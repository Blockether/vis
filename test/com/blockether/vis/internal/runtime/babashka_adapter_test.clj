(ns com.blockether.vis.internal.runtime.babashka-adapter-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.net StandardProtocolFamily UnixDomainSocketAddress]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]))

(defn- package-file
  []
  (let [os
        ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))

        arch
        ({"aarch64" "arm64" "amd64" "x64"} (System/getProperty "os.arch"))

        file
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]

    (when (.isFile file) file)))

(defn- with-worker
  [archive serve! f]
  (let [adapter
        (runtime/new-variant babashka/adapter {})

        dir
        ^java.io.File (runtime/install! adapter {:archive archive})

        scratch
        (Files/createTempDirectory (.toPath (io/file "/tmp")) "bb-" (make-array FileAttribute 0))

        socket
        (.resolve scratch "s")]

    (try
      (with-open [server (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
        (.bind server (UnixDomainSocketAddress/of socket))
        (let [argv [(str (io/file dir "bb")) "--config" (str (io/file dir "bb.edn")) "--classpath"
                    (str dir) (str (io/file dir "worker.clj")) (str socket) "fixture"]
              process (.start (ProcessBuilder. ^java.util.List argv))
              accept (future (.accept server))]

          (try (with-open [^SocketChannel channel
                           (or (deref accept 5000 nil)
                               (throw (ex-info "The Babashka worker did not connect." {})))]
                 (let [connection (peer/peer-over channel)
                       pump (future (peer/pump! connection serve! (constantly "Worker stopped.")))]

                   (try (f #(peer/request! connection % 5000))
                        (finally (.close channel) (deref pump 5000 nil) (future-cancel pump)))))
               (finally (.destroyForcibly process)
                        (.waitFor process 5 TimeUnit/SECONDS)
                        (future-cancel accept)))))
      (finally (checkpoint/delete-tree! (.toFile scratch)) (checkpoint/delete-tree! dir)))))

(defdescribe
  adapter-wire
  (when-let [archive (package-file)]
    (it
      "uses one call per tool and captures checkpoint values as JSON"
      (let [calls (atom [])
            serve! (fn [connection {:strs [tool payload id]}]
                     (swap! calls conj [tool (json/read-json payload)])
                     (when (peer/claim-reply! connection id)
                       (peer/send-line! connection
                                        {"id" id
                                         "value" (wire/json-str {"value" (if (= tool "start")
                                                                           {"__vis_host_task__"
                                                                            {"id" "task-1"}}
                                                                           "ok")})})))]

        (with-worker
          archive
          serve!
          (fn [request!]
            (let [run! (fn [source]
                         (request! {"op" "run_block"
                                    "code" source
                                    "context" {"session" {} "roots" {} "typed_handles" true}}))
                  capture! #(request! {"op" "capture"})]

              (expect (= "json" (get (request! {"op" "install_runtime"}) "capture_codec")))
              (request! {"op" "install_sdk" "code" {"source" "nil"}})
              (request! {"op" "bind_tools"
                         "code" {"tools"
                                 (mapv (fn [tool]
                                         {"id" tool "name" (str "vis/" tool) "keywords" true})
                                       ["show" "edit" "attach" "start" "use"])}})
              (expect
                (=
                  {"stdout" "ok\nok\nok\nok\n"}
                  (run!
                    (str
                      "(def nothing nil) (def sample (with-meta {:k (list 'ns/x 1/3 4N "
                      "9007199254740992 1.25M -0.0 \\c) :s #{true false}} {:m :kept})) "
                      "(def unsupported (Object.)) (defn printer [] (prn nothing sample (meta sample))) "
                      "(do (require '[clojure.string :as s]) "
                      "(defmacro upper [x] `(s/upper-case ~x)) "
                      "(defn ^{:private true} matched [] (upper (re-find #\"[a-z]+\" \"abc1\")))) "
                      "(println (vis/show \"missing.txt\" {:limit 4})) "
                      "(println (vis/edit \"missing.txt\" \"a\" \"b\")) "
                      "(println (vis/attach \"missing.png\")) "
                      "(println (vis/use [(vis/start)]))"))))
              (expect (= [["show" {"args" ["missing.txt"] "kwargs" {"limit" 4}}]
                          ["edit" {"args" ["missing.txt" "a" "b"] "kwargs" nil}]
                          ["attach" {"args" ["missing.png"] "kwargs" nil}]
                          ["start" {"args" [] "kwargs" nil}]
                          ["use"
                           {"args" [[{"__vis_handle__" {"kind" "task" "id" "task-1"}}]]
                            "kwargs" nil}]]
                         @calls))
              (let [before (run! "(printer)")
                    state (capture!)]

                (expect (seq (get (json/read-json (get state "source")) "forms")))

                (expect (= {"unsupported" "not_serializable"} (get state "omissions")))
                (expect (contains? (get state "values") "nothing"))
                (expect (nil? (get-in state ["values" "nothing"])))
                (expect (= "metadata" (get-in state ["values" "sample" "type"])))
                (run! "(doseq [n '[nothing sample unsupported printer upper matched]] (ns-unmap *ns* n))")
                (request! {"op" "restore" "code" state})
                (expect (= before (run! "(printer)")))
                (expect (= {"stdout" "ABC\ntrue\n"}
                           (run! "(println (matched)) (println (:private (meta #'matched)))")))
                (request! {"op" "restore" "code" {"source" "(defn legacy [] 17)"}})
                (expect (= {"stdout" "17\n"} (run! "(println (legacy))")))))))))))
