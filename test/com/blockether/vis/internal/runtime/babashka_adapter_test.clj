(ns com.blockether.vis.internal.runtime.babashka-adapter-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.guest :as guest]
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

(defdescribe callback-handshake
  (it "closes a worker with an unknown protocol before installing the SDK"
      (let [ops (atom [])
            closes (atom 0)]
        (with-redefs [worker/start-runtime-peer! (fn [& _] {:close! #(swap! closes inc)})
                      peer/request! (fn [_ {:strs [op]} _]
                                      (swap! ops conj op)
                                      {"protocol" 4 "version" "1.12.214" "sdk" 2 "capture_codec" "json"})]
          (let [problem (try (#'babashka/start! (io/file ".") {:environment {:session-id "fixture"}})
                             (catch clojure.lang.ExceptionInfo e (ex-message e)))]
            (expect (= "Babashka worker protocol does not match." problem))
            (expect (= ["install_runtime"] @ops))
            (expect (= 1 @closes)))))))

(defdescribe legacy-callbacks
  (it "uses JSON strings after the handshake with an older pinned worker"
      (let [serve (atom nil)
            replies (atom [])
            peer {:serving (atom {1 {}})}]
        (with-redefs [worker/start-runtime-peer! (fn [_ _ _ _ _ handle!]
                                                   (reset! serve handle!)
                                                   {:close! (constantly nil)})
                      peer/request! (fn [_ {:strs [op]} _]
                                      (when (= "install_runtime" op)
                                        {"protocol" 2 "version" "1.12.214" "sdk" 2 "capture_codec" "json"}))
                      guest/handler (constantly identity)
                      peer/send-line! (fn [_ frame] (swap! replies conj frame))]
          (let [context (#'babashka/start! (io/file ".") {:environment {:session-id "fixture"}})]
            (try
              (swap! (:active context) assoc "block-1" apply)
              (@serve peer {"id" 1 "session" "fixture" "call" "block-1" "op" "host_call" "tool" "echo"
                            "payload" "{\"args\":[\"ok\"],\"kwargs\":null}"})
              (expect (= [{"id" 1 "value" "{\"value\":\"ok\"}"}] @replies))
              (finally (runtime/cancel! babashka/adapter context false))))))))

(defdescribe callback-service
  (it "normalizes each result once and returns normalization errors to the guest"
      (let [value {:fixture-value {:item-name Double/POSITIVE_INFINITY "literal-key" [nil :fixture/ok]}}
            calls (atom 0)
            normalize wire/->wire
            context {:session "fixture" :active (atom {"block-1" apply})}
            invoke (fn [] (#'babashka/sdk-service context {"session" "fixture" "call" "block-1"
                                                            "op" "host_call" "tool" "echo"
                                                            "payload" {"args" [] "kwargs" nil}}))]
        (with-redefs [guest/handler (constantly (constantly value))
                      wire/->wire (fn [x]
                                    (when (and (map? x) (or (contains? x :fixture-value)
                                                            (contains? x "fixture_value")))
                                      (swap! calls inc))
                                    (normalize x))]
          (expect (= {"value" {"value" {"fixture_value" {"item_name" nil "literal-key" [nil "fixture/ok"]}}}}
                     (invoke)))
          (expect (= 1 @calls)))
        (with-redefs [guest/handler (constantly (constantly {:some-key 1 "some_key" 2}))]
          (let [reply (invoke)]
            (expect (= "Ambiguous wire key some_key" (get-in reply ["value" "error"])))
            (expect (= "wire/key-collision" (get-in reply ["value" "error_data" "type"])))))))
  (it "refuses a callback outside the owning call and drops a cancelled reply"
      (let [calls (atom 0)
            context {:session "fixture" :active (atom {"block-1" apply})}
            message {"id" 1 "session" "fixture" "call" "block-1" "op" "host_call"
                     "tool" "echo" "payload" {"args" [] "kwargs" nil}}
            peer {:serving (atom {1 {}})}
            frames (atom [])]
        (with-redefs [guest/handler (constantly (fn [] (swap! calls inc)))
                      peer/send-line! (fn [_ frame] (swap! frames conj frame))]
          (doseq [outside [(assoc message "session" "other") (assoc message "call" "old-block")]]
            (expect (= {"value" {"error" "The tool is not bound to this block."}}
                       (#'babashka/sdk-service context outside))))
          (doseq [payload ["{\"args\":[],\"kwargs\":null}" {"args" [] "kwargs" []}]]
            (expect (= {"value" {"error" "Invalid guest tool arguments."}}
                       (#'babashka/sdk-service context (assoc message "payload" payload)))))
          (expect (zero? @calls))
          (expect (peer/claim-reply! peer 1))
          (#'babashka/serve! context peer message)
          (expect (empty? @frames))))))

(defdescribe
  adapter-wire
  (when-let [archive (package-file)]
    (it "exchanges structured callbacks and keeps tool errors separate from transport errors"
        (let [text "a\n\"\\é"
              requests (atom [])
              serve! (fn [connection {:strs [tool id] :as frame}]
                       (swap! requests conj frame)
                       (when (peer/claim-reply! connection id)
                         (peer/send-line! connection
                                          (case tool
                                            "echo" {"id" id "value" {"value" (get frame "payload")}}
                                            "empty" {"id" id "value" {"value" nil}}
                                            "refuse" {"id" id "value" {"error" "Tool refused."
                                                                       "error_data" {"count" 2}}}
                                            "disconnect" {"id" id "error" "Transport failed."}))))]
          (with-worker archive serve!
            (fn [request!]
              (expect (= 3 (get (request! {"op" "install_runtime"}) "protocol")))
              (request! {"op" "install_sdk" "code" {"source" "nil"}})
              (let [result (request!
                             {"op" "run_block" "call" "block-1"
                              "context" {"session" {} "roots" {}}
                              "code" (str "(println (= [" (wire/json-str text) " nil] "
                                          "(get (vis/call \"echo\" " (wire/json-str text) " nil) \"args\"))) "
                                          "(println (nil? (vis/call \"empty\"))) "
                                          "(doseq [tool [\"refuse\" \"disconnect\"]] "
                                          "(try (vis/call tool) (catch Exception e "
                                          "(println (ex-message e) (get (ex-data e) \"count\")))))")})]
                (expect (= {"stdout" "true\ntrue\nTool refused. 2\nTransport failed. nil\n"} result))
                (expect (= 4 (count @requests)))
                (expect (= {"args" [text nil] "kwargs" nil} (get (first @requests) "payload"))))))))
    (it
      "uses one call per tool and captures checkpoint values as JSON"
      (let [calls (atom [])
            serve! (fn [connection {:strs [tool payload id]}]
                     (swap! calls conj [tool payload])
                     (when (peer/claim-reply! connection id)
                       (peer/send-line! connection
                                        {"id" id
                                         "value" {"value" (if (= tool "start")
                                                             {"__vis_host_task__" {"id" "task-1"}}
                                                             "ok")}})))]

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
                           (run! "(println (matched)) (println (:private (meta #'matched)))")))))))))))
