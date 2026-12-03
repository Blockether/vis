(ns com.blockether.vis.internal.runtime.guest-contract-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.foundation.shim-file :as shim-file]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-descriptor :as guest-descriptor]
            [com.blockether.vis.internal.runtime.guest-render :as render]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io BufferedReader File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util UUID]))

(set! *warn-on-reflection* true)

(def ^:private fixture
  (delay (json/read-json (slurp (io/resource "vis-contract/fixtures/guest-protocol.json")))))

(defn- matches!
  [definition value]
  (let [fault (document/explain-json "runtime" definition value)]
    (expect (nil? fault) (str definition ": " (document/explain-text fault value)))))

(defn- sample [definition]
  (some #(when (= definition (get % "definition")) (get % "value")) (get @fixture "valid")))

(defdescribe contract-values
  (it "accepts the valid frames and refuses the invalid ones"
      (doseq [{:strs [definition value also]} (get @fixture "valid")]
        (matches! definition value)
        (when also (matches! also value))
        (case definition
          "host_call_request" (matches! "host_call_arguments" (json/read-json (get value "payload")))
          "host_call_reply" (matches! "host_call_result" (json/read-json (get value "value")))
          nil))
      (doseq [{:strs [definition value reason]} (get @fixture "invalid")]
        (expect (not (document/valid-json? "runtime" definition value)) reason)))
  (it "accepts the guest language descriptors"
      (doseq [language [:python :clojure]]
        (matches! "guest_language_descriptor" (guest-descriptor/descriptor language))))
  (it "accepts all declared Clojure bindings and an extension binding"
      (let [spec {:ext/name "fixture"
                  :ext/engine {:ext.engine/alias 'fixture
                               :ext.engine/symbols [{:ext.symbol/symbol 'echo
                                                     :ext.symbol/fn identity
                                                     :ext.symbol/call {:pos ["value"]}
                                                     :ext.symbol/tag :observation
                                                     :ext.symbol/description "Return a value."}]}}
            bound {"fixture_echo" {:sym 'fixture_echo :val identity}}
            rows (guest/catalog {:environment {:extensions (atom [spec])}} :clojure bound)]
        (expect (some #(= "fixture/echo" (get % "name")) rows))
        (doseq [row rows]
          (matches! "binding_row" (wire/->wire row)))))
  (it "accepts MCP bindings with and without a tool input schema"
      (let [schema {"type" "object"}]
        (with-redefs [guest/bound-row (constantly {})
                      mcp/guest-catalog (constantly {"attributes" {"echo" "echo"}})]
          (doseq [expected [nil schema]]
            (let [rows (#'guest/mcp-rows {:language :clojure} "fixture" "fixture" [{"name" "echo" "input_schema" expected}])
                  row (get rows "fixture.echo")]
              (expect (= expected (get row "contract")))
              (matches! "binding_row" row))))))
  (it "accepts the typed error from the Python file door"
      (let [door (get-in (first (extension/ext-sandbox-shims shim-file/vis-extension))
                         [:shim/bindings "__vis_file_call__"])
            request (sample "file_request")
            error (door (assoc-in request ["args" 1 "limit"] false))]
        (matches! "file_request" request)
        (matches! "file_error_envelope" error)
        (expect (= {"__vis_file_error__" {"kind" "ValueError" "message" "show: limit must be a positive integer"}}
                   error))))
  (it "accepts host page tokens, print, bytes and binding changes"
      (let [bytes (sample "bytes_envelope")
            store (pages/new-store)
            echo (guest/handler {:tools (atom {"byte_echo" {:val identity}})} "byte_echo")
            bind (guest/block-context {:mcp-bindings (atom {"fixture.echo" {}})})
            reply (render/grep-reply "more: next \"offset\": 5" {"query" "x"})
            page (pages/seal store "owner" reply)]
        (matches! "page_envelope" page)
        (let [request (get-in page ["__vis_page__" "all"])]
          (matches! "page_all" request)
          (expect (= (get-in reply ["__vis_page__" "all" "replay"])
                     (pages/replay! store "owner" request)))
          (expect (try (pages/replay! store "neighbor" request) false
                       (catch clojure.lang.ExceptionInfo _ true))))
        (matches! "print_envelope"
                  (render/attachment-reply {"filename" "a.txt" "media_type" "text/plain" "size" 2}
                                           (.getBytes "a\n" "UTF-8") {}))
        (let [row {"op" "_bash_logs" "id" "demo" "status" "running" "out" "some log"}
              logs (host/guest-display (assoc-in page ["__vis_page__" "data"] row))]
          (matches! "page_envelope" logs)
          (expect (= "shell demo: running\nsome log" (get-in logs ["__vis_page__" "display"]))))
        (matches! "bytes_envelope" (echo bytes))
        (matches! "block_context_delta" bind)
        (expect (= ["fixture.echo"] (get-in bind ["__vis_bind__" "remove"]))))))

(defdescribe council-references
  (it "uses task ownership and kind, not caller fields, to resolve a child"
      (let [reference {"__vis_handle__" {"kind" "task" "id" "attempt"}}
            args [[{"child" reference "task" "Follow up"}
                   {"after" [reference "a2"] "task" "Check"}]]]
        (with-redefs [task/guest-task (fn [sid id]
                                      (when (= id "attempt")
                                        (case sid
                                          "parent" {:kind :subagent :child-session-id "owned-child"}
                                          "other" {:kind :task :child-session-id "wrong-kind"}
                                          nil)))]
          (matches! "task_reference" reference)
          (expect (= [[{"child" "owned-child" "task" "Follow up"}
                       {"after" ["owned-child" "a2"] "task" "Check"}]]
                     (host/council-arguments "parent" args)))
          (doseq [sid ["other" "neighbor"]]
            (expect (try (host/council-arguments sid args) false
                         (catch clojure.lang.ExceptionInfo _ true))))))))

(defn- worker-package
  []
  (let [os ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))
        arch ({"aarch64" "arm64" "amd64" "x64" "x86_64" "x64"} (System/getProperty "os.arch"))
        file (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]
    (when (.isFile file) file)))

(defn- tap-reader
  [^BufferedReader reader frames]
  (proxy [BufferedReader] [reader]
    (readLine []
      (when-let [line (.readLine reader)]
        (swap! frames conj (json/read-json line))
        line))))

(defn- trace-worker!
  [archive outbound inbound]
  (let [adapter (runtime/new-variant babashka/adapter {})
        ^File installed (runtime/install! adapter {:archive archive})
        root (.toFile (Files/createTempDirectory "vis-guest-contract-" (make-array FileAttribute 0)))
        path (.getCanonicalPath root)
        sample-file (io/file root "example.txt")
        env {:session-id (str (UUID/randomUUID))
             :workspace/root path
             :jail-policy-fn (constantly {:allow-read-write [path] :net-enabled? false})}
        handler guest/handler
        send! peer/send-line!
        pump! peer/pump!]
    (try
      ;; Use the staged executable with the guest sources in this checkout.
      (doseq [source ["worker.clj" "vis.clj" "bb.edn"]]
        (io/copy (io/file "packages/vis-runtime-babashka" source) (io/file installed source)))
      (spit sample-file "first\nsecond\nthird\n")
      (with-redefs [guest/handler (fn [ctx tool]
                                  (if (= "fixture_error" tool)
                                    (fn [] (throw (ex-info "Tool failed." {:retry-count 2})))
                                    (handler ctx tool)))
                    peer/send-line! (fn [connection frame]
                                     (swap! outbound conj (wire/->wire frame))
                                     (send! connection frame))
                    peer/pump! (fn [connection serve reason]
                                 (pump! (update connection :reader tap-reader inbound) serve reason))]
        (let [context (runtime/start! adapter {:environment env})]
          (try
            (runtime/bind-data! adapter context 'label "data")
            (with-redefs [checkpoint/read-state
                          (constantly {:source "(defn answer [] n)" :values {"n" (.getBytes "42" "UTF-8")}})]
              (runtime/restore! adapter context (:session-id env)))
            (let [result (runtime/eval-block!
                           adapter env
                           (str "(println label (answer))"
                                "(let [page (vis/show \"example.txt\" {:limit 1})] "
                                "  (println (vis/next-page page)) (println (vis/all page))"
                                "  (println :walk (mapv :next-offset (vis/pages page 3)))"
                                "  (println :zero (count (vis/pages page 0)))"
                                "  (try (vis/pages page -1) (catch Exception e (println :invalid (ex-message e)))))"
                                "(vis/edit \"example.txt\" \"first\" \"revised\")"
                                "(try (vis/call \"fixture_error\") "
                                "(catch Exception e (println \"Retry count:\" (get (ex-data e) \"retry_count\"))))"
                                "(throw (ex-info \"test block error\" {}))")
                           {:runtime/context context})]
              (expect (str/includes? (:stdout result) "data 42"))
              (expect (str/includes? (:stdout result) "second"))
              (expect (str/includes? (:stdout result) "Retry count: 2"))
              (expect (str/includes? (:stdout result) "example.txt  1-3 of 3\n1│ first\n2│ second"))
              (expect (str/includes? (:stdout result) ":walk [2 3 nil]"))
              (expect (str/includes? (:stdout result) ":zero 0"))
              (expect (str/includes? (:stdout result) ":invalid The page count must be a non-negative integer."))
              (expect (= "test block error" (get-in result [:error :message])))
              (expect (= "revised\nsecond\nthird\n" (slurp sample-file))))
            (expect (= "value" (get (:inventory (runtime/capture adapter context)) "n")))
            (finally (runtime/cancel! adapter context false)))))
      (finally
        (checkpoint/delete-tree! installed)
        (checkpoint/delete-tree! root)))))

(def ^:private reply-definitions
  {"install_runtime" "reply_runtime_features"
   "install_sdk" "reply_ack"
   "bind_tools" "reply_ack"
   "bind_data" "reply_ack"
   "capture" "reply_capture"
   "restore" "reply_ack"
   "run_block" "reply_run_block"})

(defdescribe contract-frames
  (when (= "1" (System/getenv "VIS_REQUIRE_BABASHKA_E2E"))
    (it "has the staged executable for this host"
        (expect (some? (worker-package)))))
  (when-let [archive (worker-package)]
    (it "accepts the frames that a Babashka worker and the host exchange"
        (let [outbound (atom [])
              inbound (atom [])]
          (trace-worker! archive outbound inbound)
          (let [requests (filter #(contains? % "op") @outbound)
                ops (into {} (map (juxt #(get % "id") #(get % "op"))) requests)
                replies (remove #(or (contains? % "op") (contains? % "event")) @inbound)]
            (expect (= (set (keys reply-definitions)) (set (vals ops))))
            (expect (= (set (keys ops)) (into #{} (map #(get % "id")) replies)))
            (let [tools (frequencies (keep #(get % "tool") @inbound))
                  [next-call all-call pages-call zero-call invalid-call]
                  (for [frame @inbound :when (= "__vis_page_call__" (get frame "tool"))]
                    (first (get (json/read-json (get frame "payload")) "args")))
                  page (some (fn [frame]
                               (when (and (not (contains? frame "op")) (string? (get frame "value")))
                                 (get-in (json/read-json (get frame "value")) ["value" "__vis_page__"])))
                             @outbound)]
              (expect (= {"show" 1 "edit" 1 "__vis_page_call__" 5 "fixture_error" 1} tools))
              (expect (= (get page "next") next-call))
              (expect (= (get page "all") all-call))
              (let [batch (assoc (get page "all") "door" "page_pages")]
                (expect (= (assoc batch "max_pages" 3) pages-call))
                (expect (= (assoc batch "max_pages" 0) zero-call))
                (expect (= (assoc batch "max_pages" -1) invalid-call)))
              (let [calls (filter #(= "__vis_page_call__" (get % "tool")) @inbound)
                    responses (into {} (map (fn [frame] [(get frame "id") (get frame "value")]))
                                    (remove #(contains? % "op") @outbound))
                    result (fn [frame] (get (json/read-json (get responses (get frame "id"))) "value"))]
                (matches! "page_pages_result" (result (nth calls 2)))
                (matches! "page_pages_result" (result (nth calls 3)))))
            (expect (some #(= "block_stdout" (get % "event")) @inbound))
            (doseq [frame @outbound]
              (if (contains? frame "op")
                (matches! "host_to_guest_request" frame)
                (do (matches! "host_call" frame)
                    (matches! "host_call_result" (json/read-json (get frame "value"))))))
            (doseq [frame @inbound]
              (cond (contains? frame "op")
                    (let [{:strs [args] :as payload} (json/read-json (get frame "payload"))
                          tool (get frame "tool")
                          replay (assoc payload "tool" tool)]
                      (matches! "host_call" frame)
                      (matches! "host_call_arguments" payload)
                      (when (#{"show" "edit"} tool)
                        (matches! "file_request" replay))
                      (when (= "__vis_page_call__" tool)
                        (let [request (first args)]
                          (case (get request "door")
                            "page_pages" (when-not (neg? (get request "max_pages")) (matches! "page_pages_request" request))
                            "page_all" (matches! "page_all_request" request)
                            "page_next" (matches! "page_next" request)))))
                    (contains? frame "event")
                    (matches! "guest_to_host_event" frame)
                    :else
                    (do (matches! "guest_to_host_reply" frame)
                        (matches! (get reply-definitions (get ops (get frame "id"))) frame)))))))))
