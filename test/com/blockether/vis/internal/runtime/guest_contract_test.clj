(ns com.blockether.vis.internal.runtime.guest-contract-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.foundation.shim-file :as shim-file]
            [com.blockether.vis.internal.python.env :as python]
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
           [java.nio.file Files Path]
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
  (it "publishes a reserved wire id for each built-in UI door"
      (let [app-op (fn [_ op app & _] {"operation" op "app" app})
            bound {"ui_state" {:sym 'ui_state :val (constantly "extension")}}
            ctx {:tools (atom bound) :language :clojure}
            catalog (into {} (map (juxt #(get % "name") identity)) (guest/catalog ctx :clojure bound))]
        (with-redefs-fn {#'guest/app-op app-op}
          (fn []
            (doseq [[member operation args]
                    [["state" "state" ["a"]] ["events" "events" ["a"]] ["changed" "watch" ["a"]]
                     ["patch" "patch" ["a" []]] ["close" "close" ["a"]]]
                    :let [binding (get catalog (str "vis.ui/" member))
                          legacy (str "ui." member)
                          tool (str "__vis_ui_" member "__")
                          request {"tool" tool "args" args "kwargs" nil}]]
              (matches! "binding_row" binding)
              (matches! "tool_request" request)
              (matches! "operation_name" tool)
              (expect (= tool (get binding "id")))
              (expect (= {"operation" operation "app" "a"}
                         (apply (guest/handler ctx tool) args)
                         (apply (guest/handler ctx legacy) args))))
            (expect (= "extension" ((guest/handler ctx "ui_state"))))
            (expect (= (get-in catalog ["vis.ui/state" "contract"])
                       ((guest/handler ctx "contract") "ui.state")))))))
  (it "finds a UI tool by its original dotted name"
      (let [apropos (guest/handler {:language :clojure} "apropos")]
        (expect (= ["vis.ui/state"] (mapv #(get % "name") (apropos "^ui\\.state$"))))))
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
  (it "sends only the published file error fields for an invalid path"
      (let [door (get-in (first (extension/ext-sandbox-shims shim-file/vis-extension))
                         [:shim/bindings "__vis_file_call__"])
            request (assoc-in (sample "file_request") ["args" 0] nil)
            error (door request)]
        (matches! "file_error_envelope" error)
        (expect (= {"__vis_file_error__" {"kind" "TypeError" "message" "Give a file path string."}} error))))
  (it "selects attachment versions before making guest rows"
      (let [guest-list (guest/handler {} "attachments")
            bridge (get (attach/attach-bridge-bindings) "__vis_list_attachments__")
            source [{:id "v2" :filename "chart.png" :version 2 :media-type "image/png"}
                    {:id "notes" :filename "notes.txt" :version 1}
                    {:id "v1" :filename "chart.png" :version 1 :media-type "image/png"}]]
        ;; Another namespace can leave an outside source, such as MCP resources.
        (with-redefs-fn {#'attach/outside-sources (atom (sorted-map))}
          (fn []
            (binding [mpl/*attachment-reader* {:list (constantly source)}]
              (let [expected (mapv #(update-keys % (fn [k] (str/replace k "-" "_")))
                                     (json/read-json (bridge "chart.png")))
                    decoded (atom 0)
                    read-json json/read-json]
                (with-redefs [json/read-json (fn [& args] (swap! decoded inc) (apply read-json args))]
                  (let [actual (guest-list "chart.png")]
                    (expect (= ["v1" "v2"] (mapv #(get % "id") actual)))
                    (expect (= expected actual))
                    (expect (= "image/png" (get-in actual [0 "media_type"])))
                    (expect (= ["v2" "notes" "v1"] (mapv #(get % "id") (guest-list))))
                    (expect (zero? @decoded))))))))))
  (it "returns the gateway's typed version error and message"
      (let [door (get (attach/attach-bridge-bindings) "__vis_get_attachment__")]
        (binding [mpl/*attachment-reader* {:list (constantly [])}]
          (doseq [[version kind] [["first" "ValueError"] [[] "TypeError"]]]
            (let [reply (door "chart.png" version true)]
              (matches! "guest_value" reply)
              (expect (= {"version_error" kind
                          "message" (str "get_attachment: version must be an integer, got " (wire/json-str version))}
                         (select-keys reply ["version_error" "message"]))))))))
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
            (runtime/eval-block! adapter env "(def n 42) (defn answer [] n)" {:runtime/context context})
            (let [state (runtime/capture adapter context)]
              (runtime/eval-block! adapter env "(ns-unmap *ns* 'answer) (ns-unmap *ns* 'n)"
                                   {:runtime/context context})
              (with-redefs [checkpoint/read-state (constantly state)]
                (runtime/restore! adapter context (:session-id env))))
            (let [result (runtime/eval-block!
                           adapter env
                           (str "(println label (answer))"
                                "(let [page (vis/show \"example.txt\" {:limit 1})] "
                                "  (println (vis/next-page page)) (println (vis/all page))"
                                "  (println :walk (mapv :next-offset (vis/pages page 3)))"
                                "  (println :zero (count (vis/pages page 0)))"
                                "  (try (vis/pages page -1) (catch Exception e (println :invalid (ex-message e)))))"
                                "(vis/edit \"example.txt\" \"first\" \"revised\")"
                                "(try (vis/wait-first []) (catch Exception e (println (ex-message e))))"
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
              (expect (str/includes? (:stdout result) "wait takes a host handle or a nonempty list of host handles"))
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
                    (get-in frame ["payload" "args" 0]))
                  page (some (fn [frame]
                               (when-not (contains? frame "op")
                                 (get-in frame ["value" "value" "__vis_page__"])))
                             @outbound)]
              (expect (= {"show" 1 "edit" 1 "__vis_page_call__" 5 "fixture_error" 1 "wait_first" 1} tools))
              (expect (= (get page "next") next-call))
              (expect (= (get page "all") all-call))
              (let [batch (assoc (get page "all") "door" "page_pages")]
                (expect (= (assoc batch "max_pages" 3) pages-call))
                (expect (= (assoc batch "max_pages" 0) zero-call))
                (expect (= (assoc batch "max_pages" -1) invalid-call)))
              (let [calls (filter #(= "__vis_page_call__" (get % "tool")) @inbound)
                    responses (into {} (map (fn [frame] [(get frame "id") (get frame "value")]))
                                    (remove #(contains? % "op") @outbound))
                    result (fn [frame] (get-in responses [(get frame "id") "value"]))]
                (matches! "page_pages_result" (result (nth calls 2)))
                (matches! "page_pages_result" (result (nth calls 3)))))
            (expect (some #(= "block_stdout" (get % "event")) @inbound))
            (doseq [frame @outbound]
              (if (contains? frame "op")
                (matches! "host_to_guest_request" frame)
                (matches! "babashka_host_call_reply" frame)))
            (doseq [frame @inbound]
              (cond (contains? frame "op")
                    (let [{:strs [args] :as payload} (get frame "payload")
                          tool (get frame "tool")
                          replay (assoc payload "tool" tool)]
                      (matches! "babashka_host_call_request" frame)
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

(defn- with-scoped-search
  [f]
  (let [attrs
        (make-array FileAttribute 0)

        ^Path root
        (.toRealPath (Files/createTempDirectory "vis-grep-root-" attrs)
                     (make-array java.nio.file.LinkOption 0))

        ^Path other
        (.toRealPath (Files/createTempDirectory "vis-grep-other-" attrs)
                     (make-array java.nio.file.LinkOption 0))

        outside
        (.resolve other "scope-marker.txt")

        protected
        (.resolve root "scope-marker-denied.txt")

        policy
        {:allow-read-write [(str root)] :deny-read [(str protected)] :net-enabled? false}

        env
        {:session-id (str (UUID/randomUUID))
         :workspace/root (str root)
         :jail-policy-fn (constantly policy)
         :security-policy {:jail-enabled true :process-jail policy}}]

    (try (spit (.toFile outside) "scope-marker outside\n")
         (spit (.toFile protected) "scope-marker protected\n")
         (spit (.toFile (.resolve root "scope-marker-ok.txt")) "scope-marker allowed\n")
         (Files/createSymbolicLink (.resolve root "scope-marker-link.txt") outside attrs)
         (binding [extension/*current-environment* env]
           (f env
              (select-keys (extension/builtin-sandbox-bindings (constantly env)) ['grep])
              (str outside)))
         (finally (checkpoint/delete-tree! (.toFile root))
                  (checkpoint/delete-tree! (.toFile other))))))

(defn- expect-scoped-search!
  [outcome]
  (expect (nil? (:error outcome)) (pr-str (:error outcome)))
  (let [text (:stdout outcome)]
    (doseq [label ["absolute" "symlink"]]
      (expect (str/includes? text (str label ": ")))
      (expect (re-find (re-pattern (str label ": .*escapes the allowed workspace roots")) text)))
    (expect (str/includes? text "scope-marker allowed"))
    (doseq [name ["scope-marker outside" "scope-marker-denied.txt" "scope-marker-link.txt"]]
      (expect (not (str/includes? (last (str/split text #"sweep: " 2)) name))))))

(defdescribe
  scoped-python-tools
  (it
    "applies session access to grep roots and files in the sandbox"
    (with-scoped-search
      (fn [env bindings outside]
        (let [root
              (:workspace/root env)

              {:keys [python-context]}
              (python/create-python-context bindings
                                            (constantly [root])
                                            {:worker? true
                                             :enabled? false
                                             :jail-enabled? true
                                             :session-id (:session-id env)
                                             :worker-policy-fn (:jail-policy-fn env)}
                                            nil)]

          (try
            (expect-scoped-search!
              (python/run-python-block
                python-context
                (str
                  "for label, path in [('absolute', " (pr-str outside)
                  "), ('symlink', 'scope-marker-link.txt')]:\n" "    try:\n"
                  "        print(label + ': ' + str(await grep(query='scope-marker', paths=[path])))\n"
                  "    except Exception as error:\n"
                  "        print(label + ': ' + str(error))\n"
                  "print('sweep: ' + str(await grep(query='scope-marker')))\n")))
            (finally (python/dispose-python-context! python-context)))))))
  (it
    "sends incomplete apps and empty waits to the gateway"
    (let [{:keys [python-context]} (python/create-python-context {} nil nil nil)]
      (try (let [calls (atom [])
                 answer @#'host/answer
                 result
                 (with-redefs-fn {#'host/answer
                                  (fn [tool f args]
                                    (when (#{"__vis_attach_page__" "__vis_wait_first__"} tool)
                                      (swap! calls conj tool))
                                    (answer tool f args))}
                   #(python/run-python-block
                      python-context
                      (str
                        "try:\n    attach({'placement': 'attachment'})\n"
                        "except Exception as error:\n    print(type(error).__name__, error)\n"
                        "try:\n    await wait([])\n"
                        "except Exception as error:\n    print(type(error).__name__, error)\n")))]

             (expect (nil? (:error result)) (pr-str (:error result)))
             (expect (= ["__vis_attach_page__" "__vis_wait_first__"] @calls))
             (expect (str/includes? (:stdout result) "VisToolError Invalid live view:"))
             (expect (str/includes? (:stdout result) "nodes"))
             (expect (str/includes?
                       (:stdout result)
                       "TypeError wait takes a host handle or a nonempty list of host handles")))
           (finally (python/dispose-python-context! python-context))))))

(defdescribe
  scoped-babashka-tools
  (when-let [archive (worker-package)]
    (it
      "applies session access to grep roots and files in the sandbox"
      (with-scoped-search
        (fn [env bindings outside]
          (let [adapter (runtime/new-variant babashka/adapter {})
                installed (runtime/install! adapter {:archive archive})]

            (try
              (doseq [source ["worker.clj" "vis.clj" "bb.edn"]]
                (io/copy (io/file "packages/vis-runtime-babashka" source)
                         (io/file installed source)))
              (let [context (runtime/start! adapter {:environment env :bindings bindings})]
                (try
                  (let
                    [result
                     (runtime/eval-block!
                       adapter
                       env
                       (str
                         "(doseq [[label path] [[\"absolute\" " (pr-str outside)
                         "] [\"symlink\" \"scope-marker-link.txt\"]]]"
                         "  (try (println (str label \": \" (vis/grep {:query \"scope-marker\" :paths [path]})))"
                         "       (catch Exception e (println (str label \": \" (ex-message e))))))"
                         "(println (str \"sweep: \" (vis/grep {:query \"scope-marker\"})))")
                       {:runtime/context context})]
                    (expect-scoped-search! result))
                  (finally (runtime/cancel! adapter context false))))
              (finally (checkpoint/delete-tree! installed)))))))))
