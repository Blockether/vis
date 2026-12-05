(ns com.blockether.vis.internal.runtime.package-services-test
  (:require [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.harness.discovery :as discovery]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.session-services :as session-services]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.guest :as sdk]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [com.blockether.vis.internal.runtime.guest-file-fixture :as fixture-file]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]
            [com.blockether.vis.test-direct-runtime :as direct]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around defdescribe expect it set-ns-context!]])
  (:import [java.io RandomAccessFile]
           [java.nio.file CopyOption Files LinkOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util Base64]
           [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:dynamic ^:private *adapter* nil)

(set-ns-context!
  [(around [run]
     (if-let [archive (runtime-fixture/pinned-archive)]
       (let [dir (.toFile (Files/createTempDirectory "vis-sdk-package-" (make-array FileAttribute 0)))]
         (try
           (binding [packages/*registry* (atom {})]
             (binding [*adapter* (runtime-fixture/package-adapter! archive dir)]
               (run)))
           (finally (checkpoint/delete-tree! dir))))
       (run)))])

(defn- block!
  [env code & [options]]
  (let [result (guest/run-block! env code options)]
    (expect (nil? (:error result)) (pr-str {:source code :error (:error result)}))
    (:stdout result)))

(defn- check-tools!
  [env]
  (block! env (runtime-fixture/source-text "services/empty-block.txt"))
  (let [both
        (CountDownLatch. 2)

        surfaces
        '[gh.runs clj.run_tests py.run_tests js.run_tests music.status uplink.info spel.installed
          gh/alias_probe]

        bindings
        (mapv (fn [sym]
                {:id (str sym) :handler (constantly "bound")})
              surfaces)

        gh
        (assoc (first bindings)
          :summary "List runs."
          :public-contract {"parameters" [{"name" "limit" "kind" "keyword_only"}]}
          :contract {"parameters" [{"name" "limit" "kind" "keyword_only"}]}
          :parallel? true
          :handler (fn [options]
                 (.countDown both)
                 (when-not (.await both 5 TimeUnit/SECONDS)
                   (throw (ex-info "Both host calls must run together." {})))
                 (get options "limit")))

        context
        (runtime/context env)]

    (runtime/bind-tools! *adapter* context (assoc bindings 0 gh) [])
    (expect (= "[3 2]\n"
               (block! env (runtime-fixture/source-text "services/parallel-tools.txt"))))
    (expect
      (=
        "[\"bound\" \"bound\" \"bound\" \"bound\" \"bound\" \"bound\"]\n"
        (block!
          env
          (runtime-fixture/source-text "services/language-tools.txt"))))
    (expect (= "bound\n" (block! env (runtime-fixture/source-text "services/dotted-alias.txt"))))
    (expect (str/includes? (block! env (runtime-fixture/source-text "services/find-tool-help.txt")) "List runs."))
    (expect (= "limit\n"
               (block! env (runtime-fixture/source-text "services/tool-contract.txt"))))
    (runtime/bind-tools! *adapter* context [] surfaces)
    (expect (= "nil\n" (block! env (runtime-fixture/source-text "services/unbound-tool.txt"))))
    (let [doc (block! env (runtime-fixture/source-text "services/grep-help.txt"))]
      (expect (str/includes? doc "(vis/grep [spec] [spec opts])"))
      (expect (str/includes? doc "Search the workspace"))
      (expect (not (re-find #"next\(r|\.pages\(\)|\.all\(\)|StopIteration" doc))))
    (doseq [tool ["show" "ls" "edit" "bash" "fold_session"]]
      (expect (str/includes? (block! env (runtime-fixture/source-text "services/builtin-help.txt" {"form-1" tool}))
                             (str "# vis/" tool))))
    (expect (= "true\n"
               (block! env (runtime-fixture/source-text "services/builtin-contract.txt"))))))

(defn- check-context!
  [env]
  (let [counter
        (atom 0)

        project
        renderer/project-ctx]

    (with-redefs [renderer/project-ctx (fn [snapshot & [opts]]
                                         (-> (project snapshot opts)
                                             (assoc "test_value" (str @counter))
                                             (update-in ["workspace" "filesystem_roots"]
                                                        (fnil conj [])
                                                        "fixture_path = ~/fixture")))]
      (doseq [n [1 2]]
        (reset! counter n)
        (expect (= (str n " true\n")
                   (block! env
                           (runtime-fixture/source-text "services/session-context.txt"))))))))

(defn- check-discovery!
  [env]
  (expect (str/starts-with? (block! env (runtime-fixture/source-text "services/jail-help.txt")) "# jail\n"))
  (with-redefs [discovery/skills (constantly [{:name "fixture-skill" :description "Fixture summary."
                                              :body "Whole skill body."}])]
    (expect (str/includes? (block! env (runtime-fixture/source-text "services/skill-help.txt")) "Whole skill body.")))
  (expect (str/includes? (block! env (runtime-fixture/source-text "services/reject-path-help.txt")) "is not a handle"))
  (expect (= "[]\n" (block! env (runtime-fixture/source-text "services/list-definitions.txt"))))
  (block! env (runtime-fixture/source-text "services/create-definitions.txt"))
  (expect (= "[{\"name\" \"probe\", \"kind\" \"helper\"} {\"name\" \"test-value\", \"kind\" \"value\"}]\n"
             (block! env (runtime-fixture/source-text "services/list-definitions.txt"))))
  (expect (str/includes? (block! env (runtime-fixture/source-text "services/definition-help.txt")) "(defn probe"))
  (expect (= "[]\n" (block! env (runtime-fixture/source-text "services/remove-definitions.txt"))))
  (let [contracts (json/read-json
                    (block! env (runtime-fixture/source-text "services/replaced-definitions.txt")))]
    (doseq [contract contracts]
      (expect (document/valid-json? "symbol" "callable" contract)
              (pr-str (document/explain-json "symbol" "callable" contract))))
    (expect (= "observation" (get (first contracts) "tag")))
    (expect (= "mutation" (get (nth contracts 2) "tag")))
    (let [show (some #(when (= "show" (:guest/id %)) %) sdk/verbs)]
      (expect (= (assoc (extension/public-callable-contract show) "name" "vis/show"
                         "signature" "[path] [path start] [path start end] [path opts]"
                         "parameters" (mapv #(assoc % "default_source" (when (get % "default_is_none") "None"))
                                            (get (extension/public-callable-contract show) "parameters"))) (first contracts))))))

(defn- check-files!
  [env dir]
  (let [file
        (io/file dir "rows.txt")

        path
        (pr-str (.getPath file))]

    (spit file "first\r\nsecond\r\nthird\r\n")
    (expect (= "true true true\n"
               (block! env
                       (runtime-fixture/source-text "services/show-file.txt" {"form-1" path}))))
    (expect (= "true true\n"
               (block! env
                       (runtime-fixture/source-text "services/edit-file.txt" {"form-1" path}))))
    (spit file "first\r\nsecond\r\nthird\r\n")
    (expect (= "2│ changed\n3│ again\n"
               (block! env
                       (runtime-fixture/source-text "services/invalid-edit.txt" {"form-1" path}))))
    (expect (= "first\r\nchanged\r\nagain\r\nthird\r\n" (slurp file)))
    (expect (= "edit: old #1: expected one match, found 0\n"
               (block! env (runtime-fixture/source-text "services/missing-file.txt" {"form-1" path}))))
    (expect (= "ls: limit must be an int >= 1 or None, got True\n"
               (block! env (runtime-fixture/source-text "services/invalid-list-limit.txt"))))
    (expect
      (=
        "true true\n"
        (block!
          env
          (runtime-fixture/source-text "services/list-paths.txt"))))
    (expect
      (=
        "true true\n"
        (block!
          env
          (runtime-fixture/source-text "services/grep-nil-context.txt"))))))

(defn- check-write-authority!
  [env dir]
  (let [file (io/file dir "unchanged.txt")
        handler sdk/handler
        marker {"__vis_write__" {"path" (.getPath file) "data" {"__vis_bytes__" "Ygo="}}}]
    (spit file "a\n")
    (with-redefs [sdk/handler (fn [ctx tool]
                                (if (= "doc" tool) (constantly marker) (handler ctx tool)))]
      (block! env (runtime-fixture/source-text "services/write-denied.txt")))
    (expect (= "a\n" (slurp file)))))

(defn- check-tasks!
  [env]
  (expect (= "true true false\n"
             (block! env
                     (runtime-fixture/source-text "services/task-waits.txt"))))
  ;; Settle an ordinary Council child descriptor without a paid model call.
  (let [attempts
        (atom [])

        owner
        (:session-id env)]

    (with-redefs-fn {#'agents/runtime
                     (atom
                       {:run (fn [_ specs]
                               (mapv (fn [_]
                                       (let [settle
                                             (promise)

                                             {:keys [row complete!]}
                                             (task/start-manual!
                                               owner
                                               {:kind :subagent
                                                :external-settlement? true
                                                :name "fixture child"
                                                :guest-data {:child-id "a1"}
                                                :snapshot (constantly {:status "running"})}
                                               (fn [_]
                                                 (@settle (constantly {:state :cancelled}))))]

                                         (deliver settle complete!)
                                         (swap! attempts conj complete!)
                                         (task/guest-task owner (:id row))))
                                     specs))})}
      (fn []
        (try (expect (= "running true cancelled\n"
                        (block! env
                                (runtime-fixture/source-text "services/task-type.txt"))))
             (finally (doseq [settle @attempts]
                        (settle (constantly {:state :cancelled})))))))))

(defn- check-council-refs! [env language]
  (let [sid (:session-id env)
        child-id (str (random-uuid))
        seen (atom [])
        started (atom [])]
    (try
      (with-redefs-fn {#'agents/runtime
                       (atom {:run (fn [_ specs]
                                     (swap! seen conj specs)
                                     (mapv (fn [_]
                                             (let [entry (task/start-manual! sid {:kind :subagent
                                                                                 :name "fixture child"
                                                                                 :guest-data {:child-session-id child-id :child-id "a1"}}
                                                                            (fn [_]))
                                                   id (get-in entry [:row :id])]
                                               (swap! started conj id)
                                               (task/guest-task sid id)))
                                           specs))})}
        #(expect (= "ready\n"
                    (block! env
                            (if (= "python" language)
                              (str "child, = await council.run(['Check'])\n"
                                   "following, = await council.run([{'child': child, 'task': 'Again'}])\n"
                                   "print('ready')")
                              (runtime-fixture/source-text "services/council-retry.txt"))))))
      (expect (= [["Check"] [{"child" child-id "task" "Again"}]] @seen))
      (finally (doseq [id @started] (task/discard! sid id))))))

(defn- check-extension-task!
  [env]
  (let [context (runtime/context env)
        owner (:session-id env)
        task-id (atom nil)
        id "fixture.job"]
    (try
      (runtime/bind-tools! *adapter* context
        [{:id id :contract {"parameters" [{"name" "value" "required" true}]}
          :handler (fn [{:strs [value]}]
                     (let [{:keys [row complete!]} (task/start-manual! owner {:name "fixture job"} (fn [_]))]
                       (reset! task-id (:id row))
                       (complete! (constantly {:state :done :value (inc (long value))}))
                       {"__vis_host_task__" (task/guest-task owner (:id row))}))}] [])
      (expect (= "tool 42\n"
                 (block! env (runtime-fixture/source-text "services/extension-task.txt"))))
      (finally
        (runtime/bind-tools! *adapter* context [] [id])
        (when-let [id @task-id] (task/discard! owner id))))))

(defn- check-pages!
  [env path]
  (expect
    (= "true true true true true true true\n"
       (block! env
               (runtime-fixture/source-text "services/file-log-pages.txt" {"form-1" (pr-str path)})))))

(defn- check-mcp!
  [env]
  (let [sid
        (str (:session-id env))

        env
        (assoc env :session-id sid)

        server
        "bb-fixture"

        path
        (.getCanonicalPath (io/file "test/resources/mcp/fake_mcp_server.py"))]

    (try
      (expect (= [server]
                 (get (mcp/set-session-servers! sid
                                                {server {"transport" "stdio"
                                                         "command" "python3"
                                                         "args" [path "bb-parity"]}})
                      "connected")))
      (environment/sync-active-extension-symbols! env)
      (expect
        (=
          "connected\n"
          (block!
            env
            (runtime-fixture/source-text "services/mcp-context.txt"))))
      (expect
        (=
          "echo: sdk\n"
          (block!
            env
            (runtime-fixture/source-text "services/mcp-invoke.txt"))))
      (expect (str/includes? (block! env (runtime-fixture/source-text "services/mcp-doc.txt"))
                             "echo back the msg"))
      (expect (= "true\n"
                 (block! env
                         (runtime-fixture/source-text "services/mcp-call-task.txt"))))
      ;; Check the exact names again in a new block after a cache refresh.
      (expect
        (=
          "echo-dash echo-clash echo_clash\n"
          (block!
            env
            (runtime-fixture/source-text "services/mcp-named-tools.txt"))))
      (expect
        (= "first second first: hello\n"
           (block!
             env
             (runtime-fixture/source-text "services/mcp-prompts.txt"))))
      (finally (mcp/clear-session-servers! sid)))
    (expect (= "nil\n" (block! env (runtime-fixture/source-text "services/mcp-unbind.txt"))))))

(defn- wait-first-code
  [runtime-id]
  (if (= "python" runtime-id)
    (str "import asyncio\n"
         "a = await bash('sleep 5; printf parity-first')\n"
         "b = await bash('sleep 8; printf parity-later')\n"
         "done, pending = await asyncio.wait([a, b], timeout=7, return_when=asyncio.FIRST_COMPLETED)\n"
         "assert done == {a} and pending == {b}\n"
         "print(a.out)\n"
         "done, _ = await wait(b, timeout=7)\nassert b in done\nprint(b.out)")
    (runtime-fixture/source-text "services/first-completed.txt")))

(defn- check-project-path-and-wait!
  []
  (let [dir
        (.toFile (Files/createTempDirectory "vis-package-parity-" (make-array FileAttribute 0)))

        router
        (svar/make-router [{:id :lmstudio
                            :api-key "test"
                            :base-url "http://127.0.0.1:1234/v1"
                            :models [{:name "model"}]}])]

    (try
      (spit (io/file dir "vis.yml") "jail:\n  enabled: true\n")
      (binding [workspace/*workspace-root*
                (str dir)

                runtime/*adapters*
                (atom {"python" direct/adapter (runtime-fixture/pinned-id) *adapter*})]
        (doseq
          [[runtime-id file-code wait-code]
           [["python"
             "print(show('parity-rows.txt'))\nprint(edit('parity-rows.txt', 'before', 'after'))"
             (str "h = await bash('sleep 5; printf parity-wait')\n"
                  "done, pending = await wait(h, timeout=7)\nassert h in done\nprint(h.out)")]
            [(runtime-fixture/pinned-id)
             (runtime-fixture/source-text "services/project-files.txt")
             (runtime-fixture/source-text "services/project-wait.txt")]]]
          (let [file (io/file dir "parity-rows.txt")
                env (environment/create-environment router
                                                    {:runtime-id runtime-id
                                                     :db (str (io/file dir "sessions.db"))})]

            (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                 (expect (get-in env [:security-policy :jail-enabled]))
                 (spit file "before\n")
                 (expect (= "parity-rows.txt  1-1 of 1\n1│ before\n1│ after\n"
                            (block! env file-code)))
                 (expect (= "after\n" (slurp file)))
                 (expect (= "parity-wait\n" (block! env wait-code {:timeout-ms 3000})))
                 (expect (= "parity-first\nparity-later\n"
                            (block! env (wait-first-code runtime-id) {:timeout-ms 3000})))
                 (when (= (runtime-fixture/pinned-id) runtime-id)
                   (let [source (runtime-fixture/source-text "services/settled-task-deadline.txt")]
                     (expect (true? (:timeout? (guest/run-block! env source {:timeout-ms 3000}))))))
                 (finally (environment/dispose-environment! env)
                          (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env))))))))
      (finally (checkpoint/delete-tree! dir)))))

(defn- window-code
  [runtime-id]
  (if (= "python" runtime-id)
    (str "import json\n"
         "s = next(show('./pages//./a.txt', limit=1))\n"
         "l = ls('pages', limit=1, offset=0)\n"
         "g = await grep({'query': 'window-test', 'paths': ['pages'], 'limit': 1, 'context': 0})\n"
         "def invalid(p, size):\n"
         "    try: p.all(size)\n"
         "    except ValueError as ex: return str(ex)\n"
         "print(json.dumps([[str(p.all()), str(p.all(3)), str(p.all(None)), str(next(p)), "
         "[invalid(p, size) for size in (0, -1, True, 1.5, '2')]] for p in (s, l, g)]))")
    (runtime-fixture/source-text "services/window-parity.txt")))

(defn- window-hint [language tool cursor]
  (let [{:strs [option_name option_assignment ls_continue grep_continue] :as spelling}
        (get (if (= :python language)
               (guest-docs/descriptor language)
               (json/read-json (slurp (runtime-fixture/pinned-source "src/ui/descriptor.json"))))
             "spelling")
        max-pages (format option_name "max_pages")]
    (case tool
      :ls (str (format ls_continue (format option_assignment "offset" cursor))
               ", a higher " max-pages ", or " (format option_assignment "limit" (get spelling "nil")) ".")
      :grep (str (format grep_continue cursor) ", a higher " max-pages ", or a narrower search."))))

(defn- map-window-hint [text tool cursor]
  (let [from (window-hint :clojure tool cursor)
        to (window-hint :python tool cursor)]
    (expect (str/ends-with? text from))
    (str (subs text 0 (- (count text) (count from))) to)))

(defn- read-windows!
  [router dir runtime-id]
  (let [env (environment/create-environment router {:runtime-id runtime-id
                                                    :db (str (io/file dir "windows.db"))})]
    (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
         (json/read-json (block! env (window-code runtime-id)))
         (finally (environment/dispose-environment! env)
                  (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))

(defn- check-window-parity!
  []
  (let [dir (.toFile (Files/createTempDirectory "vis-package-windows-" (make-array FileAttribute 0)))
        router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                   :models [{:name "model"}]}])
        handler sdk/handler
        calls (atom {})]
    (try
      (spit (io/file dir "vis.yml") "jail:\n  enabled: true\n")
      (.mkdir (io/file dir "pages"))
      (spit (io/file dir "pages/a.txt") (str "first\nwindow-test\n" (apply str (repeat 9 "show-line\n")) "last-line\n"))
      (doseq [name ["b" "c" "d" "e" "f" "g" "h" "i" "j" "k"]]
        (spit (io/file dir "pages" (str name ".txt")) "window-test\n"))
      (binding [workspace/*workspace-root* (str dir)
                runtime/*adapters* (atom {"python" direct/adapter (runtime-fixture/pinned-id) *adapter*})]
        (let [[python pinned]
              (with-redefs [sdk/handler (fn [ctx tool]
                                          (let [invoke (handler ctx tool)]
                                            (if (= "__vis_page_call__" tool)
                                              (fn [request]
                                                (swap! calls update (:language ctx) (fnil conj [])
                                                       request)
                                                (invoke request))
                                              invoke)))]
                (mapv #(read-windows! router dir %) ["python" (runtime-fixture/pinned-id)]))]
          (doseq [language [:python :clojure]]
            (let [requests (get @calls language)]
              (expect (= {"page_next" 4 "page_all" 24} (frequencies (map #(get % "door") requests))))
              (expect (every? #(and (string? (get % "token")) (not (contains? % "replay"))) requests))))
          (expect (= python (-> pinned
                            (update-in [1 1] map-window-hint :ls 3)
                                (update-in [2 0] map-window-hint :grep 10)
                                (update-in [2 1] map-window-hint :grep 3))))
          (expect (str/ends-with? (get-in python [0 1]) "… more lines remain; next starts at 5."))
          (expect (= (get-in python [0 0]) (get-in python [0 2])))
          (expect (= (get-in python [1 0]) (get-in python [1 2])))
          (expect (str/includes? (get-in python [1 1]) "stopped after 3 pages"))
          (expect (str/includes? (get-in python [2 0]) "stopped after 10 pages"))
          (expect (str/includes? (get-in python [2 1]) "stopped after 3 pages"))
          (expect (= 11 (count (re-seq #"(?m)^grep .*  1 hit ·" (get-in python [2 2])))))
          (doseq [row python]
            (expect (= (repeat 5 "The page count must be positive.") (last row))))))
      (finally (checkpoint/delete-tree! dir)))))

(defn- run-file-case! [env ^java.io.File dir path {:strs [call file] :as row}]
  (let [target (io/file dir (get row "target_path" path))
        state (get file "state")
        tool (get call "tool")
        input (if (get row "path_conversion_fails")
                (runtime-fixture/source-text "services/throw-on-path-conversion.txt")
                (pr-str (get row "input_path" path)))
        old (if (get row "changes_conversion_fails")
              {"__vis_edit_arguments__" true}
              (get call "old"))
        invocation (case tool
                     "show" (runtime-fixture/source-text "services/show-file-with-options.txt" {"form-1" input "form-2" (pr-str (update-keys (dissoc call "tool") keyword))})
                     "edit" (runtime-fixture/source-text "services/edit-file-with-options.txt" {"form-1" input "form-2" (pr-str old) "form-3" (pr-str (when-not (get row "changes_conversion_fails") (get call "new")))}))
        invocation (if (get row "changes_conversion_fails")
                     (runtime-fixture/source-text "services/edit-convert-pairs.txt" {"form-1" invocation "form-2" input})
                     invocation)
        result (runtime-fixture/source-text "services/file-case-result.txt" {"form-1" invocation "form-2" (case tool
                      "show" (runtime-fixture/source-text "services/show-file-result.txt" {"form-1" (when (get-in row ["expect" "window"])
                                    (runtime-fixture/source-text "services/show-file-window-field.txt"))})
                      "edit" (if (get row "changes_conversion_fails")
                                (runtime-fixture/source-text "services/edit-pairs-result.txt")
                                (runtime-fixture/source-text "services/edit-preview-result.txt")))})]
    (io/make-parents target)
    (when-let [directory (get row "make_directory")]
      (.mkdir (io/file dir directory)))
    (try (cond (= "directory" state) (.mkdir target)
               (= "large" state) (with-open [f (RandomAccessFile. target "rw")] (.setLength f 16777217))
               (contains? file "text") (spit target (get file "text") :encoding "UTF-8")
               (contains? file "base64") (Files/write (.toPath target) (.decode (Base64/getDecoder) ^String (get file "base64"))
                                                       (make-array java.nio.file.OpenOption 0)))
         (let [run! #(block! env result)
               observed (json/read-json (if (= "fifo" state) (fixture-file/with-fifo! target run!) (run!)))
               after (cond (= "fifo" state) file
                           (.isDirectory target) {"state" "directory"}
                           (not (.exists target)) {"state" "missing"}
                           (= "large" state) (do (expect (= 16777217 (.length target))) file)
                           (contains? file "base64") {"base64" (.encodeToString (Base64/getEncoder) (Files/readAllBytes (.toPath target)))}
                           :else {"text" (slurp target :encoding "UTF-8")})]
           (cond-> observed
             (contains? observed "message") (update "message" str/replace (.getPath dir) "<root>")
             (= "edit" tool) (assoc "file" after)))
         (finally (Files/deleteIfExists (.toPath target))))))

(defn- check-file-cases! []
  (let [dir (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-package-file-cases-" (make-array FileAttribute 0))))
        router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                   :models [{:name "model"}]}])
        {:strs [path cases]} (json/read-json (slurp (io/resource "vis-contract/fixtures/file-verbs.json") :encoding "UTF-8"))]
    (try (binding [workspace/*workspace-root* (str dir)
                   runtime/*adapters* (atom {(runtime-fixture/pinned-id) *adapter*})]
           (let [env (environment/create-environment router {:runtime-id (runtime-fixture/pinned-id)
                                                      :db (str dir "/file-cases.db")})]
             (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (doseq [row cases :when (not-any? #(get row %) ["python_only" "path_conversion_fails" "changes_conversion_fails"])]
                    (let [expected (get row "expect")
                          expected (if (str/starts-with? (get expected "message" "") "argument should be a str or an os.PathLike")
                                     (assoc expected "message" "Give a file path string.")
                                     expected)]
                      (expect (= expected (run-file-case! env dir path row)) (get row "name"))))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
         (finally (checkpoint/delete-tree! dir)))))

(defn- check-raw-file-primitives! []
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-package-host-files-" (make-array FileAttribute 0))))
        path (.getPath root)
        grants (fixture-file/exact-grants path)
        adapter *adapter*
        handler sdk/handler]
    (try
        (doseq [limited? [false true]]
          (let [env {:session-id (str (random-uuid))
                     :workspace/root path
                     :security-policy {:jail-enabled true
                                       :process-jail (when limited? {:write-limited? true :write-rules grants
                                                                     :deny-write-rules [(str path "/permission-denied")]})}
                     :jail-policy-fn (constantly {:allow-read [path] :allow-read-write [path]
                                                  :net-enabled? false})}
                context (runtime/start! adapter {:environment env
                                                 :package-bindings (fn [_] (session-services/bindings (constantly env) [] nil nil))})]
            (try
              (fixture-file/check-host-primitives!
                path limited?
                (fn [tool path]
                  (let [calls (atom [])
                        call (case tool
                               "show" (runtime-fixture/source-text "services/raw-show-file.txt" {"form-1" (pr-str path)})
                               "edit" (runtime-fixture/source-text "services/raw-edit-file.txt" {"form-1" (pr-str path)}))
                        result (with-redefs [sdk/handler (fn [ctx id]
                                                          (let [run (handler ctx id)]
                                                            (if (= id tool)
                                                              (fn [& args]
                                                                (swap! calls conj args)
                                                                (apply run args))
                                                              run)))]
                                 (runtime/eval-block! adapter env
                                   (runtime-fixture/source-text "services/raw-file-result.txt" {"form-1" call})
                                   {:runtime/context context}))]
                    (expect (nil? (:error result)) (pr-str (:error result)))
                    (expect (= [path] (mapv first @calls)))
                    (json/read-json (:stdout result)))))
              (finally (runtime/cancel! adapter context false)))))
      (finally (checkpoint/delete-tree! root)))))

(defdescribe file-primitives
  (when (runtime-fixture/pinned-archive)
               (it "runs the shared file primitives with one raw request per package call"
                   (check-raw-file-primitives!))))

(defdescribe
  package-services
  (when (runtime-fixture/pinned-archive)
    (it "keeps the shared file cases in the package sandbox" (check-file-cases!))
    (it "reads the same windows as Python with one call per package window"
        (check-window-parity!))
    (it
      "reads a fresh authorized file on each package continuation"
      (let [^java.io.File dir (.toFile (Files/createTempDirectory "vis-package-snapshot-" (make-array FileAttribute 0)))
              file (io/file dir "rows.txt")
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {(runtime-fixture/pinned-id) *adapter*})]
              (let [env (environment/create-environment router {:runtime-id (runtime-fixture/pinned-id)
                                                       :db (str (io/file dir "snapshot.db"))})]
                (try
                  (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (spit file "first\nsecond\nthird\n")
                  (block! env (runtime-fixture/source-text "services/start-file-window.txt"))
                  (spit file "new\nchanged\nreplaced\n")
                  (expect (str/includes? (block! env (runtime-fixture/source-text "services/continue-file-window.txt")) "2│ changed"))
                  (io/delete-file file)
                  (expect (str/starts-with?
                            (block! env (runtime-fixture/source-text "services/removed-file-window.txt"))
                            "FileNotFoundError\n"))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
            (finally (checkpoint/delete-tree! dir)))))
    (it "refuses changed file identities or bytes and replaces ordinary edits atomically"
        (let [dir (Files/createTempDirectory "vis-package-edit-" (make-array FileAttribute 0))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])
              file (.resolve dir "rows.txt")
              edit-code (fn [path]
                          (runtime-fixture/source-text "services/edit-file-atomically.txt" {"form-1" (pr-str (str path))}))]
          (try (binding [workspace/*workspace-root* (str dir)
                         runtime/*adapters* (atom {(runtime-fixture/pinned-id) *adapter*})]
                 (let [env (environment/create-environment router {:runtime-id (runtime-fixture/pinned-id)
                                                       :db (str dir "/edit.db")})]
                   (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                        (doseq [kind [:inode :content :link]]
                          (let [link (.resolve dir "link.txt")
                                path (if (= kind :link) link file)
                                replacement (.resolve dir "replacement.txt")
                                other (.resolve dir "other.txt")
                                move! #(Files/move replacement path (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING]))]
                            (spit (.toFile file) "old")
                            (case kind
                              :inode (spit (.toFile replacement) "old")
                              :link (do (spit (.toFile other) "old")
                                        (Files/createSymbolicLink link file (make-array FileAttribute 0))
                                        (Files/createSymbolicLink replacement other (make-array FileAttribute 0)))
                              :content nil)
                            (with-redefs [guest-file/*before-edit-commit*
                                          #(if (= kind :content)
                                             (spit (.toFile file) "external")
                                             (move!))]
                              (let [display (if (= kind :link) (.getFileName path) path)]
                                (expect (= (str display ": file changed during the call; no edit was written.\n")
                                           (block! env (edit-code display))))))
                            (expect (= (if (= kind :content) "external" "old") (slurp (.toFile path))))))
                        (let [mode (PosixFilePermissions/fromString "rw-r-----")]
                          (spit (.toFile file) "old")
                          (Files/setPosixFilePermissions file mode)
                          (with-open [opened (RandomAccessFile. (.toFile file) "r")]
                            (expect (= "1│ new\n" (block! env (edit-code file))))
                            (expect (= "old" (.readLine opened)))
                            (expect (= "new" (slurp (.toFile file))))
                            (expect (= mode (Files/getPosixFilePermissions file (make-array LinkOption 0))))))
                        (finally (environment/dispose-environment! env)
                                 (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
               (finally (checkpoint/delete-tree! (.toFile dir))))))
    (it "reads relative files and parks host waits in both jailed guests"
        (check-project-path-and-wait!))
    (it "resolves Council handles in both jailed guests"
        (let [dir (Files/createTempDirectory "vis-council-refs-" (make-array FileAttribute 0))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (try (binding [workspace/*workspace-root* (str dir)
                         runtime/*adapters* (atom {"python" direct/adapter (runtime-fixture/pinned-id) *adapter*})]
                 (doseq [language [(runtime-fixture/pinned-id) "python"]]
                   (let [env (environment/create-environment router {:runtime-id language
                                                                     :db (str dir "/council.db")})]
                     (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                          (check-council-refs! env language)
                          (finally (environment/dispose-environment! env)
                                   (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env))))))))
               (finally (checkpoint/delete-tree! (.toFile dir))))))
    (it "does not read the next page when the host window request is absent"
        (let [^java.io.File dir (.toFile (Files/createTempDirectory "vis-package-window-" (make-array FileAttribute 0)))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])
              calls (atom [])
              handler sdk/handler]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {(runtime-fixture/pinned-id) *adapter*})]
              (let [env (environment/create-environment router {:runtime-id (runtime-fixture/pinned-id)
                                                       :db (str (io/file dir "page.db"))})]
                (try
                  (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (with-redefs [sdk/handler (fn [ctx tool]
                                              (if (= "ls" tool)
                                                (fn [& args]
                                                  (swap! calls conj args)
                                                  (if (= 1 (count @calls))
                                                    {"__vis_page__" {"text" "First page" "next_offset" 1 "data" {}
                                                                      "next" {"tool" "ls" "args" ["."] "kwargs" {"offset" 1}}}}
                                                    {"__vis_page__" {"text" "Last page" "next_offset" nil "data" {} "next" nil}}))
                                                (handler ctx tool)))]
                    (expect (= "The host did not supply a window for this page.\n"
                               (block! env (runtime-fixture/source-text "services/missing-window.txt"))))
                    (expect (= 1 (count @calls))))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
            (finally (checkpoint/delete-tree! dir)))))
    (doseq [[name check]
            [["binds named tools with contracts" (fn [env _] (check-tools! env))]
             ["looks up documentation and session definitions" (fn [env _] (check-discovery! env))]
             ["refreshes the session context before each block" (fn [env _] (check-context! env))]
             ["reads, edits and continues real file and log pages"
              (fn [env dir]
                (check-files! env dir)
                (check-pages! env (str (io/file dir "rows.txt"))))]
             ["does not grant writes from a tool result" check-write-authority!]
             ["settles shell and Council Tasks" (fn [env _] (check-tasks! env))]
             ["returns an extension Task through the session worker" (fn [env _] (check-extension-task! env))]
             ["resolves MCP tools and prompts by their admitted aliases" (fn [env _] (check-mcp! env))]]]
      (it name
          (let [dir (.toFile (Files/createTempDirectory "vis-package-sdk-" (make-array FileAttribute 0)))
                router (svar/make-router [{:id :lmstudio :api-key "test"
                                           :base-url "http://127.0.0.1:1234/v1" :models [{:name "model"}]}])]
            (binding [runtime/*adapters* (atom {(runtime-fixture/pinned-id) *adapter*})]
              (try
                (let [env (environment/create-environment
                            router {:runtime-id (runtime-fixture/pinned-id)
                                :db (.getPath (io/file dir "sessions.db"))})]
                  (try
                    (check env dir)
                    (finally (environment/dispose-environment! env)
                             (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env))))))
                (finally (checkpoint/delete-tree! dir)))))))))

(defn- read-log-windows!
  [router dir runtime-id]
  (let [env (environment/create-environment router {:runtime-id runtime-id
                                                    :db (str (io/file dir "logs.db"))})]
    (try
      (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
      (json/read-json
        (block! env
                (if (= "python" runtime-id)
                  (str "import json\n"
                       "h = await bash(\"printf ' one\\ntwø \\nthree'\", wait=5)\n"
                       "p = h.logs(0, lines=1)\n"
                       "try:\n    p.all(0)\nexcept ValueError as e:\n    fault = str(e)\n"
                       "print(json.dumps([p.all(), p.all(2), next(p).all(), h.logs(lines=-1).all(), fault]))")
                  (runtime-fixture/source-text "services/log-windows.txt"))))
      (finally (environment/dispose-environment! env)
               (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))

(defdescribe log-window-parity
  (when (runtime-fixture/pinned-archive)
    (it "reads byte-equal shell log windows in both guests"
        (let [dir (.toFile (Files/createTempDirectory "vis-log-windows-" (make-array FileAttribute 0)))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {"python" direct/adapter (runtime-fixture/pinned-id) *adapter*})]
              (let [python (read-log-windows! router dir "python")

                       pinned
                       (read-log-windows! router dir (runtime-fixture/pinned-id))]
                (expect (= python pinned))
                (expect (= [" one\ntwø \nthree" " one\ntwø \n" "twø \nthree"
                            "threetwø \n one\n" "The page count must be positive."] python))))
            (finally (checkpoint/delete-tree! dir)))))))
