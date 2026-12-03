(ns com.blockether.vis.internal.runtime.babashka-sdk-test
  (:require [charred.api :as json]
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
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.guest :as sdk]
            [com.blockether.vis.internal.runtime.python :as python]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

(defn- package-file
  []
  (let [os
        ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))

        arch
        ({"aarch64" "arm64" "amd64" "x64"} (System/getProperty "os.arch"))

        f
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]

    (when (.isFile f) f)))

(defn- block!
  [env code & [options]]
  (let [result (guest/run-block! env code options)]
    (expect (nil? (:error result)) (pr-str {:source code :error (:error result)}))
    (:stdout result)))

(defn- check-tools!
  [env]
  (block! env "nil")
  (let [both
        (CountDownLatch. 2)

        surfaces
        '[gh.runs clj.run_tests py.run_tests js.run_tests music.status uplink.info spel.installed
          gh/alias_probe]

        bindings
        (mapv (fn [sym]
                {:sym sym :val (constantly "bound")})
              surfaces)

        gh
        (assoc (first bindings)
          :doc "List runs."
          :signature "(*, limit=3)"
          :keys "Keys: limit"
          :result "Returns: A list."
          :val (fn [options]
                 (.countDown both)
                 (when-not (.await both 5 TimeUnit/SECONDS)
                   (throw (ex-info "Both host calls must run together." {})))
                 (get options "limit")))

        context
        (runtime/context env)]

    (runtime/bind-tools! babashka/adapter context (assoc bindings 0 gh) [])
    (expect (= "[3 2]\n"
               (block! env "(prn (vis/gather #(gh/runs {:limit 3}) #(gh/runs {:limit 2})))")))
    (expect
      (=
        "[\"bound\" \"bound\" \"bound\" \"bound\" \"bound\" \"bound\"]\n"
        (block!
          env
          "(prn [(clj/run_tests) (py/run_tests) (js/run_tests) (music/status) (uplink/info) (spel/installed)])")))
    (expect (= "bound\n" (block! env "(println (gh/alias_probe))")))
    (expect (str/includes? (block! env "(prn (vis/apropos \"gh.runs\"))") "List runs."))
    (expect (str/includes? (block! env "(println (vis/doc 'gh/runs))") "Keys: limit"))
    (runtime/bind-tools! babashka/adapter context [] surfaces)
    (expect (= "nil\n" (block! env "(prn (resolve 'gh/runs))")))
    (let [doc (block! env "(println (vis/doc 'vis/grep))")]
      (expect (str/includes? doc "(vis/grep {:query"))
      (expect (str/includes? doc "(vis/next-page page)"))
      (expect (not (re-find #"next\(r|\.pages\(\)|\.all\(\)|StopIteration" doc))))
    (doseq [[tool example] [["show" "(vis/show"] ["ls" "(vis/ls"] ["edit" "(vis/edit"]
                          ["bash" "(vis/bash"] ["fold_session" "(vis/fold_session"]]]
      (expect (str/includes? (block! env (str "(println (vis/doc 'vis/" tool "))")) example)))
    (expect (= "true\n"
               (block! env "(println (seq? (seq (get (vis/contract 'vis/grep) \"parameters\"))))")))))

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
                                                        {"python_name" "fixture_path"
                                                         "cwd" "~/fixture"})))]
      (doseq [n [1 2]]
        (reset! counter n)
        (expect (= (str n " true\n")
                   (block! env
                           (str "(println (get vis/session \"test_value\") "
                                "(and (string? (:project_root_path vis/roots)) "
                                "(.endsWith (:fixture_path vis/roots) \"/fixture\")))"))))))))

(defn- check-discovery!
  [env]
  (expect (str/starts-with? (block! env "(println (vis/doc \" JAIL.md \"))") "# jail\n"))
  (with-redefs [discovery/skills (constantly [{:name "fixture-skill" :description "Fixture summary."
                                              :body "Whole skill body."}])]
    (expect (str/includes? (block! env "(println (vis/doc 'fixture-skill))") "Whole skill body.")))
  (expect (= "nil\n" (block! env "(prn (vis/doc \"../sessions.db\"))")))
  (expect (= "[]\n" (block! env "(prn (vis/defs))")))
  (block! env "(defn probe \"Probe doc.\" [x] (inc x)) (def test-value 42)")
  (expect (= "[{\"name\" \"probe\", \"kind\" \"helper\"} {\"name\" \"test-value\", \"kind\" \"value\"}]\n"
             (block! env "(prn (vis/defs))")))
  (expect (str/includes? (block! env "(println (vis/defs 'probe))") "(defn probe"))
  (expect (= "[]\n" (block! env "(ns-unmap *ns* 'probe) (ns-unmap *ns* 'test-value) (prn (vis/defs))")))
  (let [contracts (json/read-json
                    (block! env (str "(require '[cheshire.core :as json]) "
                                     "(println (json/generate-string (mapv vis/contract "
                                     "['vis/show 'vis/defs 'vis/edit 'vis.ui/button 'vis/grep])))")))]
    (doseq [contract contracts]
      (expect (document/valid? "symbol" contract) (pr-str contract)))
    (expect (= "observation" (get (first contracts) "tag")))
    (expect (= "mutation" (get (nth contracts 2) "tag")))
    (let [show (some #(when (= "show" (:guest/id %)) %) sdk/verbs)]
      (expect (= (extension/symbol-contract show "vis/show") (first contracts))))))

(defn- check-files!
  [env dir]
  (let [file
        (io/file dir "rows.txt")

        path
        (pr-str (.getPath file))]

    (spit file "first\r\nsecond\r\nthird\r\n")
    (expect (= "true true true\n"
               (block! env
                       (str
                         "(let [p (vis/show "
                         path
                         " {:limit 1}) n (vis/next-page p)] "
                         "(println (boolean (re-find #\"1-1 of 3\" (str p))) "
                         "(boolean (re-find #\"2│ second\" (str n))) (= 3 (:next-offset n))))"))))
    (expect (= "true true\n"
               (block! env
                       (str "(let [f " path " p (vis/show f {:limit 1})] "
                            "(spit f \"first\\r\\nsecond-reopened\\r\\nthird\\r\\n\") "
                            "(println (clojure.string/includes? (str (vis/next-page p)) \"2│ second-reopened\") "
                            "(clojure.string/ends-with? (vis/all p 1) \"… more lines remain; next starts at 2.\")))"))))
    (spit file "first\r\nsecond\r\nthird\r\n")
    (expect (= "2│ changed\n3│ again\n"
               (block! env
                       (str "(println (vis/edit " path " \"second\" \"changed\\r\\nagain\"))"))))
    (expect (= "first\r\nchanged\r\nagain\r\nthird\r\n" (slurp file)))
    (let [handler sdk/handler]
      (with-redefs [sdk/handler (fn [ctx tool]
                                  (let [invoke (handler ctx tool)]
                                    (if (= "edit" tool)
                                      (fn [& args]
                                        (assoc-in (apply invoke args) ["__vis_write__" "expect"]
                                                  (apply str (repeat 64 "0"))))
                                      invoke)))]
        (expect (= (str (.getPath file) ": file changed during the call; no edit was written.\n")
                   (block! env (str "(try (vis/edit " path " \"changed\" \"must not write\") "
                                    "(catch Exception e (println (ex-message e))))"))))))
    (expect (= "first\r\nchanged\r\nagain\r\nthird\r\n" (slurp file)))
    (expect (= "edit: old #1: expected one match, found 0\n"
               (block! env (str "(try (vis/edit " path " \"missing\" \"new\") "
                                "(catch Exception e (println (ex-message e))))"))))
    (expect (= "ls: limit must be an int >= 1 or nil, got true\n"
               (block! env "(try (vis/ls \".\" {:limit true}) (catch Exception e (println (ex-message e))))")))
    (expect
      (=
        "true true\n"
        (block!
          env
          "(let [p (vis/ls [\".\" \"packages\"] {:limit 1})] (println (vector? (:next-offset p)) (some? (vis/next-page p))))")))
    (expect
      (=
        "true true\n"
        (block!
          env
          "(let [p (vis/grep {:query \"defn\" :paths [\"src\"] :limit 1 :context 0}) n (vis/next-page p)] (println (some? (:next-offset p)) (not= (str p) (str n))))")))))

(defn- check-write-authority!
  [env dir]
  (let [submitted (io/file dir "submitted.txt")
        other (io/file dir "other.txt")
        submitted-path (.getPath submitted)
        other-path (.getPath other)
        original "a\n"
        handler sdk/handler
        run (fn [id code reply]
              (spit submitted original)
              (spit other original)
              (let [stdout (with-redefs [sdk/handler (fn [ctx tool]
                                                      (if (= id tool) reply (handler ctx tool)))]
                             (block! env (str "(try " code " (catch Exception e (println (ex-message e))))")))]
                [stdout (slurp submitted) (slurp other)]))
        edit-code (str "(vis/edit " (pr-str submitted-path) " \"a\" \"b\")")
        valid-reply (fn [source old new]
                      ((handler {} "edit") source old new))
        result-other (run "edit" edit-code
                          (fn [& args]
                            (assoc-in (apply valid-reply args) ["__vis_write__" "path"] other-path)))
        result-no-file (run "tools" "(vis/tools)"
                            (fn []
                              (valid-reply {"__vis_file__" {"path" other-path "state" "ok"
                                                           "data" {"__vis_bytes__" "YQo="}}} "a" "b")))
        result-duplicate (run "edit" edit-code
                              (fn [& args]
                                (let [write (apply valid-reply args)]
                                  (assoc write "value" [write]))))]
    (expect (= [(str other-path ": write path was not sent by this call.\n") original original]
               result-other))
    (expect (= [(str other-path ": write path was not sent by this call.\n") original original]
               result-no-file))
    (expect (= [(str submitted-path ": this call returned more than one write for the path.\n") original original]
               result-duplicate))))

(defn- check-tasks!
  [env]
  (expect (= "true true false\n"
             (block! env
                     (str "(let [w (council/changed) h (vis/bash \"printf sdk-ok\") "
                          "r (vis/wait-first [w h] 3000)] "
                          "(println (and (seq (:done r)) (= #{w h} (set (concat (:done r) (:pending r))))) "
                          "(= \"sdk-ok\" (get (vis/result h 3000) \"out\")) (vis/cancel h)) "
                          "(vis/cancel w))"))))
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
                                (str "(let [[c] (council/run [\"Test\"])] "
                                     "(println (get (vis/snapshot c) \"status\") "
                                     "(vis/cancel c) (get (vis/wait c 3000) \"state\")))"))))
             (finally (doseq [settle @attempts]
                        (settle (constantly {:state :cancelled})))))))))

(defn- fixture-job "Add one to the test value." [value] (inc (long value)))

(defn- check-extension-task!
  [env]
  (let [ext
        (extension/build-extension
          {:ext/name "bb-sdk-job"
           :ext/description "Run a test job."
           :ext/kind "tools"
           :ext/engine {:ext.engine/alias 'bb_job
                        :ext.engine/symbols [(assoc (extension/symbol #'fixture-job {:raw? true})
                                               :ext.symbol/python-task? true
                                               :ext.symbol/detachable? false)]}})

        installed
        (:extensions env)]

    (swap! installed conj ext)
    (try
      (environment/sync-extension-symbols-into! (runtime/context env) env @installed)
      (expect
        (=
          "tool 42\n"
          (block!
            env
            "(let [job (bb_job/fixture_job 41)] (println (get job \"kind\") (vis/result job 3000)))")))
      (finally (swap! installed #(vec (remove #{ext} %)))
               (environment/sync-active-extension-symbols! env)))))

(defn- check-pages!
  [env path]
  (expect
    (= "true true true true true true true\n"
       (block! env
               (str "(let [p (vis/show "
                    (pr-str path)
                    " {:limit 1}) "
                    "g (vis/grep {:query \"defn\" :paths [\"src\"] :limit 1 :context 0}) "
                    "l (vis/ls \"src\" {:limit 1}) "
                    "h (vis/bash \"printf 'one\\ntwo\\n'\") _ (vis/result h 3000) "
                    "b (vis/logs h {:offset 0 :lines 1}) n (vis/next-page b) "
                    "tail (vis/logs h {:lines -1}) head (vis/next-page tail)] "
                    "(println (= 2 (count (vis/pages g 2))) "
                    "(boolean (re-find #\"3│ again\" (vis/all p))) "
                    "(= 2 (count (vis/pages l 2))) "
                    "(and (= \"one\\n\" (get b \"out\")) (= \"two\\n\" (get n \"out\"))) "
                    "(nil? (vis/next-page n)) "
                    "(and (= \"two\\n\" (str tail)) (= \"one\\n\" (str head))) "
                    "(nil? (vis/next-page head))))")))))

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
            "(println (get-in vis/session [\"env\" \"mcp\" \"servers\" \"bb-fixture\" \"status\"]))")))
      (expect
        (=
          "echo: sdk\n"
          (block!
            env
            "(println (get-in (vis/result (bb_fixture/echo {:msg \"sdk\"})) [\"content\" 0 \"text\"]))")))
      (expect (str/includes? (block! env "(println (vis/doc 'bb_fixture/echo))")
                             "echo back the msg"))
      (expect (= "true\n"
                 (block! env
                         (str "(vis/mcp! 'bb-fixture) "
                              "(println (contains? (vis/contract 'bb_fixture/echo) \"properties\"))"))))
      ;; Check the exact names again in a new block after a cache refresh.
      (expect
        (=
          "echo-dash echo-clash echo_clash\n"
          (block!
            env
            (str
              "(println " "(get-in (vis/result (bb_fixture/echo_dash)) [\"content\" 0 \"text\"]) "
              "(get-in (vis/result (vis/mcp-call 'bb-fixture \"echo-clash\")) [\"content\" 0 \"text\"]) "
              "(get-in (vis/result (bb_fixture/echo_clash)) [\"content\" 0 \"text\"]))"))))
      (expect
        (= "first second first: hello\n"
           (block!
             env
             (str "(let [p (vis/result (vis/mcp-prompts 'bb_fixture)) "
                  "n (vis/result (vis/mcp-prompts 'bb-fixture {:cursor (get p \"nextCursor\")})) "
                  "r (vis/result (vis/mcp-prompt 'bb_fixture \"first\" {:message \"hello\"}))] "
                  "(println (get-in p [\"prompts\" 0 \"name\"]) "
                  "(get-in n [\"prompts\" 0 \"name\"]) "
                  "(get-in r [\"messages\" 0 \"content\" \"text\"])))"))))
      (finally (mcp/clear-session-servers! sid)))
    (expect (= "nil\n" (block! env "(prn (resolve 'bb_fixture/echo))")))))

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
    (str "(let [a (vis/bash \"sleep 5; printf parity-first\") "
         "b (vis/bash \"sleep 8; printf parity-later\") "
         "{:keys [done pending]} (vis/wait-first [a b] 7000)] "
         "(assert (= [a] done)) (assert (= [b] pending)) "
         "(assert (= {:done [] :pending []} (vis/wait-first []))) "
         "(assert (try (vis/wait-first [{\"id\" \"not-a-task\"}] 0) false (catch Exception _ true))) "
         "(println (get (vis/result a) \"out\")) "
         "(println (get (vis/result b 7000) \"out\")))")))

(defn- check-project-path-and-wait!
  [archive]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-bb-parity-" (make-array FileAttribute 0)))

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
                (atom {"python" python/adapter "babashka" babashka/adapter})]

        (runtime/install! babashka/adapter {:archive archive})
        (doseq
          [[runtime-id file-code wait-code]
           [["python"
             "print(show('parity-rows.txt'))\nprint(edit('parity-rows.txt', 'before', 'after'))"
             (str "h = await bash('sleep 5; printf parity-wait')\n"
                  "done, pending = await wait(h, timeout=7)\nassert h in done\nprint(h.out)")]
            ["babashka"
             (str "(println (vis/show \"parity-rows.txt\")) "
                  "(println (vis/edit \"parity-rows.txt\" \"before\" \"after\"))")
             "(println (get (vis/result (vis/bash \"sleep 5; printf parity-wait\") 7000) \"out\"))"]]]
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
                 (when (= "babashka" runtime-id)
                   (let [source (str "(let [h (vis/bash \"printf done\")] "
                                     "(vis/wait h 2000) "
                                     "(let [end (+ (System/nanoTime) 5000000000)] (while (< (System/nanoTime) end) (vis/wait h 2000))))")]
                     (expect (true? (:timeout? (guest/run-block! env source {:timeout-ms 3000}))))))
                 (finally (environment/dispose-environment! env)
                          (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env))))))))
      (finally (checkpoint/delete-tree! dir)))))

(defdescribe
  babashka-sdk
  (when-let [archive (package-file)]
    (it "reads relative files and parks host waits in both jailed guests"
        (check-project-path-and-wait! archive))
    (it "uses contracts, named tools, pages, live context and Tasks in a real guest"
        (let [^java.io.File dir (.toFile (Files/createTempDirectory "vis-bb-sdk-"
                                                                    (make-array FileAttribute 0)))
              router (svar/make-router [{:id :lmstudio
                                         :api-key "test"
                                         :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])
              policy jail/runtime-worker-policy]

          (binding [runtime/*adapters* (atom {"babashka" babashka/adapter})]
            (try (runtime/install! babashka/adapter {:archive archive})
                 (let [env (environment/create-environment
                             router
                             {:runtime-id "babashka" :db (.getPath (io/file dir "sessions.db"))})]
                   (try (with-redefs [jail/runtime-worker-policy
                                      (fn [base manifest authority]
                                        (policy (update base :allow-read-write conj (.getPath dir))
                                                manifest
                                                authority))]
                          (check-tools! env)
                          (check-discovery! env)
                          (check-context! env)
                          (check-files! env dir)
                          (check-write-authority! env dir)
                          (check-tasks! env)
                          (check-extension-task! env)
                          (check-pages! env (str (io/file dir "rows.txt")))
                          (check-mcp! env))
                        (finally (environment/dispose-environment! env)
                                 (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id
                                                                                     env))))))
                 (finally (checkpoint/delete-tree! dir))))))))
