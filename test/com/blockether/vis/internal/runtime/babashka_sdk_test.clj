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
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [com.blockether.vis.internal.runtime.guest-file-fixture :as fixture-file]
            [com.blockether.vis.internal.runtime.python :as python]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io RandomAccessFile]
           [java.nio.file CopyOption FileSystemException Files LinkOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util Base64]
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
                            "(println (clojure.string/includes? (str (vis/next-page p)) \"2│ second\") "
                            "(and (clojure.string/includes? (vis/all p) \"2│ second\") "
                             "(not (clojure.string/includes? (vis/all p) \"second-reopened\")) "
                             "(clojure.string/ends-with? (vis/all p 1) \"… more lines remain; next starts at 2.\"))))"))))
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
                                        (let [reply (apply invoke args)]
                                          (cond-> reply (contains? reply "__vis_write__")
                                            (assoc-in ["__vis_write__" "expect"] (apply str (repeat 64 "0"))))))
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
    (str "(require '[cheshire.core :as json]) "
         "(let [s (vis/next-page (vis/show \"./pages//./a.txt\" {:limit 1})) "
         "l (vis/ls \"pages\" {:limit 1 :offset 0}) "
         "g (vis/grep {:query \"window-test\" :paths [\"pages\"] :limit 1 :context 0}) "
         "invalid (fn [p size] (try (vis/all p size) (catch Exception e (ex-message e))))] "
         "(println (json/generate-string (mapv (fn [p] [(vis/all p) (vis/all p 3) (vis/all p nil) "
         "(str (vis/next-page p)) (mapv #(invalid p %) [0 -1 true 1.5 \"2\"])]) [s l g]))))")))

(defn- window-hint [language tool cursor]
  (let [{:strs [option_name option_assignment ls_continue grep_continue] :as spelling}
        (get (guest-docs/descriptor language) "spelling")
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
  [archive]
  (let [dir (.toFile (Files/createTempDirectory "vis-bb-windows-" (make-array FileAttribute 0)))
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
                runtime/*adapters* (atom {"python" python/adapter "babashka" babashka/adapter})]
        (runtime/install! babashka/adapter {:archive archive})
        (let [[python babashka]
              (with-redefs [sdk/handler (fn [ctx tool]
                                          (let [invoke (handler ctx tool)]
                                            (if (= "__vis_page_call__" tool)
                                              (fn [request]
                                                (swap! calls update (:language ctx) (fnil conj [])
                                                       [(get request "door") (get-in request ["replay" "tool"])])
                                                (invoke request))
                                              invoke)))]
                (mapv #(read-windows! router dir %) ["python" "babashka"]))]
          (doseq [language [:python :clojure]]
            (expect (= {["page.next" "show"] 2 ["page.next" "ls"] 1 ["page.next" "grep"] 1
                        ["page.all" "show"] 8 ["page.all" "ls"] 8 ["page.all" "grep"] 8}
                       (frequencies (get @calls language)))))
          (expect (= python (-> babashka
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
                '(reify Object (toString [_] (throw (ex-info "path conversion happened" {:file/error-type "LookupError"}))))
                (get row "input_path" path))
        old (if (get row "changes_conversion_fails")
              {"__vis_edit_arguments__" true}
              (get call "old"))
        invocation (case tool
                     "show" (str "(vis/show " (pr-str input) " " (pr-str (update-keys (dissoc call "tool") keyword)) ")")
                     "edit" (str "(vis/edit " (pr-str input) " " (pr-str old)
                                 " " (pr-str (when-not (get row "changes_conversion_fails") (get call "new"))) ")"))
        invocation (if (get row "changes_conversion_fails")
                     (str "(do " invocation " (vis/edit " (pr-str input)
                          " {\"__vis_edit_pairs__\" [{\"__vis_edit_error__\" 0}]}))")
                     invocation)
        result (str "(require '[cheshire.core :as json]) (println (json/generate-string "
                    "(try (let [r " invocation "] "
                    (case tool
                      "show" (str "(let [text (str r) off (:next-offset r)] "
                                  "{\"text\" text \"next_offset\" off \"footer\" "
                                  "(when off (subs (vis/all r 1) (inc (count text))))"
                                   (when (get-in row ["expect" "window"]) " \"window\" (vis/all r)") "})")
                      "edit" (if (get row "changes_conversion_fails")
                                (str "(if (= {\"__vis_edit_error__\" 0} r) "
                                     "{\"error_type\" \"LookupError\" \"message\" \"pairs were read\"} "
                                     "{\"preview\" (str r)})")
                                "{\"preview\" (str r)}"))
                    ") (catch Exception e {\"error_type\" (:file/error-type (ex-data e)) \"message\" (ex-message e)}))))")]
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

(defn- check-file-cases! [archive]
  (let [dir (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-bb-file-cases-" (make-array FileAttribute 0))))
        router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                   :models [{:name "model"}]}])
        {:strs [path cases]} (json/read-json (slurp (io/resource "vis-contract/fixtures/file-verbs.json") :encoding "UTF-8"))]
    (try (binding [workspace/*workspace-root* (str dir)
                   runtime/*adapters* (atom {"babashka" babashka/adapter})]
           (runtime/install! babashka/adapter {:archive archive})
           (let [env (environment/create-environment router {:runtime-id "babashka" :db (str dir "/file-cases.db")})]
             (try (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (doseq [row cases :when (not (get row "python_only"))]
                    (expect (= (get row "expect") (run-file-case! env dir path row)) (get row "name")))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
         (finally (checkpoint/delete-tree! dir)))))

(defn- check-file-primitives! [archive]
  (let [parent (.toPath (io/file "target"))
        ;; The OS temporary directory has its own write grant. Test the narrow grant outside it.
        root (.getCanonicalFile (.toFile (Files/createTempDirectory parent "vis-bb-file-primitives-" (make-array FileAttribute 0))))
        path (.getPath root)
        grants (fixture-file/exact-grants path)
        adapter (runtime/new-variant babashka/adapter {})
        installed (runtime/install! adapter {:archive archive})]
    (try
      (doseq [limited? [false true]]
        (let [env {:session-id (str (random-uuid))
                   :workspace/root path
                   :jail-policy-fn (constantly {:allow-read [path]
                                                :allow-read-write (if limited? grants [path])
                                                :write-limited? limited?
                                                :net-enabled? false})}
              context (runtime/start! adapter {:environment env})]
          (try
            (fixture-file/check-primitives!
              path limited?
              (fn [tool path]
                (let [call (case tool
                             "show" (str "(vis/show " (pr-str path) ")")
                             "edit" (str "(vis/edit " (pr-str path) " \"old\" \"new\")"))
                      result (runtime/eval-block! adapter env
                               (str "(require '[cheshire.core :as json]) "
                                    "(println (json/generate-string (try " call " nil "
                                    "(catch Exception e (or (:file/error-type (ex-data e)) (ex-message e))))))")
                               {:runtime/context context})]
                  (expect (nil? (:error result)) (pr-str (:error result)))
                  (json/read-json (:stdout result)))))
            (finally (runtime/cancel! adapter context false)))))
      (finally (checkpoint/delete-tree! installed)
               (checkpoint/delete-tree! root)))))

(defn- check-raw-file-primitives! [archive]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-bb-host-files-" (make-array FileAttribute 0))))
        path (.getPath root)
        grants (fixture-file/exact-grants path)
        adapter (runtime/new-variant babashka/adapter {})
        installed (runtime/install! adapter {:archive archive})
        handler sdk/handler
        catalog sdk/catalog]
    (try
      (with-redefs [sdk/catalog (fn [& args]
                                 (mapv (fn [row]
                                         (if (#{"show" "edit"} (get row "id"))
                                           (dissoc row "files" "file_limit" "file_mode")
                                           row))
                                       (apply catalog args)))]
        (doseq [limited? [false true]]
          (let [env {:session-id (str (random-uuid))
                     :workspace/root path
                     :security-policy {:jail-enabled true
                                       :process-jail (when limited? {:write-limited? true :write-rules grants
                                                                     :deny-write-rules [(str path "/permission-denied")]})}
                     :jail-policy-fn (constantly {:allow-read [path] :allow-read-write [path]
                                                  :net-enabled? false})}
                context (runtime/start! adapter {:environment env})]
            (try
              (fixture-file/check-host-primitives!
                path limited?
                (fn [tool path]
                  (let [calls (atom [])
                        call (case tool
                               "show" (str "(vis/show " (pr-str path) ")")
                               "edit" (str "(vis/edit " (pr-str path) " \"old\" \"new\")"))
                        result (with-redefs [sdk/handler (fn [ctx id]
                                                          (let [run (handler ctx id)]
                                                            (if (= id tool)
                                                              (fn [& args]
                                                                (swap! calls conj args)
                                                                (apply run args))
                                                              run)))]
                                 (runtime/eval-block! adapter env
                                   (str "(require '[cheshire.core :as json]) "
                                        "(println (json/generate-string (try " call " nil "
                                        "(catch Exception e (or (:file/error-type (ex-data e)) (ex-message e))))))")
                                   {:runtime/context context}))]
                    (expect (nil? (:error result)) (pr-str (:error result)))
                    (expect (= [path] (mapv first @calls)))
                    (json/read-json (:stdout result)))))
              (finally (runtime/cancel! adapter context false))))))
      (finally (checkpoint/delete-tree! installed)
               (checkpoint/delete-tree! root)))))

(defdescribe file-primitives
  (it "edits the open file when Babashka cannot create a temporary sibling on a read-only mount"
      ;; Load the guest on the JVM because SCI cannot construct FileSystemException.
      (load-file "packages/vis-runtime-babashka/vis.clj")
      (let [file-info (ns-resolve 'vis 'file-info)
            commit! (ns-resolve 'vis 'commit-file!)
            create-temp (ns-resolve 'vis 'create-sibling-temp)
            dir (Files/createTempDirectory "vis-edit-erofs-" (make-array FileAttribute 0))
            file (.toFile (.resolve dir "rows.txt"))
            opened (volatile! [])]
        (try
          (spit file "old")
          (with-open [descriptor (RandomAccessFile. file "r")]
            (let [[info snapshot] (file-info file 128 "write" opened)]
              (with-redefs-fn {create-temp (fn [_] (throw (FileSystemException. (str dir) nil "Read-only file system")))}
                #(commit! {"path" (get info "path")
                           "data" {"__vis_bytes__" "bmV3"}
                           "expect" (util/sha256-hex (.getBytes "old" "UTF-8"))}
                          snapshot)))
            (expect (= "new" (slurp file)))
            (expect (= "new" (.readLine descriptor))))
          (finally (doseq [f @opened] (.close ^java.io.Closeable f))
                   (checkpoint/delete-tree! (.toFile dir))))))
  (when-let [archive (package-file)]
    (it "runs the shared file primitive cases in the Babashka sandbox"
        (check-file-primitives! archive))
    (it "runs the host file transaction with one raw request per Babashka call"
        (check-raw-file-primitives! archive))))

(defdescribe
  babashka-sdk
  (when-let [archive (package-file)]
    (it "keeps the shared file cases in the Babashka sandbox"
        (check-file-cases! archive))
    (it "reads the same windows as Python with one call per Babashka window"
        (check-window-parity! archive))
    (it "uses the original Babashka file snapshot after a change or removal"
        (let [^java.io.File dir (.toFile (Files/createTempDirectory "vis-bb-snapshot-" (make-array FileAttribute 0)))
              file (io/file dir "rows.txt")
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {"babashka" babashka/adapter})]
              (runtime/install! babashka/adapter {:archive archive})
              (let [env (environment/create-environment router {:runtime-id "babashka" :db (str (io/file dir "snapshot.db"))})]
                (try
                  (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (spit file "first\nsecond\nthird\n")
                  (block! env "(def snapshot-page (vis/show \"rows.txt\" {:limit 1}))")
                  (spit file "new\nchanged\nreplaced\n")
                  (expect (str/includes? (block! env "(println (vis/next-page snapshot-page))") "2│ second"))
                  (io/delete-file file)
                  (expect (str/includes? (block! env "(println (vis/all snapshot-page))") "3│ third"))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
            (finally (checkpoint/delete-tree! dir)))))
    (it "refuses changed file identities or bytes and replaces ordinary edits atomically"
        (let [dir (Files/createTempDirectory "vis-bb-edit-" (make-array FileAttribute 0))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])
              file (.resolve dir "rows.txt")
              edit-code (fn [path]
                          (str "(try (println (vis/edit " (pr-str (str path)) " \"old\" \"new\")) "
                               "(catch Exception e (println (ex-message e))))"))
              handler sdk/handler]
          (try (binding [workspace/*workspace-root* (str dir)
                         runtime/*adapters* (atom {"babashka" babashka/adapter})]
                 (runtime/install! babashka/adapter {:archive archive})
                 (let [env (environment/create-environment router {:runtime-id "babashka" :db (str dir "/edit.db")})]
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
                            (with-redefs [sdk/handler (fn [ctx tool]
                                                        (let [invoke (handler ctx tool)]
                                                          (if (= "edit" tool)
                                                            (fn [& args]
                                                              (let [reply (apply invoke args)]
                                                                (when (contains? reply "__vis_write__")
                                                                  (if (= kind :content)
                                                                    (spit (.toFile file) "external")
                                                                    (move!)))
                                                                reply))
                                                            invoke)))]
                              (expect (= (str path ": file changed during the call; no edit was written.\n")
                                         (block! env (edit-code path)))))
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
        (check-project-path-and-wait! archive))
    (it "does not read the next page when the host window request is absent"
        (let [^java.io.File dir (.toFile (Files/createTempDirectory "vis-bb-window-" (make-array FileAttribute 0)))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])
              calls (atom [])
              handler sdk/handler]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {"babashka" babashka/adapter})]
              (runtime/install! babashka/adapter {:archive archive})
              (let [env (environment/create-environment router {:runtime-id "babashka" :db (str (io/file dir "page.db"))})]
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
                               (block! env "(try (vis/all (vis/ls \".\")) (catch Exception e (println (ex-message e))))")))
                    (expect (= 1 (count @calls))))
                  (finally (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))
            (finally (checkpoint/delete-tree! dir)))))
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
                  (str "(require '[cheshire.core :as json]) "
                       "(let [h (vis/bash \"printf ' one\ntwø \nthree'\") _ (vis/result h 5000) "
                       "p (vis/logs h {:offset 0 :lines 1}) "
                       "fault (try (vis/all p 0) (catch Exception e (ex-message e)))] "
                       "(println (json/generate-string [(vis/all p) (vis/all p 2) "
                       "(vis/all (vis/next-page p)) (vis/all (vis/logs h {:lines -1})) fault])))"))))
      (finally (environment/dispose-environment! env)
               (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id env)))))))

(defdescribe log-window-parity
  (when-let [archive (package-file)]
    (it "reads byte-equal shell log windows in both guests"
        (let [dir (.toFile (Files/createTempDirectory "vis-log-windows-" (make-array FileAttribute 0)))
              router (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (try
            (binding [workspace/*workspace-root* (str dir)
                      runtime/*adapters* (atom {"python" python/adapter "babashka" babashka/adapter})]
              (runtime/install! babashka/adapter {:archive archive})
              (let [python (read-log-windows! router dir "python")
                    babashka (read-log-windows! router dir "babashka")]
                (expect (= python babashka))
                (expect (= [" one\ntwø \nthree" " one\ntwø \n" "twø \nthree"
                            "threetwø \n one\n" "The page count must be positive."] python))))
            (finally (checkpoint/delete-tree! dir)))))))
