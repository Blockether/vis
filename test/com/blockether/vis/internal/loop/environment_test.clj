(ns com.blockether.vis.internal.loop.environment-test
  "Extension and tool selection for a new session: `--extensions` and `--tools` in the
   CLI and the TUI, and the `extensions` and `tools` fields of `POST /v1/sessions`."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe describe expect it]]))

(def ^:private extension-selection (deref #'loop-env/extension-selection))

(def ^:private extensions-to-turn-off (deref #'loop-env/extensions-to-turn-off))

(def ^:private registered
  [{:ext/name "gh" :optional true} {:ext/name "spel" :optional true}
   {:ext/name "clj" :optional true} {:ext/name "foundation-harness"}])

(defn- turned-off
  [names]
  (with-redefs [python-extensions/ensure-python-extensions-loaded!
                (constantly nil)

                extension/registered-extensions
                (constantly registered)

                scoped/engine-setting!
                (fn [ext]
                  (when (:optional ext) {:id (str "extension_" (:ext/name ext))}))]

    (sort (map :ext/name (extensions-to-turn-off (extension-selection names))))))

(defn- error-data [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defdescribe
  extension-selection-test
  (describe "parsing"
            (it "reads names as a list to keep and -names as a list to turn off"
                (expect (= {:keep #{"gh" "clj"}} (extension-selection ["gh" " clj"])))
                (expect (= {:drop #{"spel"}} (extension-selection ["-spel"])))
                (expect (= {:keep #{}} (extension-selection []))))
            (it "rejects a list that mixes both forms"
                (expect (= {:status 400 :type :extension/mixed-selection}
                           (error-data #(extension-selection ["gh" "-spel"]))))))
  (describe "optional extensions to turn off"
            (it "turns off every optional extension outside the keep list"
                (expect (= ["spel"] (turned-off ["gh" "clj"])))
                (expect (= ["clj" "gh" "spel"] (turned-off []))))
            (it "turns off only the -names" (expect (= ["spel"] (turned-off ["-spel"]))))
            (it "rejects an unknown name before the session starts"
                (let [data (error-data #(turned-off ["-spell"]))]
                  (expect (= :extension/unknown (:type data)))
                  (expect (= ["spell"] (:extensions data)))))
            (it "rejects an engine part that has no Auto/On/Off setting"
                (expect (=
                          {:status 400 :type :extension/required :extensions ["foundation-harness"]}
                          (error-data #(turned-off ["-foundation-harness"]))))))
  (describe
    "configuration tiers"
    (it "treats an extension from a tier that the session does not read as unknown"
        (with-redefs [python-extensions/ensure-python-extensions-loaded!
                      (constantly nil)

                      extension/registered-extensions
                      (constantly [{:ext/name "gh" :optional true :ext/source-scope "project"}
                                   {:ext/name "mcp" :optional true}])

                      scoped/engine-setting!
                      (fn [ext]
                        (when (:optional ext) {:id (str "extension_" (:ext/name ext))}))]

          (binding [workspace/*config-sources* #{}]
            (expect (= :extension/unknown
                       (:type (error-data #(doall (extensions-to-turn-off (extension-selection
                                                                            ["gh"])))))))
            (expect (= ["mcp"] (map :ext/name (extensions-to-turn-off (extension-selection []))))))
          (binding [workspace/*config-sources* #{"project"}]
            (expect (= ["mcp"]
                       (map :ext/name (extensions-to-turn-off (extension-selection ["gh"]))))))))))

(def ^:private py-tools ["py.lint_code" "py.repl_start" "py.repl_eval" "py.repl_stop"])

(defn- kept
  "The tools of `py-tools` that the tool list `names` keeps."
  [names]
  (let [selection (loop-env/tool-selection names)]
    (filterv #(loop-env/tool-on? selection py-tools %) py-tools)))

(defn- checked
  "Validate the tool list `names` against one optional `py` extension and one part of Vis."
  [names]
  (with-redefs [python-extensions/ensure-python-extensions-loaded!
                (constantly nil)

                extension/registered-extensions
                (constantly [{:ext/name "py" :optional true :tools (conj py-tools "py._private")}
                             {:ext/name "foundation-harness" :tools ["cat"]}])

                scoped/engine-setting!
                (fn [ext]
                  (when (:optional ext) (str "engines_" (:ext/name ext))))

                loop-env/ext-tool-names
                :tools]

    (loop-env/check-tool-selection! names)))

(defn- py-extension
  []
  {:ext/name "py"
   :ext/engine {:ext.engine/alias 'py
                :ext.engine/exact-symbol-names? true
                :ext.engine/symbols (mapv #(hash-map :ext.symbol/symbol (symbol %)) py-tools)}})

(defn- synced
  "Sync `py-extension` for a session with the tool list `names`. Return the bound and the
   removed names. `optional?` false makes the extension a part of Vis."
  [names optional?]
  (let [bound
        (atom #{})

        removed
        (atom #{})

        ext
        (py-extension)]

    (with-redefs [extension/wrap-extension-thunked
                  (fn [ext _]
                    (into {}
                          (map (fn [entry]
                                 [(:ext.symbol/symbol entry) identity]))
                          (extension/ext-symbols ext)))

                  scoped/engine-setting!
                  (constantly (when optional? "engines_py"))

                  env/set-python-bindings!
                  (fn [_ entries]
                    (swap! bound into (map (comp env/sym->py-name :sym)) entries))

                  env/remove-python-bindings!
                  (fn [_ targets]
                    (swap! removed into (map env/sym->py-name) targets))]

      (loop-env/sync-extension-symbols-into! ::context
                                             {:extensions (atom [ext])
                                              :config/tools (atom (loop-env/tool-selection names))}
                                             [ext]))
    {:bound @bound :removed @removed}))

(defn- temp-db-path
  "A database path in a new temporary directory."
  []
  (str (java.io.File. (str (java.nio.file.Files/createTempDirectory
                             "vis-tools"
                             (make-array java.nio.file.attribute.FileAttribute 0)))
                      "vis.mdb")))

(defdescribe
  tool-selection-test
  (describe "parsing"
            (it "rejects an empty list and a list that mixes both forms"
                (expect (= {:status 400 :type :tool/empty-selection}
                           (error-data #(loop-env/tool-selection []))))
                (expect (= {:status 400 :type :tool/mixed-selection}
                           (error-data #(loop-env/tool-selection ["py.lint_code"
                                                                  "-py.repl_stop"]))))))
  (describe
    "tools that a list keeps"
    (it "turns off only the -names"
        (expect (= ["py.repl_start" "py.repl_eval" "py.repl_stop"] (kept ["-py.lint_code"])))
        (expect (= ["py.lint_code" "py.repl_start" "py.repl_eval"] (kept ["-py.repl_stop"]))))
    (it "keeps only the named tools of the extension that they name"
        (expect (= ["py.lint_code" "py.repl_eval"] (kept ["py.lint_code" " py.repl_eval"]))))
    (it "reads * as any characters and a dot as a dot"
        (expect (= ["py.lint_code"] (kept ["-py.repl_*"])))
        (expect (= ["py.repl_start" "py.repl_eval" "py.repl_stop"] (kept ["py.repl_*"])))
        (expect (= py-tools (kept ["-py-lint_code"]))))
    (it "leaves an extension alone when a keep list names none of its tools"
        (expect (= py-tools (kept ["gh.runs"])))))
  (describe "validation"
            (it "returns the trimmed list to save"
                (expect (= ["-py.repl_*"] (checked [" -py.repl_*"]))))
            (it "rejects a name that matches no tool and lists the tools of its extension"
                (let [e (try (checked ["py.lint"]) nil (catch clojure.lang.ExceptionInfo e e))]
                  (expect (= {:status 400 :type :tool/unknown :tools ["py.lint"]} (ex-data e)))
                  (expect (= (str "Unknown tool: py.lint. Tools of py: py.lint_code, py.repl_eval, "
                                  "py.repl_start, py.repl_stop.")
                             (ex-message e)))))
            (it "rejects a tool of a part of Vis"
                (expect (= ["cat"] (:tools (error-data #(checked ["-cat"])))))))
  (describe "sandbox bindings"
            (it "binds only the tools that the session's list keeps"
                (expect (= {:bound #{"py.lint_code" "py.repl_start" "py.repl_eval"}
                            :removed #{"py.repl_stop"}}
                           (synced ["-py.repl_stop"] true))))
            (it "never removes a tool of a part of Vis"
                (expect (= {:bound (set py-tools) :removed #{}} (synced ["-py.repl_stop"] false)))))
  (describe
    "a saved session"
    (it "keeps the tool list that it was created with"
        (let [path
              (temp-db-path)

              router
              {:providers [{:id :lmstudio}]}

              created
              (loop-env/create-environment router {:db path :tools ["-py.repl_stop"]})

              sid
              (:session-id created)

              _
              (loop-env/dispose-environment! created)

              resumed
              (loop-env/create-environment router {:db path :session sid})]

          (try (expect (= ["py.repl_stop"] (:names @(:config/tools resumed))))
               (finally (loop-env/dispose-environment! resumed)))))
    (it
      "replaces the tool list of a live session and keeps the new list for a resume"
      (let [path
            (temp-db-path)

            router
            {:providers [{:id :lmstudio}]}

            created
            (loop-env/create-environment router {:db path :tools ["-py.repl_stop"]})

            sid
            (:session-id created)

            k
            (loop-env/cache-key sid)

            cache
            @#'loop-env/cache]

        (swap! cache assoc k {:environment created})
        (try (with-redefs [config/resolve-db-spec
                           (constantly path)

                           python-extensions/prepare-project!
                           (constantly nil)

                           loop-env/check-tool-selection!
                           vec]

               (expect (= ["py.lint_code"] (loop-env/set-session-tools! sid ["py.lint_code"]))))
             (expect (= ["py.lint_code"] (:names @(:config/tools created))))
             (finally (swap! cache dissoc k) (loop-env/dispose-environment! created)))
        (let [resumed (loop-env/create-environment router {:db path :session sid})]
          (try (expect (= ["py.lint_code"] (:names @(:config/tools resumed))))
               (finally (loop-env/dispose-environment! resumed))))))))

(defn- policy-allows
  "The tools of `py-tools` that the scoped tool lists `lists` keep for a session."
  [lists]
  (with-redefs [scoped/engine-setting! (constantly "engines_py")]
    (let [environment {:config/tool-policy (atom (mapv (deref #'loop-env/list-selection) lists))}]
      (filterv #(loop-env/tool-allowed? environment (py-extension) %) py-tools))))

(defn- gated-call
  "Call `py.repl_stop` of a `py` extension through the extension wrapper while the scoped
   lists `lists` apply. `raw?` takes the raw path. Return the call count and the error type."
  [lists raw?]
  (let [calls
        (atom 0)

        ext
        (assoc-in (py-extension)
          [:ext/engine :ext.engine/symbols]
          [{:ext.symbol/symbol 'py.repl_stop
            :ext.symbol/raw? raw?
            :ext.symbol/fn (fn []
                             (swap! calls inc)
                             :done)}])

        environment
        {:config/tool-policy (atom (mapv (deref #'loop-env/list-selection) lists))
         :config/tool-on? (deref #'loop-env/tool-call-allowed?)}]

    (with-redefs [scoped/engine-setting!
                  (constantly "engines_py")

                  scoped/engine-mode
                  (constantly "on")]

      (let [f
            (get (extension/wrap-extension ext environment) 'py.repl_stop)

            error
            (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))]

        {:calls @calls :error error}))))

(defn- door-extension
  "An optional extension with one tool and one door, whose handles start with `srv`."
  []
  {:ext/name "door"
   :ext/engine {:ext.engine/alias 'door
                :ext.engine/symbols [{:ext.symbol/symbol 'look}
                                     {:ext.symbol/symbol 'call
                                      :ext.symbol/binding '__door__
                                      :ext.symbol/handles {:names (fn []
                                                                    ["srv"])}}]}})

(defn- door-allows
  "The names of `tools` that the scoped tool lists `lists` keep for `door-extension`. A
   string is the name of a handle, and a symbol is a symbol of the extension."
  [lists tools]
  (with-redefs [scoped/engine-setting! (constantly "engines_door")]
    (let [environment {:config/tool-policy (atom (mapv (deref #'loop-env/list-selection) lists))}]
      (filterv #(#'loop-env/tool-call-allowed? environment (door-extension) %) tools))))

(defn- with-door
  "Run `(f)` in a project whose one optional extension is `door-extension`."
  [f]
  (with-redefs [python-extensions/ensure-python-extensions-loaded!
                (constantly nil)

                extension/registered-extensions
                (constantly [(door-extension)])

                scoped/engine-setting!
                (constantly "engines_door")]

    (f)))

(defn- door-checked
  "Validate the tool list `names` against `door-extension`. Return it, or the error type."
  [names]
  (with-door #(try (loop-env/check-tool-selection! names)
                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))

;; #458: a tool list names the handle of a door, such as a tool of an MCP server.
(defdescribe
  door-tool-lists-test
  (let [handles ["srv" "srv.read" "srv.write" "srv.prompts.greet" "other.read"]]
    (it "turns off the handles that a deny list names, and never the door"
        (expect (= ["srv" "other.read"] (door-allows [{:deny ["srv.*"]}] handles)))
        (expect (= ["srv" "srv.write" "srv.prompts.greet" "other.read"]
                   (door-allows [{:deny ["srv.read"]}] handles)))
        ;; A list of an older Vis names the door. It still turns off each handle, so an
        ;; update turns no tool on. The door stays in the sandbox.
        (expect (= ['call] (door-allows [{:deny ["door_call"]}] ['call "srv.read" "other.read"])))
        (expect (= ['call "srv.read"] (door-allows [{:deny ["__door__"]}] ['call "srv.read"]))))
    (it "reads the name that a server gives a tool as the name that a block calls"
        ;; Release review 2026-11-17: Vis took `-srv.get-issue` and left `srv.get_issue` on.
        (let [handles ["srv" "srv.get_issue" "srv.read" "srv.prompts.say_hi"]]
          (expect (= ["srv" "srv.read" "srv.prompts.say_hi"]
                     (door-allows [{:deny ["srv.get-issue"]}] handles)))
          (expect (= ["srv" "srv.get_issue"] (door-allows [{:allow ["srv.get-issue"]}] handles)))
          (expect (= ["srv" "srv.get_issue" "srv.read"]
                     (door-allows [{:deny ["srv.prompts.say-hi"]}] handles)))))
    (it "keeps only the named handles of the first name that an allow list names"
        ;; The call of `srv` itself lists its tools. Only a list that names `srv` turns it off.
        (expect (= ["srv" "srv.read" "other.read"] (door-allows [{:allow ["srv.read"]}] handles)))
        (expect (= ["other.read"] (door-allows [{:allow ["srv.none"]} {:deny ["srv"]}] handles)))
        (expect (= ['look "srv.read" "srv.write"]
                   (door-allows [{:allow ["door_look"]}] ['look "srv.read" "srv.write"]))))
    (it
      "takes the name of a handle in a tool list, and refuses the name of the door"
      (expect (= ["door_look" "srv" "srv.*"] (with-door #(vec (loop-env/selectable-tools)))))
      (expect (= ["srv.read" "srv.*" "s*.read" "-srv"]
                 (mapcat door-checked [["srv.read" "srv.*" "s*.read"] ["-srv"]])))
      (expect (= [:tool/unknown :tool/unknown :tool/unknown]
                 (mapv door-checked [["door_call"] ["__door__"] ["srvx.read"]])))
      (expect
        (=
          "Unknown tool: door_call. A tool list names the tools that door_call runs, by the name that py3 calls, such as srv.*."
          (with-door #(try (loop-env/check-tool-selection! ["-door_call"])
                           (catch clojure.lang.ExceptionInfo e (ex-message e)))))))))

;; #416: tool lists in configuration and in scoped settings, not only `--tools`.
(defdescribe
  scoped-tool-lists-test
  (describe "an allow list"
            (it "keeps only its tools of the extension that it names"
                (expect (= ["py.lint_code" "py.repl_eval"]
                           (policy-allows [{:allow ["py.lint_code" "py.repl_eval"]}]))))
            (it "keeps a tool that a later release adds off"
                (expect (false? (loop-env/tool-on? (loop-env/tool-selection ["py.lint_code"])
                                                   py-tools
                                                   "py.format_code"))))
            (it "keeps every tool off when the extension renames the named tools"
                (expect (= [] (policy-allows [{:allow ["py.lint"]}])))))
  (describe "lists of several scopes"
            (it "apply together, so a narrower scope never turns a tool on again"
                (expect (= ["py.repl_eval"]
                           (policy-allows [{:allow ["py.repl_*"]} {:deny ["py.repl_st*"]}
                                           {:allow ["py.lint_code" "py.repl_eval"]}])))))
  (describe
    "dispatch"
    (it "refuses a saved handle of a tool that is off before the extension runs"
        (expect (= {:calls 0 :error :tool/disabled} (gated-call [{:deny ["py.repl_stop"]}] false)))
        (expect (= {:calls 0 :error :tool/disabled} (gated-call [{:deny ["py.repl_stop"]}] true))))
    (it "runs a tool that every list keeps"
        (expect (= {:calls 1 :error nil} (gated-call [{:deny ["py.lint_code"]}] true)))))
  (describe
    "a session"
    (it
      "follows a settings write at once and keeps it for a resume"
      (let [path
            (temp-db-path)

            router
            {:providers [{:id :lmstudio}]}

            created
            (loop-env/create-environment router {:db path})

            sid
            (:session-id created)

            db-info
            (:db-info created)

            k
            (loop-env/cache-key sid)

            cache
            @#'loop-env/cache]

        (swap! cache assoc k {:environment created})
        (try (with-redefs [scoped/engine-setting! (constantly "engines_py")]
               (expect (loop-env/tool-allowed? created (py-extension) "py.repl_stop"))
               (scoped/set-definition! db-info
                                       (scoped/target db-info "session" sid)
                                       ["tools"]
                                       "deny"
                                       ["py.repl_stop"])
               (expect (not (loop-env/tool-allowed? created (py-extension) "py.repl_stop")))
               (expect (loop-env/tool-allowed? created (py-extension) "py.lint_code")))
             (finally (swap! cache dissoc k) (loop-env/dispose-environment! created)))
        (let [resumed (loop-env/create-environment router {:db path :session sid})]
          (try (with-redefs [scoped/engine-setting! (constantly "engines_py")]
                 (expect (not (loop-env/tool-allowed? resumed (py-extension) "py.repl_stop"))))
               (finally (loop-env/dispose-environment! resumed))))))))

(defdescribe
  reload-unbind-test
  ;; #415: a reload dropped an extension row or one of its symbols, and the session kept
  ;; the old tool bound. No row asked to remove the name.
  (it
    "removes each name that the last sync bound and the current rows no longer bind"
    (let [removed
          (atom nil)

          reserved
          (atom #{})

          ext
          (py-extension)

          environment
          {:extensions (atom [ext]) :bound-extension-symbols (atom #{})}

          sync!
          #(loop-env/sync-extension-symbols-into! ::context environment @(:extensions environment))

          names
          #(set (map env/sym->py-name %))]

      (with-redefs [extension/wrap-extension-thunked
                    (fn [ext _]
                      (into {}
                            (map (fn [entry]
                                   [(:ext.symbol/symbol entry) identity]))
                            (extension/ext-symbols ext)))

                    env/set-python-bindings!
                    (fn [_ _])

                    env/unowned-bindings
                    (fn [_ syms]
                      (remove #(@reserved (env/sym->py-name %)) syms))

                    env/remove-python-bindings!
                    (fn [_ targets]
                      (reset! removed (names targets)))]

        (sync!)
        (let [bound (names @(:bound-extension-symbols environment))]
          (expect (contains? bound "py.lint_code") (pr-str bound))
          (expect (empty? @removed))
          (swap! (:extensions environment)
            (fn [[row]]
              [(update-in row
                          [:ext/engine :ext.engine/symbols]
                          (partial filterv #(not= 'py.lint_code (:ext.symbol/symbol %))))]))
          (sync!)
          (expect (= #{"py.lint_code"} @removed))
          ;; The sandbox now reserves one name, so the sync keeps it and stops tracking it.
          (reset! reserved #{"py.repl_stop"})
          (reset! (:extensions environment) [])
          (sync!)
          (expect (= (disj bound "py.lint_code" "py.repl_stop") @removed))
          (expect (empty? @(:bound-extension-symbols environment))))))))

(defdescribe
  unchanged-sync-test
  (it
    "binds nothing again for an unchanged plan, and the tools read the new environment"
    (let [bind-calls
          (atom 0)

          tools
          (atom {})

          ext
          (py-extension)

          base
          {:extensions (atom [ext]) :bound-extension-symbols (atom #{}) :extension-sync (atom nil)}

          sync!
          #(loop-env/sync-extension-symbols-into! ::context % @(:extensions %))]

      (with-redefs [extension/wrap-extension-thunked
                    (fn [ext env-thunk]
                      (into {}
                            (map (fn [entry]
                                   [(:ext.symbol/symbol entry)
                                    (fn []
                                      (env-thunk))]))
                            (extension/ext-symbols ext)))

                    env/set-python-bindings!
                    (fn [_ entries]
                      (swap! bind-calls inc)
                      (swap! tools into (map (juxt (comp env/sym->py-name :sym) :val)) entries))

                    env/remove-python-bindings!
                    (fn [_ _])]

        (sync! (assoc base :turn 1))
        (sync! (assoc base :turn 2))
        (expect (= 1 @bind-calls))
        (expect (= 2 (:turn ((get @tools "py.lint_code")))))
        ;; A reload gives new rows, so the tools bind again.
        (swap! (:extensions base) (fn [[row]]
                                    [(assoc row :reloaded true)]))
        (sync! (assoc base :turn 3))
        (expect (= 2 @bind-calls))))))

(defdescribe
  turn-environment-test
  (it "gives the tools the turn environment in a first, a warm and a renewed sandbox"
      (let [created
            (loop-env/create-environment {:providers [{:id :lmstudio}]} {:db (temp-db-path)})

            where
            #(str (:marker extension/*current-environment*))

            ext
            {:ext/name "probe"
             :ext/activation-fn (constantly true)
             :ext/engine {:ext.engine/symbols [{:ext.symbol/symbol 'probe_where
                                                :ext.symbol/raw? true
                                                :ext.symbol/fn where}]}}

            called
            (fn [environment]
              (some-> (env/run-python-block (env/python-context environment) "print(probe_where())")
                      :stdout
                      str/trim))]

        (try (with-redefs [scoped/engine-mode (constantly "on")]
               (loop-env/install-extension! created ext)
               (let [first-turn (assoc created :marker "turn-1")
                     second-turn (assoc created :marker "turn-2")]

                 (loop-env/sync-active-extension-symbols! first-turn)
                 (expect (= "turn-1" (called first-turn)))
                 (loop-env/sync-active-extension-symbols! second-turn)
                 (expect (= "turn-2" (called second-turn)))
                 (env/renew-python-sandbox! second-turn)
                 (expect (= "turn-2" (called second-turn)))))
             (finally (loop-env/dispose-environment! created))))))


(defn- synthetic-cache-entry [sid lock]
  {:environment {:session-id sid}
   :lock lock
   :last-active (java.util.concurrent.atomic.AtomicLong. 0)})

(defdescribe reaper-entry-ownership-test
  [(around-each [f]
     (with-redefs-fn {#'loop-env/cache (atom {})} f))]
  (it "does not dispose a successor while holding the predecessor lock"
      (let [sid "reap-session"
            cache @#'loop-env/cache
            disposed (atom [])
            successor-lock (java.util.concurrent.locks.ReentrantLock.)
            successor (synthetic-cache-entry sid successor-lock)
            predecessor-lock (proxy [java.util.concurrent.locks.ReentrantLock] []
                               (tryLock []
                                 (swap! cache assoc sid successor)
                                 (proxy-super tryLock)))]
        (swap! cache assoc sid (synthetic-cache-entry sid predecessor-lock))
        (.lock successor-lock)
        (try (with-redefs-fn {#'loop-env/dispose-environment!
                              (fn [env & _] (swap! disposed conj env))}
               #(expect (false? (#'loop-env/evict-if-idle! sid 0 :memory-pressure str))))
             (expect (empty? @disposed))
             (expect (identical? successor (get @cache sid)))
             (finally (.unlock successor-lock)))))
  (it "does not remove a replacement installed while it disposes the predecessor"
      (let [sid "reap-session"
            cache @#'loop-env/cache
            predecessor (synthetic-cache-entry sid (java.util.concurrent.locks.ReentrantLock.))
            successor (synthetic-cache-entry sid (java.util.concurrent.locks.ReentrantLock.))]
        (swap! cache assoc sid predecessor)
        (with-redefs-fn {#'loop-env/dispose-environment!
                         (fn [env & _]
                           (expect (identical? (:environment predecessor) env))
                           (swap! cache assoc sid successor))}
          #(#'loop-env/evict-if-idle! sid 0 :memory-pressure str))
        (expect (identical? successor (get @cache sid))))))

(defdescribe
  app-reconnect-retired-test
  (it "runs the reload hook of an app in a fresh sandbox after its worker retired"
      (let [sid "retired-app-session"
            k (loop-env/cache-key sid)
            cache @#'loop-env/cache
            app {:session-id sid :extension "vis-review" :key "review-1" :hook ":reopen"}
            calls (atom [])]
        (swap! cache assoc k {:environment {:python-context-retired-atom (atom true)}})
        (try (with-redefs-fn
               {#'env/python-context-if-built (constantly "vis_sandbox_1")
                #'extension/run-app-hook
                (fn [environment _ _]
                  (if (env/retired-context-error environment)
                    (throw (ex-info "Python environment is disposed or retired" {}))
                    (swap! calls conj :hook)))
                #'loop-env/with-turn-lock
                (fn [_ f _] (swap! calls conj :turn-lock) (f {}))}
               (fn []
                 (expect (nil? (#'loop-env/reconnect-app! app)))
                 (#'loop-env/connect-app! app)
                 (expect (= [:turn-lock :hook] @calls))))
             (finally (swap! cache dissoc k))))))
