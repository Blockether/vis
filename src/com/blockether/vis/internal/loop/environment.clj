(ns com.blockether.vis.internal.loop.environment
  "Session environment lifecycle and the in-process session cache.

   Creates and disposes a session environment (router, Python sandbox and
   security snapshot), keeps Python extension symbols in sync, caches live
   environments, reaps idle ones, applies `/reload` and provider changes to
   cached sessions, and serializes turns per session."
  (:require [clojure.string :as str]
            [com.blockether.anomaly.core :as anomaly]
            [com.blockether.vis.internal.attachment.compactor :as compactor]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.sandbox.scoped-policy :as scoped-policy]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.foundation.workspace-ctx :as workspace-ctx]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.extension.client :as client-extensions]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [com.blockether.vis.internal.loop.cache-warmer :as cache-warmer]
            [com.blockether.vis.internal.loop.compaction :as compaction]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.loop.python-exec :as python-exec]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.persistance.codec :as codec]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.python.worker :as python-worker]
            [com.blockether.vis.internal.sandbox.egress-proxy :as egress]
            [com.blockether.vis.internal.sandbox.gateway :as gateway-sandbox]
            [com.blockether.vis.internal.sandbox.jail :as process-jail]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.runtime.activation :as runtime-activation]
            [com.blockether.vis.internal.runtime.session-services :as session-services]
            [com.blockether.vis.internal.runtime.python :as python-runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.nativeresolver :as nr]
            [taoensso.telemere :as tel])
  (:import [java.lang.foreign Arena Linker MemorySegment ValueLayout ValueLayout$OfInt
            ValueLayout$OfLong]
           [java.lang.invoke MethodHandle]))

(def tool-selection-setting
  "Session setting that keeps the tool list a session was created with. The colon keeps
   it apart from snake_case toggle ids."
  "launch:tools")

(defn tool-selection
  "Parse a tool list from `--tools`. Names keep only those tools of the extensions that
   they name, `-name` entries turn those tools off, and `*` matches any characters. Return
   `{:keep patterns :names names}`, `{:drop patterns :names names}` or nil. Throw a 400
   error for an empty or mixed list."
  [names]
  (when (some? names)
    (let [names
          (into [] (comp (map (comp str/trim str)) (remove str/blank?)) names)

          dropped
          (filterv #(str/starts-with? % "-") names)]

      (cond (empty? names)
            (throw (ex-info (str "Name at least one tool. To turn off every optional extension, "
                                 "use --extensions none.")
                            {:status 400 :type :tool/empty-selection}))
            (empty? dropped) {:keep (mapv scoped-policy/tool-pattern names) :names names}
            (= (count dropped) (count names)) (let [names (mapv #(subs % 1) dropped)]
                                                {:drop (mapv scoped-policy/tool-pattern names)
                                                 :names names})
            :else (throw
                    (ex-info
                      "Use either tool names to keep or -names to turn off, not both in one list."
                      {:status 400 :type :tool/mixed-selection}))))))

(defn- tool-alias
  "The part of a dotted tool name before its first dot, or nil."
  [s]
  (when (str/includes? s ".") (first (str/split s #"\." 2))))

(defn tool-on?
  "False when `selection` turns off `tool`. `tools` are the names of every tool of the
   extension that owns `tool`. A keep list changes only the extensions that it names: by
   a tool, or by the alias of a dotted name. So a tool that a new release adds, or a
   renamed tool, stays off (#416)."
  [selection tools tool]
  (let [hit?
        (fn [pattern tool-name]
          (boolean (re-matches pattern tool-name)))

        alias
        (tool-alias tool)]

    (cond (:drop selection) (not-any? #(hit? % tool) (:drop selection))
          (:keep selection)
          (or (boolean (some #(hit? % tool) (:keep selection)))
              (not (or (some (fn [pattern]
                               (some #(hit? pattern %) tools))
                             (:keep selection))
                       (and alias (some #(= alias (tool-alias %)) (:names selection))))))
          :else true)))

(defn- ext-tool-names
  "The names that `py3` binds for the symbols of `ext`. A door has no
   name here: a block calls its handles."
  [ext]
  (into []
        (comp (remove :ext.symbol/binding)
              (map #(env/sym->py-name (extension/symbol-binding ext (:ext.symbol/symbol %)))))
        (extension/ext-symbols ext)))

(defn- handle-tool-names
  "The names that a tool list can give for the handles under the first name `root`,
   such as an MCP server: the handle itself, and each name under it."
  [root]
  [root (str root ".*")])

(defn- door-tool-names
  "The names that a tool list of an older Vis gave the doors of `ext`, such as
   `mcp_call`. No new list can name them."
  [ext]
  (into []
        (comp (filter :ext.symbol/binding)
              (map #(env/sym->py-name (extension/symbol-binding ext (:ext.symbol/symbol %)))))
        (extension/ext-symbols ext)))

(defn- list-selection
  "The selection of one scoped `{:allow names}` or `{:deny names}` tool list."
  [{:keys [allow deny]}]
  (if allow
    {:keep (mapv scoped-policy/tool-pattern allow) :names (vec allow)}
    {:drop (mapv scoped-policy/tool-pattern deny) :names (vec deny)}))

(defn session-tool-policy
  "The selections of the scoped tool lists that apply to `session-id` (see
   `scoped-policy/tool-lists`). A session that the database does not know has none."
  [db-info session-id]
  (if (and db-info session-id (persistance/db-get-session db-info session-id))
    (mapv list-selection (scoped-policy/tool-lists db-info session-id))
    []))

(defn- listed-on?
  "False when the tool list of `environment` or a scoped tool list turns off `tool` of
   `ext`. `tools` are the names of [[tool-on?]]. Every list applies. Parts of Vis stay on."
  [environment ext tools tool]
  (or (not (scoped/engine-setting! ext))
      (every? #(tool-on? % tools tool)
              (cons (some-> (:config/tools environment)
                            deref)
                    (some-> (:config/tool-policy environment)
                            deref)))))

(defn tool-allowed?
  "False when the tool list of `environment` or a scoped tool list turns off `tool`, the
   bound name of a tool of `ext`. Every list applies. Parts of Vis stay on."
  [environment ext tool]
  (listed-on? environment ext (ext-tool-names ext) tool))

(defn- tool-call-allowed?
  "[[tool-allowed?]] for `tool` of `ext`: the symbol of a tool, or the name of a handle
   of a door as a string. The extension wrapper calls it before each call, so a saved
   handle of a tool that is off fails before extension IO.

   A door itself stays on, because a tool list names its handles. Each first name of
   a handle is an extension of its own for a list, so `linear.get_issue` in a keep
   list turns off the other tools of `linear` and no tool of another server."
  [environment ext tool]
  (cond (string? tool)
        (and (listed-on? environment ext (handle-tool-names (first (str/split tool #"\." 2))) tool)
             ;; A list that an older Vis saved names the door. Its `-name` still turns
             ;; off each handle, so an update turns no tool on.
             (every? #(listed-on? environment ext [%] %) (door-tool-names ext)))
        (some #(and (= tool (:ext.symbol/symbol %)) (:ext.symbol/binding %))
              (extension/ext-symbols ext))
        true
        :else (tool-allowed? environment
                             ext
                             (env/sym->py-name (extension/symbol-binding ext tool)))))

(defn- sync-plan!
  "Bind and remove the sandbox names of `plan`, then record `plan-key` in `sync-atom`."
  [python-context environment plan sync-atom plan-key]
  (let [bound
        (keep (fn [[op value]]
                (when (= op :bind) value))
              plan)

        bound-names
        (set (map (comp env/sym->py-name :sym) bound))

        ;; A reload can drop a row, or a symbol of a row, so no step of `plan` removes
        ;; its name. Remove each name that the last sync bound and this one does not (#415).
        ;; Keep a name that the sandbox now reserves, for example for a new root. Its value
        ;; replaced the tool, so the reset below also stops tracking the name.
        unbound
        (some->> (:bound-extension-symbols environment)
                 deref
                 (remove #(bound-names (env/sym->py-name %)))
                 not-empty
                 (#(if (runtime/python-session? environment) (env/unowned-bindings python-context %) %)))]

    ;; A failed sync leaves no key, so the next sync binds again. Until the sync
    ;; completes, the tracked names also hold each name that it can bind.
    (some-> sync-atom (reset! {:env environment}))
    (some-> (:bound-extension-symbols environment)
            (swap! into (keep :sym) bound))
    ;; One batch for each direction, so a sandbox build pays a few guest calls, not
    ;; several for each symbol. A name that an active extension binds stays bound.
    (runtime/bind-tools! (runtime/adapter environment) python-context bound
      (concat (keep (fn [[op value]]
                      (when (and (= op :remove) (not (bound-names (env/sym->py-name value))))
                        value))
                    plan)
              unbound))
    (some-> (:bound-extension-symbols environment)
            (reset! (set (keep :sym bound))))
    (some-> sync-atom (swap! assoc :key plan-key))
    nil))

(defn- plan-shape
  "A sync plan step without its tool fn. Each sync wraps the tools again, so the fn
   is new each time; the extension rows in the plan key decide a changed tool."
  [[op value]]
  (if (and (= op :bind) (fn? (:val value))) [op (dissoc value :val)] [op value]))

(defn sync-extension-symbols-into!
  "The symbol sync itself, against a context handed in EXPLICITLY.

   Separate from [[sync-active-extension-symbols!]] for one caller: the delay
   that builds a session's sandbox runs this with its own fresh context. That
   caller cannot reach the context through `environment`, because doing so
   would re-enter the very delay it is running inside, and a Clojure delay
   answers re-entry with a deadlock — the session's first turn would hang.

   With an `:extension-sync` atom, the tools read the environment of the last sync at
   call time. A sync whose plan is the same as the last one for this context then makes
   no guest call: it only gives the tools the new environment."
  [python-context environment active-extensions]
  (let [sync-atom
        (:extension-sync environment)

        env-thunk
        (if sync-atom #(or (:env @sync-atom) environment) (constantly environment))

        installed
        (vec (or (some-> (:extensions environment)
                         deref)
                 []))

        active-set
        (set (map :ext/name active-extensions))

        plan
        (vec
          (for [ext
                installed

                :let [by-sym
                      (into {}
                            (map (juxt :ext.symbol/symbol identity) (extension/ext-symbols ext)))]
                [sym f]
                (try (extension/wrap-extension-thunked ext env-thunk) (catch Throwable _ nil))]

            (let [target
                  (extension/sandbox-binding ext sym)

                  entry
                  (get by-sym sym)]

              ;; Bound only when the extension is active, the symbol's `:active-fn` holds for
              ;; env and the tool lists keep it — one gate for every Python binding.
              ;; Deactivated extensions get their members REMOVED, not nil'd:
              ;; `putMember nil` parks a None under the name, which `apropos` kept
              ;; listing and which called as 'NoneType is not callable' — a disabled
              ;; tool must not exist in the sandbox at all.
              (if (and (contains? active-set (:ext/name ext))
                       (extension/symbol-active? entry environment)
                       (tool-call-allowed? environment ext sym))
                ;; The metadata keys the bound py-name, so `doc(db_status)`, `apropos("mcp")`,
                ;; `inspect.signature` and `typing.get_type_hints` answer with the declared
                ;; contract. ALIASED extensions bind here (per turn), NOT at context creation.
                [:bind
                 {:sym target
                  :val f
                  :task? (:ext.symbol/python-task? entry)
                  :task-kind (:ext.symbol/task-kind entry)
                   :detachable? (:ext.symbol/detachable? entry)
                  :doc (extension/symbol-doc-text entry)
                  :signature (extension/symbol-signature entry)
                  :contract (extension/symbol-contract entry (env/sym->py-name target))
                  :keys (extension/symbol-keys-line entry)
                  :result (extension/symbol-result-line entry)}]
                [:remove target]))))

        plan-key
        [python-context installed (mapv plan-shape plan)]]

    (if (and sync-atom (= plan-key (:key @sync-atom)))
      (swap! sync-atom assoc :env environment)
      (sync-plan! python-context environment plan sync-atom plan-key))))

(defn sync-active-extension-symbols!
  "Make the Python sandbox's callable globals match active extension state.

   `install-extension!` keeps every extension row in `:extensions`, but only
   active extensions contribute callable symbols. Called after per-env
   installation and again at turn start so `:ext/activation-fn` changes become
   real tool availability, not just prompt visibility.

   The Python sandbox is FLAT globals (no namespaces/aliases/macros): active
   extensions putMember their symbols straight into the top scope; deactivated
   extensions have theirs removed (putMember nil). Symbol names are snake-ified
   by env/set-python-binding!."
  ([environment]
   (sync-active-extension-symbols! environment (prompt/active-extensions environment)))
  ([environment active-extensions]
   (when-let [active-atom (:active-extensions environment)]
     (reset! active-atom (vec (or active-extensions []))))
   ;; Reads the sandbox WITHOUT building one. Per-env installation runs while a
   ;; session is still cold, and starting an interpreter to seed symbols nobody
   ;; asked for is exactly the wait this laziness exists to remove. A sandbox
   ;; built later seeds itself: `create-environment`'s delay ends by calling
   ;; `sync-extension-symbols-into!` with its own fresh context, and with this
   ;; environment, which the line below keeps for it.
   (some-> (:extension-sync environment) (swap! assoc :env environment))
   (when-let [context (if (runtime/python-session? environment)
                       (env/python-context-if-built environment)
                       (runtime/context-if-built environment))]
     (sync-extension-symbols-into! context environment active-extensions))
   environment))

(defn- with-extension
  "`exts` with `ext` in place of the row with the same `:ext/name`, as the last row."
  [exts ext]
  (let [ext-name (:ext/name ext)]
    (conj (filterv #(not= ext-name (:ext/name %)) exts) ext)))

(defn- python-extension-row?
  "True for a row that a Python extension catalog supplies."
  [ext]
  (contains? ext :ext/source-scope))

(defonce ^:private _package-reload-listener
  (python-extensions/add-reload-listener! ::package-reload
                                          (fn [_] (swap! package-catalog/reload-epoch inc))))

(defn- refresh-package-extensions!
  [environment]
  (when-let [stamp (:extension/package-epoch environment)]
    (let [epoch @package-catalog/reload-epoch]
      (when (not= epoch @stamp)
        (extension/with-context {:env environment}
          (let [packages (package-catalog/session-extensions environment)
                clients (client-extensions/extensions-for (:session-id environment))]
            (swap! (:extensions environment)
                   #(reduce with-extension (filterv (complement ::package-catalog/package) %)
                            (concat packages clients)))
            (sync-active-extension-symbols! environment)))
        (reset! stamp epoch))))
  environment)

(defn install-extension!
  "Register a validated extension into `environment` (per-env registration,
   distinct from the global-registry `register-extension!` defined earlier
   in this file).

   If an extension with the same `:ext/name` is already registered,
   it is replaced (not duplicated). Enables hot-swap via
   `reload-extension!` (removed for GraalVM native-image compatibility).

   Returns `environment` for chaining."
  [environment ext]
  (when-not (:extensions environment)
    (anomaly/incorrect! "Invalid vis environment - missing :extensions atom"
                        {:type :vis/invalid-env}))
  (swap! (:extensions environment) with-extension ext)
  ;; Extension rows stay installed even when inactive, but callable symbol
  ;; bindings are activation-aware (sync-active-extension-symbols!). The Python
  ;; sandbox has no passive Java class/import config — the agent writes Python +
  ;; uses its own stdlib; the Clojure tools do any Java work.
  (sync-active-extension-symbols! environment)
  environment)

;; Environment Lifecycle

(defn dispose-environment!
  "Disposes a vis environment and releases resources. For persistent DBs
   (created with `:path`), data is preserved. For disposable DBs, all
   data is deleted.

   Every env owns its DB connection, so disposing one always closes it. With a
   `cause`, it first logs why the sandbox stops (`env/log-sandbox-stop!`)."
  ([environment] (dispose-environment! environment nil nil))
  ([environment cause detail]
   (when cause (env/log-sandbox-stop! (:session-id environment) cause detail))
   ;; Drop this session from the SHARED gateway egress proxy's registry. The shared
   ;; proxy + CA are daemon-lifetime (internal.sandbox.gateway/shutdown!), not
   ;; per-session, so nothing is stopped here — only this session's policy is removed.
   ;; EVERY step before the sandbox is best-effort AND cannot skip it. These run
   ;; first because they need the environment intact, but not one of them is worth
   ;; the Python worker: a throw here used to abandon that whole process, and a
   ;; caller that swallowed the exception leaked a worker silently on every
   ;; recycle. Worker teardown is therefore a `finally`, and a failure is LOGGED
   ;; rather than dropped, because a leak nothing reports is one nobody can find.
   (try
     (doseq [[step run!]
             [[:egress-proxy
               #(when-let [tok (:sandbox-token environment)] (gateway-sandbox/unregister-session!
                                                               tok))]
              [:prompt-cache-warmer #(cache-warmer/stop! (:prompt-cache-warmer environment))]
              [:llm-session
               #(when-let [a (:llm-session-atom environment)] (locking a
                                                                (transcript/close-llm-session! a)))]
              ;; BEFORE the context goes: the session's helper-source memo outlives
              ;; both the context and the engine, and nothing else ever drops it
              ;; (see `env-python/forget-session-defs!`).
              [:session-defs
               #(when-let [sid (:session-id environment)] (env/forget-session-defs! sid))]
              [:file-grant
               #(process-jail/release-grants! (:session-id environment)
                                              (:grant-owner environment))]
              [:extension-packages #(package-catalog/stop! environment)]]]
       (try (run!)
            (catch Throwable t
              (tel/log! :warn
                        ["gateway: env teardown step failed" (name step)
                         (str (:session-id environment)) (ex-message t)]))))
     (finally
       ;; The sandbox goes LAST and always. For a gateway session this kills its
       ;; worker process and releases both the sandbox and trusted extension
       ;; namespaces without entering a possibly wedged interpreter.
       ;; A sandbox that was never built has no interpreter to kill, and building
       ;; one here would start a process for the sole purpose of ending it.
       (try (runtime/close! (runtime/adapter environment) environment)
            (when-let [release! (:session/scratch-release! environment)] (release!))
            (catch Throwable t
              (tel/log! :error
                        ["gateway: sandbox dispose failed - session LEAKED"
                         (str (:session-id environment)) (ex-message t)])))
       (when (:db-info environment)
         (try (persistance/db-dispose-connection! (:db-info environment))
              (catch Throwable t
                (tel/log! :warn ["gateway: env db close failed" (ex-message t)]))))))))

(defonce ^:private last-good-security-snapshot
  ;; A failed project reload may retain only that project's last valid policy.
  (atom {}))

(defn- security-config-snapshot
  "Read, validate, resolve, and hash security configuration once for the bound
   workspace. Child environments inherit this exact immutable value.

   Invalid live configuration retains only this workspace's last-good snapshot,
   or a deny-safe default on its first load. Another project's grants must never
   become the fallback. An explicit rebuild replaces the snapshot."
  ([] (security-config-snapshot nil nil))
  ([db session-id]
   (let [root
         (.getCanonicalPath (workspace/cwd))

         cache-key
         [root session-id]]

     (try
       (let [snap (if db
                    (scoped-policy/snapshot db session-id)
                    (security-policy/snapshot (or (config/load-config-raw) {}) {:base-dir root}))]
         (swap! last-good-security-snapshot assoc cache-key snap)
         snap)
       (catch Throwable e
         (let [last-good
               (get @last-good-security-snapshot cache-key)

               invalid?
               (and (instance? clojure.lang.ExceptionInfo e)
                    (= :vis/invalid-config (:type (ex-data e))))]

           (tel/log! {:level :warn
                      :id ::security-config-invalid
                      :data
                      (if invalid? {:problems (:problems (ex-data e))} {:error (ex-message e)})
                      :msg (str "security config could not be applied; "
                                (if last-good
                                  "keeping this workspace's last-good policy"
                                  "falling back to a deny-safe policy")
                                " so the session survives")})
           (let [problems
                 (try (config/config-problems) (catch Throwable _ nil))

                 base
                 (or last-good
                     (try (security-policy/snapshot {} {:base-dir root}) (catch Throwable _ {})))]

             (assoc base
               :config-error {"source" (or (:source (ex-data e)) "vis.yml / ~/.vis/state.yml")
                              "message" (str "The live config on disk could not be applied; "
                                             (if last-good
                                               "the last-good policy is in effect."
                                               "a deny-safe policy is in effect."))
                              "problems" (if (seq problems) (vec problems) [(ex-message e)])
                              "hint"
                              (str "Fix the keys above in vis.yml or ~/.vis/state.yml, then run "
                                   "/reload. Keys are snake_case strings; the config is closed, "
                                   "so unknown or renamed keys are rejected.")}))))))))

(defn- saved-workspace
  "Workspace saved for the existing session `session-id`, or nil for an unknown session.

   A resumed session always works in its saved folder. When that folder cannot be read,
   throw: a silent fallback puts the sandbox, the file index and the extensions in the
   gateway directory (#364)."
  [db-info session-id]
  (when (and session-id (persistance/db-get-session db-info session-id))
    (or (some->> (persistance/db-latest-session-state-id db-info session-id)
                 (persistance/db-workspace-for-session db-info))
        (throw (ex-info "Session has no readable saved workspace"
                        {:type :session/workspace-missing :session-id session-id})))))

(defn create-environment
  "Creates a vis environment (component) for session lifecycle and
   querying.

   The environment holds:
     - Python sandbox context with custom bindings + bindings cache
     - DB connection (or shared-mem datasource)
     - Router (LLM provider config)
     - Extension registry atom

   Params:
     `router` - Required. Result of `llm/make-router`.
     `opts`   - Map with `:db` and optional `:session`,
                 `:channel`, `:external-id`, `:title`, `:sources`, `:tools` and `:origin`
                 (see [[tool-selection]]). A resumed session keeps its saved tools.

     `:db` accepted forms:
       nil               - no DB (sandbox-only execution)
       :memory           - ephemeral in-process SQLite DB
       path string       - persistent SQLite DB at path
       {:path p}         - persistent SQLite DB at path
       {:datasource ds}  - caller-owned DataSource (not closed on dispose)

   Returns the vis environment map."
  [router {:keys [db session channel external-id title workspace-id sources tools origin parent-session-id
                 claimed? defer-project-extensions? runtime-id client-registration]}]
  (when-not router (anomaly/incorrect! "Missing router" {:type :vis/missing-router}))
  ;; Everything from here to the end runs with the sandbox GUARDED: the session is
  ;; built ~130 lines before this function returns, and workspace resolution,
  ;; extension registration and the defs restore all still run after it. A throw in
  ;; that stretch used to ABANDON the sandbox — and an abandoned one is never
  ;; reclaimed, because nothing else disposes a session the loop no longer points
  ;; at: its namespace, its host doors and the native memory behind them stay live
  ;; for the process. So the failure path leaked worse than success ever could, on
  ;; exactly the runs a caller would retry.
  (let [pending (volatile! nil)
        scratch-lease (volatile! nil)
        client-session-id (volatile! nil)]
    (try
      (let [db-info (persistance/db-create-connection! db)
            _ (compactor/watch! db-info)
            resolved-session-id (persistance/db-resolve-session-id db-info session)
            persisted-session (when resolved-session-id
                                (persistance/db-get-session db-info resolved-session-id))
            runtime-id (or (if persisted-session (:runtime-id persisted-session) runtime-id)
                           runtime/python-id)
            runtime-binding (runtime-activation/session-binding! runtime-id (:runtime-artifact-digest persisted-session))
            guest-adapter (if (= runtime-id runtime/python-id)
                            python-runtime/adapter
                            (:adapter runtime-binding))
            _ (when-not guest-adapter
                (throw (ex-info "Session runtime is not installed" {:runtime-id runtime-id})))
            ;; A rebuild normally receives only the session id. Recover the immutable
            ;; channel from persistence so channel-owned stable prompt blocks remain
            ;; byte-identical across processes (notably the autonomous CLI block).
            resolved-channel (or channel (:channel persisted-session) :tui)
            state-atom (atom {:custom-bindings {} :environment nil :session-id nil})
            environment-atom (atom nil)
            environment-id (str (random-uuid))
            ;; SINGLE turn-state atom holds all per-turn cursor fields
            ;; (current-{turn-position,iteration,form-idx,iteration-id,
            ;;  session-turn-id,user-request}-atom). All six fields live
            ;; under map keys with the same names minus `current-` /
            ;; `-atom`. Reads via `ctx-loop/read-turn-state`; writes via
            ;; `ctx-loop/set-turn-state!` / `swap-turn-state!`. Extension
            ;; symbol wrappers close over THIS atom; the loop swap!s it
            ;; between turns and forms.
            turn-state-atom (ctx-loop/make-turn-state-atom)
            ;; Seed iteration to 1 so early hooks reading the atom before
            ;; the loop's per-turn reset see a sensible value.
            _ (swap! turn-state-atom assoc :iteration 1)
            ;; Title atom: in-memory cache for the session title.
            ;; The DB column on `session_state` is the persisted
            ;; truth; this atom is the fast read path for  and
            ;; the source for the title hint / channel chrome at iteration
            ;; boundaries. `set-title!` writes both, in that order, then
            ;; broadcasts to every registered listener.
            ;; On RESUME (no caller-supplied title) seed the atom from the PERSISTED
            ;; session title. Without this a fresh process starts the atom empty, so
            ;; `maybe-auto-title!`'s guard sees "untitled" and RE-titles the session
            ;; from the next message (e.g. a "continue") — overwriting a good title
            ;; cross-process. Placeholder titles ("Untitled") still fall through to
            ;; auto-title via `usable-existing-title`.
            resolved-title (or (not-empty (str title))
                               (some-> persisted-session
                                       :title
                                       str
                                       not-empty))
            session-title-atom (atom (or resolved-title ""))
            root-resolved-model (loop-router/resolve-effective-model router)
            root-model (or (:name root-resolved-model) "unknown")
            root-provider (:provider root-resolved-model)
            ;; Routing digest surfaced in the model-facing ctx (`routing`): the CURRENT
            ;; model + provider, nothing more. The provider/model CATALOG is deliberately
            ;; NOT shipped — there is no child dispatch to act on it, and it cost ~445
            ;; tokens on EVERY request. STRING-KEYED: this
            ;; digest lands in ctx as `session_routing` and crosses the Python boundary.
            routing-digest (cond-> {"model" root-model}
                             root-provider
                             (assoc "provider" (name root-provider)))
            ;; Check the full project catalog before storing the session. Install
            ;; the same catalog below so a concurrent reload cannot change the check.
            catalog (when client-registration
                      (manifest/initialize!)
                      (when (= runtime-id runtime/python-id)
                        (python-extensions/ensure-python-extensions-loaded!))
                      (let [{:keys [owner payload live?]} client-registration
                            catalog (extension/registered-extensions)
                            sid (java.util.UUID/randomUUID)]
                        (client-extensions/register! sid owner payload live?
                                                     {:extensions (atom catalog)})
                        (vreset! client-session-id sid)
                        catalog))
            ;; Workspace pin (1:1 with session_state):
            ;;   - resuming a session       → derive workspace from its latest state
            ;;   - brand-new session        → mint a workspace, pass its id
            ;;                                into db-store-session! below
            ;; db-info nil (sandbox-only mode) → skip; iteration loop never asserts
            ;;                                workspace pin when there's no DB
            active-workspace (when db-info
                               (cond
                                 ;; Resume path: the existing session already pins a
                                 ;; workspace; honour it or fail, never fall back to user.dir.
                                 resolved-session-id (saved-workspace db-info resolved-session-id)
                                 ;; New session, the caller made the workspace row.
                                 workspace-id (persistance/db-workspace-get db-info workspace-id)
                                 ;; New session, no pre-spawn: work in cwd.
                                 :else (workspace/ensure-workspace! db-info {})))
            session-id (or resolved-session-id
                           (persistance/db-store-session! db-info
                                                          (cond-> {:channel resolved-channel
                                                                   :external-id external-id
                                                                   :model root-model
                                                                   :title title
                                                                   :workspace-id (:id
                                                                                   active-workspace)
                                                                   ;; A session is claimed from the start and
                                                                   ;; shows in the cross-channel list.
                                                                   ;; `:claimed? false` keeps scaffolding,
                                                                   ;; such as a temporary automation run, out.
                                                                   :claimed? (not (false? claimed?))}
                                                            @client-session-id
                                                            (assoc :session-id @client-session-id)

                                                            root-provider
                                                            (assoc :provider root-provider)

                                                            runtime-id
                                                            (assoc :runtime-id runtime-id
                                                                   :runtime-artifact-digest (runtime-activation/pin-session! runtime-binding))

                                                            origin
                                                            (assoc :origin origin)

                                                            parent-session-id
                                                            (assoc :parent-session-id parent-session-id))))
            scratch (:path (vreset! scratch-lease
                                        (paths/claim-session-scratch! session-id (:db-file db-info))))
            ;; A new session keeps the configuration tiers it was created with.
            ;; `open-env!` reads them back when it rebuilds the session.
            _ (when (and sources db-info (not resolved-session-id))
                (persistance/db-set-scoped-setting! db-info
                                                    "session"
                                                    session-id
                                                    workspace/config-sources-setting
                                                    (vec (sort sources))))
            ;; A new session also keeps its tool list. A resumed session reads it back,
            ;; so every rebuild path binds the same tools.
            tools (if resolved-session-id
                    (get (persistance/db-scoped-settings db-info "session" resolved-session-id)
                         tool-selection-setting)
                    tools)
            _ (when (and tools db-info (not resolved-session-id))
                (persistance/db-set-scoped-setting! db-info
                                                    "session"
                                                    session-id
                                                    tool-selection-setting
                                                    (vec tools)))
            ;; Resolve the session_state row id ONCE here (reliable at env build)
            ;; and stamp it on the env, so workspace operations and turns do not re-query
            ;; it. The per-call re-query intermittently returned nil for fresh sessions.
            session-state-id (when (and db-info session-id)
                               (persistance/db-latest-session-state-id db-info session-id))
            persisted-prompt-cache-state
            (when resolved-session-id (transcript/load-prompt-cache-state db-info session-state-id))
            ;; Context wiring (see ctx-loop). `ctx-atom` carries stable session
            ;; context, while `turn-state-atom` tracks live counters. Seeded fresh;
            ;; reloaded from session_turn_state.ctx (JSON BLOB) on session resume.
            ctx-atom (ctx-loop/make-ctx-atom session-id)
            ;; Large folds already invalidate the provider cache. Once their cumulative
            ;; newly reclaimed wire crosses the threshold, rebase the standing session
            ;; snapshot too instead of retaining an unbounded chain of historical deltas.
            session-rebase-atom (atom {:reclaimed-tokens 0 :pending? false})
            ;; `fold_session` records a summary or discard intent using the key grammar in
            ;; `ctx-engine/fold-key`, and returns a visible receipt.
            compaction (compaction/compaction-verbs ctx-atom
                                                    session-rebase-atom
                                                    #(compaction/checkpoint-fold! @environment-atom
                                                                                  %))
            ;; Build the ctx-loop env subset used by the engine bindings + helpers.
            ;; Just the cursor counters + the single ctx-atom. Warnings
            ;; live as `:engine/warnings` on the ctx itself, no side atoms.
            ;; (D12 retired `:engine/pending-satisfies` along with
            ;; satisfy-hint!; hook-task satisfaction is plain `plan_step`.)
            _ctx-loop-env {:ctx-atom ctx-atom
                           :turn-state-atom turn-state-atom
                           ;; DB + session id ride on the same env
                           ;; map so `build-introspect-bindings`
                           ;; can hit `session_turn_iteration.forms`
                           ;; for the per-form / per-iter / per-turn
                           ;; introspection verbs without an extra
                           ;; closure capture.
                           :db-info db-info
                           :session-id session-id}
            ;; The current human turn and engine context flow through ctx. Introspection
            ;; reads archived entries and per-form rows directly from the database.
            env-bindings (merge
                           ;; BUILT-IN extension kernel (`foundation`):
                           ;; cat/ls/rg/patch/… interned BARE into the
                           ;; sandbox ns next to the engine verbs — no
                           ;; `v/` alias. env resolved lazily (atom not
                           ;; built yet). Listed FIRST so engine verbs
                           ;; below win any accidental name collision.
                           (extension/builtin-sandbox-bindings (fn []
                                                                 @environment-atom))
                           ;; Engine verbs (no `done` — a plain-text reply
                           ;; finalizes the turn): the compaction verbs.
                           ;; `gather` is GUEST-side now — the interpreter's own
                           ;; worker pool runs the thunks, because a Python
                           ;; callable can only be called from inside the
                           ;; interpreter, never from a host thread.
                           ;; No context mutator or introspect
                           ;; bindings are installed here.
                           compaction)
            ;; Security configuration is resolved exactly once per environment; it never
            ;; re-reads model-writable vis.yml mid-life. `/reload` bumps
            ;; `policy-reload-epoch` and reads the policy of each live env again. Only an env
            ;; whose policy changed recycles at its next turn and rebuilds this snapshot (#408).
            ;; The snapshot holds the subagent file grants of the store, so
            ;; this env takes over the live grant of its session.
            grant-owner (Object.)
            _ (process-jail/own-grants! session-id grant-owner)
            policy-root (or (:root active-workspace) workspace/*workspace-root*)
            invocation-overrides toggles/*invocation-overrides*
            read-policy (fn []
                          (binding [workspace/*workspace-root* policy-root]
                            (let [security-config (security-config-snapshot db-info session-id)
                                  values (merge (scoped/values db-info session-id)
                                                invocation-overrides)]

                              {:security-config security-config :toggle-values values})))
            policy (read-policy)
            security-config (:security-config policy)
            toggle-values (atom (:toggle-values policy))
            configured-rw-roots (security-policy/read-write-roots security-config)
            ;; Engine substrate: embedded CPython (env/create-python-context builds a
            ;; deny-by-default Python session, wires the Clojure tools as Python
            ;; callables, and installs doc/apropos introspection). Its live roots are the
            ;; workspace overlay plus immutable configured read/write roots. Python
            ;; filesystem bindings consume the same roots through the environment below.
            workspace-atom (atom active-workspace)
            sandbox-roots-fn (when (or active-workspace scratch (seq configured-rw-roots))
                               (fn []
                                 (let [ws @workspace-atom]
                                   (vec (distinct (concat (when ws [(str (:root ws))])
                                                          configured-rw-roots))))))
            access-view-fn (fn []
                             (security-policy/access-view security-config))
            jail-config (:process-jail security-config)
            ;; A later council.grant replaces the jail value of this child session.
            live-jail-config #(assoc (process-jail/live-jail session-id jail-config)
                                :session/scratch scratch)
            filesystem-policy-fn #(process-jail/runtime-policy (assoc (live-jail-config)
                                                                 :roots-fn sandbox-roots-fn))
            jail-enabled? (not (:disabled? jail-config))
            net-cfg (:network security-config)
            ;; Host sockets stay available to the interpreter; the jail is the ONE
            ;; network switch. With the jail OFF there is no egress proxy AND no
            ;; in-interpreter domain guard — the sandbox network is unconfined, the
            ;; same all-or-nothing containment the OS process jail gives subprocesses.
            net-on? true
            ;; One shared gateway proxy serves every environment. Unguessable tokens
            ;; attribute requests to this environment's immutable policy snapshot.
            sandbox-token (str (java.util.UUID/randomUUID))
            compiled-network-policy (some-> (egress/compile-policy net-cfg)
                                            (assoc :mitm?
                                              (boolean (seq (:rules net-cfg))) :network-filters-fn
                                              #(extension/network-filters @environment-atom)))
            _register-sandbox (when (and sandbox-roots-fn jail-enabled?)
                                (gateway-sandbox/register-session! sandbox-token
                                                                   (constantly
                                                                     compiled-network-policy)))
            ;; The user-controlled keys come only from config-validation/process-jail-config.
            ;; Per-spawn evaluation retains live workspace roots, lazy proxy startup and
            ;; the resolved `environment:` declarations; nothing else re-reads config.
            jail-policy-fn
            (when sandbox-roots-fn
              (fn []
                (let [proxy? (and jail-enabled? net-on?)
                      proxy-port (when proxy? (gateway-sandbox/ensure-proxy!))
                      ca-file (when proxy? (gateway-sandbox/ensure-ca!))
                      java-trust (when proxy? (gateway-sandbox/ensure-java-trust!))
                      worker-proxy-port (when proxy?
                                          (gateway-sandbox/ensure-session-proxy! sandbox-token
                                                                                 session-id))]

                  (merge (live-jail-config)
                         {:roots-fn sandbox-roots-fn
                          :net-enabled? net-on?
                          ;; Resolved per spawn (never baked into the session snapshot), so a
                          ;; `.env` edit or a refreshed keychain item reaches the next child.
                          :env-values (binding [workspace/*workspace-root*
                                                (or (:root @workspace-atom)
                                                    workspace/*workspace-root*)]
                                        (config/child-environment-values))
                          :proxy-port proxy-port
                          :worker-proxy-port worker-proxy-port
                          :proxy-token (when proxy? sandbox-token)
                          :java-trust-store (:java-trust-store java-trust)
                          :java-trust-store-password (:java-trust-store-password java-trust)
                          :ca-file ca-file}
                         ;; Read at every spawn, after this session took its front door (#469).
                         (when proxy? (gateway-sandbox/loopback-grant compiled-network-policy))))))
            network-opts {;; The worker launch reads this policy before its first
                          ;; interpreter request; the same snapshot configures its
                          ;; runtime audit-hook backstop immediately afterwards.
                          :worker? true
                          :worker-policy-fn jail-policy-fn
                          :filesystem-policy-fn filesystem-policy-fn
                          :enabled? net-on?
                          :jail-enabled? jail-enabled?
                          :write-limited? (boolean (:write-limited? jail-config))
                          :write-rules (:write-rules jail-config)
                          :allowed-domains (:allowed-domains net-cfg)
                          :denied-domains (:denied-domains net-cfg)
                          :exclude-domains (:exclude-domains net-cfg)
                          :allow-private (:allow-private net-cfg)
                          :rules (:rules net-cfg)}
            ;; The sandbox is a DELAY, not a value: an interpreter is what makes a
            ;; session expensive to create, and a session that never runs Python
            ;; never needs one. Whoever first enters Python pays for it, through
            ;; `env/python-context`; teardown and liveness checks read the sandbox
            ;; without building one (`env/sandbox-if-built`). This makes a fresh
            ;; one for the session and again for `env/renew-python-sandbox!` after
            ;; a timed-out block retires its worker, so the turn can go on.
            new-sandbox
            (fn []
              (delay
                ;; Bind the session's pinned root: whoever forces this delay, on any thread,
                ;; builds the sandbox and loads extensions for the saved workspace (#364).
                (binding [workspace/*workspace-root* (or (:root @workspace-atom)
                                                         workspace/*workspace-root*)]
                  (let [built (perf/timed :sandbox/create
                                          (runtime/start! guest-adapter
                                            {:bindings (merge env-bindings (:custom-bindings @state-atom))
                                             :roots sandbox-roots-fn
                                             ;; The extension workers start while the sandbox builds (#396).
                                             :options (assoc network-opts
                                                        :session-id session-id
                                                        :on-configured
                                                        (fn [session]
                                                          (when-let [environment @environment-atom]
                                                            (python-extensions/prewarm-session-contexts!
                                                              session environment
                                                              (some-> (:active-extensions environment)
                                                                      deref)))))}))
                        python-context (:python-context built)]

                    (vreset! pending built)
                    ;; Every step past the build carries its own teardown. `create-environment`'s
                    ;; try/catch used to cover this stretch; it has long returned by the time
                    ;; this delay runs, so the failure path has to live in here. An abandoned
                    ;; sandbox is never reclaimed — its Python namespace is a reference cycle
                    ;; through every function defined in it, and the host half holds one closure
                    ;; per tool — which is why the FAILURE path leaks worse than success can.
                    (try
                      ;; A gateway restart or a `/resume` in a new process builds a FRESH sandbox
                      ;; while the transcript still shows the helpers this session refined, so the
                      ;; next call would be a NameError against code the model can read. Re-create
                      ;; them from the snapshot `execute-code` wrote after every block.
                      ;; Defaults and decorators can read the path bindings during replay.
                      (env/bind-ctx! python-context
                        {"workspace" (workspace-ctx/render-block
                                         {:workspace {:root (workspace/cwd)}
                                          :project-paths (:project-paths security-config)
                                          :policy security-config})})
                      (perf/timed :sandbox/restore-defs
                                  (runtime/restore! guest-adapter python-context session-id))
                      ;; Extensions installed while this sandbox was still cold skipped their
                      ;; symbol sync; give them their globals now. The context goes in by hand
                      ;; because reaching it through the environment would re-enter THIS delay.
                      ;; The tools run with the environment of the last turn sync,
                      ;; also when this build is the first or a renewed sandbox.
                      (when-let [environment (some-> @environment-atom
                                                     (as-> base
                                                       (or (some-> (:extension-sync base)
                                                                   deref
                                                                   :env)
                                                           base)))]
                        (perf/timed :sandbox/sync-symbols
                                    (sync-extension-symbols-into! python-context
                                                                  environment
                                                                  (prompt/active-extensions
                                                                    environment))))
                      built
                      (catch Throwable t
                        (try (env/dispose-python-context! python-context) (catch Throwable _ nil))
                        (throw t)))))))
            env (cond-> {:environment-id environment-id
                         :session-id session-id
                         :runtime-id runtime-id
                         :runtime/adapter guest-adapter
                          :runtime/block-slots-fn session-services/block-slots
                          :runtime/attachment-reader-fn attach/session-reader
                         :runtime/artifact (dissoc runtime-binding :adapter)
                         :session/scratch scratch
                         :session/scratch-release! (:release! @scratch-lease)
                         :grant-owner grant-owner
                         ;; Owner of the package workers of this environment. A
                         ;; rebuild of the same session gets a new owner, so disposing the old
                         ;; environment never stops the workers of the new one.
                         :extension/package-scope (when (package-catalog/extension-runtime? runtime-id)
                                           [session-id environment-id])
                         :extension/package-epoch (when (package-catalog/extension-runtime? runtime-id) (atom nil))
                         :session/state-id session-state-id
                         :channel resolved-channel
                         ;; Immutable canonical security policy plus its live workspace overlay.
                         ;; Python session, native file tools, shell, managed language processes,
                         ;; and egress all derive from this same environment-owned value.
                         :security-policy security-config
                         :config/toggles toggle-values
                         :config/sources sources
                         ;; An atom, so `set-session-tools!` can change a live session.
                         :config/tools (atom (tool-selection tools))
                         ;; The scoped tool lists. A settings write and a rebuild refresh them.
                         :config/tool-policy (atom (session-tool-policy db-info session-id))
                         :config/tool-on? tool-call-allowed?
                         :security/filesystem-roots configured-rw-roots
                         :security/no-search-roots (security-policy/no-search-roots security-config)
                         :access-view-fn access-view-fn
                         ;; What the Python sandbox can ACTUALLY reach this session.
                         ;; `python_exec` applies its network options.
                         :sandbox-caps {:network network-opts}
                         ;; Live workspace pointer for sandbox confinement. run-turn!
                         ;; refreshes it so `sandbox-roots-fn` tracks the active root.
                         :workspace-atom workspace-atom
                         ;; routing digest → rendered into ctx as `routing`
                         ;; (current model + provider only).
                         :routing routing-digest
                         :db-info db-info
                         ;; Per-session OS-jail policy fn — the shell jail is ALWAYS ON; nil only when
                         ;; no sandbox roots exist. Shell/subprocess executors consult it per spawn; see process-jail.
                         :jail-policy-fn jail-policy-fn
                         ;; This session's unguessable token for the SHARED gateway egress proxy /
                         ;; MITM CA (internal.sandbox.gateway). Registered at env build; dropped from
                         ;; the proxy's session registry in dispose-environment!.
                         :sandbox-token sandbox-token}
                  ;; Workspace info attached at env-build time so the extension
                  ;; wrapper's `(workspace/workspace-root env)` finds a non-blank
                  ;; root the very first time it fires.
                  active-workspace
                  (assoc :workspace
                    active-workspace :workspace/id
                    (:id active-workspace) :workspace/root
                    (:root active-workspace)))
            env (assoc env
                  ;; Context atoms — visible to the rest of the loop so renderer /
                  ;; per-iter capture / done snapshot can read or stamp them.
                  :ctx-atom ctx-atom
                  :turn-state-atom turn-state-atom
                  :session-rebase-atom session-rebase-atom
                  ;; PROMPT-CACHE STABILITY: the standing `session = {…}` block rides
                  ;; in the cached system prefix and is normally frozen across turns.
                  ;; State changes ride as appended `session[...] = …` deltas. A large
                  ;; fold rebases this block to the current materialized session in the
                  ;; request that the fold already rewrites, which bounds the delta chain
                  ;; without a second cache miss at the next turn. The latest fresh
                  ;; terminal persists this exact block and baseline so a quick restart
                  ;; can retain the same provider prefix; stale checkpoints render a
                  ;; fresh canonical block.
                  :standing-ctx-atom (atom (:standing-ctx persisted-prompt-cache-state))
                  :state-atom state-atom
                  ;; The session's sandbox, unbuilt until something enters Python.
                  ;; `env/python-context` / `env/sandbox-ns` force it; teardown and
                  ;; liveness read it through `env/sandbox-if-built` and never do.
                  ;; It also carries what used to sit beside it as `:python-engine`
                  ;; and `:initial-ns-keys` — both come out of the same build. The
                  ;; atom lets `env/renew-python-sandbox!` swap in a replacement.
                  :python-sandbox (when (= runtime-id runtime/python-id) (atom (new-sandbox)))
                  :python-sandbox-factory (when (= runtime-id runtime/python-id) new-sandbox)
                  :runtime/retired? (atom false)
                  :runtime/guest (when-not (= runtime-id runtime/python-id) (atom nil))
                  :runtime/guest-factory
                  (when-not (= runtime-id runtime/python-id)
                    (fn []
                      (let [base @environment-atom
                            environment (or (:env @(:extension-sync base)) base)
                            custom (:custom-bindings @state-atom)
                            context (runtime/start! guest-adapter
                                      {:environment environment
                                       :bindings (merge env-bindings custom)
                                       :package-bindings
                                       (fn [capabilities]
                                         (let [env! (fn [] (or (:env @(:extension-sync base)) base))
                                               tools (extension/builtin-package-tool-bindings env!)]
                                           (if (contains? capabilities "session_services")
                                             (session-services/bindings env! tools
                                                                        (:language (runtime/descriptor guest-adapter))
                                                                        (get compaction 'fold-session))
                                             tools)))})]
                        (try
                          (runtime/restore! guest-adapter context session-id)
                          (doseq [[sym val] custom :when (and (some? val) (not (fn? val)))]
                            (runtime/bind-data! guest-adapter context sym val))
                          (sync-extension-symbols-into! context environment
                                                        (prompt/active-extensions environment))
                          context
                          (catch Throwable t
                            (runtime/cancel! guest-adapter context false)
                            (throw t))))))
                  ;; A failed guest interrupt makes reuse of that worker unsafe even
                  ;; while a probe can still enter around extension-owned host work.
                  ;; A timed-out block renews the sandbox within its turn; any other
                  ;; retirement makes the next turn abandon this environment.
                  :python-context-retired-atom (atom false)
                  ;; A reload keeps this env when its policy reads the same again (#408).
                  ;; Other settings values do not decide the sandbox policy.
                  :policy-current? (fn []
                                     (= (dissoc policy :toggle-values)
                                        (dissoc (read-policy) :toggle-values)))
                  ;; Long-lived per-env LRU map: `{var-name-string →
                  ;; last-used-turn-pos}`. Merged from each iteration's
                  ;; `:lru` after eval.
                  :def-resolve-lru-atom (atom {})
                  :router router
                  ;; A provider with a `:server-continuation` prompt cache keeps one explicit
                  ;; session/cursor per Vis environment, opened lazily on its first iteration
                  ;; and closed with env.
                  :llm-session-atom (atom nil)
                  ;; Keepalive warms for the provider prompt cache, see `cache-warmer`.
                  :prompt-cache-warmer (cache-warmer/create)
                  ;; Compact fingerprints and weights support reuse telemetry without
                  ;; retaining full requests. Exact accepted prefixes live in the single
                  ;; disk checkpoint and are read only for cross-turn restoration.
                  :prompt-cache-history-atom (atom
                                               (if-let [route (:route persisted-prompt-cache-state)]
                                                 {route (transcript/compact-prompt-cache-entry
                                                          (:entry persisted-prompt-cache-state))}
                                                 {}))
                  :session-title-atom session-title-atom
                  :extensions (atom [])
                  :active-extensions (atom [])
                  :bound-extension-symbols (atom #{})
                  :extension-sync (atom nil)
                  :extensions/deferred? (boolean defer-project-extensions?))]

        (reset! environment-atom env)
        (swap! state-atom assoc :environment env :session-id session-id)
        ;; Restore the context state when resuming. Sandbox helpers and variables
        ;; are not in the DB: they come back from the session snapshot file
        ;; (`python.env/restore-session-defs!`).
        (when resolved-session-id
          ;; The latest session_turn_state.ctx (JSON BLOB) carries the persisted
          ;; context snapshot. Cursor is iter-local so we don't restore it; the
          ;; renderer stamps a fresh one from the loop counters.
          (try (when-let [persisted-ctx (persistance/db-load-latest-ctx db-info session-id)]
                 ;; The JSON frame IS the whole ctx now (no separate task/fact/archive
                 ;; tables). It has no `"engine_*"` ephemeral keys (stripped before
                 ;; JSON), so re-seed those empty here so swap! callers don't need
                 ;; nil-guards. Read once, on resume; the live render stays in-memory.
                 (reset! ctx-atom (assoc persisted-ctx
                                    "session_id" session-id
                                    "engine_warnings" []
                                    "engine_pending_satisfies" [])))
               (catch Throwable t
                 (tel/log! {:level :warn
                            :id ::restore-ctx-failed
                            :data {:error (ex-message t) :session-id session-id}
                            :msg "Failed to restore context state from DB - starting empty"}))))
        ;; Initialize the one closed distribution manifest before installing its
        ;; registered extensions into this environment.
        (manifest/initialize!)
        ;; The gateway serves many projects. Discovery and registration both resolve
        ;; under this session's pinned workspace, including on resume and recycle.
        ;; A deferred env installs only the global catalog: its first turn rebuilds it
        ;; with the project catalog that is prepared meanwhile (#508).
        (extension/with-context {:env env}
                                (cond
                                  ;; A Babashka session has no Python rows. The other runtime
                                  ;; can be absent, so it loads only its own packages.
                                  (not= runtime-id runtime/python-id)
                                  (do (doseq [ext (or catalog (extension/registered-extensions))
                                              :when (not (python-extension-row? ext))]
                                        (install-extension! env ext))
                                      (refresh-package-extensions! env))
                                  catalog
                                  (doseq [ext catalog] (install-extension! env ext))
                                  :else
                                  (do (python-extensions/ensure-python-extensions-loaded!
                                        (when defer-project-extensions? {:global-only? true}))
                                      (extension/register-extensions! env install-extension!))))
        (doseq [ext (client-extensions/extensions-for session-id)]
          (install-extension! env ext))
        (let [final-env (loop-router/kickoff-session-providers env)]
          ;; Callbacks installed above closed over `environment-atom`; publish the
          ;; fully decorated session before create-environment returns.
          (reset! environment-atom final-env)
          (swap! state-atom assoc :environment final-env)
          final-env))
      (catch Throwable t
        ;; Best-effort: a teardown must never replace the real failure with its own.
        (when-let [sid @client-session-id]
          (try (client-extensions/detach! sid) (catch Throwable _ nil)))
        (try (env/dispose-python-context! (:python-context @pending)) (catch Throwable _ nil))
        (when-let [release! (:release! @scratch-lease)]
          (try (release!) (catch Throwable _ nil)))
        (throw t)))))

;; Session env cache

;; In-process session cache + channel utilities

(defonce
  ^{:doc
    "In-process env cache.

   Keyed by `java.util.UUID` session-soul-id. Under the 1:1 session ↔
   workspace invariant this key is isomorphic to `(:workspace/id env)`
   — one cache entry = one session = one workspace = one Python sandbox
   lineage. Lookups normalize incoming strings to UUID via `cache-key`
   so string-id callers keep working alongside the UUID key."}
  cache
  (atom {}))

(defn policy-stale?
  [entry]
  (boolean (when-let [^java.util.concurrent.atomic.AtomicLong epoch (:policy-epoch entry)]
             (< (.get epoch) (long @python-exec/policy-reload-epoch)))))

(defn- policy-unchanged?
  "True when the reloaded configuration gives `entry` the same sandbox policy. An env
   without a policy check, or a check that fails, counts as changed (#408)."
  [entry]
  (let [environment
        (:environment entry)

        current?
        (:policy-current? environment)]

    (and (some? current?)
         (try (boolean (current?))
              (catch Throwable t
                (tel/log! :warn
                          ["gateway: reload could not read a session policy"
                           (str (:session-id environment)) (ex-message t)])
                false)))))

(defn- advance-policy-epoch!
  "Move `entry` to `epoch`, but never back past a later reload."
  [entry epoch]
  (when-let [^java.util.concurrent.atomic.AtomicLong stamp (:policy-epoch entry)]
    (loop []

      (let [current (.get stamp)]
        (when (and (< current (long epoch)) (not (.compareAndSet stamp current (long epoch))))
          (recur))))))

(def ^:private settings-change-detail
  "Restart reason of a sandbox that a settings reload replaced."
  "a settings reload (`/reload` or an access change) gave the session a new security policy")

(defn dispose-reloaded-sandbox!
  "Close an idle, reload-stale sandbox without rebuilding it. The cached env and
   its lock remain until the next turn rebuilds the policy. Recheck ownership
   under the lock so a displaced entry cannot close another turn's sandbox."
  [k]
  (let [^java.util.concurrent.locks.ReentrantLock lock (:lock (get @cache k))]
    (when (and lock (not (.isHeldByCurrentThread lock)) (.tryLock lock))
      (try (let [cur (get @cache k)]
             (when (and (identical? lock (:lock cur)) (policy-stale? cur))
               (env/log-sandbox-stop! (:session-id (:environment cur))
                                      :settings-change
                                      settings-change-detail)
               (env/dispose-sandbox! (:environment cur))))
           (catch Throwable t
             (tel/log! :error ["gateway: reload failed to dispose sandbox" (str k) (ex-message t)]))
           (finally (.unlock lock))))))

(defn mark-policy-reload!
  "Read the policy of every cached env again after a reload. An env with the same
   policy takes the new epoch and keeps its sandbox (#408). Close idle workers whose
   policy changed now. Busy sessions close their stale sandbox after the current turn
   releases its lock. The next turn rebuilds the environment from the reloaded
   configuration."
  []
  (let [epoch (swap! python-exec/policy-reload-epoch inc)]
    (doseq [[k entry] @cache]
      (if (policy-unchanged? entry)
        (advance-policy-epoch! entry epoch)
        (dispose-reloaded-sandbox! k))))
  nil)

;; Run after config reload; keep the Var so namespace reloads retain live wiring.
(defonce ^:private _policy-reload-hook
  (extension/register-reload-hook! ::security-policy-reload #'mark-policy-reload!))

(defn cache-key
  "Normalize an id-shaped value (UUID or string-UUID) to a UUID
   suitable for keying `cache`. Nil → nil so wrapped lookups stay
   honest."
  [id]
  (codec/->uuid id))

;; Idle-env reaper — authoritative backstop against unbounded Python worker
;; growth. Every cached session env pins one process (see `dispose-environment!`);
;; the cache itself is never bounded and the tab-close release path (TUI → gateway
;; `/release`) is best-effort and skips busy / still-open / stale-registry sessions,
;; so workers leaked whenever that path missed. A background daemon thread sweeps
;; on an interval and disposes envs that have gone idle past a TTL — guarded by
;; each entry's `ReentrantLock` (a running turn holds it, so `tryLock` failing means
;; "busy, skip") so an eval is never killed mid-flight. Evicting a resident env is
;; SAFE: the transcript lives in the DB and `ensure-env!` transparently rebuilds
;; the session on the next touch.

(def ^:private env-idle-ttl-ms
  "Idle window before a cached session env's Python session is disposed by the
   background reaper. Override with `VIS_ENV_IDLE_TTL_MS`; <= 0 disables the TTL
   sweep. Default 30 min. This is the only age limit on a sandbox: a session that
   keeps working keeps its interpreter, however many turns it runs.

   The window is longer than the time a person needs to read an answer and write
   the next request. A shorter window stopped the sandbox between two turns of a
   live conversation, when no limit needed its memory. `env-cache-max` and
   `env-rss-budget-mb` bound the memory of idle sandboxes; this window only
   returns the memory of a session that nobody uses.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (or (some-> (System/getenv "VIS_ENV_IDLE_TTL_MS")
                     str/trim
                     parse-long)
             (* 30 60 1000))))

(def ^:private env-cache-max
  "Soft cap on resident session envs. After the TTL sweep, if the cache still
   exceeds this the reaper force-evicts the least-recently-active idle entries
   (still lock-guarded) until back under the cap. Override with
   `VIS_ENV_CACHE_MAX`; <= 0 disables it. Default 128.

   The cap counts busy and idle envs together. A lead with its subagents holds more
   than 8 sandboxes, and a cap of 8 then stopped each idle sandbox on the next sweep.
   A worker measured 60 to 120 MB, so `env-rss-budget-mb` bounds the memory first.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (or (some-> (System/getenv "VIS_ENV_CACHE_MAX")
                     str/trim
                     parse-long)
             128)))

(def ^:private env-reaper-interval-ms
  "How often the idle-env reaper wakes to sweep. Override with
   `VIS_ENV_REAPER_INTERVAL_MS`. Default 60 s.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (or (some-> (System/getenv "VIS_ENV_REAPER_INTERVAL_MS")
                     str/trim
                     parse-long)
             (* 60 1000))))

(def ^:private rss-budget-floor-mb
  "The warm floor of a gateway with its Python workers, in MB. A `-Xmx5g` JVM gateway
   sits above 3 GB resident before any session is busy. A warm native gateway with
   seven workers measured 2.9 GB resident and 4.6 GB of physical footprint (#467)."
  5120)

(defn- meminfo-total-mb
  "`MemTotal` of `/proc/meminfo` in MB, or nil off Linux."
  []
  (let [path (java.nio.file.Path/of "/proc/meminfo" (make-array String 0))]
    (when (java.nio.file.Files/isRegularFile path (make-array java.nio.file.LinkOption 0))
      (when-let [kb (some-> (re-find #"(?m)^MemTotal:\s+(\d+)\s+kB"
                                     (java.nio.file.Files/readString path))
                            second
                            parse-long)]
        (quot (long kb) 1024)))))

(defn- physical-memory-mb
  "Physical memory of this machine in MB, or 0 when unknown. Never throws.

   The JDK and the native image answer the cgroup limit inside a Docker container,
   but the host's memory inside an LXC guest, which has no cgroup limit of its own:
   257 GB on a 16 GB guest. lxcfs gives that guest its own `/proc/meminfo`, so on
   Linux the smaller of the two counts."
  ^long []
  (try (let [os
             (java.lang.management.ManagementFactory/getOperatingSystemMXBean)

             reported
             (if (instance? com.sun.management.OperatingSystemMXBean os)
               (quot (max 0 (.getTotalMemorySize ^com.sun.management.OperatingSystemMXBean os))
                     1048576)
               0)

             meminfo
             (long (or (meminfo-total-mb) 0))]

         (cond (not (pos? meminfo)) reported
               (not (pos? reported)) meminfo
               :else (min reported meminfo)))
       (catch Throwable t (cancellation/preserve-interrupt! t) 0)))

(defn- rss-budget-mb
  "The RSS budget in MB for the `VIS_ENV_RSS_BUDGET_MB` value `override` on a machine
   with `physical-mb` of memory. Without an override: a third of physical memory, at
   least [[rss-budget-floor-mb]], and never more than three quarters of physical
   memory. Unknown memory gives the floor."
  ^long [override physical-mb]
  (or (some-> override
              str/trim
              parse-long)
      (if (pos? (long physical-mb))
        (min (quot (* 3 (long physical-mb)) 4)
             (max (long rss-budget-floor-mb) (quot (long physical-mb) 3)))
        (long rss-budget-floor-mb))))

(def ^:private env-rss-budget-mb
  "Resident-set ceiling in MB. JVM heap alone misses each interpreter worker's
   native allocations, so this gate samples the gateway plus every live Python
   worker and evicts idle envs when their aggregate RSS is high. Override
   with `VIS_ENV_RSS_BUDGET_MB`; <= 0 disables. Default: [[rss-budget-mb]].

   The budget follows physical memory, the same way for both runtimes. A fixed
   budget is wrong on every machine but one: 3 GB is no pressure on a 36 GB machine
   with 67 % free. A gate below the idle floor is not a gate either: measured on a
   working gateway it read `pressure=true` on every reaper sweep for hours, and
   the reaper stopped every idle env on every sweep (#467).

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer, and the
   memory size would be the BUILDER's memory."
  (delay (rss-budget-mb (System/getenv "VIS_ENV_RSS_BUDGET_MB") (physical-memory-mb))))

(defn- runtime-pids
  "The gateway and every live Python worker it owns, once each."
  []
  (distinct (cons (.pid (java.lang.ProcessHandle/current)) (env/python-worker-pids))))

(defn- proc-rss-bytes
  [pid]
  (let [status-path (java.nio.file.Path/of (str "/proc/" pid "/status") (make-array String 0))]
    (if (java.nio.file.Files/isRegularFile status-path (make-array java.nio.file.LinkOption 0))
      (let [status (java.nio.file.Files/readString status-path)
            kb (some-> (re-find #"(?m)^VmRSS:\s+(\d+)\s+kB" status)
                       second
                       parse-long)]

        (* (long (or kb 0)) 1024))
      0)))

(defn- process-rss-bytes
  "Best-effort resident set of the gateway PLUS its Python worker processes.
   Reads procfs on Linux and one `ps` sample on macOS/other Unix hosts. Returns
   0 when unavailable; never throws."
  []
  (try (let [pids
             (vec (runtime-pids))

             procfs?
             (java.nio.file.Files/isRegularFile (java.nio.file.Path/of "/proc/self/status"
                                                                       (make-array String 0))
                                                (make-array java.nio.file.LinkOption 0))]

         (if procfs?
           (reduce (fn [total pid]
                     (+ (long total) (long (proc-rss-bytes pid))))
                   0
                   pids)
           (let [process (.exec (Runtime/getRuntime)
                                ^"[Ljava.lang.String;"
                                (into-array String ["ps" "-o" "rss=" "-p" (str/join "," pids)]))]
             (try (if (and (.waitFor process 2 java.util.concurrent.TimeUnit/SECONDS)
                           (zero? (.exitValue process)))
                    (->> (slurp (.getInputStream process))
                         str/split-lines
                         (keep (fn [line]
                                 (some-> line
                                         str/trim
                                         parse-long)))
                         (reduce + 0)
                         long
                         (* 1024))
                    0)
                  (finally (.destroy process))))))
       ;; Same shape as the shell's usage sampler: `ps` is best-effort, the
       ;; cancel that interrupted it is not.
       (catch Throwable t (cancellation/preserve-interrupt! t) 0)))

(defn- heap-used-pct
  "Current JVM heap utilization as an integer percent of the max heap
   (used = total - free). 0 when the max heap is unknown."
  []
  (let [rt
        (Runtime/getRuntime)

        mx
        (.maxMemory rt)]

    (if (pos? mx) (long (/ (* 100 (- (.totalMemory rt) (.freeMemory rt))) mx)) 0)))

(def ^:private system-free-floor-pct
  "Free memory of the whole machine, in percent, below which the reaper stops idle
   sandboxes, whatever process holds the memory. Override with `VIS_ENV_MIN_FREE_PCT`;
   <= 0 disables this gate. Default 25: at a Jetsam event the macOS free percentage
   was 28 %, and a kernel panic followed while Vis was below its own budget (#543).

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (or (some-> (System/getenv "VIS_ENV_MIN_FREE_PCT")
                     str/trim
                     parse-long)
             25)))

(def ^:private sysctl-by-name
  "`sysctlbyname` of the C library on macOS, or nil. A downcall, not a `sysctl`
   process: the reaper reads it on each sweep and after each eviction."
  (delay (when (str/includes? (str/lower-case (System/getProperty "os.name" "")) "mac")
           (try (nr/downcall (.defaultLookup (Linker/nativeLinker))
                             "sysctlbyname"
                             (nr/fd :i32 :ptr :ptr :ptr :ptr :i64))
                (catch Throwable t (cancellation/preserve-interrupt! t) nil)))))

(defn- sysctl-int
  "The 32-bit integer value of the macOS sysctl `name`, or nil."
  [^String name]
  (when-let [^MethodHandle handle @sysctl-by-name]
    (with-open [arena (Arena/ofConfined)]
      (let [value (.allocate arena 8)
            size (.allocate arena 8)]
        (.set size ^ValueLayout$OfLong ValueLayout/JAVA_LONG 0 (long 4))
        (when (zero? (int (.invokeWithArguments handle
                                                 (object-array [(.allocateFrom arena name) value
                                                                size MemorySegment/NULL
                                                                (long 0)]))))
          (long (.get value ^ValueLayout$OfInt ValueLayout/JAVA_INT 0)))))))

(defn- meminfo-available-pct
  "`MemAvailable` of `/proc/meminfo` as a percent of `MemTotal`, or nil off Linux."
  []
  (let [path (java.nio.file.Path/of "/proc/meminfo" (make-array String 0))]
    (when (java.nio.file.Files/isRegularFile path (make-array java.nio.file.LinkOption 0))
      (let [text (java.nio.file.Files/readString path)
            kb (fn [field]
                 (some-> (re-find (re-pattern (str "(?m)^" field ":\\s+(\\d+)\\s+kB")) text)
                         second
                         parse-long))
            total (kb "MemTotal")
            available (kb "MemAvailable")]
        (when (and total available (pos? (long total)))
          (quot (* 100 (long available)) (long total)))))))

(defn- system-free-pct
  "Free memory of the whole machine in percent, or nil when unknown. Never throws.
   macOS: `kern.memorystatus_level`, the free percentage of `memory_pressure`, and 0
   when the kernel reports a warning or critical pressure level. Linux: `MemAvailable`."
  []
  (try (if-let [level (sysctl-int "kern.memorystatus_level")]
         (if (>= (long (or (sysctl-int "kern.memorystatus_vm_pressure_level") 0)) 2) 0 level)
         (meminfo-available-pct))
       (catch Throwable t (cancellation/preserve-interrupt! t) nil)))

(defn- system-memory-pressure?
  "True when the free memory percent `free-pct` of the machine is below
   [[system-free-floor-pct]]. The RSS budget sees only Vis: another program can use
   the memory, and macOS kept its pressure level normal with 12 GB in swap (#543)."
  ([] (system-memory-pressure? (system-free-pct)))
  ([free-pct]
   (and (some? free-pct)
        (pos? (long @system-free-floor-pct))
        (< (long free-pct) (long @system-free-floor-pct)))))

(defn- memory-pressure?
  "True when gateway-plus-worker RSS crosses [[env-rss-budget-mb]], or when the
   machine is low on free memory ([[system-memory-pressure?]]).

   RSS is the truthful gauge here: a session's native Python heap lives in its
   worker process, outside JVM heap accounting. Evicting an idle env kills that
   worker, whereas a JVM heap gate would fire on unrelated work and miss Python
   growth. Accepts a sampled RSS value to avoid duplicate process calls during
   metrics and reaper sweeps.

   On macOS the `ps` sample leaves out the pages that the memory compressor or
   swap holds, which the physical footprint of Activity Monitor counts. Reading the
   footprint needs `proc_pid_rusage`, which no `ps` field gives. The gate guards
   the RAM that Vis holds now, and a budget of a third of RAM leaves room for the
   difference (#467)."
  ([] (memory-pressure? (process-rss-bytes)))
  ([rss-bytes] (memory-pressure? rss-bytes (system-free-pct)))
  ([rss-bytes free-pct]
   (or (and (pos? (long @env-rss-budget-mb))
            (>= (long rss-bytes) (* (long @env-rss-budget-mb) 1024 1024)))
       (system-memory-pressure? free-pct))))

(defn- cpu-load-pct
  "Whole-process CPU load as a percent (0–100; -1 when the JVM can't sample the
   interval yet). Uses com.sun's OperatingSystemMXBean when present; never throws."
  ^long []
  (let [os (java.lang.management.ManagementFactory/getOperatingSystemMXBean)]
    (if (instance? com.sun.management.OperatingSystemMXBean os)
      (let [v (.getProcessCpuLoad ^com.sun.management.OperatingSystemMXBean os)]
        (if (>= v 0.0) (Math/round (* v 100.0)) -1))
      -1)))

(defn gateway-runtime-metrics
  "Bounded process/runtime gauges for the gateway metrics endpoint. Values are
   sampled on demand; no profiler or background allocation is required."
  []
  (let [rt
        (Runtime/getRuntime)

        heap-used
        (- (.totalMemory rt) (.freeMemory rt))

        rss
        (process-rss-bytes)

        gc-beans
        (java.lang.management.ManagementFactory/getGarbageCollectorMXBeans)

        thread-bean
        (java.lang.management.ManagementFactory/getThreadMXBean)]

    {:jvm-heap-used-bytes heap-used
     :jvm-heap-committed-bytes (.totalMemory rt)
     :jvm-heap-max-bytes (.maxMemory rt)
     :process-rss-bytes rss
     :jvm-gc-count-total (reduce (fn [^long n bean]
                                   (let [v (.getCollectionCount
                                             ^java.lang.management.GarbageCollectorMXBean bean)]
                                     (+ n (long (max 0 v)))))
                                 (long 0)
                                 gc-beans)
     :jvm-gc-time-ms-total (reduce (fn [^long n bean]
                                     (let [v (.getCollectionTime
                                               ^java.lang.management.GarbageCollectorMXBean bean)]
                                       (+ n (long (max 0 v)))))
                                   (long 0)
                                   gc-beans)
     :jvm-thread-count (.getThreadCount thread-bean)
     :env-cache-size (count @cache)
     :env-memory-pressure (memory-pressure? rss)}))

(defn- mem-log-enabled?
  "Master switch for memory-observability logging, shared conceptually with the
   per-block heap sample in `internal.python.env`. Enabled unless VIS_MEM_LOG is a
   falsey token (0/false/off/no) — one flag silences the reaper sweep summary."
  []
  (let [raw (some-> (System/getenv "VIS_MEM_LOG")
                    str/trim
                    str/lower-case)]
    (not (contains? #{"0" "false" "off" "no"} raw))))

(defn- new-cache-entry
  "Build a cache entry wrapping `env`: the environment, its per-session
   `ReentrantLock` (one turn at a time), an `AtomicLong` `:last-active`
   epoch-ms stamp the reaper reads to decide idleness, and the `:condemned`
   flag `condemn-env!` raises when this entry's turn was declared over by a
   thread that never came back."
  [env]
  {:environment env
   :lock (java.util.concurrent.locks.ReentrantLock.)
   :condemned (java.util.concurrent.atomic.AtomicBoolean. false)
   :last-active (java.util.concurrent.atomic.AtomicLong. (util/now-ms))
   ;; The `/reload` epoch this env was built under. `send!` recycles the entry
   ;; when a later `/reload` has bumped `policy-reload-epoch` past this stamp.
   :policy-epoch (java.util.concurrent.atomic.AtomicLong. (long @python-exec/policy-reload-epoch))})

(defn touch-entry!
  "Bump `entry`'s `:last-active` stamp to now so the reaper treats it as warm.
   Returns `entry` for threading."
  [entry]
  (when-let [^java.util.concurrent.atomic.AtomicLong la (:last-active entry)]
    (.set la (util/now-ms)))
  entry)

(defn- drives-owned-view?
  "True when an extension namespace of `environment`'s sandbox drives an open
   panel or header, or holds an open app. Disposal would close that view, or
   disconnect that app, while its work continues. Only the idle limit obeys this:
   the sandbox limit and the memory limit are bounds on the whole gateway."
  [environment]
  (boolean (some-> (env/python-context-if-built environment)
                   python-extensions/drives-owned-view?)))

(defn- evict-if-idle!
  "Dispose + `dissoc` cache entry `k` when its lock is free (no turn running)
   and it has been idle at least `min-idle-ms` (0 = force). The `:idle-timeout`
   cause also keeps an entry whose sandbox drives an open owned view
   ([[drives-owned-view?]]); each other cause stops it, or one session with a
   view in each sandbox defeats the sandbox limit and the memory limit.
   Lock-guarded and re-checked under the lock, so it never races a live turn or a
   concurrent `close!`. `cause` and `(detail-fn idle-ms)` say why, for the log. Returns true
   iff it evicted. Eviction only puts the session to sleep, so the processes that
   its Python started keep running."
  [k min-idle-ms cause detail-fn]
  (let [entry
        (get @cache k)

        ^java.util.concurrent.locks.ReentrantLock lock
        (:lock entry)]

    (boolean
      (when (and entry lock (.tryLock lock))
        (try (let [cur
                   (get @cache k)

                   ^java.util.concurrent.atomic.AtomicLong la
                   (:last-active cur)

                   idle
                   (if la (- (util/now-ms) (.get la)) 0)]

               (when (and (identical? entry cur)
                          (>= (long idle) (long min-idle-ms))
                          (not (task/live? (:session-id (:environment cur))))
                          (not (and (= :idle-timeout cause)
                                    (drives-owned-view? (:environment cur)))))
                 (try (binding [python-worker/*keep-children?* true]
                        (dispose-environment! (:environment cur) cause (detail-fn idle)))
                      (catch Throwable _ nil))
                 (swap! cache #(if (identical? cur (get % k)) (dissoc % k) %))
                 true))
             (finally (.unlock lock)))))))

(defn reap-idle-envs!
  "One reaper sweep: dispose + evict cached session envs idle past
   `env-idle-ttl-ms`, then — if the cache still exceeds
   `env-cache-max` — force-evict the least-recently-active idle entries until
   back under the cap. Every eviction is lock-guarded (a running turn is
   skipped). Returns the number of entries evicted. Safe to call directly
   (tests / manual sweeps).

   Under memory pressure past `env-rss-budget-mb` the sweep first evicts the
   least-recently-active idle env, whatever its age, and samples RSS again. It
   stops when the total is below the budget, so one pressured sweep does not
   evict every idle env when one eviction is enough (#467)."
  []
  (let [now
        (util/now-ms)

        age
        (fn [entry]
          (if-let [^java.util.concurrent.atomic.AtomicLong la (:last-active entry)]
            (- now (.get la))
            0))

        rss-bytes
        (process-rss-bytes)

        free-pct
        (system-free-pct)

        pressure?
        (memory-pressure? rss-bytes free-pct)

        pressure-detail
        (fn [_]
          (if (system-memory-pressure? free-pct)
            (format (str "the machine had %d %% free memory, below the %d %% limit"
                         " (VIS_ENV_MIN_FREE_PCT), so the gateway stopped its least recently"
                         " used idle sandbox")
                    (long free-pct)
                    (long @system-free-floor-pct))
            (format (str "the gateway and its Python workers used %d MB of memory, over the %d MB"
                         " limit (VIS_ENV_RSS_BUDGET_MB), so the gateway stopped its least recently"
                         " used idle sandbox")
                    (quot (long rss-bytes) 1048576)
                    (long @env-rss-budget-mb))))

        idle-detail
        (fn [idle-ms]
          (format "it was idle for %d s, over the %d s idle limit (VIS_ENV_IDLE_TTL_MS)"
                  (quot (long idle-ms) 1000)
                  (quot (long @env-idle-ttl-ms) 1000)))

        limit-detail
        (fn [_]
          (format (str "the gateway keeps at most %d live sandboxes (VIS_ENV_CACHE_MAX), and this"
                       " one was the least recently used idle one")
                  (long @env-cache-max)))

        pressure-evicted
        (if pressure?
          (loop [candidates
                 (sort-by (fn [[_ e]]
                            (age e))
                          >
                          @cache)

                 n
                 0]

            (if-let [[k _] (first candidates)]
              (if (evict-if-idle! k 0 :memory-pressure pressure-detail)
                (if (memory-pressure?) (recur (rest candidates) (inc n)) (inc n))
                (recur (rest candidates) n))
              n))
          0)

        ttl-evicted
        (if (pos? (long @env-idle-ttl-ms))
          (->> @cache
               (filter (fn [[_ entry]]
                         (>= (long (age entry)) (long @env-idle-ttl-ms))))
               (reduce (fn [n [k _]]
                         (if (evict-if-idle! k @env-idle-ttl-ms :idle-timeout idle-detail)
                           (inc (long n))
                           n))
                       0))
          0)

        lru-evicted
        (if (pos? (long @env-cache-max))
          (let [snapshot
                @cache

                over
                (- (long (count snapshot)) (long @env-cache-max))]

            (if (pos? (long over))
              (->> snapshot
                   (sort-by (fn [[_ e]]
                              (age e))
                            >)
                   (take over)
                   (reduce (fn [n [k _]]
                             (if (evict-if-idle! k 0 :session-limit limit-detail) (inc (long n)) n))
                           0))
              0))
          0)

        total
        (+ (long pressure-evicted) (long ttl-evicted) (long lru-evicted))

        cpu
        (cpu-load-pct)]

    (when (mem-log-enabled?)
      (tel/log! {:level (if (or (pos? (long total)) pressure?) :info :debug)
                 :id ::env-reaper-sweep
                 :data {:evicted total
                        :pressure-evicted pressure-evicted
                        :ttl-evicted ttl-evicted
                        :lru-evicted lru-evicted
                        :heap-used-pct (heap-used-pct)
                        :process-rss-bytes rss-bytes
                        :rss-budget-mb @env-rss-budget-mb
                        :cpu-proc-pct cpu
                        :memory-pressure? pressure?
                        :system-free-pct free-pct
                        :cache-size (count @cache)}}
                (format
                  (str
                    "env-reaper evicted=%d (memory=%d ttl=%d lru=%d) heap=%d%% rss=%dMB budget=%dMB"
                    " cpu=%d%% pressure=%s cache=%d")
                  (long total)
                  (long pressure-evicted)
                  (long ttl-evicted)
                  (long lru-evicted)
                  (long (heap-used-pct))
                  (quot (long rss-bytes) 1048576)
                  (long @env-rss-budget-mb)
                  cpu
                  pressure?
                  (count @cache))))
    total))

(defn- reaper-loop
  "Background sweep loop: sleep the interval, sweep, repeat. Exits on interrupt;
   any sweep error is logged and swallowed so a single bad sweep never kills the
   reaper."
  []
  (loop []

    (let [continue? (try (Thread/sleep (long @env-reaper-interval-ms))
                         (reap-idle-envs!)
                         true
                         (catch InterruptedException _ false)
                         (catch Throwable t
                           (tel/log! {:level :warn :data {:error (ex-message t)}}
                                     "env-reaper sweep failed")
                           true))]
      (when continue? (recur)))))

(defonce ^:private env-reaper-thread (atom nil))

(defn- env-reaper-enabled?
  "True when the sweep interval and at least one eviction policy are enabled."
  []
  (and (pos? (long @env-reaper-interval-ms))
       (or (pos? (long @env-idle-ttl-ms))
           (pos? (long @env-cache-max))
           (pos? (long @env-rss-budget-mb))
           (pos? (long @system-free-floor-pct)))))

(defn- ensure-env-reaper!
  "Start the idle-env reaper daemon thread once, lazily, on the first cache
   insert. Started here (not at namespace load) so a native-image build-time
   init never spawns a thread, and only when reaping is actually enabled."
  []
  (when (and (env-reaper-enabled?) (nil? @env-reaper-thread))
    (locking cache
      (when (nil? @env-reaper-thread)
        (let [t (doto (Thread. ^Runnable reaper-loop "vis-env-reaper") (.setDaemon true))]
          (reset! env-reaper-thread t)
          (.start t))))))

(defn cache-env!
  "Insert `env` into the cache under `session-id` (UUID, or string
   normalized via `cache-key`). Returns `{:id <UUID> :environment env}`."
  [session-id env]
  (let [k
        (cache-key session-id)

        ;; Whatever this insert is about to displace. Overwriting the entry used
        ;; to drop it on the floor: its Python session — the namespace, its host
        ;; doors and the native memory behind them — stayed reachable for the life
        ;; of the process, because nothing else ever disposes an env the cache no
        ;; longer points at. A gateway up 16h held 36 such stranded sessions against
        ;; 3 live ones and only 5 reaper evictions: the difference was displaced
        ;; envs.
        displaced
        (get @cache k)]

    (swap! cache assoc k (new-cache-entry env))
    ;; Lock-guarded like `evict-if-idle!`, and only for a DIFFERENT env: a turn
    ;; running on the displaced env must finish on it rather than have its
    ;; interpreter closed underneath. A busy one is left to the reaper, which
    ;; sweeps whatever the cache still points at — this only rescues what the
    ;; cache has already forgotten.
    (when-let [old (:environment displaced)]
      (when-not (identical? old env)
        (let [^java.util.concurrent.locks.ReentrantLock lock (:lock displaced)]
          (when (and lock (.tryLock lock))
            (try (dispose-environment! old) (catch Throwable _ nil) (finally (.unlock lock)))))))
    (ensure-env-reaper!)
    {:id k :environment env}))

(defn sync-cached-extension-symbols!
  "Synchronize extension bindings in every idle cached session immediately.

   A Settings change is process-wide while each session owns a persistent
   Python context. Busy contexts retain their started tool surface and are
   synchronized at the next turn boundary. `entries` limits the sync to part of
   the cache. Returns the refreshed count."
  ([] (sync-cached-extension-symbols! @cache))
  ([entries]
   (reduce-kv (fn [refreshed _ {:keys [environment lock]}]
                (if (and lock (.tryLock ^java.util.concurrent.locks.ReentrantLock lock))
                  (try (sync-active-extension-symbols! environment)
                       (unchecked-inc (long refreshed))
                       (finally (.unlock ^java.util.concurrent.locks.ReentrantLock lock)))
                  refreshed))
              0
              entries)))

(defn- affected-cache-entries
  "The cache entries whose settings `event` can change. A session-scoped write
   changes only its own session; every other scope can reach any session."
  [event]
  (let [entries @cache]
    (if (= "session" (:scope event))
      (select-keys entries [(cache-key (:target-id event))])
      entries)))

;; A Settings flip must reach the TOOLS, whatever channel made it. The fan-out
;; used to sit inline in the gateway's HTTP settings handler, so a flip from the
;; TUI dialog (which calls `toggles/set-enabled!` straight) or from an extension
;; persisted to state.yml and refreshed nothing — every other cached session kept
;; its stale tool surface until a restart. The toggle registry is the ONE seam
;; every channel goes through, so the fan-out belongs on its listener.
;; `notify!` swallows listener throws, and `defonce` keeps the registration
;; idempotent across `(require ... :reload)`.
(defn- refresh-cached-settings!
  [event]
  (let [entries (affected-cache-entries event)]
    (doseq [{:keys [environment]} (vals entries)]
      (when-let [values (:config/toggles environment)]
        (let [rows (scoped/settings
                     (:db-info environment)
                     (scoped/target (:db-info environment) "session" (:session-id environment)))
              effective (into {} (map (juxt :id :value)) rows)
              source (:source (first (filter #(= (:id event) (:id %)) rows)))]

          (reset! values (cond-> effective
                           (and (not (:scope event)) (#{"global" "default"} source))
                           (assoc (:id event) (:new event)))))))
    (when (= ["tools"] (:section event))
      (doseq [{:keys [environment]} (vals entries)]
        (some-> (:config/tool-policy environment)
                (reset! (session-tool-policy (:db-info environment) (:session-id environment))))))
    (when (#{["workspace"] ["jail"]} (:section event)) (mark-policy-reload!))
    (sync-cached-extension-symbols! entries)))

(defonce ^:private _toggle-extension-sync-listener
  (toggles/add-listener! #(when-not (false? (:persist? %)) (refresh-cached-settings! %))))

(defonce ^:private _scoped-settings-sync-listener (scoped/add-listener! refresh-cached-settings!))

(defn- kickoff-cached-sessions
  "Run provider kickoff for each cached entry against the router of its project,
   outside any cache swap: extension hooks have side effects, and a contended `swap!`
   would repeat them. `router`, when not nil, is the router of the caller's project;
   every other project rebuilds its router from its own config. Answers
   `{:refreshed {id [environment refreshed]} :failures {id throwable}}`."
  [router entries]
  (let [routers (atom (if router {(workspace/cwd-root) router} {}))]
    (reduce-kv (fn [acc id {:keys [environment]}]
                 (try (extension/with-context {:env environment}
                                              (let [root (workspace/cwd-root)
                                                    project-router
                                                    (or (get @routers root)
                                                        (let [r (loop-router/rebuild-router!
                                                                  (config/load-config false))]
                                                          (swap! routers assoc root r)
                                                          r))]

                                                (assoc-in acc
                                                  [:refreshed id]
                                                  [environment
                                                   (loop-router/kickoff-session-providers
                                                     (assoc environment :router project-router))])))
                      (catch Throwable t (assoc-in acc [:failures id] t))))
               {:refreshed {} :failures {}}
               entries)))

(defn- seat-refreshed-environments
  "Pure cache merge: seat each refreshed environment only where the cache still
   holds the environment it was computed from, so an evicted session stays evicted
   and a concurrently replaced one is not overwritten."
  [m refreshed]
  (reduce-kv (fn [acc id [environment refreshed-environment]]
               (if (identical? environment (get-in acc [id :environment]))
                 (assoc-in acc [id :environment] refreshed-environment)
                 acc))
             m
             refreshed))

(defn refresh-cached-routers!
  "Reseat `:router` on every cached env's environment map.

   `create-environment` snapshots the router into
   `(:router env)` at construction time, and the iteration loop calls
   `(svar/ask-code! (:router environment) ...)` - not the global
   `router-atom`. So when a frontend changes provider
   config and rebuilds the global router, every long-lived env in the
   cache (TUI keeps one for the whole session) keeps talking to the
   *previous* model until disposed.

   Provider kickoff hooks run against each session before its new snapshot is
   seated, covering providers added or reconfigured while that session is live.
   They run outside the cache swap, once per environment: a session replaced
   while its kickoff ran is kicked off again on its new environment, and an
   evicted one is dropped. A session whose kickoff fails keeps its previous
   environment while every other session moves; the failures are then thrown as
   one ex-info naming the affected session ids, with the first failure as cause.
   Call this immediately after `rebuild-router!` so the next `send!` on any cached
   session picks up the new router. `router` is the new router of the caller's
   project, or nil when that project has none. Every other cached env gets the
   router of its own project, rebuilt from the config of that project."
  [router]
  (loop [entries
         @cache

         failures
         {}]

    (let [{:keys [refreshed] :as kicked}
          (kickoff-cached-sessions router entries)

          failures
          (merge failures (:failures kicked))

          seated
          (swap! cache seat-refreshed-environments refreshed)

          replaced
          (into {}
                (keep (fn [[id [_ refreshed-environment]]]
                        (when-let [entry (get seated id)]
                          (when-not (identical? refreshed-environment (:environment entry))
                            [id entry]))))
                refreshed)]

      (cond (seq replaced) (recur replaced failures)
            (seq failures) (throw (ex-info
                                    (str "Provider kickoff failed for " (count failures)
                                         " cached session(s), which keep their previous router: "
                                         (str/join ", " (keys failures)))
                                    {:type :vis/provider-kickoff-failed
                                     :session-ids (vec (keys failures))
                                     :errors (update-vals failures #(or (ex-message %) (str %)))}
                                    (val (first failures)))))))
  nil)

(defn reload-router!
  "Rebuild the LLM routers from the freshly reloaded config and reseat them on
   every cached env. Registered as a `/reload` hook and as the provider rebuild hook.

   `reload-slash` re-reads vis.yml through `config/reload-config!`, but the
   router is an immutable SNAPSHOT: built once by `get-router` and captured
   again inside every long-lived session env (`(:router environment)`). Without
   this hook a `default_model` / provider edit only took effect after a full
   restart — the engine kept routing turns through the previous router, and
   every frontend that names the router default (the TUI footer model chip via
   `resolve-effective-model`) kept showing the OLD model.

   `get-router` keeps one router for each project root, and a config edit can
   change all of them. A gateway request binds no project, so its root is the
   launch directory of the daemon, which often has no router. A check of only that
   root left every project router on the old default: the footer named the new
   default, but turns ran on the old one. So every router is dropped. The caller's
   root rebuilds at once when it had a router, and the project of each cached env
   rebuilds with it. Any other project rebuilds on its next `get-router`.

   Builds nothing when no router exists and no env is cached, so lazy first use is
   preserved: a `/reload` must not force OAuth token fetches at TUI boot. Returns nil."
  []
  (let [built (loop-router/forget-routers!)]
    (refresh-cached-routers! (when (contains? built (workspace/cwd-root))
                               (loop-router/rebuild-router! (config/current-config)))))
  nil)

;; Wire `reload-router!` into the `/reload` slash. `run-reload-hooks!` runs
;; AFTER `config/reload-config!`, so the rebuild always sees the new config.
;; `defonce` keeps the registration idempotent across `(require ... :reload)`.
(defonce ^:private _router-reload-hook
  (extension/register-reload-hook! ::router-reload reload-router!))

;; Keep live session envs in sync with Python-extension (re)loads. Each env
;; caches its own `:extensions` rows — slash dispatch (`active-slashes env`),
;; operation hooks and sandbox bindings read those, NOT the global registry — so a
;; `/reload` that swaps the registry must also reseat every cached env. A reload
;; keeps the env of a session whose policy did not change (#408). Without this
;; reseat, a newly added extension stayed invisible to running sessions and stale
;; rows called into the registration that replaced theirs (#415). Same propagation
;; pattern as `refresh-cached-routers!`.

(defn- project-extension-row?
  "True for a row that a project's Python extension catalog supplies."
  [ext]
  (= "project" (:ext/source-scope ext)))

(defn- reseated-extensions
  "The extension rows of a session after a Python catalog change.

   Rebuild them in the order of `create-environment`: the `global` rows that no
   `project` row replaces, then `project`, then the live `clients` of the session.
   Keep each other row that no Python catalog supplies after them, in its order."
  [rows global project clients]
  (let [project-names
        (into #{} (map :ext/name) project)

        supplied
        (concat (remove #(project-names (:ext/name %)) global) project clients)

        supplied-names
        (into #{} (map :ext/name) supplied)]

    (reduce with-extension
            []
            (concat supplied
                    (remove #(or (python-extension-row? %) (supplied-names (:ext/name %))) rows)))))

(defonce ^:private reseat-lock
  ;; A heal notifies without the load lock. One reseat at a time, so the last reseat
  ;; reads the newest catalogs.
  (Object.))

(defn- reseat-python-extensions!
  "Reseat the extension rows of each cached session after a Python catalog change.

   A global catalog change reaches every session. A project catalog change reaches
   the sessions in that project. A global change keeps the project rows of a session,
   also when its project catalog is not loaded. Operation hooks and network filters
   use the new rows at once, and sandbox bindings change at the next turn. This runs
   no guest code and takes no session lock."
  [{:keys [project-root]}]
  (let [changed-root (some-> project-root
                             workspace/normalize-root)]
    (locking reseat-lock
      (let [global (extension/registered-extensions nil)]
        (doseq [[k {:keys [environment]}] @cache
                :let [rows (:extensions environment)]
                ;; A Babashka session never gets Python rows.
                :when (and rows (= runtime/python-id (:runtime-id environment)))]

          (try (when (or (nil? changed-root)
                         (= changed-root
                            (binding [workspace/*workspace-root* (workspace/workspace-root
                                                                   environment)]
                              (workspace/cwd-root))))
                 (let [project (when changed-root
                                 (filterv project-extension-row?
                                   (extension/registered-extensions changed-root)))
                       clients (client-extensions/extensions-for (:session-id environment))]

                   (swap! rows (fn [current]
                                 (reseated-extensions current
                                                      global
                                                      (or project
                                                          (filterv project-extension-row? current))
                                                      clients)))))
               (catch Throwable t
                 (tel/log! {:level :warn
                            :id ::reseat-extensions-failed
                            :data {:session (str k) :error (ex-message t)}}))))))))

;; Keep the Var so namespace reloads retain live wiring.
(defonce ^:private _python-extension-reseat
  (python-extensions/add-change-listener! ::reseat-python-extensions #'reseat-python-extensions!))

(defn- reconnect-app!
  "Run the `reload` hook of disconnected `app` in its extension, in the session of the
   app. The hook opens the app again. A session without a live sandbox is not asked,
   because its first step loads the extension. A retired sandbox is not live: its
   worker stopped to discard the changes of a block. Answers true when the hook ran."
  [{:keys [session-id extension] :as app}]
  (if (nil? session-id)
    ;; A global app runs in its extension outside each session.
    (if (str/starts-with? (:hook app) "apps/")
      (package-catalog/run-global-app! app)
      (extension/run-app-hook nil extension app))
    (when-let [environment (:environment (get @cache (cache-key session-id)))]
      (if (runtime/babashka-session? environment)
        ;; A worker can lose its view while the session's turn lock is held.
        ;; Refresh and connect under that lock in `connect-app!` instead.
        nil
        (when-let [context (env/python-context-if-built environment)]
          (when-not (or (env/python-context-disposed? context)
                        (env/retired-context-error environment))
            (extension/run-app-hook environment extension app)))))))

(defn- reconnect-app-soon!
  "[[reconnect-app!]] on another thread: the caller retires the owner of the app and
   holds the lock that the new owner needs."
  [app]
  (future (try (reconnect-app! app)
               (catch Throwable t
                 (tel/log! {:level :warn
                            :id ::app-reconnect-failed
                            :data {:app app :error (ex-message t)}}))))
  nil)

;; Keep the Var so namespace reloads retain live wiring.
(defonce ^:private _app-reconnect (view/set-disconnect-listener! #'reconnect-app-soon!))

(defn set-provider!
  "Set the single active provider config. Persists to disk, updates
   in-memory state, rebuilds the global router, and reseats cached
   session envs. `provider` is a svar-native provider map
   `{:id :base-url :api-key :models [...]}`. Replaces an existing
   provider with the same `:id` or appends a new entry."
  [provider]
  (let [cfg
        (or (config/current-config) {:providers []})

        pid
        (:id provider)

        provs
        (vec (:providers cfg))

        idx
        (some (fn [[i p]]
                (when (= (:id p) pid) i))
              (map-indexed vector provs))

        updated
        (if idx (assoc provs idx provider) (conj provs provider))

        prioritized
        (vec (cons provider (remove #(= (:id %) pid) updated)))

        new-cfg
        {:providers prioritized}]

    ;; The machine store carries far more than providers — toggles, the vision
    ;; memory, the MCP servers, the selection tags. Handing `save-config!` a map
    ;; that holds ONLY `:providers` replaced the file with that one key and
    ;; silently erased the rest, so the write goes through the locked
    ;; read-modify-write and touches nothing else.
    (config/update-machine-config!
      (fn [raw]
        (assoc raw "providers" (mapv providers/persisted-provider-config prioritized)))
      :set-provider!)
    (reset! @#'config/active-config new-cfg)
    (try (let [r (loop-router/rebuild-router! new-cfg)]
           (refresh-cached-routers! r))
         (catch Exception e
           (tel/log! {:level :warn :data {:error (ex-message e)}}
                     "Failed to rebuild router after provider change")))
    new-cfg))

(defn- extension-selection
  "Parse an extension selection from `--extensions`. Names keep only those extensions,
   `-name` entries turn those off, and an empty list turns every optional extension off.
   Return `{:keep names}`, `{:drop names}` or nil. Throw a 400 error for a mixed list."
  [names]
  (when (some? names)
    (let [names
          (into [] (comp (map (comp str/trim str)) (remove str/blank?)) names)

          dropped
          (filter #(str/starts-with? % "-") names)]

      (cond (empty? names) {:keep #{}}
            (empty? dropped) {:keep (set names)}
            (= (count dropped) (count names)) {:drop (set (map #(subs % 1) dropped))}
            :else (throw (ex-info (str "Use either extension names to keep or -names to turn off, "
                                       "not both in one list.")
                                  {:status 400 :type :extension/mixed-selection}))))))

(defn- extensions-to-turn-off
  "Validate `selection` against the extensions of the bound project. Return the
   optional extensions that the selection turns off. Throw a 400 error for an unknown
   name or for an engine part, which has no Auto/On/Off setting."
  [selection]
  (when selection
    (python-extensions/ensure-python-extensions-loaded!)
    (let [registered
          ;; An extension from a tier that the session does not read is not available.
          (filter #(let [scope (:ext/source-scope %)] (or (nil? scope)
                                                          (sources/source-enabled? scope)))
                  (extension/registered-extensions))

          by-name
          (into {} (map (juxt :ext/name identity)) registered)

          optional
          (filterv scoped/engine-setting! registered)

          named
          (or (:keep selection) (:drop selection))

          unknown
          (sort (remove by-name named))

          fixed
          (sort (remove #(scoped/engine-setting! (by-name %)) (filter by-name (:drop selection))))]

      (when (seq unknown)
        (throw (ex-info (str "Unknown extension: "
                             (str/join ", " unknown)
                             ". Extensions you can select: "
                             (str/join ", " (sort (map :ext/name optional)))
                             ".")
                        {:status 400 :type :extension/unknown :extensions (vec unknown)})))
      (when (seq fixed)
        (throw (ex-info (str "Part of Vis, cannot be turned off: " (str/join ", " fixed) ".")
                        {:status 400 :type :extension/required :extensions (vec fixed)})))
      (if-let [keep-names (:keep selection)]
        (remove #(contains? keep-names (:ext/name %)) optional)
        (map by-name (:drop selection))))))

(defn check-extension-selection!
  "Validate an extension selection against the extensions of the bound project.
   Return the extensions that it turns off. Throw a 400 error for a bad selection."
  [extensions]
  (doall (extensions-to-turn-off (extension-selection extensions))))

(defn- unknown-tool-hint
  "One hint for an unknown tool name: the tools of the extension that it names, or one
   example name. For the name of a door, the name of a handle that the door runs."
  [tool-name selectable]
  (let [prefix
        (first (str/split tool-name #"\." 2))

        same
        (filter #(str/starts-with? % (str prefix ".")) selectable)

        handles
        (filter #(str/ends-with? % ".*") selectable)]

    (cond (some #(some #{tool-name} (door-tool-names %)) (extension/registered-extensions))
          (str "A tool list names the tools that " tool-name
               " runs, by the name that py3 calls"
               (when (seq handles) (str ", such as " (first handles)))
               ".")
          (and (str/includes? tool-name ".") (seq same))
          (str "Tools of " prefix ": " (str/join ", " same) ".")
          (seq selectable)
          (str "Use the name that py3 binds, such as " (first selectable) ".")
          :else "No optional extension has tools in this session.")))

(defn selectable-tools
  "The sorted names of the tools that a tool list can name in the bound project: the
   public tools of its optional extensions. Each handle of a door, such as an MCP
   server, gives its first name and that name with `.*`."
  []
  (python-extensions/ensure-python-extensions-loaded!)
  (sort (into #{}
              (comp (filter #(let [scope (:ext/source-scope %)] (or (nil? scope)
                                                                    (sources/source-enabled?
                                                                      scope))))
                    (filter scoped/engine-setting!)
                    (mapcat #(concat (ext-tool-names %)
                                     (mapcat handle-tool-names (extension/handle-roots %))))
                    (remove #(str/starts-with? (last (str/split % #"\.")) "_")))
              (extension/registered-extensions))))

(defn- settings-tool-names
  "The tools that a scoped tool list can name where `root` runs, or nil when that
   project cannot load. Settings suggest these names and refuse others."
  [root]
  (try (binding [workspace/*workspace-root* (or root workspace/*workspace-root*)]
         (python-extensions/prepare-project! (workspace/cwd))
         (vec (selectable-tools)))
       (catch Exception e (tel/log! {:level :warn :id ::tool-names-failed} (ex-message e)) nil)))

(defonce ^:private _settings-tool-names (scoped-policy/set-tool-names-fn! settings-tool-names))

(defn check-tool-selection!
  "Validate a tool list against the tools of the optional extensions of the bound project.
   Return the trimmed list to save, or nil without a list. Throw a 400 error for a bad list
   or for a name that matches no tool."
  [tools]
  (when-let [{:keys [names]} (tool-selection tools)]
    (let [selectable (selectable-tools)
          unknown (remove #(scoped-policy/tool-known? selectable %) names)]

      (when (seq unknown)
        (throw (ex-info (str "Unknown tool: " (str/join ", " unknown)
                             ". " (unknown-tool-hint (first unknown) selectable))
                        {:status 400 :type :tool/unknown :tools (vec unknown)})))
      (into [] (comp (map (comp str/trim str)) (remove str/blank?)) tools))))

(defn turn-off-extensions!
  "Set each extension in `extensions` to Off for the new session of `env`."
  [env extensions]
  (when (seq extensions)
    (let [db-info
          (:db-info env)

          session-id
          (:session-id env)

          target
          (scoped/target db-info "session" session-id)]

      (doseq [ext extensions]
        (scoped/set-setting! db-info target (scoped/engine-setting! ext) "value" "off"))
      (when-let [values (:config/toggles env)]
        (reset! values (merge (scoped/values db-info session-id)
                              toggles/*invocation-overrides*))))))

(declare complete-deferred-env!)

(defn open-env!
  "Open or resume a session with its project and configuration tiers bound before
   resolving config and providers. A new session takes `:sources`, `:extensions` (see
   `extension-selection`), `:tools` (see [[tool-selection]]) and `:origin`; a resumed
   session keeps what it was created with.

   A new session without a selection does not wait for a project that is not prepared:
   it opens with the global catalog, and the project is prepared in the background. The
   first turn, or the end of that preparation when the session is idle, rebuilds the env
   with the project catalog (#508)."
  [id {:keys [channel external-id title workspace-id sources extensions tools origin parent-session-id
              claimed? runtime-id client-registration]}]
  (let [db
        (config/resolve-db-spec)

        db-info
        (persistance/db-shared-connection! db)

        active-workspace
        (if id
          (saved-workspace db-info (persistance/db-resolve-session-id db-info id))
          (when workspace-id (persistance/db-workspace-get db-info workspace-id)))

        sources
        (if id
          (workspace/session-config-sources db-info id)
          (sources/normalize-config-sources sources))]

    (binding [workspace/*workspace-root*
              (or (:root active-workspace) workspace/*workspace-root*)

              sources/*config-sources*
              sources]

      (let [python?
            (= runtime/python-id
               (or (if id
                     (:runtime-id (persistance/db-get-session
                                    db-info
                                    (persistance/db-resolve-session-id db-info id)))
                     runtime-id)
                   runtime/python-id))

            ;; Only a Python session prepares Python packages. Python can be absent
            ;; from a gateway that runs Babashka sessions.
            deferred?
            (and python?
                 (not id)
                 (nil? extensions)
                 (nil? tools)
                 (nil? client-registration)
                 (not (python-extensions/project-ready? (workspace/cwd))))

            _
            (when (and python? (not deferred?)) (python-extensions/prepare-project! (workspace/cwd)))

            turned-off
            (when-not id (check-extension-selection! extensions))

            tools
            (when-not id (check-tool-selection! tools))

            env
            (create-environment (loop-router/get-router)
                                (cond-> {:db db :sources sources
                                         :client-registration client-registration}
                                  deferred?
                                  (assoc :defer-project-extensions? true)

                                  tools
                                  (assoc :tools tools)

                                  id
                                  (assoc :session id)

                                  channel
                                  (assoc :channel channel)

                                  external-id
                                  (assoc :external-id external-id)

                                  title
                                  (assoc :title title)

                                  workspace-id
                                  (assoc :workspace-id workspace-id)

                                  (and runtime-id (not id))
                                  (assoc :runtime-id runtime-id)

                                  (and origin (not id))
                                  (assoc :origin origin)

                                  (and parent-session-id (not id))
                                  (assoc :parent-session-id parent-session-id)

                                  (and (false? claimed?) (not id))
                                  (assoc :claimed? false)))]

        (turn-off-extensions! env turned-off)
        (when deferred? (complete-deferred-env! (:session-id env) (workspace/cwd)))
        env))))

(defn set-session-tools!
  "Replace the tool list of saved session `id` (see [[tool-selection]]). Validate the
   list against the project and tiers of that session, save it, and rebind the tools of
   its cached environment: at once when it is idle, at the next iteration when busy.
   Pass `[\"*\"]` to turn every tool on again. Return the saved list."
  [id tools]
  (let [db-info
        (persistance/db-shared-connection! (config/resolve-db-spec))

        session-id
        (persistance/db-resolve-session-id db-info id)

        tools
        (binding [workspace/*workspace-root*
                  (or (:root (saved-workspace db-info session-id)) workspace/*workspace-root*)

                  sources/*config-sources*
                  (workspace/session-config-sources db-info session-id)]

          (python-extensions/prepare-project! (workspace/cwd))
          (or (check-tool-selection! tools)
              (throw (ex-info "tools must be a list of tool names"
                              {:status 400 :type :invalid-request}))))

        entries
        (select-keys @cache [(cache-key id)])]

    (persistance/db-set-scoped-setting! db-info "session" session-id tool-selection-setting tools)
    (doseq [{:keys [environment]} (vals entries)]
      (some-> (:config/tools environment)
              (reset! (tool-selection tools))))
    (sync-cached-extension-symbols! entries)
    tools))

(defn ensure-env!
  [id]
  (let [k (cache-key id)]
    (if-let [entry (get @cache k)]
      ;; NB: a cache HIT does NOT touch `:last-active`. Idleness must reflect
      ;; real turn activity (marked in `send!`'s finally), not passive reads:
      ;; hot render/status paths (`gateway.state/live-env`, `context-snapshot`)
      ;; resolve the env via `env-for` on every poll, and touching here reset
      ;; the idle clock each time — so a rendered-but-idle session was NEVER
      ;; reaped (its Python session stayed resident indefinitely).
      entry
      (let [env (open-env! k {})]
        (swap! cache (fn [m]
                       (if (contains? m k) m (assoc m k (new-cache-entry env)))))
        (ensure-env-reaper!)
        (get @cache k)))))

(defn recycle-env!
  "`/reload` recycle: rebuild a FRESH env for session `k` under the new security
   policy and swap it into the existing cache entry IN PLACE — REUSING the same
   `ReentrantLock` so a caller queued on the lock re-reads the fresh env — then
   dispose the OLD Python session (and its own per-env DB connection). MUST be
   called while holding the entry lock, so no turn races the swap and `old` is
   stable. The transcript lives in the DB; `open-env!` resumes it, and the
   session snapshot restores the helpers and variables the old sandbox saved.
   The session lives on, so the processes that its Python started keep running."
  ([k] (recycle-env! k :settings-change settings-change-detail))
  ([k cause detail]
   (when-let [old (get @cache k)]
     (when cause (env/log-sandbox-stop! (:session-id (:environment old)) cause detail))
     (let [fresh-env (open-env! k {})]
       (swap! cache assoc
         k
         (assoc old
           :environment fresh-env
           :last-active (java.util.concurrent.atomic.AtomicLong. (util/now-ms))
           ;; Restamp to the current epoch: the fresh env carries the latest
           ;; security-policy snapshot, so it is no longer reload-stale.
           :policy-epoch (java.util.concurrent.atomic.AtomicLong.
                           (long @python-exec/policy-reload-epoch))))
       ;; A teardown failure must not take the swap down, but it must not vanish
       ;; either: an unreported failure leaks a worker nobody can find.
       (try (binding [python-worker/*keep-children?* true]
              (dispose-environment! (:environment old)))
            (catch Throwable t
              (tel/log! :error
                        ["gateway: recycle failed to dispose the old env" (str k)
                         (ex-message t)])))))))

(defn- recycle-deferred-env!
  "Rebuild the deferred env of `k` with its project catalog. Call it under the entry lock.
   No sandbox ran in that env, so a stop is logged only for a sandbox that was built."
  [k]
  (let [old (:environment (get @cache k))]
    (if (env/python-context-if-built old)
      (recycle-env! k :extensions-ready "the project extensions are ready")
      (recycle-env! k nil nil))))

(defn- complete-deferred-env!
  "Prepare project `root` of the deferred session `session-id` in the background. Then
   rebuild the env when it is idle; a busy or uncached session rebuilds at its next turn."
  [session-id root]
  (future
    (try (python-extensions/prepare-project! root)
         (let [k (cache-key session-id)]
           (when-let [{:keys [^java.util.concurrent.locks.ReentrantLock lock]} (get @cache k)]
             (when (.tryLock lock)
               (try (when (:extensions/deferred? (:environment (get @cache k)))
                      (recycle-deferred-env! k))
                    (finally (.unlock lock))))))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::deferred-extensions-failed
                      :data {:session-id (str session-id) :root root :error (ex-message t)}}
                     "could not prepare the extensions of a new session in the background")))))

(def ^:private ENGINE_LOCK_POLL_MS
  "How long one attempt at a session's turn lock waits before `send!` re-reads
   the cache entry it is queueing on.

   Not a deadline: a turn legitimately owns that lock for its whole run, and a
   queued turn is supposed to wait. It is the beat at which the waiter notices
   its entry was CONDEMNED (see [[condemn-env!]]) and stops waiting for a thread
   that is never coming back."
  250)

(defn- detach-entry!
  "Drop `entry` from the cache, but only while it is still `k`'s entry.

   The abandoned turn may still own the lock, so full environment disposal remains
   unsafe. Its Python interpreter is now a separate process, however: retire that
   process without entering it as soon as cache ownership moves on. The stale host
   thread may linger, but its Python heap and worker capacity do not."
  [k entry]
  (loop []

    (let [m @cache]
      (cond (not (identical? entry (get m k))) false
            (compare-and-set! cache m (dissoc m k))
            (do (let [environment (:environment entry)]
                  (if (runtime/python-session? environment)
                    (python-exec/retire-python-context-once! (env/python-context-if-built environment)
                                                             environment :environment-detached nil)
                    (runtime/close! (runtime/adapter environment) environment)))
                true)
            :else (recur)))))

(defn condemn-env!
  "Mark session `id`'s engine entry CONDEMNED: the daemon has already declared
   this session's turn over, but the thread that ran it never came back, so it
   may be holding the entry's `ReentrantLock` forever.

   The mark is a fact the NEXT turn reads: [[acquire-turn-lock!]] abandons a
   condemned entry instead of queueing behind a dead lock. A worker that does
   thaw clears the mark simply by taking the lock normally, so a backstop that
   fired early costs nothing. Returns true when an entry was marked."
  [id]
  (boolean (when-let [^java.util.concurrent.atomic.AtomicBoolean flag
                      (:condemned (get @cache (cache-key id)))]
             (.set flag true)
             true)))

(defn acquire-turn-lock!
  "Take session `id`'s one-turn-at-a-time lock and return the entry that owns
   it, WITHOUT ever parking on it forever.

   This used to be a bare `.lock`. A turn wedged inside the engine — parked on
   CPython's GIL, where `Thread.interrupt` cannot reach it — never unlocks, so
   every later turn for that session parked in `Unsafe.park`: `turn.started` on
   the wire, not one event after it, and deaf to its own cancel, for the life of
   the daemon. Meanwhile the cancel backstop had already synthesized
   `turn.cancelled` and the daemon reported the session idle.

   So the wait is a POLL. Each round re-reads the session's CURRENT entry, and a
   CONDEMNED one is detached and rebuilt rather than waited on; `tryLock` is
   interruptible, so a queued turn's own cancel finally reaches it.

   A FREE lock is not enough. A session whose context was disposed — a teardown,
   a recycle, an environment that failed halfway through being built — cannot be
   entered again, and `env-python/context-enterable?` is what says so. A normal
   cancel leaves the session standing; only a worker that fails to acknowledge or
   unwind the interrupt is retired, and that process has already been killed.

   Nothing is disposed here because parent-side host work may still hold the old
   environment. The expensive interpreter process is already reclaimed on the
   retirement path. Rescue happens at most once per acquisition — a fresh context
   that still refuses is a real turn failure, not a reason to keep minting workers.

   With `wait?` false, a lock that another caller holds answers nil after one poll."
  ([id] (acquire-turn-lock! id true))
  ([id wait?]
   (let [k (cache-key id)]
    (loop [rescued? false]
      (let [{:keys [^java.util.concurrent.locks.ReentrantLock lock
                    ^java.util.concurrent.atomic.AtomicBoolean condemned]
             :as entry}
            (ensure-env! id)]
        (if (.tryLock lock (long ENGINE_LOCK_POLL_MS) java.util.concurrent.TimeUnit/MILLISECONDS)
          (cond
            ;; A recycle swapped a new env in while this turn waited on the shared lock.
            (not (identical? entry (get @cache k))) (do (.unlock lock) (recur rescued?))
            (try (or rescued? (policy-stale? entry) (runtime/enterable? (:environment entry)))
                   ;; The bounded guest readiness check is interruptible. Its caller
                   ;; already owns this lock, even though send! has not received it yet.
                   (catch Throwable error (.unlock lock) (throw error)))
            (do (when condemned (.set condemned false)) entry)
            :else
            (do
              (.unlock lock)
              (detach-entry! k entry)
              (tel/log!
                {:level :warn :id ::engine-context-unsafe :data {:session k}}
                "Session runtime context is retired or cannot be entered; starting a fresh context")
              (recur true)))
          (when wait?
            (when (and condemned (.get condemned) (detach-entry! k entry))
              (tel/log!
                {:level :warn :id ::engine-abandoned :data {:session k}}
                "Session engine abandoned: its turn was declared over but its thread never returned - starting a fresh context"))
            (recur rescued?))))))))

(defn with-turn-lock
  "Call `f` with the current environment of session `id` while this caller holds the
   one-turn lock of the session. A turn and a single block both run here. With
   `wait?` false, a session whose lock is held answers nil and `f` does not run."
  ([id f] (with-turn-lock id f true))
  ([id f wait?]
   (let [k (cache-key id)]
     ;; ONE turn per session, and the lock is TAKEN right here — through
     ;; `acquire-turn-lock!`, which never parks on a lock a wedged turn is
     ;; never going to release. Extension reload marks envs dirty; the actual
     ;; sandbox reset happens under the lock below, after prior IR/render is
     ;; finished and before the next user code executes.
     (when-let [{:keys [^java.util.concurrent.locks.ReentrantLock lock] :as entry}
                (acquire-turn-lock! id wait?)]
       (try
         ;; Apply a pending `/reload` FIRST: if this entry was built under an
         ;; older policy epoch, recycle it now so the turn runs against a
         ;; security-policy snapshot rebuilt from the freshly-reloaded vis.yml
         ;; (new network domains / filesystem roots take effect here). Done under
         ;; the lock, before the turn, so no eval races the swap.
         (when (policy-stale? (or (get @cache k) entry)) (recycle-env! k))
         ;; A session that opened before its project was prepared gets the project
         ;; catalog now. The rebuild waits for that preparation (#508).
         (when (:extensions/deferred? (:environment (or (get @cache k) entry)))
           (recycle-deferred-env! k))
         ;; Re-read :environment UNDER the lock: a `/reload` recycle by an earlier
         ;; queued turn or a router/extension reseat may have swapped it since we
         ;; captured `entry`, so the queued turn runs against the CURRENT context.
         (f (refresh-package-extensions! (:environment (or (get @cache k) entry))))
         (finally
           ;; Housekeeping must NEVER strand the lock. A throw here used to skip
           ;; the `.unlock` below, pinning this session's entry as permanently
           ;; "busy": `evict-if-idle!` tryLocks, fails forever, and the session —
           ;; plus every door and namespace it holds — leaks for the life of the
           ;; gateway. Unlock in an inner `finally` so it is unconditional.
           (try (touch-entry! (or (get @cache k) entry))
                (catch Throwable _ nil)
                (finally (.unlock lock)
                         ;; After unlocking: a reload racing this handoff either closes
                         ;; the idle sandbox itself or is picked up here. Never wait for
                         ;; another turn (or the idle TTL) to reclaim the old worker.
                         (dispose-reloaded-sandbox! k)))))))))

(defn- connect-app!
  "Bring the owner of disconnected `app` back for a person who opens the app: run its
   `reload` hook in its extension. A session without a live sandbox gets one under the
   one-turn lock, as its first step does. Answers true when the hook ran, and nil while
   a turn holds that lock: the first step of the turn loads the extension."
  [{:keys [session-id extension] :as app}]
  (or (reconnect-app! app)
      (when session-id
        (with-turn-lock session-id #(extension/run-app-hook % extension app) false))))

;; Keep the Var so namespace reloads retain live wiring.
(defonce ^:private _app-connect (view/set-connector! #'connect-app!))

(defn- for-agent
  "The apps of `apps` that session `session-id` lists, without their `:roles`. An app
   with `:roles` shows only in a session whose agent has one of these roles: a managed
   subagent is a `subagent`, every other session a `leader`."
  [db-info session-id apps]
  (let [role (if (persistance/db-agent-info db-info (str session-id)) "subagent" "leader")]
    (into []
          (keep #(when (or (nil? (:roles %)) (some #{role} (:roles %))) (dissoc % :roles)))
          apps)))

(defn- declared-apps
  "The apps that the extensions of session `session-id` declare for each session. A
   session with an environment answers from its own extensions. Another session
   answers from the bound extensions of its saved workspace. An
   unknown session has none. A nil `session-id` answers the global apps of the
   global extensions."
  [session-id]
  (cond
    (nil? session-id)
    (do (python-extensions/ensure-python-extensions-loaded! {:global-only? true})
        (into (extension/global-apps) (package-catalog/app-catalog true)))
    :else
    (if-let [environment (some-> (get @cache (cache-key session-id))
                                 :environment
                                 (as-> e (when-not (:extensions/deferred? e) e)))]
      (for-agent (:db-info environment) session-id (extension/session-apps environment))
      (let [db-info (persistance/db-shared-connection! (config/resolve-db-spec))
            sid (persistance/db-resolve-session-id db-info session-id)]
        (when-let [workspace (saved-workspace db-info sid)]
          (let [id (:runtime-id (persistance/db-get-session db-info sid))]
            (extension/with-context {:env {:session-id session-id :workspace/root (:root workspace) :runtime-id id}}
              (if (package-catalog/extension-runtime? id)
                (for-agent db-info sid (package-catalog/app-catalog false))
                (do (python-extensions/ensure-python-extensions-loaded!)
                    (for-agent db-info sid (extension/session-apps)))))))))))

;; Keep the Var so namespace reloads retain live wiring.
(defonce ^:private _app-declare (view/set-declarer! #'declared-apps))
