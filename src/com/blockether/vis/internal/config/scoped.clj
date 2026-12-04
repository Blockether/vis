(ns com.blockether.vis.internal.config.scoped
  "Sparse settings overlays shared by every gateway client.

   Resolution is per key: global, canonical project, organizational group, session.
   Missing is inheritance, false is a value. Project writes use the existing local
   YAML overlay; group/session writes belong to their durable entities and cascade
   on deletion. Moving a session changes ancestors, not its overrides. New sessions
   start without overrides; a fork copies the overrides of its source. Provider
   administration and client preferences are not session settings. Resource availability is checked at invocation time;
   an already running external call is not cancelled by a settings edit."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.toggle :as contract]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [com.blockether.vis.internal.error :as error]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.persistance.core :as store]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]))

(defonce ^:private listeners (atom #{}))

(defn add-listener!
  "Listen for a successful scoped write. Returns a detach function."
  [f]
  (swap! listeners conj f)
  #(swap! listeners disj f))

(defn- notify-listeners!
  [event]
  (doseq [f @listeners]
    (try (f event)
         (catch Exception _
           (tel/log! {:level :warn :id ::refresh-failed}
                     "Settings saved; a cached environment could not refresh")))))

(defn target
  "Validate a read/write target; omitted scope means global, never current session."
  [db scope target-id]
  (let [scope
        (or scope "global")

        id
        (some-> target-id
                str
                str/trim
                not-empty)

        entity
        (case scope
          "global"
          nil

          "project"
          (when id
            (or (store/db-get-project db id)
                (store/db-get-project-by-root db nil (workspace/normalize-root id))))

          "group"
          (when id (store/db-get-session-group db id))

          "session"
          (when id (store/db-get-session db id))

          (throw (ex-info "Unknown settings scope" {:status 400 :type :invalid-scope})))

        _
        (when (and (= scope "global") id)
          (throw (ex-info "Global settings do not take a target id" {:status 400})))

        _
        (when (and (not= scope "global") (nil? entity))
          (throw (ex-info "Settings target not found" {:status (if id 404 400)})))

        pinned-workspace
        (when (and (= scope "session") (nil? (:project-id entity)))
          (some->> (store/db-latest-session-state-id db id)
                   (store/db-workspace-for-session db)))

        pinned-root
        (some-> (:root pinned-workspace)
                workspace/normalize-root)

        project
        (cond (= scope "project") entity
              (:project-id entity) (store/db-get-project db (:project-id entity))
              pinned-root (store/db-get-project-by-root db nil pinned-root))

        group-id
        (case scope
          "session"
          (:group-id entity)

          "group"
          id

          nil)]

    {:scope scope
     :target-id (if (= scope "project")
                  (some-> (:id project)
                          str)
                  id)
     :project-id (some-> (:id project)
                         str)
     :group-id (some-> group-id
                       str)
     :root (some-> (or (:workspace-root project) pinned-root)
                   workspace/normalize-root)
     :label (or (:title entity) (:name entity) "Global")}))

(defn resolve-layers
  "Resolve each declared key independently and retain its last explicit source.
   Layers are ordered least-specific first. Illegal scope declarations in YAML
   do not gain power by bypassing an HTTP writer."
  [specs layers scope overrides]
  (mapv (fn [{:keys [id default scopes inheritance type choices] :as spec}]
          (let [allowed
                (set scopes)

                ;; A restricted boolean denies with false, a restricted enum with its first choice.
                denial?
                (fn [value]
                  (or (false? value) (and (= :enum type) (= value (first choices)))))

                resolved
                (reduce (fn [result layer]
                          (if (and (allowed (:scope layer))
                                   (contains? (:values layer) id)
                                   (not (and (= "restrict" inheritance)
                                             (denial? (:value result))
                                             (not= "default" (:source result)))))
                            {:value (toggles/coerce-legacy-value spec (get (:values layer) id))
                             :source (:scope layer)}
                            result))
                        {:value default :source "default"}
                        layers)]

            (merge spec resolved {:scope scope :is-override (contains? overrides id)})))
        specs))

(defn- raw-toggles
  "Typed values of a raw `toggles` map, read as the settings available where `root` runs."
  [root raw]
  (into {}
        (keep (fn [[id value]]
                (let [spec (toggles/target-toggle-spec root id)]
                  ;; A setting in external storage takes no value from a Vis file.
                  (when-not (:read-fn spec)
                    (when-let [chosen (toggles/spec-value spec value)]
                      [id (:value chosen)])))))
        (toggles/with-current-ids (get raw "toggles"))))

(def ^:dynamic *read-external?*
  "False for a reader that needs no value from external storage. A read of that storage
   calls its extension, waits while the extension is busy, and cannot return while the
   reader is a call of that extension."
  true)

(defn- external-values
  "The project values that extensions keep in their own storage, as id -> value, for the
   project at `root`, read once inside [[util/with-memo-scope]]. A reader without a saved
   choice returns nil and gives no entry. A reader that fails or returns a value of
   another type gives no entry and a warning: one extension must not stop the settings
   list or a turn. A cancelled reader throws. Each turn reads again, so one error of one
   setting of one project warns at most once each minute. It reads nothing without a
   `root`, without [[*read-external?*]], or for a session that does not read the project
   tier."
  [root]
  (if-not (and root *read-external?* (sources/source-enabled? "project"))
    {}
    (util/scope-cached
      [::external-values root]
      []
      #(into {}
             (keep
               (fn [{:keys [id owner read-fn] :as spec}]
                 (when read-fn
                   (try (when-some [raw (read-fn root)]
                          (if-let [chosen (toggles/spec-value spec raw)]
                            [id (:value chosen)]
                            (throw (ex-info (str "The value "
                                                 (util/truncate (wire/json-str raw) 80)
                                                 " does not fit the "
                                                 (name (:type spec))
                                                 " setting")
                                            {}))))
                        (catch Exception e
                          ;; A cancelled reader stays cancelled: the default is not its answer.
                          (when (some (partial instance? InterruptedException)
                                      (error/error-chain e))
                            (throw e))
                          (let [reason (error/error-message e)]
                            (tel/log! {:level :warn
                                       :id ::external-read-failed
                                       :limit [[1 60000]]
                                       :limit-by [id root reason]
                                       :data {:id id :owner owner :root root :error reason}}
                                      "A setting could not read its external storage")
                            nil))))))
             (toggles/target-toggles root)))))

(defn- write-external!
  "Save `value` of the setting `spec` in the storage of its owner, for the project at
   `root`. Nil removes the saved choice. That storage has one writer, its owner: Vis
   saves no second value. A failure gives a warning and the message that Settings shows."
  [root {:keys [id label owner write-fn]} value]
  ;; A caller that holds a memo scope must read the new value after this write.
  (some-> util/*memo-scope*
          (swap! dissoc [::external-values root]))
  (try (write-fn root value)
       (catch Exception e
         (let [reason (error/error-message e)]
           (tel/log! {:level :warn
                      :id ::external-write-failed
                      :data {:id id :owner owner :root root :error reason}}
                     "A setting could not write its external storage")
           ;; A 4xx status: the message is for the person, and the gateway works.
           (throw (ex-info (str label " was not saved: " reason)
                           {:status 409 :type :setting-not-saved :id id}
                           e))))))

(defn- project-values
  "The typed project values of `root`: the `toggles` of the tier that `load-raw` reads
   there, then the values in external storage."
  [root load-raw]
  (merge (binding [workspace/*workspace-root* root]
           (raw-toggles root (load-raw)))
         (external-values root)))

(defn layers
  "Read ancestors afresh, including memberships and project configuration. A session
   reads the configuration tiers that it was created with, on every thread. A value in
   external storage is the project value of its key for every reader."
  [db {:keys [scope target-id root group-id]}]
  (binding [sources/*config-sources* (if (= scope "session")
                                         (workspace/session-config-sources db target-id)
                                         sources/*config-sources*)]
    (let [global (merge (raw-toggles root (config/load-global-yaml-config-raw))
                        (raw-toggles root (config/load-global-config-raw)))
          project (when root (project-values root config/load-project-tiers-raw))]

      (cond-> [{:scope "global" :values global}]
        root
        (conj {:scope "project" :values project})

        group-id
        (conj {:scope "group" :values (store/db-scoped-settings db "group" group-id)})

        (= scope "session")
        (conj {:scope "session" :values (store/db-scoped-settings db "session" target-id)})))))

(defn- toggle-values
  "The `toggles` map of one raw config tier, or nil when it is absent or not a map."
  [raw]
  (let [values (get raw "toggles")]
    (when (map? values) (toggles/with-current-ids values))))

(defn- project-winners
  "Typed project-tier `toggles` that win over the global tiers under the session rules:
   the key allows the project scope, and a restricted global denial stands."
  [global project]
  (let [typed
        #(raw-toggles nil {"toggles" %})

        specs
        (filterv #(contains? project (:id %)) (toggles/registered-toggles))]

    (into {}
          (keep (fn [{:keys [id value source]}]
                  (when (= "project" source) [id value])))
          (resolve-layers specs
                          [{:scope "global" :values (typed global)}
                           {:scope "project" :values (typed project)}]
                          "project"
                          {}))))

(defn hydrate!
  "Apply YAML `toggles` to the process registry without a write to `state.yml`.
   Without `project?`, the global tiers set any registered key. With `project?`, the
   merged configuration sets the keys. A project value that the session rules refuse
   gives way to the global value. A repository then cannot change a global-only
   setting, for example the server that receives a secret."
  [project?]
  (let [global
        (merge (toggle-values (config/load-global-yaml-config-raw))
               (toggle-values (config/load-global-config-raw)))

        values
        (if project?
          (let [project
                (toggle-values (config/load-project-tiers-raw))

                refused
                (remove (set (keys (project-winners global project))) (keys project))]

            (merge (apply dissoc (toggle-values (config/load-config-raw)) refused)
                   (select-keys global refused)))
          global)]

    (binding [toggles/*persist-writes* false]
      (toggles/hydrate-from-config! {"toggles" values}))))

(defn- own-values
  [db {:keys [scope target-id root]}]
  (case scope
    "global"
    (raw-toggles root (config/load-global-config-raw))

    "project"
    (project-values root config/load-project-config-raw)

    (store/db-scoped-settings db scope target-id)))

(defn- definition-prefix [section] (str "config:" (str/join "/" section) ":"))

(defn own-definitions
  "Read only definitions written at this target, not inherited entries."
  [db {:keys [scope target-id root]} section]
  (case scope
    "global"
    (get-in (config/load-global-config-raw) section {})

    "project"
    (binding [workspace/*workspace-root* root]
      (get-in (config/load-project-config-raw) section {}))

    (let [prefix
          (definition-prefix section)

          entries
          (into {}
                (keep (fn [[k v]]
                        (when (str/starts-with? k prefix) [(subs k (count prefix)) v])))
                (store/db-scoped-settings db scope target-id))]

      ;; The store keeps a value as an older Vis version wrote it.
      (get-in (config-validation/without-retired-keys (assoc-in {} section entries)) section))))

(defn definition-layers
  "Named definitions of `section` at each scope of `target`, least specific first, as
   `[scope entries]` pairs. Entries hold only the names that a scope writes."
  [db {:keys [scope root group-id] :as target} section]
  (let [global
        (merge (get-in (config/load-global-yaml-config-raw) section)
               (get-in (config/load-global-config-raw) section))

        project
        (when root
          (binding [workspace/*workspace-root* root]
            (get-in (config/load-project-tiers-raw) section)))]

    (cond-> [["global" global]]
      root
      (conj ["project" project])

      group-id
      (conj ["group" (own-definitions db {:scope "group" :target-id group-id} section)])

      (= scope "session")
      (conj ["session" (own-definitions db target section)]))))

(defn definitions
  "Resolve named definitions atomically per name, never merging credentials across scopes.
   `name-fn` gives each name its canonical spelling, or nil to drop it, before layers merge."
  ([db target section] (definitions db target section identity))
  ([db target section name-fn]
   (let [rename
         (fn [entries]
           (into {}
                 (keep (fn [[name value]]
                         (when-let [name (name-fn name)]
                           [name value])))
                 entries))

         layers
         (definition-layers db target section)

         own
         (rename (own-definitions db target section))]

     (->> layers
          (reduce (fn [result [source entries]]
                    (reduce-kv (fn [result name value]
                                 (assoc result
                                   name {:name name
                                         :value value
                                         :source source
                                         :is-override (contains? own name)}))
                               result
                               (rename entries)))
                  {})
          vals
          (sort-by :name)
          vec))))

(defn set-definition!
  "Persist one validated named definition; nil removes only this target's override."
  [db {:keys [scope target-id root] :as target} section name value]
  (let [edit (fn [raw]
               (if (nil? value)
                 (update-in raw section dissoc name)
                 (assoc-in raw (conj section name) value)))]
    (case scope
      "global"
      (config/update-machine-config! edit)

      "project"
      (do (when-not root (throw (ex-info "Project has no workspace root" {:status 409})))
          (binding [workspace/*workspace-root* root]
            (config/update-project-config! edit)))

      (store/db-set-scoped-setting! db
                                    scope
                                    target-id
                                    (str (definition-prefix section) name)
                                    value))
    (notify-listeners! (assoc target
                         :section section
                         :name name))
    nil))

(defn inherited-layers
  "Resolve ancestors without this target's writable overlay; authored YAML remains."
  [db {:keys [scope root] :as target}]
  (case scope
    "global"
    [{:scope "global" :values (raw-toggles root (config/load-global-yaml-config-raw))}]

    "project"
    (conj (vec (filter #(= "global" (:scope %)) (layers db target)))
          {:scope "project"
           :values (when root
                     (binding [workspace/*workspace-root* root]
                       (raw-toggles root (config/load-project-root-config-raw))))})

    (vec (remove #(= scope (:scope %)) (layers db target)))))

(defn inherited-definitions
  "Named ancestor values after removing only the selected writable overlay."
  [db {:keys [scope root] :as target} section]
  (let [ancestors (case scope
                    "global"
                    [{:scope "global"
                      :values (get-in (config/load-global-yaml-config-raw) section)}]

                    "project"
                    [{:scope "global"
                      :values (merge (get-in (config/load-global-yaml-config-raw) section)
                                     (get-in (config/load-global-config-raw) section))}
                     {:scope "project"
                      :values (when root
                                (binding [workspace/*workspace-root* root]
                                  (get-in (config/load-project-root-config-raw) section)))}]

                    (map (fn [{:keys [name value source]}]
                           {:scope source :values {name value}})
                         (definitions db
                                      (if (= scope "session")
                                        (assoc target
                                          :scope (if (:group-id target) "group" "project")
                                          :target-id (:group-id target))
                                        (assoc target
                                          :scope "project"
                                          :group-id nil))
                                      section)))]
    (reduce (fn [result {:keys [scope values]}]
              (reduce-kv #(assoc %1 %2 {:value %3 :source scope}) result (or values {})))
            {}
            ancestors)))

(def ^:private provider-thinking-keys
  "Session thinking settings whose default is a key of the session's provider entry."
  {"reasoning_level" :reasoning-level "reasoning_effort" :reasoning-effort})

(defn- saved-session-model
  "The saved model choice of session `sid` as `{:provider :model}`, or nil."
  [db sid]
  (when (and db sid) (store/db-get-session-model-pref db sid)))

(defonce ^:private session-model-fn (atom saved-session-model))

(defn set-session-model-fn!
  "Install `(f db sid)`, which returns the model choice of a session. Filled by
   `gateway.wiring` with `session.model/model-of`, which also sees an unsaved choice."
  [f]
  (reset! session-model-fn f)
  nil)

(defn- session-provider
  "The configured provider entry that session `target-id` routes to. The session's
   own model choice names it, else the default pair, else the first provider."
  [db {:keys [target-id root]}]
  (let [cfg
        (if root
          (binding [workspace/*workspace-root* root]
            (config/load-config))
          (config/load-config))

        fleet
        (:providers cfg)

        chosen
        (some-> (@session-model-fn db target-id)
                :provider
                name)

        model-ref
        (str (:default-model cfg))

        default-id
        (some-> (if (str/includes? model-ref "/")
                  (first (str/split model-ref #"/" 2))
                  (:default-provider cfg))
                name)

        named
        (fn [id]
          (some #(when (= id (name (:id %))) %) fleet))]

    (if chosen
      (named chosen)
      (or (some-> default-id
                  named)
          (first fleet)))))

(defn- with-provider-defaults
  "Use the session provider's thinking settings as the defaults of a session target."
  [db target specs]
  (if-let [provider (when (= "session" (:scope target)) (session-provider db target))]
    (mapv (fn [{:keys [id choices] :as spec}]
            (let [value (some->> (get provider-thinking-keys id)
                                 (get provider))]
              (if (and value (contains? (set (map name choices)) value))
                (assoc spec :default value)
                spec)))
          specs)
    specs))

(defn settings
  "Effective, own and inherited values, with provenance and eligible scopes. A session
   target takes its thinking defaults from its provider entry."
  [db target]
  ;; One scope: the own, inherited and effective columns read external storage once.
  (util/with-memo-scope
    (let [specs
          (with-provider-defaults db target (toggles/target-toggles (:root target)))

          own
          (own-values db target)

          inherited
          (into {}
                (map (juxt :id identity))
                (resolve-layers specs (inherited-layers db target) (:scope target) {}))]

      (mapv (fn [{:keys [id] :as row}]
              (assoc row
                :own-value (toggles/coerce-legacy-value row (get own id))
                :inherited-value (get-in inherited [id :value])
                :inherited-source (get-in inherited [id :source])))
            (resolve-layers specs (layers db target) (:scope target) own)))))

(defn- specificity
  "Position in resolution order: later scopes win; `default` precedes them all."
  ^long [scope]
  (.indexOf ^java.util.List contract/scopes scope))

(defn mark-overridden
  "Mark each row read at `owner` that a more specific scope decides for session
   `session-id`, naming that scope and the value the session uses. A blank or
   unknown session, or one outside the owner, such as another project's, marks nothing."
  [db owner rows session-id]
  (let [context
        (when-let [id (some-> session-id
                              str
                              str/trim
                              not-empty)]
          (try (target db "session" id) (catch clojure.lang.ExceptionInfo _ nil)))

        related?
        (when context
          (case (:scope owner)
            "global"
            true

            "project"
            (= (:project-id owner) (:project-id context))

            "group"
            (= (:target-id owner) (:group-id context))

            false))

        winners
        (when related? (into {} (map (juxt :id identity)) (settings db context)))

        rank
        (specificity (:scope owner))]

    (mapv (fn [{:keys [id] :as row}]
            (let [{:keys [source value]} (get winners id)]
              (cond-> row
                (and source (< rank (specificity source)))
                (assoc :overridden-by {:scope source :value value}))))
          rows)))

(declare session-target)

(defn values
  "The session snapshot used by callbacks; does not mutate the global registry.
   The `:value` of each [[settings]] row, without its inherited and own columns."
  [db session-id]
  (perf/timed
    :config/session-values
    (let [target
          (session-target db session-id)

          specs
          (with-provider-defaults db target (toggles/target-toggles (:root target)))]

      (into {} (map (juxt :id :value)) (resolve-layers specs (layers db target) "session" {})))))

(defn resource-id
  "Stable collision-resistant toggle id for a named skill, MCP server or extension."
  [kind resource-name]
  (str (name kind) "_" (util/sha256-hex resource-name)))

(defn register-resource!
  "Expose availability in the same scoped catalog as ordinary settings."
  [kind resource-name]
  (let [id (resource-id kind resource-name)]
    (when-not (toggles/toggle-spec id)
      (toggles/register-toggle! {:id id
                                 :label resource-name
                                 :default true
                                 :group kind
                                 :scopes contract/scopes
                                 :persist? true}))
    id))

(defn engine-setting!
  "Register Auto/On/Off only for optional tool extensions, never infrastructure."
  [ext]
  (when (and (seq (get-in ext [:ext/engine :ext.engine/symbols]))
             (not (get-in ext [:ext/engine :ext.engine/builtin?]))
             (empty? (:ext/providers ext))
             (empty? (:ext/channels ext)))
    (let [id (resource-id :engines (:ext/name ext))]
      (when-not (toggles/toggle-spec id)
        (toggles/register-toggle! {:id id
                                   :label (:ext/name ext)
                                   :type :enum
                                   :choices ["auto" "on" "off"]
                                   :default "auto"
                                   :description
                                   "Auto detects applicability; On stays active; Off denies tools."
                                   :group :engines
                                   :scopes contract/scopes
                                   :persist? true
                                   :owner (:ext/name ext)}))
      id)))

(defn session-target
  "[[target]] of session `session-id`, resolved once inside [[util/with-memo-scope]]."
  [db session-id]
  (util/scope-cached [::session-target session-id] [db] #(target db "session" session-id)))

(defn live-values
  "The session values [[engine-mode]] and [[resource-enabled?]] read for `env`,
   resolved once so a caller checking many extensions, skills or servers pays
   for one resolution. Pass it as a `delay`: only a check that needs a session
   value forces it. Inside [[util/with-memo-scope]], callers share one resolution.
   Nil outside a session, where both read the process-wide settings."
  [env]
  (let [db
        (:db-info env)

        session-id
        (:session-id env)]

    (when (and db session-id)
      ;; An engine or a resource is never in external storage, so no extension is called.
      (util/scope-cached [::values session-id]
                         [db]
                         #(binding [*read-external?* false] (values db session-id))))))

(defn- live-value
  "`id`'s live value from `live`, a map or a delay of one, resolved afresh when
   `live` predates the id's registration."
  [env live id]
  (let [live (force live)]
    (if (contains? live id)
      (get live id)
      (if-let [fresh (binding [util/*memo-scope* nil]
                       (live-values env))]
        (get fresh id)
        (toggles/value-of id)))))

(defn source-enabled?
  "True when session `env` reads configuration tier `tier`. Without a session
   environment, the bound `sources/*config-sources*` decides."
  [env tier]
  (let [sources
        (if (contains? env :config/sources) (:config/sources env) sources/*config-sources*)]
    (or (nil? sources) (contains? sources tier))))

(defn engine-mode
  "Live Auto/On/Off mode, independent of the response snapshot. An extension from a
   configuration tier that the session does not read is always Off. Pass a delay of
   [[live-values]] when checking several extensions."
  ([env ext] (engine-mode env ext nil))
  ([env ext live]
   (cond (some->> (:ext/source-scope ext)
                  (source-enabled? env)
                  not)
         "off"
         :else (if-let [id (engine-setting! ext)]
                 (or (live-value env live id) "auto")
                 "auto"))))

(defn resource-enabled?
  "Live gate: saved names and cached handles cannot bypass a scoped disable.
   Pass a delay of [[live-values]] when checking several resources."
  ([env kind resource-name] (resource-enabled? env kind resource-name nil))
  ([env kind resource-name live]
   (not (false? (live-value env live (register-resource! kind resource-name))))))

(defn- run-change-hooks!
  "Call the `:on-change-fn` of each setting whose effective value at `target` changed
   between the `before` and `after` rows. Return the failures as id -> message. A failed
   hook never undoes the saved value, and one failure does not stop the other hooks."
  [target before after]
  (let [old (into {} (map (juxt :id :value)) before)]
    (into {}
          (keep
            (fn [{:keys [id label value on-change-fn secret?]}]
              (when (and on-change-fn (contains? old id) (not= value (get old id)))
                (try (on-change-fn {:id id
                                    :old (get old id)
                                    :new value
                                    :scope (:scope target)
                                    :target-id (:target-id target)})
                     nil
                     (catch Throwable t
                       ;; The hook message of a secret setting can hold the value.
                       (let [reason (when-not secret? (error/error-message t))]
                         (tel/log! {:level :warn
                                    :id ::change-hook-failed
                                    :data (cond-> {:id id :scope (:scope target)}
                                            reason
                                            (assoc :error reason))}
                                   "A setting change hook failed")
                         [id
                          (str "Saved, but the change hook of " label
                               " failed" (if reason (str ": " reason) "."))]))))))
          after)))

(defn set-setting!
  "Write one eligible key, or inherit by deleting it. Validate before any write."
  [db target id action value]
  (let [_
        (when-not (contract/toggle-id? id)
          (throw (ex-info "Setting id must be lower-case snake_case" {:status 400 :id id})))

        spec
        (or (toggles/target-toggle-spec (:root target) id)
            (throw (ex-info "Unknown setting" {:status 404 :id id})))

        scope
        (:scope target)

        _
        (when-not (some #{scope} (:scopes spec))
          (throw (ex-info "This setting is not available in that scope"
                          {:status 400 :type :invalid-setting-scope :id id :scope scope})))

        before
        (settings db target)

        current
        (:value (first (filter #(= id (:id %)) before)))

        selected
        (case action
          "inherit"
          nil

          "toggle"
          (when (= :boolean (:type spec)) {:value (not current)})

          "cycle"
          (when (= :enum (:type spec))
            (let [choices
                  (:choices spec)

                  index
                  (.indexOf ^java.util.List choices current)]

              {:value (nth choices (mod (inc index) (count choices)))}))

          "value"
          (toggles/wire-value (:root target) id value)

          nil)

        _
        (when-let [problem (or (when (and (= "value" action) (= :object (:type spec)))
                                 (toggles/write-problem spec value))
                               (when (and (not= action "inherit") (nil? selected))
                                 "Invalid setting action or value"))]
          (throw (ex-info problem {:status 400 :id id})))

        v
        (:value selected)

        edit
        (fn [raw]
          (if (= action "inherit")
            (update raw "toggles" dissoc id)
            (assoc-in raw ["toggles" id] v)))]

    (case scope
      "global"
      (do (config/update-machine-config! edit)
          (binding [toggles/*overrides*
                    nil

                    toggles/*persist-writes*
                    false]

            (toggles/set-value! id (:value (first (filter #(= id (:id %)) (settings db target)))))))

      "project"
      (do (when-not (:root target) (throw (ex-info "Project has no workspace root" {:status 409})))
          (if (:write-fn spec)
            (write-external! (:root target) spec v)
            (binding [workspace/*workspace-root* (:root target)]
              (config/update-project-config! edit))))

      (store/db-set-scoped-setting! db scope (:target-id target) id v))
    (notify-listeners! (assoc target :id id))
    (let [after
          (settings db target)

          error
          (get (run-change-hooks! target before after) id)]

      (cond-> (first (filter #(= id (:id %)) after))
        error
        (assoc :change-error error)))))

(defn edit-settings!
  "Edit one owner atomically. `edit` validates inside the storage lock/transaction.
   It receives the current store and returns section/name/value edits; nil inherits.
   An edit of a project setting in external storage goes to its owner after the store
   is saved, outside the store lock. A failed external write leaves the other edits saved.
   Returns the failed change hooks and external writes as setting id -> message."
  [db {:keys [scope target-id root] :as target} edit]
  (let [external-spec
        (fn [{:keys [section name]}]
          (when (and (= "project" scope) (= ["toggles"] section))
            (let [spec (toggles/target-toggle-spec root name)]
              (when (:write-fn spec) spec))))

        external
        (volatile! [])

        apply-raw
        (fn [current-db raw]
          (let [{outside true stored false} (group-by #(some? (external-spec %)) (edit current-db))]
            (vreset! external (vec outside))
            (reduce (fn [result {:keys [section name value]}]
                      (if (nil? value)
                        (if (seq section)
                          (update-in result section dissoc name)
                          (dissoc result name))
                        (assoc-in result (conj section name) value)))
                    raw
                    stored)))

        ;; One scope: `edit` reads the settings inside the store lock. It gets there the
        ;; external values that `before` read, so the lock does not wait for an extension.
        before
        (util/with-memo-scope
          (let [before (settings db target)]
            (case scope
              "global"
              (config/update-machine-config! #(apply-raw db %))

              "project"
              (do (when-not root (throw (ex-info "Project has no workspace root" {:status 409})))
                  (binding [workspace/*workspace-root* root]
                    (config/update-project-config! #(apply-raw db %))))

              (store/db-edit-scoped-settings!
                db
                scope
                target-id
                (fn [tx raw]
                  (reduce (fn [result {:keys [section name value]}]
                            (let [id (if (= section ["toggles"])
                                       name
                                       (str (definition-prefix section) name))]
                              (if (nil? value) (dissoc result id) (assoc result id value))))
                          raw
                          (edit tx)))))
            before))

        write-errors
        (into {}
              (keep (fn [{:keys [name value] :as change}]
                      (try (write-external! root (external-spec change) value)
                           nil
                           (catch clojure.lang.ExceptionInfo e [name (ex-message e)]))))
              @external)]

    (when (= scope "global")
      (binding [toggles/*overrides*
                nil

                toggles/*persist-writes*
                false]

        (doseq [{:keys [id value]} (settings db target)]
          (toggles/set-value! id value))))
    (notify-listeners! target)
    (merge (run-change-hooks! target before (settings db target)) write-errors)))
