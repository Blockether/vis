;; Installed extension packages in sessions.
(ns com.blockether.vis.internal.extension.package-catalog
  "Load installed packages for a session runtime. The gateway owns one
   pool of package workers. Each session environment owns its workers in that pool."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.loose-catalog :as loose]
            [com.blockether.vis.internal.extension.loose-access :as access]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.legacy-store :as legacy-store]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.runtime.packages :as runtime-packages]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]))

(defonce ^:private workers
  ;; Holds the live pool. `close!` swaps in a new pool, so a gateway that starts
  ;; again in the same process can register again.
  (atom (worker/pool)))

(defonce ^:private reload-epoch (atom 0))
(defonce ^:private reload-handler (atom nil))

(defn generation
  "Return the catalog generation. A session refreshes its packages when this changes."
  []
  @reload-epoch)

(defn set-reload-handler!
  "Set the gateway callback that receives a reload id. Use nil to clear it."
  [f]
  (reset! reload-handler f)
  nil)

(defn complete-reload!
  "Mark the session catalogs for refresh. Tell the gateway and return the reload id."
  []
  (swap! reload-epoch inc)
  (loose/clear!)
  (let [id (str (random-uuid))]
    (when-let [f @reload-handler]
      (try (f id)
           (catch Throwable t
             (tel/log! {:level :warn :id ::reload-handler-failed :data {:error (ex-message t)}}))))
    id))

(defn extension-runtime?
  "True when the runtime package owns extension loading. Do not select another loader for a disabled worker."
  [id]
  (boolean (some #{"extension"} (get (runtime-packages/descriptor id) "roles"))))

(defn- extension-runtimes []
  (eduction (filter #(some #{"extension"} (get % "roles")))
            (map #(get % "id"))
            (runtime-packages/descriptors)))

(defn selected-runtime!
  "Return the configured runtime that supports extension packages."
  []
  (runtime-packages/discover-installed!)
  (let [id (config/effective-runtime)]
    (install/check-runtime! id)
    id))

(defn- installed-rows
  [tier ids]
  (for [{:keys [scope directory]} (config/extension-package-scopes)
        :when (or (nil? tier) (= tier scope))
        id ids
        row (install/installed id (io/file directory))]
    [scope directory id row]))

(defn installed-inventory
  "List active package receipts in each scope. Do not bind packages or hide duplicates."
  [id]
  (mapv (fn [[scope _ _ row]] (assoc row "scope" scope)) (installed-rows nil [id])))

(defn- installed-packages
  [tier ids]
  ;; The project package replaces a global package with the same name.
  (reduce (fn [packages [scope directory id {:strs [name path] :as row}]]
            (if-let [receipt (install/approved-install id row)]
              (assoc packages name {:package-root path :runtime-id id
                                    :state-scope [scope directory]
                                     :project-path (get (legacy-store/migration directory name) "project_path")
                                    :approved-install? true
                                    :executable-approval (get receipt "executables")})
              (do (tel/log! {:level :warn :id ::approval-required
                             :data {:name name :path path}
                             :msg "Review the extension and install or sync it with --trust."})
                  packages)))
          (sorted-map)
          (installed-rows tier
                          (remove #(runtime-packages/operation-unavailable?
                                     (runtime-packages/descriptor %)
                                     :extension)
                            ids))))

(defn loose-runtime?
  "True when the runtime package owns loose sources, even if its worker is unavailable."
  [id]
  (loose/supported? (runtime-packages/descriptor id)))

(defn loose-inputs
  "Hash the selected loose sources under the session workspace."
  [id]
  (loose/scan nil [id]))

(defn session-stamp
  "Invalidate bindings on reload, runtime update or source change."
  [inputs]
  [(generation) (loose/stamp inputs)])

(defn loose-status
  "Return the last discovery status for a workspace without running code."
  [root]
  (loose/status root))

(defn- host-entry!
  [root {:keys [runtime-id] :as opts}]
  (worker/register! @workers
                    (assoc opts :scope [::host root]
                           :environment {:runtime-id runtime-id :workspace/root root})))

(defn- catalog-report
  [tier ids root]
  (let [{:keys [rows failures]}
        (loose/resolve-rows (loose/scan tier ids) (generation))

        packages
        (merge rows (installed-packages tier ids))

        ;; Each package starts its own worker. Start them at once, then keep the order.
        results
        (worker/in-parallel (fn [[name opts]]
                              (try {:bound [name opts (:spec (host-entry! root opts))]}
                                   (catch Exception t {:name name :opts opts :error t})))
                            (seq packages))

        {:keys [bound failed package-failed]}
        (reduce (fn [acc {:keys [name opts error] :as result}]
                  (if-not error
                    (update acc :bound conj (:bound result))
                    (let [source
                          (get-in opts [:source :path])

                          failure
                          {:file (or source (:package-root opts))
                           :extension name
                           :project-root root
                           :error (ex-message error)}]

                      (if source
                        (update acc :failed conj failure)
                        (do (tel/log! {:level :warn :id ::package-failed :data failure})
                            (update acc :package-failed conj failure))))))
                {:bound [] :failed failures :package-failed []}
                results)]

    (when tier
      (loose/publish-status! root
                             failed
                             (into {}
                                   (keep (fn [[name opts _]]
                                           (when-let [path (get-in opts [:source :path])]
                                             [path
                                              {:ext-name name
                                               :project-root root
                                               :loose-identity (access/identity-for
                                                                 (runtime-packages/descriptor
                                                                   (:runtime-id opts))
                                                                 (:source opts)
                                                                 (:declaration opts))}])))
                                   bound)))
    {:bound bound :failed (into failed package-failed)}))

(defn- catalog [tier ids root] (:bound (catalog-report tier ids root)))

(defn diagnose!
  "Check which extensions the selected runtime can bind in this workspace."
  [id]
  (runtime-packages/discover-installed!)
  (when (extension-runtime? id)
    (let [{:keys [bound failed]} (catalog-report nil [id] (workspace/cwd-root))]
      {:loaded (mapv first bound) :failed failed})))

(defn app-catalog
  "List the bound app shortcuts of the workspace or the gateway."
  [global?]
  (let [slot (if global? :ext/global-app :ext/session-app)
        id (:runtime-id extension/*current-environment*)]
    (into []
          (keep (fn [[name _ spec]]
                  (when-let [app (get spec slot)]
                    (assoc app :extension name))))
          (catalog (when global? "global")
                   (if id [id] (extension-runtimes))
                   (when-not global? (workspace/cwd-root))))))

(defn run-global-app!
  "Run a bound global app in its gateway-owned worker."
  [{:keys [extension] :as app}]
  (when-let [[_ _ spec] (some #(when (= extension (first %)) %)
                              (catalog "global" (extension-runtimes) nil))]
    (extension/run-app-hook {:extensions (atom [spec])} extension app)))

(defn sync-host-catalog!
  "Publish bound providers and settings for one scope, and return automation metadata."
  [root]
  (binding [workspace/*workspace-root* root
            sources/*config-sources* nil]
    (let [rows (vec (catalog (if root "project" "global") (extension-runtimes) root))
          host-rows (mapv (fn [[name _ spec]]
                            (-> (select-keys spec [:ext/name :ext/providers :ext/toggles :ext/automations])
                                (update :ext/toggles #(mapv (fn [setting] (assoc setting :owner name)) %))))
                          rows)]
      (worker/prune-scope! @workers [::host root] (set (map first rows)))
      (registry/set-package-providers! root host-rows)
      (toggles/set-package-toggles! root host-rows)
      ;; Package settings are not registered at the first gateway hydration.
      (when (and (nil? root) (some (comp seq :ext/toggles) host-rows))
        (scoped/hydrate! false))
      host-rows)))

(defn automation-runtime
  "The runtime of an installed automation, unless the in-process catalog owns its key."
  [root extension key]
  (binding [workspace/*workspace-root* root]
    (when-not (some (fn [ext]
                      (and (= extension (:ext/name ext))
                           (some #(= key (:key %)) (:ext/automations ext))))
                    (extension/registered-extensions root))
      (some (fn [[name opts spec]]
              (when (and (= name extension)
                         (some #(= key (:key %)) (:ext/automations spec)))
                (:runtime-id opts)))
            (catalog (if root "project" "global") (extension-runtimes) root)))))

(defn registration-catalog
  "Return the bound package extensions of a workspace for client declaration checks."
  [runtime-id]
  (mapv #(nth % 2) (catalog nil [runtime-id] (workspace/cwd-root))))

(defn command-catalog
  "List bound slash commands and keybindings for the active runtime."
  []
  (let [env extension/*current-environment*]
    (mapv (fn [[_ _ spec]] (select-keys spec [:ext/name :ext/slash-commands :ext/keybindings]))
          (catalog nil (if-let [id (:runtime-id env)] [id] (extension-runtimes))
                   (workspace/cwd-root)))))

(defn session-extensions
  "Resolve the extensions for this session. Keep a working package when its replacement fails."
  ([environment] (session-extensions environment (loose-inputs (:runtime-id environment))))
  ([{scope :extension/package-scope :keys [runtime-id] :as environment} inputs]
   (let [pool
         @workers

         {:keys [rows failures]}
         (loose/resolve-rows inputs @reload-epoch)

         packages
         (merge rows (installed-packages nil [runtime-id]))

         ;; Each package starts its own worker. Start them at once, then keep the order.
         specs
         (into []
               (keep identity)
               (worker/in-parallel
                 (fn [[name opts]]
                   (when-let [spec (try (:spec (worker/register! pool
                                                                 (assoc opts
                                                                   :scope scope
                                                                   :environment environment)))
                                        (catch Exception t
                                          (tel/log! {:level :warn
                                                     :id ::package-failed
                                                     :data {:package name
                                                            :path (or (:package-root opts)
                                                                      (get-in opts [:source :path]))
                                                            :error (ex-message t)}})
                                          (let [prior (get @pool [scope name])]
                                            (when (and (not (:source opts)) (not (:origin prior)))
                                              (:spec prior)))))]
                     (assoc spec ::package true)))
                 (seq packages)))]

     (doseq [failure failures]
       (tel/log! {:level :warn :id ::package-failed :data failure}))
     (worker/prune-scope! pool scope (into #{} (map :ext/name) specs))
     specs)))

(defn owns-open-view?
  "Return true when an open view or app belongs to a package worker of `environment`."
  [{scope :extension/package-scope}]
  (boolean (when scope (worker/scope-owns-open-view? @workers scope))))

(defn session-binding
  "Build a named session binding for an installed package tool. Keep its host call wrapper."
  [extension entry target invoke]
  (when (and (::package extension) (:extension/tool-contract entry))
    (let [parameters
          (get-in entry [:extension/tool-contract "parameters"])

          names
          (mapv #(get % "name") (filter #(get % "required") parameters))

          expected
          (into #{} (map #(get % "name")) parameters)

          declared
          (when (= :discovered (:ext/origin extension)) (:ext.symbol/contract entry))]

      {:id (str target)
       :summary (:ext.symbol/description entry)
       :public-contract (extension/public-callable-contract entry)
       :contract (if declared
                   {"declared_signature" true
                    "parameters" (mapv #(select-keys %
                                                     ["name" "required" "kind" "has_default"
                                                      "default_is_none"])
                                       (get declared "parameters"))}
                   {"parameters" (mapv #(cond-> (select-keys % ["name" "required" "aliases"])
                                          (not (get % "required")) (assoc "kind" "keyword_only"))
                                       parameters)})
       :handler (fn [arguments]
                  (when-not (and (map? arguments)
                                 (every? expected (keys arguments))
                                 (every? #(contains? arguments %) names))
                    (throw (ex-info "Give the declared parameter names."
                                    {:type :tool/invalid-arguments})))
                  (let [options (not-empty (apply dissoc arguments names))]
                    (apply invoke
                      (cond-> (mapv arguments names)
                        options
                        (conj options)))))})))

(defn stop!
  "Stop the package workers that `environment` owns."
  [{scope :extension/package-scope}]
  (when scope (worker/stop-scope! @workers scope)))

(defn close!
  "Stop all package workers. Call at gateway shutdown."
  []
  (loose/clear!)
  (worker/close! (first (reset-vals! workers (worker/pool)))))
