;; Installed extension packages in sessions.
(ns com.blockether.vis.internal.extension.package-catalog
  "Load installed packages for a session runtime. The gateway owns one
   pool of package workers. Each session environment owns its workers in that pool."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.contributions :as contributions]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.runtime.packages :as runtime-packages]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [taoensso.telemere :as tel]))

(defonce ^:private workers
  ;; Holds the live pool. `close!` swaps in a new pool, so a gateway that starts
  ;; again in the same process can register again.
  (atom (worker/pool)))

(defonce reload-epoch (atom 0))

(defn extension-runtime?
  "True when the registered runtime supplies a worker for extensions."
  [id]
  (boolean (some #{"extension"} (get (runtime-packages/descriptor id) "roles"))))

(defn- extension-runtimes []
  (eduction (filter #(some #{"extension"} (get % "roles")))
            (map #(get % "id"))
            (runtime-packages/descriptors)))

(defn- installed-packages
  [tier ids]
  ;; The project package replaces a global package with the same name.
  (reduce (fn [packages {:keys [directory scope]}]
            (reduce (fn [packages id]
                      (reduce (fn [packages {:strs [name path]}]
                                (assoc packages name {:package-root path :runtime-id id
                                                      :state-scope [scope directory]
                                                      :approved-install? true}))
                              packages
                              (install/installed id (io/file directory))))
                    packages ids))
          (sorted-map)
          (cond->> (config/extension-package-scopes)
            tier (filter #(= tier (:scope %))))))

(defn- catalog
  [tier]
  (keep (fn [[name {:keys [package-root] :as opts}]]
          (try [name opts
                (implementation/read-source! (.getCanonicalFile (io/file package-root)))]
               (catch Exception t
                 (tel/log! {:level :warn
                            :id ::descriptor-failed
                            :data {:package name :error (ex-message t)}})
                 nil)))
        (installed-packages tier (extension-runtimes))))

(defn- host-entry!
  [root {:keys [runtime-id] :as opts}]
  (let [env {:runtime-id runtime-id :workspace/root root}]
    (worker/register! @workers
                      (assoc opts
                        :scope [::host root]
                        :environment env))))

(defn app-catalog
  "List the app shortcuts of the workspace or the gateway without starting a worker."
  [global?]
  (let [slot (if global? :ext/global-app :ext/session-app)]
    (into []
          (keep (fn [[name _ contract]]
                  (when-let [app (get (contributions/app-metadata contract) slot)]
                    (assoc app :extension name))))
          (catalog (when global? "global")))))

(defn run-global-app!
  "Run a declared global app in its gateway-owned worker."
  [{:keys [extension] :as app}]
  (when-let [[_ opts _] (some #(when (= extension (first %)) %) (catalog "global"))]
    (let [spec (:spec (host-entry! nil opts))]
      (extension/run-app-hook {:extensions (atom [spec])} extension app))))

(defn sync-host-catalog!
  "Publish installed provider and setting descriptors for one scope.
   Their handlers load on use. Return the automation metadata for the scheduler."
  [root]
  (binding [workspace/*workspace-root* root
            sources/*config-sources* nil]
    (let [rows (vec (catalog (if root "project" "global")))
          host-rows (mapv
                      (fn [[name opts contract]]
                        (let [invoke
                              (fn [env id payload]
                                (worker/dispatch-callback! (host-entry! root opts) env id payload))]
                          {:ext/name name
                           :ext/providers (contributions/provider-contributions contract invoke)
                           :ext/toggles (mapv #(assoc (worker/setting-spec invoke %) :owner name)
                                              (get contract "settings"))
                           :ext/automations (contributions/automation-metadata contract
                                                                              (constantly nil))}))
                      rows)]

      (worker/prune-scope! @workers [::host root] (set (map first rows)))
      (registry/set-package-providers! root host-rows)
      (toggles/set-package-toggles! root host-rows)
      host-rows)))

(defn automation-runtime
  "The runtime of an installed automation, unless the in-process catalog owns its key."
  [root extension key]
  (binding [workspace/*workspace-root* root]
    (when-not (some (fn [ext]
                      (and (= extension (:ext/name ext))
                           (some #(= key (:key %)) (:ext/automations ext))))
                    (extension/registered-extensions root))
      (some (fn [[name opts contract]]
              (when (and (= name extension)
                         (some #(= key (get % "key")) (get contract "automations")))
                (:runtime-id opts)))
            (catalog (if root "project" "global"))))))

(defn command-catalog
  "Read slash and keybinding metadata from installed descriptors without starting a worker."
  []
  (into []
        (keep (fn [[name {:keys [package-root]}]]
                (try (let [{:strs [slash_commands keybindings]} (implementation/read-source!
                                                                  (.getCanonicalFile
                                                                    (io/file package-root)))]
                       {:ext/name name
                        :ext/slash-commands
                        (mapv #(dissoc (callbacks/slash-spec % nil) :slash/run-fn) slash_commands)
                        :ext/keybindings (mapv callbacks/command-keybinding keybindings)})
                     (catch Exception t
                       (tel/log! {:level :warn
                                  :id ::command-catalog-failed
                                  :data {:package name :error (ex-message t)}})
                       nil))))
        (installed-packages nil (extension-runtimes))))

(defn session-extensions
  "Resolve the installed snapshots for this session. Keep the last working package
   if its replacement fails to load, and stop workers whose packages were removed."
  [{scope :extension/package-scope :keys [runtime-id] :as environment}]
  (let [pool
        @workers

        packages
        (installed-packages nil [runtime-id])

        specs
        (into []
              (keep (fn [[name opts]]
                      (when-let [spec (try (:spec (worker/register! pool
                                                                    (assoc opts
                                                                      :scope scope
                                                                      :environment environment)))
                                           (catch Exception t
                                             (tel/log! {:level :warn
                                                        :id ::package-failed
                                                        :data {:package name
                                                               :path (:package-root opts)
                                                               :error (ex-message t)}})
                                             (:spec (get @pool [scope name]))))]
                        (assoc spec ::package true))))
              packages)]

    (worker/prune-scope! pool scope (set (keys packages)))
    specs))

(defn stop!
  "Stop the package workers that `environment` owns."
  [{scope :extension/package-scope}]
  (when scope (worker/stop-scope! @workers scope)))

(defn close!
  "Stop all package workers. Call at gateway shutdown."
  []
  (worker/close! (first (reset-vals! workers (worker/pool)))))
