;; Installed Babashka packages in the sessions that use the Babashka runtime.
(ns com.blockether.vis.internal.extension.babashka-packages
  "Load the installed Babashka packages into a Babashka session. The gateway owns one
   pool of package workers. Each session environment owns its workers in that pool."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.babashka-worker :as worker]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [taoensso.telemere :as tel]))

(defonce ^:private workers
  ;; Holds the live pool. `close!` swaps in a new pool, so a gateway that starts
  ;; again in the same process can register again.
  (atom (worker/pool)))

(defonce reload-epoch (atom 0))

(defonce ^:private _reload-listener
  (python-extensions/add-reload-listener! ::reload
                                          (fn [_]
                                            (swap! reload-epoch inc))))

(defn- installed-packages
  []
  ;; The project package replaces a global package with the same name.
  (reduce (fn [packages {:keys [directory scope]}]
            (reduce (fn [packages {:strs [name path]}]
                      (assoc packages name {:package-root path :state-scope [scope directory]}))
                    packages
                    (install/installed "babashka" (io/file directory))))
          (sorted-map)
          (config/extension-package-scopes)))

(defn command-catalog
  "Read slash and keybinding metadata from installed descriptors without starting a worker."
  []
  (into []
        (keep (fn [[name {:keys [package-root]}]]
                (try (let [{:strs [slash_commands keybindings]} (implementation/read-manifest!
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
        (installed-packages)))

(defn session-extensions
  "Resolve the installed snapshots for this session. Keep the last working package
   if its replacement fails to load, and stop workers whose packages were removed."
  [{:keys [babashka/scope] :as environment}]
  (let [pool
        @workers

        packages
        (installed-packages)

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
  [{:keys [babashka/scope]}]
  (when scope (worker/stop-scope! @workers scope)))

(defn close!
  "Stop all package workers. Call at gateway shutdown."
  []
  (worker/close! (first (reset-vals! workers (worker/pool)))))
