;; Installed Babashka packages in the sessions that use the Babashka runtime.
(ns com.blockether.vis.internal.extension.babashka-packages
  "Load the installed Babashka packages into a Babashka session. The gateway owns one
   pool of package workers. Each session environment owns its workers in that pool."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.babashka-worker :as worker]
            [com.blockether.vis.internal.extension.install :as install]
            [taoensso.telemere :as tel]))

(defonce ^:private workers
  ;; Holds the live pool. `close!` swaps in a new pool, so a gateway that starts
  ;; again in the same process can register again.
  (atom (worker/pool)))

(defn session-extensions
  "Register the installed Babashka packages of each package scope for `environment`.
   Return their extension specs in scope order. Log and skip a package that does not load,
   as a Python package that does not load is skipped."
  [{:keys [babashka/scope] :as environment}]
  (into []
        (mapcat
          (fn [{:keys [directory] :as package-scope}]
            (keep (fn [{:strs [name]}]
                    (try (:spec (worker/register!
                                  @workers
                                  {:scope scope
                                   :package-root
                                   (io/file directory ".runtimes" "babashka" name "current")
                                   :environment environment
                                   ;; Sessions share the durable state of one installed package.
                                   :state-scope [(:scope package-scope) directory]}))
                         (catch Throwable t
                           (tel/log! {:level :warn
                                      :id ::package-failed
                                      :data {:package name
                                             :directory directory
                                             :error (ex-message t)}
                                      :msg (str "Babashka extension '" name "' did not load")})
                           nil)))
                  (install/installed "babashka" (io/file directory)))))
        (config/extension-package-scopes)))

(defn stop!
  "Stop the package workers that `environment` owns."
  [{:keys [babashka/scope]}]
  (when scope (worker/stop-scope! @workers scope)))

(defn close!
  "Stop all package workers. Call at gateway shutdown."
  []
  (worker/close! (first (reset-vals! workers (worker/pool)))))
