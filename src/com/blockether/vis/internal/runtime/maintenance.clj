(ns com.blockether.vis.internal.runtime.maintenance
  "Host services for maintenance that does not belong to an active session worker.")

(defonce ^:private handlers (atom {}))

(defn install! "Bind the host maintenance services." [services] (reset! handlers services) nil)

(defn invoke-if-installed!
  "Run an optional maintenance operation, or return nil if it is absent."
  [service & args]
  (when-let [f (get @handlers service)]
    (apply f args)))

(defn keeping-child-processes!
  "Run `f` without stopping children of a legacy guest."
  [f]
  (if-let [keep-children (get @handlers :keep-children)] (keep-children f) (f)))

(defn log-guest-stop! [sid cause detail] (invoke-if-installed! :log-guest-stop sid cause detail))

(defn legacy-context-if-built [environment] (invoke-if-installed! :legacy-context environment))

(defn legacy-context-disposed? [context] (invoke-if-installed! :legacy-context-disposed? context))

(defn legacy-drives-owned-view? [context] (invoke-if-installed! :drives-owned-view? context))

(defn invoke!
  "Run a host maintenance service with its arguments."
  [service & args]
  (if-let [f (get @handlers service)]
    (apply f args)
    (throw (ex-info "The runtime maintenance service is not available."
                    {:status 503 :service service}))))
