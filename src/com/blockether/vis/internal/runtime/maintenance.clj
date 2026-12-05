(ns com.blockether.vis.internal.runtime.maintenance
  "Host services for maintenance that does not belong to an active session worker.")

(defonce ^:private handlers (atom {}))

(defn install! "Bind the host maintenance services." [services] (reset! handlers services) nil)

(defn invoke-if-installed!
  "Run an optional maintenance operation, or return nil if it is absent."
  [service & args]
  (when-let [f (get @handlers service)]
    (apply f args)))

(defn invoke!
  "Run a host maintenance service with its arguments."
  [service & args]
  (if-let [f (get @handlers service)]
    (apply f args)
    (throw (ex-info "The runtime maintenance service is not available."
                    {:status 503 :service service}))))
