(ns com.blockether.vis.internal.runtime.worker-settings
  "Send merged runtime flags without forwarding credentials or host paths."
  (:require [com.blockether.vis.internal.config.core :as config]))

(defn hello-limits
  "Add boolean settings for this runtime to its hello limits."
  [limits descriptor]
  (let [raw
        (get-in (config/load-config-raw) ["runtime_settings" (get descriptor "id")])

        flags
        (when (map? raw) (into {} (filter (comp boolean? val)) raw))]

    (cond-> limits
      (seq flags)
      (assoc "settings" flags))))
