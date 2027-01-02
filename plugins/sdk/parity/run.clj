(require '[cheshire.core :as json]
         '[clojure.string :as str]
         '[vis.client :as vis]
         '[vis.tools :as tools])
(let [{:keys [options requests sessions]} (json/parse-string (slurp *in*) true)
      connection (vis/create-client options)]
  (println
    (json/generate-string
      (mapv (fn [{:keys [name args kwargs]} sid]
              (let [client (vis/session connection sid)]
                (try
                  (if (seq args)
                    (tools/call client name args kwargs)
                    (let [method (ns-resolve 'vis.tools (symbol (str/replace name #"[._]" "-")))]
                      (if (seq kwargs) (method client kwargs) (method client))))
                  (catch Exception e
                    (if (:status (ex-data e))
                      (select-keys (ex-data e) [:status :code])
                      {"failure" (ex-message e)})))))
            requests sessions))))
