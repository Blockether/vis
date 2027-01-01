(require '[cheshire.core :as json] '[vis :as vis] '[vis.session :as session])
(let [[url sid protocol] *command-line-args*
      client (vis/gateway url {:headers {"x-vis-protocol" protocol
                                          "x-vis-min-gateway-protocol" protocol}})
      rows (json/parse-string (slurp *in*))]
  (session/with-tools
    client sid
    (fn []
      (println
        (json/generate-string
          (mapv (fn [{:strs [name args kwargs]}]
                  (try
                    (vis/call-tool! name args kwargs)
                    (catch Exception e {"failure" (ex-message e)})))
                rows))))))
