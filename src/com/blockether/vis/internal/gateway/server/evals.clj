(ns com.blockether.vis.internal.gateway.server.evals
  "Evaluation routes. Send the JSON body to the evaluation service."
  (:require [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]))

(defn- operation
  "The handler that runs evaluation `op` on the request body."
  [op]
  (fn [request]
    (let [body (http/body-json request)]
      (if-not (map? body)
        (http/error-response 400 :invalid-evals-request "The request body must be a JSON object")
        (try (let [{:strs [result error]} (maintenance/invoke! :evals op body)]
               (if error
                 (http/error-response 400 :invalid-evals-request error)
                 (http/json-response result)))
             (catch clojure.lang.ExceptionInfo e
               (http/error-response (or (:status (ex-data e)) 500) :evals-failed (ex-message e))))))))

(def handlers
  {[:post "/v1/evals/agreement"] (operation "agreement")
   [:post "/v1/evals/compare"] (operation "compare")
   [:post "/v1/evals/diagnose"] (operation "diagnose")
   [:post "/v1/evals/labels"] (operation "labels")
   [:post "/v1/evals/leaderboard"] (operation "leaderboard")
   [:post "/v1/evals/report"] (operation "report")})
