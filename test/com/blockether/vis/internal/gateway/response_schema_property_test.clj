(ns com.blockether.vis.internal.gateway.response-schema-property-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [com.blockether.vis.internal.gateway.response-check :as response-check]
            [lazytest.core :refer [defdescribe expect it]]
            [reitit.ring :as ring]))

(defn- refusal [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defdescribe gateway-schema-mutations
  (it "rejects damaged JSON responses and event payloads without rejecting their controls"
      (let [answers (-> (io/resource "vis-contract/fixtures/gateway-answers.json")
                        slurp wire/parse-json (get "answers"))]
        (doseq [[path fields] [["/v1/capabilities" ["version" "protocol" "features"]]
                              ["/v1/models" ["models"]]
                              ["/v1/decisions/models" ["models"]]]]
          (let [good (get answers (str "GET " path))
                body (volatile! good)
                request {:request-method :get :uri path}]
            (response-check/checked
              (fn []
                (let [handler (ring/ring-handler
                                (ring/router
                                  [[path {:get (fn [_]
                                                {:status 200
                                                 :headers {"Content-Type" "application/json"}
                                                 :body (wire/json-str @body)})}]]))]
                  (expect (= 200 (:status (handler request))))
                  (doseq [field fields
                          mutant [(dissoc good field) (assoc good field false)]]
                    (vreset! body mutant)
                    (let [error (refusal #(handler request))]
                      (expect (and (= [:get path] (:operation error)) (seq (:errors error)))
                              (pr-str {:path path :field field :present? (contains? mutant field)})))))))))
      (let [type "queue.paused"
            good {"type" type "reason" "manual" "held" 1}]
        (expect (= good (event-check/check! type good)))
        (doseq [mutant [(dissoc good "reason") (dissoc good "held")
                        (assoc good "held" -1) (assoc good "extra" true)]]
          (let [error (refusal #(event-check/check! type mutant))]
            (expect (and (= type (:type error)) (seq (:errors error))) (pr-str mutant))))))))
