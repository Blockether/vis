(ns com.blockether.vis.internal.gateway.server.sessions-property-test
  (:require [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.server.sessions :as sessions]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(h/use-mem-store!)

(defn- request [k]
  {:body (ByteArrayInputStream. (.getBytes (wire/json-str {"idempotency_key" k}) StandardCharsets/UTF_8))})

(defdescribe create-retry-identity
  (it "uses one durable session per accepted key even if the first answer is not read"
      (let [store (h/store)
            prefix (str (random-uuid))
            saved (atom [])
            refuse? (volatile! false)]
        (with-redefs-fn
          {#'loop/db-info (constantly store)
           #'state/create-session-cold! (fn [{:keys [channel]}]
                                          (when @refuse?
                                            (throw (ex-info "Create not accepted" {:status 400})))
                                          (let [id (h/store-session! store {:channel channel})]
                                            (swap! saved conj id)
                                            {:id id :channel channel}))
           #'state/publish-session-created! (fn [_ response] response)}
          (fn []
            (doseq [first-answer [:seen :lost :refused :invalid]
                    repeats [1 2 3 4]]
              (let [k (str prefix (name first-answer) repeats)
                    n (count @saved)
                    create (fn [key] (#'sessions/create-session-handler (request key)))
                    witness (pr-str [first-answer repeats])]
                (vreset! refuse? (= :refused first-answer))
                (let [response (create (if (= :invalid first-answer) 0 k))]
                  (vreset! refuse? false)
                  (when-not (= :lost first-answer)
                    (expect (= (if (= :seen first-answer) 201 400) (:status response)) witness)))
                (let [results (mapv (fn [_] (create k)) (range repeats))
                      ids (mapv #(get (wire/parse-json (:body %)) "id") results)
                      other (get (wire/parse-json (:body (create (str k "-new")))) "id")]
                  (expect (= [201] (distinct (map :status results))) witness)
                  (expect (= (+ n 2) (count @saved)) witness)
                  (expect (= [(str (nth @saved n))] (distinct ids)) witness)
                  (expect (= (str (nth @saved (inc n))) other) witness)
                  (expect (every? #(some? (db/db-get-session store %)) (subvec @saved n)) witness)))))))))
