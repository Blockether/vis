(ns com.blockether.vis.internal.gateway.state-property-test
  (:require [com.blockether.vis.internal.gateway.event-store :as event-store]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.turn-archive :as archive]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it]]))

(h/use-mem-store!)

(defn- isolated [store sid bindings f]
  (let [registry (atom {})
        queues (atom {})
        restart! (fn [] (reset! registry {}) (reset! queues {}))]
    (with-redefs-fn
      (merge {#'state/registry registry
              #'state/persisted-queues queues
              #'loop/db-info (constantly store)
              #'loop/by-id (fn [id] (when (= sid id) {:id sid}))}
             bindings)
      #(try (f restart!) (finally (#'state/drop-session! sid))))))

(defdescribe queued-turn-recovery
  (it "restores each request and its images once and keeps receipts after lost publication"
      (let [store (h/store)
            sid (str (h/store-session! store {:channel :api}))]
        (doseq [n [1 2 3 4]
                phase [:restart :held-by-live-owner :repeat-restore]
                publication-lost? [false true]]
          (let [ledger (mapv (fn [i]
                               {:turn_id (str (random-uuid)) :session_id sid :status "queued"
                                :request (str "message " i) :queued_at i :deliver "next_iteration"
                                :attachments [{:filename "same.png" :media_type "image/png"
                                               :asset_id (str "asset-" i)}]})
                             (range n))
                tids (mapv :turn_id ledger)
                into-id (str (random-uuid))
                deliver (fn [] (#'state/take-marked-queued! sid into-id 2 (constantly true)))
                live? (volatile! (= :held-by-live-owner phase))
                witness (pr-str [n phase publication-lost?])]
            (isolated store sid
                      {#'journal/stamp-alive? (fn [_] @live?)
                       #'state/restore-on-owner-exit! (fn [_])
                       #'state/drain-next-queued! (fn [& _])
                       #'state/append-event! (fn [& _]
                                               (when publication-lost?
                                                 (throw (ex-info "Publication unavailable" {}))))}
                      (fn [restart!]
                        (#'state/update-session! sid
                          (constantly {:next-seq 0 :turns (zipmap tids ledger) :turn-order tids}))
                        (restart!)
                        (when @live?
                          (expect (zero? (:queued (state/restore-pending-turns!))) witness)
                          (expect (= tids (mapv :turn-id (:turns (db/db-list-pending-turns store)))) witness)
                          (vreset! live? false))
                        (expect (= n (:queued (state/restore-pending-turns!))) witness)
                        (when (= :repeat-restore phase)
                          (expect (zero? (:queued (state/restore-pending-turns!))) witness))
                        (expect (= (mapv (juxt :turn_id :request :attachments) ledger)
                                   (mapv (juxt :queued-turn-id :request :attachments) (deliver)))
                                witness)
                        (expect (nil? (deliver)) witness)
                        (restart!)
                        (expect (empty? (:turns (db/db-list-pending-turns store))) witness)
                        (expect (= (mapv (fn [row] [(:turn_id row) (:request row) "sent" into-id 2]) ledger)
                                   (mapv (fn [tid] (mapv (state/stored-turn sid tid)
                                                          ["turn_id" "request" "status"
                                                           "into_turn_id" "iteration"]))
                                         tids))
                                witness))))))))

(defdescribe mirrored-turn-identity
  (it "shows one turn when live starts are repeated around durable hydration"
      (let [store (h/store)]
        (doseq [order [[:mirror :mirror :read] [:mirror :read :mirror] [:read :mirror :mirror]]
                n [1 2 3]]
          (let [sid (str (h/store-session! store {:channel :api}))
                rows (mapv (fn [i]
                             [(str (db/db-store-session-turn! store {:parent-session-id sid
                                                                    :user-request (str "stored " i)}))
                              (str "mirrored " i)])
                           (range n))
                observed (volatile! false)
                views (fn [] (mapv #(mapv % ["turn_id" "request"]) (state/list-turns sid)))
                check! (fn []
                         (let [actual (views)]
                           (expect (= n (count actual)) (pr-str [order n actual]))
                           (expect (= (if @observed (set rows)
                                         (set (map-indexed (fn [i [id]] [id (str "stored " i)]) rows)))
                                      (set actual))
                                   (pr-str [order n actual]))))]
            (isolated store sid {#'event-store/write-event! identity
                                 #'event-store/discard-replaced! (fn [& _])}
                      (fn [_]
                        (#'state/update-session! sid (constantly (#'state/fresh-entry sid)))
                        (doseq [step order]
                          (when (= :mirror step)
                            (doseq [[id request] rows]
                              (state/ingest-mirrored-event! sid false
                                {"type" "turn.started" "turn_id" id "request" request}))
                            (vreset! observed true))
                          (check!)))))))))

(defdescribe parked-turn-claim
  (it "resumes only the original eligible turn, or interrupts it after a newer durable turn"
      (let [store (h/store)]
        (doseq [relation [:none :older :newer :unrelated]
                expired? [false true]
                repeats [2 3 4]]
          (let [sid (str (h/store-session! store {:channel :api}))
                add-turn (fn [s request]
                           (str (db/db-store-session-turn! store {:parent-session-id s
                                                                  :user-request request})))
                _ (when (= :older relation) (add-turn sid "older"))
                tid (add-turn sid "parked")
                _ (case relation
                    :newer (add-turn sid "later")
                    :unrelated (add-turn (str (h/store-session! store {:channel :api})) "unrelated")
                    nil)
                launches (atom [])
                owner {:owner_pid 1 :owner_started_at 1}
                expected-resume? (and (not expired?) (not= :newer relation))
                witness (pr-str [relation expired? repeats])]
            (db/db-store-parked-turn!
              store sid {:turn-id tid :payload {:turn {:request "parked" :started_at (if expired? 0 100)}
                                               :launch {:request "parked" :engine-opts {}}
                                               :clean? true}} owner)
            (isolated store sid
                      {#'state/turn-resume-limit-ms (constantly 100)
                       #'util/now-ms (fn ^long [] 150)
                       #'journal/stamp-alive? (constantly false)
                       #'state/launch-turn-worker! (fn [s t request _] (swap! launches conj [s t request]))}
                      (fn [_]
                        (dotimes [_ repeats] (state/restore-pending-turns! owner))
                        (expect (= (if expected-resume? [[sid tid "parked"]] []) @launches) witness)
                        (expect (= (if (= :newer relation) :interrupted :running)
                                   (:status (db/db-read-session-turn store sid tid))) witness)
                        (db/db-delete-pending-turn! store tid))))))))

(defdescribe turn-owner-release
  (it "does not release a replacement when an earlier completion arrives late"
      (let [store (h/store)
            sid (str (h/store-session! store {:channel :api}))]
        (doseq [change [:none :same-id :new-id]
                status ["failed" "cancelled" "completed"]
                repeats [1 2]]
          (let [original "first"
                replacement (if (= :new-id change) "second" original)
                before (cancellation/cancellation-token)
                after (cancellation/cancellation-token)
                active (fn [tid token] {:turn_id tid :session_id sid :status "running" :cancel-token token})
                write! (fn [tid token]
                         (#'state/update-session! sid
                           (fn [entry]
                             (-> entry
                                 (assoc :current-turn tid)
                                 (assoc-in [:turns tid] (active tid token))))))
                replace-once? (volatile! (not= :none change))
                witness (pr-str [change status repeats])]
            (isolated store sid
                      {#'archive/write! (fn [_]
                                         (when @replace-once?
                                           (vreset! replace-once? false)
                                           (write! replacement after))
                                         nil)}
                      (fn [_]
                        (write! original before)
                        (dotimes [_ (if (= :same-id change) 1 repeats)]
                          (#'state/archive-terminal-turn! sid original {:status status}))
                        (let [entry (#'state/session-entry sid)]
                          (when-not (= :none change)
                            (expect (= replacement (:current-turn entry)) witness)
                            (expect (identical? after (get-in entry [:turns replacement :cancel-token])) witness)
                            (#'state/archive-terminal-turn! sid replacement {:status status}))
                          (expect (nil? (:current-turn (#'state/session-entry sid))) witness)))))))))
