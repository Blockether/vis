(ns com.blockether.vis.internal.gateway.activity-property-test
  (:require [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [lazytest.core :refer [defdescribe expect it]]))

(h/use-mem-store!)

(defn- save! [store sid aid ctx n]
  (let [inv (event/invocation ctx nil)
        details {:operation :read-record :presenter :generic :activity {:headline "Read record"}}
        text (str "Record " n " " (.repeat "界" (int (+ 500 (mod n 3)))))
        apply! #(db/db-activity-apply! store sid aid %)]
    (apply! (event/start-event ctx inv details))
    (apply! (event/content-event ctx inv details
                                 {"headline" "Read record" "summary" (str n)
                                  "content" [{"type" "text" "text" text}]}))
    (apply! (event/terminal-event ctx inv (assoc details :outcome :succeeded :started-at-ms 0)))
    [(:invocation-id inv) text]))

(defn- read-all [store sid aid limit q max-rows]
  (loop [after 0 rows []]
    (let [page (db/db-activity-page store sid aid {:after after :limit limit :q q})
          witness (pr-str {:after after :limit limit :query q})
          added (:rows page)
          next-after (get-in page [:history :next-after])]
      (expect (contract/valid-projection? page) witness)
      (expect (<= (count added) limit) witness)
      (if next-after
        (do (expect (and (< after next-after) (seq added) (< (count rows) max-rows)) witness)
            (recur next-after (into rows added)))
        (into rows added)))))

(defdescribe saved-activity-pages
  (it "gives the same ordered records and full detail for each legal page split"
      (let [store (h/store)
            sid (h/store-session! store {})
            aid (str (random-uuid))
            ctx (event/context)
            n (+ 2 contract/page-row-limit)
            ledger (mapv #(save! store sid aid ctx %) (range n))
            output (fn [rows] (mapv (fn [row] [(:id row) (get-in row [:presentation "content" 0 "text"])]) rows))]
        (doseq [limit [3 8 (dec contract/page-row-limit) contract/page-row-limit]]
          (expect (= ledger (output (read-all store sid aid limit nil n))) (str "limit " limit)))
        (doseq [i [0 (dec contract/page-row-limit) (dec n)]]
          (expect (= [(nth ledger i)]
                     (output (read-all store sid aid 3 (str "Record " i " ") n)))
                  (str "record " i))))))
