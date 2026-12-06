(ns com.blockether.vis.tui.golden.tuidiff-shared-activity
  "A paged Activity record for the terminal replay."
  (:require [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.tui.golden.tuidiff :as fixture]))

(defn- add-operation! [store sid aid ctx n]
  (let [inv (event/invocation ctx nil)
        details {:operation :read-record :presenter :generic
                 :activity {:headline (str "Read record " n)}}]
    (db/db-activity-apply! store sid aid (event/start-event ctx inv details))
    (db/db-activity-apply! store sid aid
                          (event/content-event ctx inv details
                                               {"headline" (str "Read record " n)
                                                "summary" (str "Record " n)
                                                "content" [{"type" "text" "text" (str "Record " n)}]}))
    (db/db-activity-apply! store sid aid
                          (event/terminal-event ctx inv (assoc details :outcome :succeeded
                                                         :started-at-ms (System/currentTimeMillis))))))

(defn -main [port root]
  (let [seed @#'fixture/seed!]
    (with-redefs [fixture/seed!
                  (fn [root]
                    (let [project-id (seed root)
                          store (loop/db-info)
                          sid "c55b6250-1526-4b99-88a5-45eb99d89f51"
                          turn-id (db/db-store-session-turn!
                                    store {:parent-session-id sid :user-request "Read the records"})
                          aid (str (random-uuid))
                          ctx (event/context)]
                      (doseq [n (range 1 36)] (add-operation! store sid aid ctx n))
                      (db/db-store-iteration!
                        store {:session-turn-id turn-id :status :done
                               :code "read_records()"
                               :forms [{:tag :observation :src "read_records()"
                                        :activity {:history {:id aid}}}]})
                      (db/db-update-session-turn!
                        store turn-id {:status :done
                                       :content [{:type "prose" :markdown "Records are ready."}]})
                      project-id))]
      (fixture/-main port "groups" root))))
