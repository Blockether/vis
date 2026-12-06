(ns com.blockether.vis.tui.golden.tuidiff-shared-live
  "A recorded Live View for the terminal reply."
  (:require [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.internal.view.sink :as sink]
            [com.blockether.vis.tui.golden.tuidiff :as fixture])
  (:import [java.nio.file Files]
           [java.util Base64]))

(defn -main [port root]
  (let [seed @#'fixture/seed!]
    (with-redefs [fixture/seed!
                  (fn [root]
                    (let [project-id (seed root)
                          store (loop/db-info)
                          sid "c55b6250-1526-4b99-88a5-45eb99d89f51"
                          turn-id (db/db-store-session-turn!
                                    store {:parent-session-id sid :user-request "Show the ledger"})
                          view {:id (str (random-uuid)) :title "Ledger" :session-id sid
                                :seq 0 :nodes [{:id "status" :type :text :text "Ledger is ready."}]}
                          file (sink/open! view)]
                      (sink/close! file {:reason :done :view view})
                      (db/db-store-iteration!
                        store {:session-turn-id turn-id :status :done
                               :code "show_ledger()"
                               :attachments [{:filename "Ledger.live.ndjson" :kind :file
                                              :media-type "application/vnd.vis.live+ndjson"
                                              :view-id (:id view)
                                              :base64 (.encodeToString (Base64/getEncoder)
                                                                       (Files/readAllBytes (.toPath file)))}]})
                      (db/db-update-session-turn!
                        store turn-id {:status :done
                                       :content [{:type "prose" :markdown "The ledger was recorded."}]})
                      project-id))]
      (fixture/-main port "groups" root))))
