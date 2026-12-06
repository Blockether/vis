(ns com.blockether.vis.tui.golden.tuidiff-shared-artifact
  "A produced file and a saved picture for the terminal replay."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.tui.golden.tuidiff :as fixture])
  (:import [java.nio.charset StandardCharsets]
           [java.util Base64]))

(defn -main [port root]
  (let [seed @#'fixture/seed!
        pictures (json/read-json (slurp (io/resource "vis-contract/fixtures/app-pictures.json")))
        data (some #(when (= "png" (get % "name")) (get-in % ["picture" "data"]))
                   (get pictures "accepted"))
        note (.encodeToString (Base64/getEncoder)
                              (.getBytes "Produced text.\n" StandardCharsets/UTF_8))]
    (with-redefs [fixture/seed!
                  (fn [root]
                    (let [project-id (seed root)
                          store (loop/db-info)
                          turn-id (db/db-store-session-turn!
                                    store
                                    {:parent-session-id "c55b6250-1526-4b99-88a5-45eb99d89f51"
                                     :user-request "Keep this picture and make a note"
                                     :attachments [{:filename "saved.png"
                                                    :media-type "image/png"
                                                    :base64 data}]})]
                      (db/db-store-iteration!
                        store {:session-turn-id turn-id :status :done
                               :code "write_note()"
                               :attachments [{:filename "note.txt" :kind :file
                                              :media-type "text/plain" :base64 note}]})
                      (db/db-update-session-turn!
                        store turn-id {:status :done
                                       :duration-ms 5
                                       :content [{:type "prose" :markdown "The note is ready."}]})
                      project-id))]
      (fixture/-main port "groups" root))))
