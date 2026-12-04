(ns com.blockether.vis.internal.view.sink-test
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.view.sink :as sink]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- with-records
  "Run `f` with its own view records."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "vis-view-sink-"})]
    (try (with-redefs-fn {#'sink/views-dir (constantly (fs/file dir))} f)
         (finally (fs/delete-tree dir)))))

(defdescribe
  app-index-test
  (it "keeps one ordered snapshot and picks up local and external writes"
      (with-records
        (fn []
          (let [a {:view-id "a" :extension "ext" :key "main"}
                b (assoc a :view-id "b")
                file (sink/index-app! "session" a)
                read-json json/read-json
                decodes (atom 0)]
            (with-redefs [json/read-json (fn [& args]
                                          (swap! decodes inc)
                                          (apply read-json args))]
              (dotimes [_ 1000]
                (spit file (str (wire/json-str a) "\n") :append true))
              (spit file "not-json\n" :append true)
              (sink/app-index "session")
              (reset! decodes 0)
              (expect (= ["a"] (:ids (sink/app-index "session"))))
              (expect (zero? @decodes))
              (sink/index-app! "session" b)
              (sink/index-app! "session" (assoc a :hooks [["reload" "owner"]]))
              (let [snapshot (sink/app-index "session")]
                (expect (= ["a" "b"] (:ids snapshot)))
                (expect (= [["reload" "owner"]] (get-in snapshot [:rows "a" :hooks])))
                (expect (= "a" (get-in snapshot [:latest ["ext" "main"] :view-id])))
                (expect (<= @decodes 2)))
              (spit file (str (wire/json-str b) "\n") :append true)
              (expect (= "b" (get-in (sink/app-index "session") [:latest ["ext" "main"] :view-id])))
              (spit file "{broken" :append true)
              (sink/app-index "session")
              (sink/index-app! "session" (assoc a :view-id "lost-tail"))
              (expect (= ["a" "b"] (:ids (sink/app-index "session"))))))))))
