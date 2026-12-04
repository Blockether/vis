(ns com.blockether.vis.internal.view.sink-test
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [clojure.java.io :as io]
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

(defdescribe
  page-notes-test
  (it "does not decode notes again until another writer replaces the file"
      (with-records
        (fn []
          (let [read-json json/read-json
                decodes (atom 0)
                file (#'sink/page-notes-file "session")]
            (with-redefs [json/read-json (fn [& args]
                                          (swap! decodes inc)
                                          (apply read-json args))]
              (expect (= [] (sink/page-notes "session")))
              (sink/note-page! "session" {:id "a" :agent-note "first"})
              (reset! decodes 0)
              (dotimes [_ 10] (expect (= ["first"] (mapv :agent-note (sink/page-notes "session")))))
              (expect (zero? @decodes))
              (let [other (io/file (.getParentFile ^java.io.File file) "other.json")]
                (spit other (wire/json-str [{:id "a" :agent-note "other"}]))
                (fs/move other file {:replace-existing true}))
              (expect (= ["other"] (mapv :agent-note (sink/page-notes "session"))))
              (expect (= 1 @decodes))
              (spit file "invalid-json")
              (expect (= [] (sink/page-notes "session")))
              (sink/note-page! "session" {:id "b" :agent-note "fixed"})
              (expect (= ["fixed"] (mapv :agent-note (sink/page-notes "session"))))))))))

(defdescribe
  page-note-updates-test
  (it "keeps the newest notes and serializes concurrent updates in one session"
      (with-records
        (fn []
          (doseq [i (range 10)]
            (sink/note-page! "session" {:id (str i) :agent-note "note"}))
          (expect (= (mapv str (range 2 10)) (mapv :id (sink/page-notes "session"))))
          (let [start (promise)
                write (fn [sid id] (future @start (sink/note-page! sid {:id id :agent-note id})))
                a (write "session" "a")
                b (write "session" "b")
                c (write "other" "c")]
            (deliver start true)
            (doseq [task [a b c]] @task)
            (let [notes (mapv :id (sink/page-notes "session"))]
              (expect (= (mapv str (range 4 10)) (subvec notes 0 6)))
              (expect (= #{"a" "b"} (set (subvec notes 6)))))
            (expect (= ["c"] (mapv :id (sink/page-notes "other")))))))))

(defdescribe
  verdict-test
  (it "reads an archived UTF-8 verdict without opening a forward reader"
      (with-records
        (fn []
          (let [file (sink/view-file "session" "view")
                result {:reason "interrupted" :summary (str "Łódź: " (apply str (repeat 12000 "x")))}
                reader io/reader
                opens (atom 0)]
            (io/make-parents file)
            (spit file (str (apply str (repeat 100000 "x")) "\r\n"))
            (sink/close! file result)
            (sink/archive! file)
            (spit file "{\"kind\":\"archive\"}" :append true)
            (with-redefs [io/reader (fn [& args]
                                      (swap! opens inc)
                                      (apply reader args))]
              (expect (= result (sink/verdict file)))
              (expect (zero? @opens)))))))
  (it "returns no verdict for empty, absent or open records"
      (with-records
        (fn []
          (let [file (sink/view-file "session" "view")]
            (expect (nil? (sink/verdict file)))
            (io/make-parents file)
            (spit file "")
            (expect (nil? (sink/verdict file)))
            (spit file "{\"kind\":\"open\"}\r")
            (expect (nil? (sink/verdict file))))))))
