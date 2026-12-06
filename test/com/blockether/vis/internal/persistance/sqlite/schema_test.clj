(ns com.blockether.vis.internal.persistance.sqlite.schema-test
  (:require [babashka.fs :as fs]
            [com.blockether.vis.internal.persistance.core :as db]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc])
  (:import (org.sqlite SQLiteDataSource)))

(defn- datasource [path]
  (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" path))))

(defdescribe fresh-store-test
  (it "creates store.db without opening or changing vis.db"
      (let [dir (fs/create-temp-dir)
            old (fs/file dir "vis.db")]
        (try (spit old "Old store")
             (let [store (db/db-create-connection! (str dir))]
               (try (expect (= (.getCanonicalPath (fs/file dir "store.db")) (:db-file store)))
                    (expect (= "Old store" (slurp old)))
                    (expect (= 2 (:auto_vacuum (jdbc/execute-one! (:datasource store)
                                                                ["PRAGMA auto_vacuum"]))))
                    (finally (db/db-dispose-connection! store))))
             (finally (fs/delete-tree dir)))))
  (it "refuses a store.db hard link to vis.db"
      (let [dir (fs/create-temp-dir)
            old (fs/file dir "vis.db")
            file (fs/file dir "store.db")]
        (try (spit old "Old store")
             (java.nio.file.Files/createLink (.toPath file) (.toPath old))
             (let [error (try (db/db-create-connection! (str dir))
                              (catch clojure.lang.ExceptionInfo e e))]
               (expect (= :persistance/older-schema (:type (ex-data error))))
               (expect (= "Old store" (slurp old))))
             (finally (fs/delete-tree dir)))))
  (it "refuses an older or newer file at the new location without changing it"
      (doseq [[version type] [[26 :persistance/older-schema] [29 :persistance/newer-schema]]]
        (let [dir (fs/create-temp-dir)
              file (fs/file dir "store.db")
              ds (datasource file)]
          (try (jdbc/execute! ds ["CREATE TABLE vis_schema (id INTEGER, generation INTEGER)"])
               (jdbc/execute! ds ["INSERT INTO vis_schema VALUES (1, ?)" version])
               (let [before (fs/read-all-bytes file)
                     error (try (db/db-create-connection! (str dir))
                                (catch clojure.lang.ExceptionInfo e e))]
                 (expect (= type (:type (ex-data error))))
                 (expect (= version (:stored-generation (ex-data error))))
                 (expect (java.util.Arrays/equals ^bytes before ^bytes (fs/read-all-bytes file))))
               (finally (fs/delete-tree dir)))))))
