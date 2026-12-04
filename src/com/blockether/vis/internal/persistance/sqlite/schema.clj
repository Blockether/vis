(ns com.blockether.vis.internal.persistance.sqlite.schema
  "Install the SQLite schema in an empty store. Do not change any other store."
  (:require [clojure.java.io :as io])
  (:import (java.sql Connection Statement)
           (javax.sql DataSource)))

(set! *warn-on-reflection* true)

(def ^:private generation 27)

(defn- number-from
  ^long [^Statement stmt ^String sql]
  (with-open [rows (.executeQuery stmt sql)]
    (if (.next rows) (.getLong rows 1) 0)))

(defn- check-generation!
  [^Statement stmt]
  (let [stored (if (pos? (number-from stmt "SELECT count(*) FROM sqlite_schema WHERE name = 'vis_schema'"))
                 (number-from stmt "SELECT generation FROM vis_schema WHERE id = 1")
                 0)]
    (when-not (= stored generation)
      (let [newer? (> stored (long generation))]
        (throw (ex-info (if newer?
                          "This Vis database is from a newer version. Use a newer Vis."
                          "This Vis database is too old or has no schema version. Use a new store directory.")
                        {:vis/user-error true
                         :type (if newer? :persistance/newer-schema :persistance/older-schema)
                         :stored-generation stored
                         :generation generation}))))))

(defn- install-on-connection!
  [^Connection conn]
  (with-open [stmt (.createStatement conn)]
    ;; SQLite must enable this before the first transaction in a new file.
    (when (zero? (number-from stmt "SELECT count(*) FROM sqlite_schema"))
      (.executeUpdate stmt "PRAGMA auto_vacuum = INCREMENTAL"))
    ;; SQLite serializes the check and DDL across processes.
    (.executeUpdate stmt "BEGIN IMMEDIATE")
    (try (if (zero? (number-from stmt "SELECT count(*) FROM sqlite_schema"))
           (do ;; SQLite JDBC executes the whole script through sqlite3_exec.
               (.executeLargeUpdate stmt (slurp (io/resource "db/sqlite/schema.sql")))
               (.executeUpdate stmt (str "INSERT INTO vis_schema VALUES (1, " generation ", "
                                         (System/currentTimeMillis) ")")))
           (check-generation! stmt))
         (.executeUpdate stmt "COMMIT")
         (catch Throwable error
           (try (.executeUpdate stmt "ROLLBACK")
                (catch Exception rollback (.addSuppressed error rollback)))
           (throw error)))))

(defn install!
  "Create the current schema in an empty store. Refuse any other schema version."
  [connectable]
  (if (instance? Connection connectable)
    (install-on-connection! connectable)
    (with-open [conn (.getConnection ^DataSource connectable)]
      (install-on-connection! conn))))
