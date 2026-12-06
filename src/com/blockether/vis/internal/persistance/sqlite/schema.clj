(ns com.blockether.vis.internal.persistance.sqlite.schema
  "Install the current SQLite schema or upgrade a generation-27 store in place.
   Refuse all other schema versions."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.sql Connection Statement)
           (javax.sql DataSource)))

(set! *warn-on-reflection* true)

(def ^:private generation 28)

(defn- number-from
  ^long [^Statement stmt ^String sql]
  (with-open [rows (.executeQuery stmt sql)]
    (if (.next rows) (.getLong rows 1) 0)))

(defn- stored-generation
  ^long [^Statement stmt]
  (if (pos? (number-from stmt "SELECT count(*) FROM sqlite_schema WHERE name = 'vis_schema'"))
    (number-from stmt "SELECT generation FROM vis_schema WHERE id = 1")
    0))

(defn- refuse-generation!
  [^long stored]
  (let [newer? (> stored (long generation))]
    (throw (ex-info
             (if newer?
               "This Vis database is from a newer version. Use a newer Vis."
               "This Vis database is too old or has no schema version. Use a new store directory.")
             {:vis/user-error true
              :type (if newer? :persistance/newer-schema :persistance/older-schema)
              :stored-generation stored
              :generation generation}))))

(defn- schema-sql [] (slurp (io/resource "db/sqlite/schema.sql")))

(defn- upgrade-turn-stats!
  [^Statement stmt]
  (let [[_ ddl]
        (re-find #"(?ms)^-- BEGIN TURN STATS\r?\n(.*?)^-- END TURN STATS\r?$" (schema-sql))

        template
        (slurp (io/resource "db/sqlite/turn-stats-upgrade.sql"))

        parts
        (str/split template #"(?m)^-- INSERT TURN STATS DDL\r?$" -1)]

    (when-not (and ddl (= 2 (count parts)))
      (throw (IllegalStateException. "Turn stats upgrade SQL is incomplete.")))
    (.executeLargeUpdate stmt (str (first parts) ddl (second parts)))))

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
             (.executeLargeUpdate stmt (schema-sql))
             (.executeUpdate stmt
                             (str "INSERT INTO vis_schema VALUES (1, "
                                  generation
                                  ", "
                                  (System/currentTimeMillis)
                                  ")")))
           (let [stored (stored-generation stmt)]
             (cond (= stored generation) nil
                   (= stored 27) (upgrade-turn-stats! stmt)
                   :else (refuse-generation! stored))))
         (.executeUpdate stmt "COMMIT")
         (catch Throwable error
           (try (.executeUpdate stmt "ROLLBACK")
                (catch Exception rollback (.addSuppressed error rollback)))
           (throw error)))))

(defn install!
  "Create the current schema or upgrade generation 27. Refuse other versions."
  [connectable]
  (if (instance? Connection connectable)
    (install-on-connection! connectable)
    (with-open [conn (.getConnection ^DataSource connectable)]
      (install-on-connection! conn))))
