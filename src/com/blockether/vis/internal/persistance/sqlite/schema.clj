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
  (let [[_ sql] (re-find #"(?s)-- BEGIN TURN STATS\n(.*?)-- END TURN STATS" (schema-sql))]
    (when-not sql (throw (IllegalStateException. "Turn stats schema is missing.")))
    (.executeLargeUpdate
      stmt
      (str
        (str/join
          "\n"
          (map #(str "DROP TRIGGER " % ";")
               ["trg_session_turn_stats_refresh" "trg_session_turn_stats_turn_soul_ai"
                "trg_session_turn_stats_turn_soul_ad" "trg_session_turn_stats_turn_soul_au"
                "trg_session_turn_stats_turn_state_ai" "trg_session_turn_stats_turn_state_ad"
                "trg_session_turn_stats_turn_state_au" "trg_session_turn_stats_turn_state_move"
                "trg_session_turn_stats_turn_iteration_ai"
                "trg_session_turn_stats_turn_iteration_ad"
                "trg_session_turn_stats_turn_iteration_au" "trg_session_turn_stats_state_ad"
                "trg_session_turn_stats_state_au" "trg_session_turn_stats_state_move"]))
        "\nDROP TABLE session_turn_stats;\n"
        sql
        "INSERT INTO session_turn_contribution
              (turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at)
            SELECT turn_id, session_soul_id, created_at, position, answer, user_status, latest_turn_at
            FROM session_turn_contribution_source;"))
    (.executeUpdate stmt
                    (str "UPDATE vis_schema SET generation = 28, updated_at = "
                         (System/currentTimeMillis)
                         " WHERE id = 1"))))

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
