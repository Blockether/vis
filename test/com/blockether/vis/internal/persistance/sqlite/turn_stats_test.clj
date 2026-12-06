(ns com.blockether.vis.internal.persistance.sqlite.turn-stats-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.persistance.sqlite.schema :as schema]
            [com.blockether.vis.internal.storage-codec :as codec]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (com.blockether.vis.store StoreDataSource)
           (java.util Random)
           (java.util.function Function)
           (java.util.zip GZIPInputStream)
           (org.sqlite ProgressHandler SQLiteConfig)))

(set! *warn-on-reflection* true)

(defn- datasource
  ^StoreDataSource [path]
  (doto (StoreDataSource. (doto (SQLiteConfig.) (.enforceForeignKeys true))
                          (reify
                            Function
                              (apply [_ data] (codec/decode data))))
    (.setUrl (str "jdbc:sqlite:" path))))

(defn- sql!
  [db statement & args]
  (jdbc/execute! db (into [statement] args) {:builder-fn rs/as-unqualified-maps}))

(defn- ids [db table] (mapv :id (sql! db (str "SELECT id FROM " table " ORDER BY id"))))

(defn- stats [db] (sql! db "SELECT * FROM session_turn_stats ORDER BY session_soul_id"))

(defn- full-stats
  [db]
  ;; The generation-27 refresh query, grouped for every session.
  (sql!
    db
    "SELECT ss.session_soul_id, COUNT(*) AS turn_count,
             COALESCE(SUM(CASE WHEN ts.request_kind = 'user'
               AND f.status IN ('done', 'error', 'interrupted') THEN 1 ELSE 0 END), 0) AS answer_count,
             json_extract(json_group_array(f.status ORDER BY ts.created_at DESC, ts.position DESC, ts.id)
               FILTER (WHERE ts.request_kind = 'user' AND f.status IS NOT NULL), '$[0]') AS last_status,
             MAX(CASE WHEN f.status <> 'running' THEN (
               SELECT MAX(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id = f.id
             ) END) AS latest_turn_at
           FROM session_state ss
           JOIN session_turn_soul ts ON ts.session_state_id = ss.id
           LEFT JOIN session_turn_state f ON f.session_turn_soul_id = ts.id AND f.version = (
             SELECT MAX(fs.version) FROM session_turn_state fs WHERE fs.session_turn_soul_id = ts.id
           )
           GROUP BY ss.session_soul_id ORDER BY ss.session_soul_id"))

(defn- table-rows
  [db]
  (into
    {}
    (for
      [{:keys [name]}
       (sql!
         db
         "SELECT name FROM pragma_table_list WHERE schema = 'main'
                                      AND type IN ('table', 'virtual', 'shadow')
                                      AND name NOT IN ('sqlite_schema', 'vis_schema',
                                                       'session_turn_stats', 'session_turn_contribution')")]
      [name
       (frequencies (map (fn [row]
                           (update-vals row #(if (bytes? %) (vec %) %)))
                         (sql! db (str "SELECT * FROM " name))))])))

(defn- copy-old-store!
  [path]
  ;; This file uses the unmodified schema at 44077b037. It has two sessions
  ;; with turns, an empty session, a Council turn, and an in-flight retry.
  (with-open [in (GZIPInputStream. (io/input-stream (io/resource
                                                      "resources/fixtures/sqlite/generation-27.db.gz")))]
    (io/copy in (fs/file path))))

(defdescribe
  stats-upgrade-test
  (it "upgrades a generation-27 store in place and retains every source row"
      (let [dir
            (fs/create-temp-dir)

            path
            (fs/file dir "store.db")

            ds
            (datasource path)]

        (try (copy-old-store! path)
             (with-open [conn (.getConnection ds)]
               (let [before (table-rows conn)
                     old-stats (stats conn)]

                 (expect (= [{:generation 27}] (sql! conn "SELECT generation FROM vis_schema")))
                 (expect (= 2 (count old-stats)))
                 (expect (= old-stats (full-stats conn)))
                 (schema/install! conn)
                 (schema/install! conn)
                 (expect (= [{:generation 28}] (sql! conn "SELECT generation FROM vis_schema")))
                 (expect (= before (table-rows conn)))
                 (expect (= old-stats (stats conn)))
                 (expect (empty? (sql! conn "PRAGMA foreign_key_check")))
                 (sql! conn "UPDATE session_turn_state SET status = 'done' WHERE id = 'retry'")
                 (expect (= (full-stats conn) (stats conn)))
                 (expect (not= old-stats (stats conn)))))
             (finally (fs/delete-tree dir))))))

(defn- add-state!
  [db state soul]
  (sql! db "INSERT OR IGNORE INTO session_soul (id, created_at) VALUES (?, 1)" soul)
  (sql! db
        "INSERT INTO workspace (id, repo_id, root, created_at) VALUES (?, 'repo', '/test', 1)"
        state)
  (sql!
    db
    "INSERT INTO session_state (id, workspace_id, session_soul_id, version, created_at)
            VALUES (?, ?, ?, (SELECT COALESCE(MAX(version), 0) + 1 FROM session_state WHERE session_soul_id = ?), 1)"
    state
    state
    soul
    soul))

(defn- add-turn!
  [db id state clock]
  (sql!
    db
    "INSERT INTO session_turn_soul (id, session_state_id, position, created_at)
            VALUES (?, ?, (SELECT COALESCE(MAX(position), 0) + 1 FROM session_turn_soul WHERE session_state_id = ?), ?)"
    id
    state
    state
    clock))

(defn- add-attempt!
  [db id turn clock status]
  (sql!
    db
    "INSERT INTO session_turn_state (id, session_turn_soul_id, version, status, created_at)
            VALUES (?, ?, (SELECT COALESCE(MAX(version), 0) + 1 FROM session_turn_state WHERE session_turn_soul_id = ?), ?, ?)"
    id
    turn
    turn
    status
    clock))

(defn- add-iteration!
  [db id attempt clock]
  (sql!
    db
    "INSERT INTO session_turn_iteration (id, session_turn_state_id, position, status, code, created_at)
            VALUES (?, ?, (SELECT COALESCE(MAX(position), 0) + 1 FROM session_turn_iteration WHERE session_turn_state_id = ?),
              'done', 'pass', ?)"
    id
    attempt
    attempt
    clock))

(defn- pick [^Random rng xs] (when (seq xs) (nth xs (.nextInt rng (count xs)))))

(defn- status [rng] (pick rng ["running" "done" "error" "interrupted"]))

(defn- mutate!
  [db ^Random rng id]
  (let [turn
        (pick rng (ids db "session_turn_soul"))

        attempt
        (pick rng (ids db "session_turn_state"))

        iteration
        (pick rng (ids db "session_turn_iteration"))

        state
        (pick rng (ids db "session_state"))

        clock
        (.nextInt rng 8)]

    (case (.nextInt rng 16)
      (0 1 2)
      (add-turn! db id state clock)

      (3 4 5)
      (when turn (add-attempt! db id turn clock (status rng)))

      (6 7)
      (when attempt (add-iteration! db id attempt clock))

      8
      (when turn
        (sql!
          db
          "UPDATE session_turn_soul SET created_at = ?,
                    request_kind = CASE request_kind WHEN 'user' THEN 'council' ELSE 'user' END,
                    council_entry_id = CASE request_kind WHEN 'user' THEN 1 END WHERE id = ?"
          clock
          turn))

      9
      (when attempt
        (sql! db "UPDATE session_turn_state SET status = ? WHERE id = ?" (status rng) attempt))

      10
      (when attempt
        (sql!
          db
          "UPDATE session_turn_state SET session_turn_soul_id = ?, version = 10000 + ? WHERE id = ?"
          turn
          (Long/parseLong id)
          attempt))

      11
      (when iteration
        (sql! db "UPDATE session_turn_iteration SET created_at = ? WHERE id = ?" clock iteration))

      12
      (when iteration (sql! db "DELETE FROM session_turn_iteration WHERE id = ?" iteration))

      13
      (when attempt (sql! db "DELETE FROM session_turn_state WHERE id = ?" attempt))

      14
      (when turn (sql! db "DELETE FROM session_turn_soul WHERE id = ?" turn))

      15
      (sql! db
            "UPDATE session_state SET session_soul_id = ?, version = 10000 + ? WHERE id = ?"
            (pick rng ["a" "b"])
            (Long/parseLong id)
            state))))

(defdescribe
  incremental-stats-test
  (it
    "matches a full refresh after each change, including moves and cascades"
    (with-open [conn (.getConnection (datasource ":memory:"))]
      (schema/install! conn)
      (add-state! conn "a0" "a")
      (add-state! conn "a1" "a")
      (add-state! conn "b0" "b")
      (sql!
        conn
        "INSERT INTO council_entry (id, author_sid, activation_id, title, content, created_at,
                    idempotency_key, fingerprint) VALUES (1, 'a', 'activation', 'Title', ?, 1, 'key', 'fp')" (codec/encode "Council request"))
      (let [rng (Random. 81)]
        (doseq [i (range 450)]
          (mutate! conn rng (str i))
          (expect (= [i (full-stats conn)] [i (stats conn)]))))
      (sql! conn "DELETE FROM session_state WHERE id = 'a0'")
      (expect (= (full-stats conn) (stats conn)))
      (sql! conn "DELETE FROM session_soul WHERE id = 'a'")
      (expect (= (full-stats conn) (stats conn)))
      (sql! conn "DELETE FROM session_soul WHERE id = 'b'")
      (expect (empty? (stats conn)))
      (expect (empty? (sql! conn "SELECT turn_id FROM session_turn_contribution"))))))

(defn- append-turn!
  [db n]
  (let [id (str n)]
    (add-turn! db id "state" n)
    (add-attempt! db id id n "running")
    (add-iteration! db id id n)
    (sql! db "UPDATE session_turn_state SET status = 'done' WHERE id = ?" id)))

(defn- append-work
  [conn n]
  (let [steps (volatile! 0)]
    (ProgressHandler/setHandler conn
                                1
                                (proxy [ProgressHandler] [] (progress [] (vswap! steps inc) 0)))
    (try (append-turn! conn n) @steps (finally (ProgressHandler/clearHandler conn)))))

(defdescribe stats-work-bound-test
             (it "uses bounded SQLite VM work per turn as the session grows"
                 (with-open [conn (.getConnection (datasource ":memory:"))]
                   (schema/install! conn)
                   (add-state! conn "state" "soul")
                   (jdbc/with-transaction [tx conn]
                                          (run! #(append-turn! tx %) (range 20))
                                          (let [small (append-work tx 20)]
                                            (run! #(append-turn! tx %) (range 21 2000))
                                            (let [large (append-work tx 2000)]
                                              (expect (pos? small))
                                              (expect (< large (* 2 small)))))))))
