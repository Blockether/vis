(ns com.blockether.vis.internal.persistance.sqlite.migration-snake-test
  "Single-migration + snake-schema guard: exactly ONE Flyway migration (V1)
   ships, and its DDL is fully canonical — snake_case identifiers only, no
   kebab, no `?`, and the cross-channel `project` table carries NO channel
   column. Plus the RETIRED-column pass, which strips what an older V1 left
   behind in a store that already exists."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.migration :as migration]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private migration-dir "db/sqlite/migration")

(defn- migration-files
  []
  (let [url (io/resource migration-dir)]
    (->> (file-seq (io/file url))
         (filter #(.isFile ^java.io.File %))
         (map #(.getName ^java.io.File %))
         (filter #(str/ends-with? % ".sql"))
         sort
         vec)))

(defn- v1-sql [] (slurp (io/resource (str migration-dir "/V1__schema.sql"))))

(defdescribe shipped-migrations-test
             (it "exactly one canonical migration ships — V1, with no V2+ leftovers"
                 (expect (= ["V1__schema.sql"] (migration-files)))))

(defdescribe
  additive-foreign-key-columns-test
  ;; #190: SQLite permits nullable REFERENCES columns with a NULL default.
  (it "accepts implicit and explicit NULL defaults without weakening other restrictions"
      (doseq [sql ["reply_entry_id INTEGER REFERENCES council_entry(id)"
                   "reply_to INTEGER DEFAULT NULL REFERENCES council_entry(id)"
                   "reply_entry_id integer references council_entry(id) default null"
                   "reply_required INTEGER NOT NULL DEFAULT 0"]]
        (expect (#'migration/addable-column? {:sql sql}))))
  (it "rejects keys, required references and non-NULL foreign-key defaults"
      (doseq [sql ["id INTEGER PRIMARY KEY" "id INTEGER UNIQUE" "content TEXT NOT NULL"
                   "reply_entry_id INTEGER NOT NULL REFERENCES council_entry(id)"
                   "reply_entry_id INTEGER NOT NULL DEFAULT NULL REFERENCES council_entry(id)"
                   "reply_entry_id INTEGER REFERENCES council_entry(id) DEFAULT 1"
                   "reply_entry_id INTEGER REFERENCES council_entry(id) DEFAULT 'NULL'"
                   "reply_entry_id INTEGER REFERENCES council_entry(id) DEFAULT NULLIF(1, 1)"]]
        (expect (not (#'migration/addable-column? {:sql sql}))))))

(defn- temp-ds
  "A file-backed store nobody else shares, with the file to delete afterwards."
  []
  (let [f (java.io.File/createTempFile "vis-retired-column-" ".db")]
    (.delete f)
    [f (doto (org.sqlite.SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (.getAbsolutePath f))))]))

(defn- exec!
  [^javax.sql.DataSource ds ^String sql]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)]

    (.executeUpdate st sql)))

(defn- columns-of
  [^javax.sql.DataSource ds ^String table]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)

              rs
              (.executeQuery st (str "PRAGMA table_info(" table ")"))]

    (loop [acc #{}]
      (if (.next rs) (recur (conj acc (str/lower-case (.getString rs "name")))) acc))))

(defn- row-count
  [^javax.sql.DataSource ds ^String table]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)

              rs
              (.executeQuery st (str "SELECT count(*) FROM " table))]

    (when (.next rs) (.getLong rs 1))))

(defn- master-sql
  "`name -> DDL` for every object in the store's schema."
  [^javax.sql.DataSource ds]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)

              rs
              (.executeQuery st "SELECT name, sql FROM sqlite_master WHERE sql IS NOT NULL")]

    (loop [acc {}]
      (if (.next rs) (recur (assoc acc (.getString rs "name") (.getString rs "sql"))) acc))))

(defn- fts-count
  [^javax.sql.DataSource ds ^String term]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)

              rs
              (.executeQuery st
                             (str "SELECT count(*) FROM transcript_reply_fts"
                                  " WHERE transcript_reply_fts MATCH '"
                                  term
                                  "'"))]

    (when (.next rs) (.getLong rs 1))))

(defn- legacy-reply-fts
  "The reply index as the RETIRED V1 shipped it: `column` is a third indexed
   field and all three sync triggers read it. This is what makes SQLite refuse
   `DROP COLUMN` on a store that already exists — the reason the retired column
   used to survive every open."
  [^String column]
  ["DROP TRIGGER trg_transcript_reply_fts_ai" "DROP TRIGGER trg_transcript_reply_fts_au"
   "DROP TRIGGER trg_transcript_reply_fts_ad" "DROP TABLE transcript_reply_fts"
   (str "CREATE VIRTUAL TABLE transcript_reply_fts USING fts5("
        "llm_assistant_prose, llm_thinking, " column
        ", " "content='session_turn_iteration', content_rowid='rowid', tokenize='unicode61')")
   (str "CREATE TRIGGER trg_transcript_reply_fts_ai AFTER INSERT ON session_turn_iteration BEGIN"
        " INSERT INTO transcript_reply_fts(rowid, llm_assistant_prose, llm_thinking, "
        column
        ")"
        " VALUES (new.rowid, new.llm_assistant_prose, new.llm_thinking, new."
        column
        "); END")
   (str "CREATE TRIGGER trg_transcript_reply_fts_ad AFTER DELETE ON session_turn_iteration BEGIN"
        " INSERT INTO transcript_reply_fts(transcript_reply_fts, rowid, llm_assistant_prose,"
        " llm_thinking, "
        column
        ")"
        " VALUES ('delete', old.rowid, old.llm_assistant_prose, old.llm_thinking, old."
        column
        "); END")
   (str "CREATE TRIGGER trg_transcript_reply_fts_au AFTER UPDATE ON session_turn_iteration BEGIN"
        " INSERT INTO transcript_reply_fts(transcript_reply_fts, rowid, llm_assistant_prose,"
        " llm_thinking, "
        column
        ")"
        " VALUES ('delete', old.rowid, old.llm_assistant_prose, old.llm_thinking, old."
        column
        ");"
        " INSERT INTO transcript_reply_fts(rowid, llm_assistant_prose, llm_thinking, "
        column
        ")"
        " VALUES (new.rowid, new.llm_assistant_prose, new.llm_thinking, new."
        column
        "); END")])

(defn- scalar
  [^javax.sql.DataSource ds ^String sql]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)

              rs
              (.executeQuery st sql)]

    (when (.next rs) (.getString rs 1))))

;; Regression: `llm_assistant_message` shipped in V1 and was then retired, but a
;; store CREATED by the older V1 kept the column — and 471 MB of raw provider
;; envelopes in it — because one canonical migration cannot alter a database
;; that already exists. The first retirement pass then dropped nothing at all on
;; a real store: SQLite refuses DROP COLUMN while the old FTS triggers read it,
;; and the best-effort catch swallowed the refusal.
(defdescribe
  retired-column-test
  (it
    "drops a retired column an existing store still carries, keeping its rows"
    (let [[^java.io.File file ds]
          (temp-ds)

          [table column]
          (first @#'migration/retired-columns)]

      (try (migration/migrate! ds [migration-dir])
           ;; the shape an older V1 left behind
           (exec! ds (str "ALTER TABLE " table " ADD COLUMN " column " TEXT"))
           (doseq [stmt (legacy-reply-fts column)]
             (exec! ds stmt))
           (exec! ds
                  (str "INSERT INTO "
                       table
                       " (id, session_turn_state_id, position, status, code, created_at,"
                       " llm_assistant_prose, " column
                       ") VALUES ('i1', 't1', 1, 'done', 'print(1)', 1, 'canary prose',"
                       " 'envelope')"))
           (expect (contains? (columns-of ds table) (str/lower-case column)))
           (migration/migrate! ds [migration-dir])
           (expect (not (contains? (columns-of ds table) (str/lower-case column))))
           ;; the table REWRITE keeps every row and every other column
           (expect (= 1 (row-count ds table)))
           (expect (contains? (columns-of ds table) "llm_thinking"))
           ;; the index and its triggers come back CANONICAL: recreated from the
           ;; shipped SQL, so nothing in the schema still names the retired column
           (let [ddl (master-sql ds)]
             (expect (every? ddl
                             ["transcript_reply_fts" "trg_transcript_reply_fts_ai"
                              "trg_transcript_reply_fts_ad" "trg_transcript_reply_fts_au"]))
             (expect (not-any? #(str/includes? % column) (vals ddl))))
           ;; rebuilt, so a row stored before the retirement is still findable,
           ;; and the recreated triggers keep feeding the index
           (expect (= 1 (fts-count ds "canary")))
           (exec! ds (str "UPDATE " table " SET llm_assistant_prose = 'kestrel' WHERE id = 'i1'"))
           (expect (= 1 (fts-count ds "kestrel")))
           (finally (.delete file)))))
  (it "drops the opening clock from a session soul, keeping the session"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             ;; the shape a V1 with the opening clock left behind
             (exec! ds "ALTER TABLE session_soul ADD COLUMN last_opened_at INTEGER")
             (exec!
               ds
               "INSERT INTO session_soul (id, created_at, last_opened_at) VALUES ('s1', 1, 5000)")
             (expect (contains? (columns-of ds "session_soul") "last_opened_at"))
             (migration/migrate! ds [migration-dir])
             (expect (not (contains? (columns-of ds "session_soul") "last_opened_at")))
             (expect (= 1 (row-count ds "session_soul")))
             (finally (.delete file)))))
  (it "drops the stored system prompt from a session state, keeping the state"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             ;; the shape a V1 with the stored system prompt left behind
             (exec! ds "ALTER TABLE session_state ADD COLUMN system_prompt TEXT")
             (exec! ds
                    (str "INSERT INTO session_state (id, session_soul_id, workspace_id, title,"
                         " version, system_prompt, created_at)"
                         " VALUES ('st1', 's1', 'w1', 'Kept', 0, 'old prompt', 1)"))
             (migration/migrate! ds [migration-dir])
             (expect (not (contains? (columns-of ds "session_state") "system_prompt")))
             (expect (= "Kept" (scalar ds "SELECT title FROM session_state WHERE id = 'st1'")))
             (finally (.delete file))))))

(defdescribe
  shared-store-retirement-test
  ;; #455: a newer Vis migrated the store under a running older gateway. It dropped
  ;; `session_state.system_prompt`, every turn of the older gateway then failed with
  ;; `no such column`, and its restart added the column back without the values.
  (it "keeps a retired column and its values while another process has the store open"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             ;; Generation 26 uses JSON but does not have the latest schema.
             (exec! ds "UPDATE vis_schema SET generation = 26")
             (exec! ds "ALTER TABLE session_state ADD COLUMN system_prompt TEXT")
             (exec! ds
                    (str "INSERT INTO session_state (id, session_soul_id, workspace_id, title,"
                         " version, system_prompt, created_at)"
                         " VALUES ('st1', 's1', 'w1', 'Kept', 0, 'old prompt', 1)"))
             (migration/migrate! ds [migration-dir] {:shared? true})
             (expect (= "old prompt" (scalar ds "SELECT system_prompt FROM session_state")))
             (expect (= "26" (scalar ds "SELECT generation FROM vis_schema")))
             ;; the next open that has the store alone retires it
             (migration/migrate! ds [migration-dir])
             (expect (not (contains? (columns-of ds "session_state") "system_prompt")))
             (expect (= (str @#'migration/schema-generation)
                        (scalar ds "SELECT generation FROM vis_schema")))
             (finally (.delete file)))))
  (it "refuses a store that a newer Vis migrated, and changes nothing in it"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             (exec! ds "UPDATE vis_schema SET generation = generation + 1")
             (let [generation (scalar ds "SELECT generation FROM vis_schema")
                   error (try (migration/migrate! ds [migration-dir]) nil (catch Exception e e))]

               (expect (= :persistance/newer-schema (:type (ex-data error))))
               (expect (str/includes? (ex-message error) "migrated by a newer Vis"))
               (expect (= generation (scalar ds "SELECT generation FROM vis_schema"))))
             (finally (.delete file)))))
  (it "names the newer Vis when a query meets a column it removed"
      (let [[^java.io.File file ds]
            (temp-ds)

            query
            #(try (sqlite/query! {:datasource ds} {:select [:system_prompt] :from :session_state})
                  nil
                  (catch Exception e e))]

        (try (migration/migrate! ds [migration-dir])
             ;; the same store generation: the plain SQLite error stays
             (expect (instance? java.sql.SQLException (query)))
             (exec! ds "UPDATE vis_schema SET generation = generation + 1")
             (let [error (query)]
               (expect (str/includes? (ex-message error) "migrated by a newer Vis"))
               (expect (instance? java.sql.SQLException (ex-cause error))))
             (finally (.delete file))))))

(defdescribe
  retired-council-kind-test
  (it "drops the Council message kind and keeps an old automatic complaint as a host entry"
      ;; User decision: Council messages have no kind, and Vis never publishes a complaint.
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             ;; the shape a V1 with message kinds and automatic complaints left behind
             (exec! ds "DROP TABLE council_entry")
             (exec! ds
                    (str "CREATE TABLE council_entry (id INTEGER PRIMARY KEY AUTOINCREMENT, "
                         "group_id TEXT, author_sid TEXT NOT NULL, activation_id TEXT NOT NULL, "
                         "source TEXT NOT NULL DEFAULT 'host' "
                         "CHECK (source IN ('host', 'sdk', 'autocomplain')), "
                         "kind TEXT NOT NULL DEFAULT 'informational' "
                         "CHECK (kind IN ('complain', 'coordination', 'informational')), "
                         "source_ref BLOB, thread_id INTEGER REFERENCES council_entry(id), "
                         "reply_required INTEGER NOT NULL DEFAULT 0, "
                         "reply_to INTEGER REFERENCES council_entry(id), title TEXT, "
                         "content TEXT NOT NULL, created_at INTEGER NOT NULL, "
                         "idempotency_key TEXT NOT NULL, fingerprint TEXT NOT NULL, "
                         "UNIQUE (author_sid, idempotency_key))"))
             (exec! ds
                    (str
                      "INSERT INTO council_entry (author_sid, activation_id, source, kind, title, "
                      "content, created_at, idempotency_key, fingerprint) VALUES ('s1', 'a1', "
                      "'autocomplain', 'complain', 'Failure', 'Python execution failed', 1, "
                      "'k1', 'f1')"))
             (migration/migrate! ds [migration-dir])
             (expect (not (contains? (columns-of ds "council_entry") "kind")))
             (expect (= 1 (row-count ds "council_entry")))
             (expect (= "host" (scalar ds "SELECT source FROM council_entry")))
             (expect (not (str/includes? (get (master-sql ds) "council_entry") "autocomplain")))
             (finally (.delete file))))))

(def ^:private draft-workspace-ddl
  "The `workspace` table of a V1 that still had drafts."
  (str "CREATE TABLE workspace (id TEXT PRIMARY KEY NOT NULL, repo_id TEXT NOT NULL, "
       "repo_root TEXT NOT NULL, root TEXT NOT NULL, "
       "state TEXT NOT NULL DEFAULT 'active' CHECK (state IN ('active', 'discarded')), "
       "fork_ms INTEGER, label TEXT, last_focused_at_ms INTEGER, filesystem_roots TEXT, "
       "workspace_kind TEXT NOT NULL DEFAULT 'trunk' "
       "CHECK (workspace_kind IN ('trunk', 'draft', 'checkpoint')), "
       "workspace_backend TEXT NOT NULL DEFAULT 'live', workspace_mechanism TEXT, "
       "parent_workspace_id TEXT REFERENCES workspace(id) ON DELETE RESTRICT, "
       "apply_fork_ms INTEGER, created_at INTEGER NOT NULL, discarded_at INTEGER)"))

(defn- draft-store!
  "Give `ds` the workspace table of a V1 with drafts: a checkout row, a draft of it
   and a discarded draft."
  [ds]
  (exec! ds "DROP TABLE workspace")
  (exec! ds draft-workspace-ddl)
  (exec! ds "CREATE INDEX idx_workspace_repo_state ON workspace(repo_id, state)")
  (exec! ds "CREATE INDEX idx_workspace_parent ON workspace(parent_workspace_id)")
  (exec! ds
         (str "INSERT INTO workspace (id, repo_id, repo_root, root, created_at)"
              " VALUES ('w1', 'r1', '/code/app', '/code/app', 1)"))
  (exec! ds
         (str "INSERT INTO workspace (id, repo_id, repo_root, root, fork_ms, label,"
              " filesystem_roots, workspace_kind, workspace_backend, workspace_mechanism,"
              " parent_workspace_id, apply_fork_ms, created_at)"
              " VALUES ('w2', 'r1', '/code/app', '/home/u/.vis/drafts/r1/fix', 5, 'fix', '[]',"
              " 'draft', 'worktree', 'worktree', 'w1', 6, 2)"))
  (exec! ds
         (str "INSERT INTO workspace (id, repo_id, repo_root, root, state, fork_ms,"
              " workspace_kind, workspace_backend, parent_workspace_id, created_at, discarded_at)"
              " VALUES ('w3', 'r1', '/code/app', '/home/u/.vis/drafts/r1/old', 'discarded', 3,"
              " 'draft', 'rift', 'w1', 3, 4)")))

(defdescribe
  retired-draft-workspace-test
  ;; User decision: Vis has no drafts. A session that worked in a draft works in the
  ;; checkout again, and the draft directory stays on disk.
  (it "returns each draft workspace to its checkout and drops the draft columns"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             (draft-store! ds)
             (exec! ds "DELETE FROM vis_schema")
             (migration/migrate! ds [migration-dir])
             (expect (= #{"id" "repo_id" "root" "state" "label" "last_focused_at_ms" "created_at"
                          "discarded_at"}
                        (columns-of ds "workspace")))
             (expect (= 3 (row-count ds "workspace")))
             (expect (= "3" (scalar ds "SELECT count(*) FROM workspace WHERE root = '/code/app'")))
             (expect (= "fix" (scalar ds "SELECT label FROM workspace WHERE id = 'w2'")))
             (expect (= "discarded" (scalar ds "SELECT state FROM workspace WHERE id = 'w3'")))
             (expect (not (str/includes? (str (master-sql ds)) "idx_workspace_parent")))
             (finally (.delete file)))))
  (it "keeps the draft columns while another process has the store open"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             (draft-store! ds)
             (migration/migrate! ds [migration-dir] {:shared? true})
             (expect (contains? (columns-of ds "workspace") "repo_root"))
             (expect (= "/home/u/.vis/drafts/r1/fix"
                        (scalar ds "SELECT root FROM workspace WHERE id = 'w2'")))
             ;; this Vis still makes a workspace in that store
             (expect (= "/code/new"
                        (:root (sqlite/db-workspace-insert! {:datasource ds}
                                                            {:repo-id "r2" :root "/code/new"}))))
             (expect (= "/code/new"
                        (scalar ds "SELECT repo_root FROM workspace WHERE repo_id = 'r2'")))
             ;; the next open that has the store alone returns the draft to its checkout
             (migration/migrate! ds [migration-dir])
             (expect (not (contains? (columns-of ds "workspace") "repo_root")))
             (expect (= "/code/app" (scalar ds "SELECT root FROM workspace WHERE id = 'w2'")))
             (expect (= "/code/new" (scalar ds "SELECT root FROM workspace WHERE repo_id = 'r2'")))
             (finally (.delete file))))))

(defdescribe
  attachment-reference-reopen-test
  (it "adds the composer reference column to an existing store without losing attachments"
      (let [[^java.io.File file ds] (temp-ds)]
        (try (migration/migrate! ds [migration-dir])
             ;; Reproduce the schema shipped before composer references were stored.
             (exec! ds "ALTER TABLE session_attachment DROP COLUMN reference")
             (exec! ds
                    (str "INSERT INTO session_attachment"
                         " (id, session_turn_soul_id, position, media_type, filename,"
                         " size_bytes, bytes, created_at)"
                         " VALUES ('a1', 't1', 0, 'image/png', 'shot.png', 3, X'010203', 1)"))
             (migration/migrate! ds [migration-dir])
             (expect (contains? (columns-of ds "session_attachment") "reference"))
             (expect (= 1 (row-count ds "session_attachment")))
             (expect (nil? (scalar ds "SELECT reference FROM session_attachment WHERE id = 'a1'")))
             (exec! ds "UPDATE session_attachment SET reference = '[IMAGE #7]' WHERE id = 'a1'")
             (migration/migrate! ds [migration-dir])
             (expect (= "[IMAGE #7]"
                        (scalar ds "SELECT reference FROM session_attachment WHERE id = 'a1'")))
             (expect (= "shot.png"
                        (scalar ds "SELECT filename FROM session_attachment WHERE id = 'a1'")))
             (expect (= "010203"
                        (scalar ds "SELECT hex(bytes) FROM session_attachment WHERE id = 'a1'")))
             (finally (.delete file))))))

(defn- refused
  "The exception `sql` raised, or nil when the store accepted it."
  [^javax.sql.DataSource ds ^String sql]
  (try (exec! ds sql) nil (catch Exception e e)))

(defn- iteration-row
  "One iteration carrying `continuity`, with only the columns V1 makes NOT NULL."
  [^String id ^long position ^String continuity]
  (str "INSERT INTO session_turn_iteration"
       " (id, session_turn_state_id, position, status, code, created_at,"
       " prompt_cache_continuity)"
       " VALUES ('"
       id
       "', 't1', "
       position
       ", 'done', 'print(1)', 1, '"
       continuity
       "')"))

;; Regression: `prompt_cache_continuity` gained a `cache-context-changed` case in
;; its CHECK, but a store created by the older canonical V1 kept the narrower
;; constraint — the additive pass only ever adds a column that is MISSING, and
;; this one was present. The first iteration recorded with the new value died
;; with SQLITE_CONSTRAINT_CHECK, and the whole turn failed with it.
(defdescribe
  drifted-column-test
  (it
    "realigns a column whose canonical definition changed, keeping its values"
    (let [[^java.io.File file ds]
          (temp-ds)

          table
          "session_turn_iteration"

          column
          "prompt_cache_continuity"]

      (try (migration/migrate! ds [migration-dir])
           ;; the shape an older V1 left behind: the same column, narrower CHECK
           (exec! ds (str "ALTER TABLE " table " DROP COLUMN " column))
           (exec! ds
                  (str "ALTER TABLE "
                       table
                       " ADD COLUMN "
                       column
                       " TEXT CHECK ( "
                       column
                       " IS NULL OR "
                       column
                       " IN ('initial', 'append-only', 'rewrite', 'expired') )"))
           (exec! ds (iteration-row "i1" 1 "expired"))
           (expect (some? (refused ds (iteration-row "i2" 2 "cache-context-changed"))))
           (migration/migrate! ds [migration-dir])
           ;; the value the shipped V1 allows is now writable, and the store kept
           ;; every row it already held
           (expect (nil? (refused ds (iteration-row "i2" 2 "cache-context-changed"))))
           (expect (= 2 (row-count ds table)))
           (expect (= "expired"
                      (scalar ds (str "SELECT " column " FROM " table " WHERE id = 'i1'"))))
           (expect (not (contains? (columns-of ds table) (str column "_vis_superseded"))))
           (finally (.delete file))))))

(defn- agent-row
  "One managed-agent row with only the columns V1 makes NOT NULL."
  [^String id ^long budget]
  (str "INSERT INTO session_agent"
       " (session_id, parent_id, leader_id, team_id, task, depth, iteration_budget,"
       " inherited_turns, spawn_key, spawn_fingerprint, checkpoint, created_at)"
       " VALUES ('"
       id
       "', 'p', 'p', 't', 'Check', 1, "
       budget
       ", 0, '"
       id
       "', 'f', x'00', 1)"))

;; Regression: the subagent iteration budget limit rose from 200 to 600. The column
;; had no DEFAULT, so the realign pass skipped it, and a store created before the
;; change refused every spawn with a budget above 200. Now the budget has no upper
;; limit, and a store with the 600 limit must accept a larger budget.
(defdescribe
  agent-budget-realign-test
  (it
    "removes the subagent budget limit in an existing store, keeping its rows"
    (let
      [[^java.io.File file ds]
       (temp-ds)

       old-table
       (->
         (re-find #"(?s)CREATE TABLE session_agent \(.*?\n\);" (v1-sql))
         (str/replace
           #"iteration_budget INTEGER NOT NULL DEFAULT 64 CHECK \(iteration_budget >= 1\)"
           "iteration_budget INTEGER NOT NULL DEFAULT 64 CHECK (iteration_budget BETWEEN 1 AND 600)"))]

      (try (migration/migrate! ds [migration-dir])
           ;; the shape an older V1 left behind: the same table, budget capped at 600
           (exec! ds "DROP TABLE session_agent")
           (exec! ds old-table)
           (exec! ds (agent-row "a1" 32))
           (expect (some? (refused ds (agent-row "a2" 601))))
           (migration/migrate! ds [migration-dir])
           (expect (nil? (refused ds (agent-row "a2" 601))))
           (expect (nil? (refused ds (agent-row "a3" 5000))))
           (expect (some? (refused ds (agent-row "a4" 0))))
           (expect (= 3 (row-count ds "session_agent")))
           (expect
             (= "32"
                (scalar ds "SELECT iteration_budget FROM session_agent WHERE session_id = 'a1'")))
           (finally (.delete file))))))
