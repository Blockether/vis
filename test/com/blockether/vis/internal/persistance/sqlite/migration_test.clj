(ns com.blockether.vis.internal.persistance.sqlite.migration-test
  "Indexed native migrations must not trigger Flyway's classpath scanner."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [babashka.fs :as fs]
            [clojure.string :as str]
            [com.blockether.vis.internal.persistance.migration-progress :as migration-progress]
            [com.blockether.vis.internal.persistance.sqlite.migration :as migration]
            [com.blockether.vis.internal.persistance.sqlite.legacy-codec :as legacy-codec]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [taoensso.nippy :as nippy]
            [com.blockether.vis.internal.storage-codec :as storage-codec])
  (:import [java.net URL URLClassLoader]
           [org.sqlite SQLiteDataSource]))

(defdescribe
  migration-resource-discovery-test
  (it
    "uses indexed SQL without scanning, while preserving JVM discovery and repair"
    (doseq [indexed? [false true]]
      (let [dir (fs/create-temp-dir {:prefix "vis-migration-discovery-"})
            base "db/sqlite/migration"
            index (io/file (str dir) base "_index.json")
            scans (atom [])
            thread (Thread/currentThread)
            original-loader (.getContextClassLoader thread)
            ds (doto (SQLiteDataSource.)
                 (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))]

        (try (when indexed?
               (io/make-parents index)
               (with-open [schema (io/input-stream (io/resource (str base "/V1__schema.sql")))]
                 (io/copy schema (io/file (.getParentFile index) "V1__schema.sql")))
               (let [program `(do (load-file "build.clj")
                                  ((ns-resolve (symbol "build") (symbol "write-migration-indexes!"))
                                    ~(str dir)))
                     {:keys [exit out err]} (shell/sh "clojure" "-M:build" "-e" (pr-str program))]

                 (expect (zero? exit) (str out err)))
               (let [value (json/read-json (slurp index))]
                 (expect (= ["V1__schema.sql"] value))
                 (expect (document/valid? "store" "migration_index" value))))
             (with-open [loader (proxy [URLClassLoader] [(into-array URL
                                                                     [(-> dir
                                                                          .toUri
                                                                          .toURL)])
                                                         (clojure.lang.RT/baseLoader)]
                                  (getResources [name]
                                    (when (= base name) (swap! scans conj name))
                                    (proxy-super getResources name)))]
               (.setContextClassLoader thread loader)
               (with-bindings {clojure.lang.Compiler/LOADER loader}
                 (expect (identical? ds (migration/migrate! ds (str "classpath:" base))))
                 (expect
                   (= {:flyway_schema_history/version "1" :flyway_schema_history/success 1}
                      (jdbc/execute-one!
                        ds
                        ["SELECT version, success FROM flyway_schema_history WHERE type = 'SQL'"])))
                 (jdbc/execute! ds ["CREATE TABLE migration_probe (id INTEGER)"])
                 (jdbc/execute! ds ["INSERT INTO migration_probe VALUES (42)"])
                 (jdbc/execute!
                   ds
                   ["UPDATE flyway_schema_history SET checksum = -999 WHERE version = '1'"])
                 (expect (identical? ds (migration/migrate! ds [base])))
                 (expect (= {:migration_probe/id 42}
                            (jdbc/execute-one! ds ["SELECT id FROM migration_probe"])))
                 (expect (if indexed? (empty? @scans) (seq @scans))
                         (str "indexed?=" indexed? ", directory scans=" (pr-str @scans)))))
             (finally (.setContextClassLoader thread original-loader) (fs/delete-tree dir)))))))

;; Regression, this Vis session (paraphrased: "give the group listing an index"):
;; an index ADDED to a table that already existed never reached a store created
;; by an older V1 - `install-missing-canonical-tables!` only brings the indexes
;; of a table it installs itself - so the query kept paying a full scan.
(defdescribe
  canonical-index-top-up-test
  (it "installs an index the canonical schema gained after the store was created"
      (let [dir
            (fs/create-temp-dir {:prefix "vis-migration-index-"})

            locations
            ["db/sqlite/migration"]

            ds
            (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))

            indexes
            (fn []
              (into #{}
                    (map :name)
                    (jdbc/execute! ds
                                   ["SELECT name FROM sqlite_master WHERE type = 'index'"]
                                   {:builder-fn rs/as-unqualified-lower-maps})))]

        (try (migration/migrate! ds locations)
             (expect (contains? (indexes) "idx_session_soul_group"))
             ;; A store created by an older V1 looks exactly like this one.
             (jdbc/execute! ds ["DROP INDEX idx_session_soul_group"])
             (expect (not (contains? (indexes) "idx_session_soul_group")))
             (expect (identical? ds (migration/migrate! ds locations)))
             (expect (contains? (indexes) "idx_session_soul_group"))
             (finally (fs/delete-tree dir))))))

(defdescribe
  migration-semantic-verification-test
  (it
    "reports all row invariants that foreign keys do not check"
    (let [dir (fs/create-temp-dir {:prefix "vis-migration-verification-"})
          locations ["db/sqlite/migration"]
          ds (doto (SQLiteDataSource.)
               (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))]
      (try (migration/migrate! ds locations {:verify? true})
           (with-open [conn (jdbc/get-connection ds)]
             (jdbc/execute! conn ["PRAGMA foreign_keys = ON"])
             (doseq [sql ["INSERT INTO project (id, owner_id, name, created_at) VALUES ('p1', 'local', 'One', 0), ('p2', 'local', 'Two', 0)"
                          "INSERT INTO session_group (id, project_id, name, color, created_at) VALUES ('g2', 'p2', 'Group', 'blue', 0)"
                          "INSERT INTO session_soul (id, project_id, group_id, created_at, claimed_at) VALUES ('s', 'p1', 'g2', 0, 0)"
                          "INSERT INTO workspace (id, repo_id, root, created_at) VALUES ('w', 'repo', '/', 0), ('w2', 'repo', '/tmp', 0)"
                          "INSERT INTO session_state (id, session_soul_id, parent_state_id, workspace_id, version, created_at) VALUES ('st', 's', 'st', 'w', 0, 0)"
                          "INSERT INTO session_state (id, session_soul_id, parent_state_id, workspace_id, version, created_at) VALUES ('head', 's', 'st', 'w2', 1, 0)"
                          "INSERT INTO session_turn_soul (id, session_state_id, position, created_at) VALUES ('t1', 'st', 1, 0), ('t2', 'st', 2, 0), ('t3', 'st', 3, 0)"
                          "INSERT INTO session_turn_state (id, session_turn_soul_id, version, status, input_tokens, input_cache_read_tokens, created_at) VALUES ('r1', 't1', 0, 'done', 2, 3, 0)"
                          "DELETE FROM session_turn_soul WHERE id = 't2'"]]
               (jdbc/execute! conn [sql]))
             (expect (empty? (jdbc/execute! conn ["PRAGMA foreign_key_check"]))))
           (let [error (try (migration/migrate! ds locations {:verify? true})
                            nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
             (expect (= :persistance/invalid-store-data (:type error)))
             (expect (= {:state-parent-cycle "st" :group-project-mismatch "s"
                         :turn-position-gap "st" :turn-input-token-total "r1"}
                        (:violations error))))
           (finally (fs/delete-tree dir)))))
  (it
    "restores a unique index and leaves it intact on the next open"
    (let [dir (fs/create-temp-dir {:prefix "vis-migration-unique-index-"})
          locations ["db/sqlite/migration"]
          ds (doto (SQLiteDataSource.)
               (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))
          index-unique?
          (fn []
            (= 1 (:unique (jdbc/execute-one! ds
                                            ["SELECT [unique] FROM pragma_index_list('session_state') WHERE name = 'uq_session_state_workspace'"]
                                            {:builder-fn rs/as-unqualified-lower-maps}))))]
      (try (migration/migrate! ds locations)
           (jdbc/execute! ds ["DROP INDEX uq_session_state_workspace"])
           (jdbc/execute! ds ["CREATE INDEX uq_session_state_workspace ON session_state(workspace_id)"])
           (expect (not (index-unique?)))
           (doseq [opts [{:shared? true} {}]]
             (migration/migrate! ds locations opts)
             (expect (index-unique?)))
           (jdbc/execute! ds ["DROP INDEX uq_session_state_workspace"])
           (jdbc/execute! ds ["CREATE INDEX uq_session_state_workspace ON session_state(workspace_id)"])
           (jdbc/execute! ds ["INSERT INTO session_soul (id, created_at, claimed_at) VALUES ('s', 0, 0)"])
           (jdbc/execute! ds ["INSERT INTO workspace (id, repo_id, root, created_at) VALUES ('w', 'r', '/', 0)"])
           (jdbc/execute! ds [(str "INSERT INTO session_state (id, session_soul_id, workspace_id, version, created_at) "
                                   "VALUES ('s0', 's', 'w', 0, 0), ('s1', 's', 'w', 1, 0)")])
           (let [error (try (migration/migrate! ds locations {:shared? true})
                            nil
                            (catch clojure.lang.ExceptionInfo e (ex-data e)))]
             (expect (= {:type :persistance/invalid-store-schema :index "uq_session_state_workspace"} error)))
           (expect (= {:unique 0}
                      (jdbc/execute-one! ds
                                         ["SELECT [unique] FROM pragma_index_list('session_state') WHERE name = 'uq_session_state_workspace'"]
                                         {:builder-fn rs/as-unqualified-lower-maps})))
           (expect (= 2 (count (jdbc/execute! ds ["SELECT id FROM session_state WHERE workspace_id = 'w'"]))))
           (jdbc/execute! ds ["DELETE FROM session_state WHERE id = 's1'"])
           (migration/migrate! ds locations)
           (expect (index-unique?))
           (finally (fs/delete-tree dir))))))

(defdescribe
  derived-session-turn-stats-migration-test
  (it
    "fills a shared old store once and repairs missing or changed triggers"
    (let [dir
          (fs/create-temp-dir {:prefix "vis-migration-turn-stats-"})

          ds
          (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))

          locations
          ["db/sqlite/migration"]

          migrate!
          #(migration/migrate! ds locations {:shared? true})

          exec!
          #(jdbc/execute! ds [%] {:builder-fn rs/as-unqualified-lower-maps})

          table-rows
          #(exec!
             "SELECT turn_count, answer_count, last_status, latest_turn_at FROM session_turn_stats")

          trigger
          "trg_session_turn_stats_turn_state_au"]

      (try
        (migrate!)
        ;; Remove the new schema objects to reproduce an older version of V1.
        (doseq [{:keys [name]} (exec! (str "SELECT name FROM sqlite_master WHERE type = 'trigger' "
                                           "AND name GLOB 'trg_session_turn_stats_*'"))]
          (exec! (str "DROP TRIGGER " name)))
        (exec! "DROP TABLE session_turn_stats")
        (exec! "DROP INDEX idx_session_agent_leader_status")
        (exec! "INSERT INTO session_soul (id, created_at, claimed_at) VALUES ('soul', 0, 0)")
        (exec!
          "INSERT INTO workspace (id, repo_id, root, created_at) VALUES ('ws', 'repo', '/', 0)")
        (exec!
          (str "INSERT INTO session_state (id, session_soul_id, workspace_id, version, created_at) "
               "VALUES ('state', 'soul', 'ws', 0, 0)"))
        (exec! (str "INSERT INTO session_turn_soul (id, session_state_id, position, created_at) "
                    "VALUES ('turn', 'state', 1, 0)"))
        (exec!
          (str
            "INSERT INTO session_turn_state (id, session_turn_soul_id, version, status, created_at) "
            "VALUES ('reply', 'turn', 0, 'done', 0)"))
        (exec!
          (str
            "INSERT INTO session_turn_iteration (id, session_turn_state_id, position, status, created_at, code) "
            "VALUES ('round', 'reply', 1, 'done', 3, '')"))
        (migrate!)
        (expect (= [{:turn_count 1 :answer_count 1 :last_status "done" :latest_turn_at 3}]
                   (table-rows)))
        (with-open [observer (jdbc/get-connection ds)]
          (let [version #(-> (jdbc/execute-one! observer
                                                ["PRAGMA data_version"]
                                                {:builder-fn rs/as-unqualified-lower-maps})
                             :data_version)
                before (version)]

            (migrate!)
            (expect (= before (version)))))
        (exec! (str "DROP TRIGGER " trigger))
        (exec! "UPDATE session_turn_state SET status = 'running' WHERE id = 'reply'")
        (migrate!)
        (expect (= [{:turn_count 1 :answer_count 0 :last_status "running" :latest_turn_at nil}]
                   (table-rows)))
        (let [sql (:sql (first (exec! (str "SELECT sql FROM sqlite_master WHERE name = '"
                                           trigger
                                           "'"))))]
          (exec! (str "DROP TRIGGER " trigger))
          (exec! (str/replace sql "WHEN " "WHEN 0 AND ")))
        (exec! "UPDATE session_turn_state SET status = 'error' WHERE id = 'reply'")
        (migrate!)
        (expect (= [{:turn_count 1 :answer_count 1 :last_status "error" :latest_turn_at 3}]
                   (table-rows)))
        (exec! "UPDATE session_turn_state SET status = 'interrupted' WHERE id = 'reply'")
        (expect (= "interrupted" (:last_status (first (table-rows)))))
        (finally (fs/delete-tree dir))))))

(defdescribe
  council-request-search-migration-test
  (it "reindexes an existing Council turn with the text people see"
      (let [dir (fs/create-temp-dir {:prefix "vis-migration-request-search-"})
            ds (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))
            migrate! #(migration/migrate! ds ["db/sqlite/migration"] {:shared? true})
            exec! #(jdbc/execute! ds [%] {:builder-fn rs/as-unqualified-lower-maps})
            snippets (fn [text]
                       (mapv :snippet
                             (jdbc/execute!
                               ds
                               [(str "SELECT snippet(transcript_request_fts, 0, '', '', '…', 20) AS snippet "
                                     "FROM transcript_request_fts WHERE transcript_request_fts MATCH ?")
                                text]
                               {:builder-fn rs/as-unqualified-lower-maps})))]
        (try (migrate!)
             (doseq [{:keys [name]} (exec! (str "SELECT name FROM sqlite_master WHERE type = 'trigger' "
                                                "AND name GLOB 'trg_transcript_request_fts_*'"))]
               (exec! (str "DROP TRIGGER " name)))
             (exec! "DROP TABLE transcript_request_fts")
             (exec! "DROP VIEW IF EXISTS transcript_request_text")
             (exec! (str "CREATE VIRTUAL TABLE transcript_request_fts USING fts5("
                         "user_request, content='session_turn_soul', content_rowid='rowid', "
                         "tokenize='unicode61', prefix='2 3')"))
             (exec! "INSERT INTO session_soul (id, created_at, claimed_at) VALUES ('soul', 0, 0)")
             (exec! "INSERT INTO workspace (id, repo_id, root, created_at) VALUES ('ws', 'repo', '/', 0)")
             (exec! (str "INSERT INTO session_state (id, session_soul_id, workspace_id, version, created_at) "
                         "VALUES ('state', 'soul', 'ws', 0, 0)"))
             (exec! (str "INSERT INTO council_entry (id, author_sid, activation_id, title, content, created_at, idempotency_key, fingerprint) "
                         "VALUES (1, 'child', 'active', 'Review', 'Zebracanvas needs review', 0, 'one', 'one')"))
             (exec! (str "INSERT INTO session_turn_soul (id, session_state_id, position, created_at, request_kind, council_entry_id, user_request) "
                         "VALUES ('turn', 'state', 1, 0, 'council', 1, 'Quartzflag is model-only')"))
             (exec! "INSERT INTO transcript_request_fts(transcript_request_fts) VALUES ('rebuild')")
             (expect (= ["Quartzflag is model-only"] (snippets "Quartzflag")))
             (migrate!)
             (expect (= ["Zebracanvas needs review"] (snippets "Zebracanvas")))
             (expect (empty? (snippets "Quartzflag")))
             (with-open [observer (jdbc/get-connection ds)]
               (let [version #(:data_version (jdbc/execute-one! observer ["PRAGMA data_version"]
                                                               {:builder-fn rs/as-unqualified-lower-maps}))
                     before (version)]
                 (migrate!)
                 (expect (= before (version)))))
             (exec! "DELETE FROM session_turn_soul WHERE id = 'turn'")
             (expect (empty? (snippets "Zebracanvas")))
             (finally (fs/delete-tree dir)))))
  (it "drops a retired request index trigger and indexes every entry of a turn"
      (let [dir (fs/create-temp-dir {:prefix "vis-migration-request-batch-"})
            ds (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))
            migrate! #(migration/migrate! ds ["db/sqlite/migration"] {:shared? true})
            exec! #(jdbc/execute! ds [%] {:builder-fn rs/as-unqualified-lower-maps})
            triggers #(set (map :name (exec! (str "SELECT name FROM sqlite_master WHERE type = 'trigger' "
                                                  "AND name GLOB 'trg_transcript_request_fts_*'"))))
            matches #(count (exec! (str "SELECT rowid FROM transcript_request_fts "
                                        "WHERE transcript_request_fts MATCH '" % "'")))]
        (try (migrate!)
             (let [current (triggers)]
               (exec! (str "CREATE TRIGGER trg_transcript_request_fts_ad AFTER DELETE ON session_turn_soul "
                           "BEGIN INSERT INTO transcript_request_fts(transcript_request_fts, rowid, user_request) "
                           "VALUES ('delete', old.rowid, old.user_request); END"))
               (migrate!)
               (expect (= current (triggers))))
             (exec! "INSERT INTO session_soul (id, created_at, claimed_at) VALUES ('soul', 0, 0)")
             (exec! "INSERT INTO workspace (id, repo_id, root, created_at) VALUES ('ws', 'repo', '/', 0)")
             (exec! (str "INSERT INTO session_state (id, session_soul_id, workspace_id, version, created_at) "
                         "VALUES ('state', 'soul', 'ws', 0, 0)"))
             (exec! (str "INSERT INTO council_entry (id, author_sid, activation_id, title, content, created_at, idempotency_key, fingerprint) "
                         "VALUES (1, 'child', 'active', 'One', 'Zebracanvas started', 0, 'one', 'one'), "
                         "(2, 'child', 'active', 'Two', 'Antaresquill passed', 0, 'two', 'two')"))
             (jdbc/with-transaction [tx ds]
               (jdbc/execute! tx [(str "INSERT INTO session_turn_council_entry (session_turn_soul_id, position, council_entry_id) "
                                       "VALUES ('turn', 2, 2)")])
               (jdbc/execute! tx [(str "INSERT INTO session_turn_soul (id, session_state_id, position, created_at, request_kind, council_entry_id, user_request) "
                                       "VALUES ('turn', 'state', 1, 0, 'council', 1, 'Quartzflag is model-only')")]))
             (expect (= [1 1 0] (mapv matches ["Zebracanvas" "Antaresquill" "Quartzflag"])))
             (exec! "DELETE FROM session_turn_soul WHERE id = 'turn'")
             (expect (= [0 0] (mapv matches ["Zebracanvas" "Antaresquill"])))
             (finally (fs/delete-tree dir))))))

(defdescribe
  session-runtime-v1-repair-test
  (it "opens a store made by the previous V1 and gives existing sessions the Python runtime"
      (let [dir (fs/create-temp-dir {:prefix "vis-migration-runtime-"})
            ds (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))
            old-dir (io/file (str dir) "old")
            resource "db/sqlite/migration/V1__schema.sql"
            current (slurp (io/resource resource))
            old (str/replace current #"(?m)^  runtime_id[ ]+TEXT NOT NULL DEFAULT 'python',\n" "")]
        (try
          (expect (not= current old))
          (.mkdir old-dir)
          (spit (io/file old-dir "V1__schema.sql") old)
          (-> (org.flywaydb.core.Flyway/configure)
              (.dataSource ds)
              (.mixed true)
              (.locations (into-array String [(str "filesystem:" old-dir)]))
              (.load)
              (.migrate))
          (jdbc/execute! ds ["INSERT INTO session_soul (id, created_at) VALUES ('old', 1)"])
          (let [checksum #(-> (jdbc/execute-one! ds ["SELECT checksum FROM flyway_schema_history WHERE version = '1'"])
                              vals first)
                original (checksum)]
            (expect (identical? ds (migration/migrate! ds ["db/sqlite/migration"])))
            (expect (not= original (checksum)))
            (expect (= {:session_soul/runtime_id "python"}
                       (jdbc/execute-one! ds ["SELECT runtime_id FROM session_soul WHERE id = 'old'"]))))
          (finally (fs/delete-tree dir))))))

(defdescribe
  bash-rename-migration-test
  (it "renames the old shell tool names in stored Activity payloads"
      (let [dir (fs/create-temp-dir {:prefix "vis-migration-bash-"})
            ds (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))
            migrate! #(migration/migrate! ds ["db/sqlite/migration"])
            old {:op "shell" :operation :_shell-logs :presenter :shell :tag :user-shell
                 :args {"op" "shell" "command" "shell"} :note "shell"}
            payload #(-> (jdbc/execute-one! ds ["SELECT payload FROM activity_invocation WHERE id = 'call'"]
                                            {:builder-fn rs/as-unqualified-lower-maps})
                         :payload
                         storage-codec/decode)]
        (try (migrate!)
             (with-open [conn (jdbc/get-connection ds)]
               (jdbc/execute! conn ["PRAGMA foreign_keys = OFF"])
               (jdbc/execute! conn [(str "INSERT INTO activity_invocation (history_id, id, sequence, state, visible, payload) "
                                         "VALUES ('history', 'call', 1, 'done', 1, ?)")
                                    (nippy/freeze old)])
               (jdbc/execute! conn ["UPDATE vis_schema SET generation = 1 WHERE id = 1"]))
             (migrate!)
             (expect (= {:op "bash" :operation :_bash-logs :presenter :bash :tag :user-bash
                         :args {"op" "bash" "command" "shell"} :note "shell"}
                        (payload)))
             (finally (fs/delete-tree dir))))))

(defdescribe
  aggregate-json-migration-test
  (it
    "converts old aggregate identifiers and Python state to JSON without changing row identity"
    (let
      [dir
       (fs/create-temp-dir {:prefix "vis-aggregate-json-"})

       locations
       ["db/sqlite/migration"]

       ds
       (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))

       store
       {:datasource ds}

       value
       {"result" [1 false nil {"custom-key" "a:b"}]}

       raw
       #(jdbc/execute-one!
          ds
          ["SELECT aggregate_key, kind, content, typeof(content) AS storage FROM extension_aggregate WHERE id = ?"
           %]
          {:builder-fn rs/as-unqualified-lower-maps})

       put-legacy!
       (fn [id key kind content]
         (jdbc/execute!
           ds
           [(str
              "INSERT INTO extension_aggregate (id, extension_id, aggregate_key, kind, content, created_at, updated_at)"
              " VALUES (?, 'test', ?, ?, ?, 1, 1)") id (pr-str key) (pr-str kind)
            (nippy/freeze content)]))

       key
       {"z" ["a" false] "a" {"b" [1 "tag/status"]}}

       query
       {:extension-id "test" :aggregate-key key :kind "graph/node"}]

      (try (migration/migrate! ds locations)
           (jdbc/execute! ds ["UPDATE vis_schema SET generation = 23 WHERE id = 1"])
           (put-legacy! "graph" {:z ["a" false] :a {:b [1 :tag/status]}} :graph/node {:old true})
           (put-legacy! "state" "counter" "py-state" value)
           (jdbc/execute! ds [(str "INSERT INTO extension_aggregate (id, extension_id, aggregate_key, kind, index_data, created_at, updated_at)"
                                   " VALUES ('shell', 'foundation-core', ?, ':shell-log', ?, 1, 1)")
                              (pr-str "shell")
                              (json/write-json-str {"shell_origin" (pr-str [:sdk-shell :client "lease"])})])
           (expect (= ":graph/node" (:kind (raw "graph"))))
           (expect (= "blob" (:storage (raw "state"))))
           (migration/migrate! ds locations)
           (expect (= "graph" (:id (db/db-get-extension-aggregate store query))))
           (let [origin (get-in (db/db-get-extension-aggregate store {:id "shell"})
                                [:index-data "shell_origin"])]
             (expect (= ["sdk-shell" "client" "lease"] (json/read-json origin)))
             (expect (document/valid? "store" "shell_origin" (json/read-json origin))))
           (expect (= "graph"
                      (:id (db/db-put-extension-aggregate! store
                                                           (assoc query :content {:new true})))))
           (let [graph
                 (raw "graph")

                 state
                 (raw "state")

                 identifiers
                 (fn [row]
                   {"aggregate_key" (json/read-json (:aggregate_key row))
                    "kind" (json/read-json (:kind row))})]

             (expect (= "{\"a\":{\"b\":[1,\"tag/status\"]},\"z\":[\"a\",false]}"
                        (:aggregate_key graph)))
             (expect (= key (get (identifiers graph) "aggregate_key")))
             (expect (document/valid? "store" "aggregate_identifiers" (identifiers graph)))
             (expect (= "text" (:storage state)))
             (expect (= value (json/read-json (:content state))))
             (expect (= value (:content (db/db-get-extension-aggregate store {:id "state"}))))
             (expect (document/valid? "store"
                                      "python_state"
                                      (assoc (identifiers state)
                                        "content" (json/read-json (:content state)))))
             (migration/migrate! ds locations)
             (expect (= state (raw "state"))))
           (let [fresh
                 (db/db-put-extension-aggregate!
                   store
                   {:extension-id "test" :aggregate-key "fresh" :kind "py-state" :content false})

                 row
                 (raw (:id fresh))]

             (expect (= false (:content fresh)))
             (expect (document/valid? "store"
                                      "python_state"
                                      {"aggregate_key" (json/read-json (:aggregate_key row))
                                       "kind" (json/read-json (:kind row))
                                       "content" (json/read-json (:content row))})))
           (finally (fs/delete-tree dir)))))
  (it
    "keeps all old rows when their normalized identifiers would collide"
    (let [dir
          (fs/create-temp-dir {:prefix "vis-aggregate-json-conflict-"})

          locations
          ["db/sqlite/migration"]

          ds
          (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))

          rows
          #(jdbc/execute! ds ["SELECT aggregate_key, kind FROM extension_aggregate ORDER BY id"])]

      (try
        (migration/migrate! ds locations)
        (jdbc/execute! ds ["UPDATE vis_schema SET generation = 23 WHERE id = 1"])
        (doseq [[id key] [["0" :other] ["1" :same] ["2" "same"]]]
          (jdbc/execute!
            ds
            ["INSERT INTO extension_aggregate (id, extension_id, aggregate_key, kind, created_at, updated_at) VALUES (?, 'test', ?, ?, 1, 1)"
             id (pr-str key) (pr-str :category)]))
        (let [before
              (rows)

              error
              (try (migration/migrate! ds locations)
                   nil
                   (catch clojure.lang.ExceptionInfo e (ex-data e)))]

          (expect (= :persistance/aggregate-json-migration (:type error)))
          (expect (= before (rows)))
          (expect (= 23
                     (:vis_schema/generation
                       (jdbc/execute-one! ds ["SELECT generation FROM vis_schema"])))))
        (finally (fs/delete-tree dir))))))

(defdescribe
  blob-json-migration-test
  (it
    "backs up the original store and resumes after the last committed range"
    (let [dir
          (fs/create-temp-dir {:prefix "vis-blob-json-"})

          ds
          (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (io/file (str dir) "vis.db"))))

          migrate!
          #(migration/migrate! ds ["db/sqlite/migration"])

          ids
          (fn [db]
            (jdbc/execute! db ["SELECT digest FROM request_roots ORDER BY digest"]))

          value
          (with-meta {:roots ["project"]} {:source :test})

          legacy
          (nippy/freeze value)

          sql
          "SELECT roots FROM request_roots WHERE digest = 'ok'"

          blob
          (fn [db]
            (:request_roots/roots (jdbc/execute-one! db [sql])))]

      (try (migrate!)
           (jdbc/execute! ds ["UPDATE vis_schema SET generation = 25 WHERE id = 1"])
           (jdbc/execute! ds
                          ["INSERT INTO request_roots (digest, roots) VALUES ('ok', ?), ('bad', ?)"
                           legacy (byte-array [0])])
           (let [error
                 (binding [legacy-codec/*batch-size* 1]
                   (try (migrate!) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

                 backup
                 (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" (:backup error))))]

             (expect (= :persistance/blob-json-migration (:type error)))
             (expect (= ["request_roots" "roots" 2] ((juxt :table :column :rowid) error)))
             (expect (fs/exists? (:backup error)))
             (expect (= (ids ds) (ids backup)))
             (expect (= 25
                        (:vis_schema/generation
                          (jdbc/execute-one! backup ["SELECT generation FROM vis_schema"]))))
             (expect (= 27
                        (:vis_schema/generation
                          (jdbc/execute-one! ds ["SELECT generation FROM vis_schema"]))))
             (expect (= (seq legacy) (seq (blob backup))))
             (expect (storage-codec/framed? (blob ds)))
             (with-open [conn (.getConnection ds)]
               (expect (= [1 2] ((juxt :rows-done :rows-total) (legacy-codec/checkpoint conn)))))
             (let [error (try (migration/migrate! ds ["db/sqlite/migration"] {:shared? true})
                              nil
                              (catch clojure.lang.ExceptionInfo e (ex-data e)))]
               (expect (= :persistance/shared-json-migration (:type error)))))
           (jdbc/execute! ds ["UPDATE request_roots SET roots = ? WHERE digest = 'bad'" legacy])
           (let [progress (atom [])]
             (binding [migration-progress/*report!* #(swap! progress conj %)]
               (migrate!))
             (expect (= {:rows_done 1 :rows_total 2} (first @progress)))
             (expect (= {:rows_done 2 :rows_total 2} (last @progress))))
           (with-open [conn (.getConnection ds)]
             (expect (nil? (legacy-codec/checkpoint conn))))
           (let [restored (storage-codec/decode (blob ds))]
             (expect (= value restored))
             (expect (= (meta value) (meta restored))))
           (expect (= 27
                      (:vis_schema/generation
                        (jdbc/execute-one! ds ["SELECT generation FROM vis_schema"]))))
           (finally (fs/delete-tree dir))))))
