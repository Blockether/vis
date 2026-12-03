(ns com.blockether.vis.internal.gateway.session-snapshot-test
  "Session snapshots (#405): export a session tree to `.vissnap` bytes and restore it."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.test-temp :as test-temp]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.trajectory :as trajectory]
            [com.blockether.vis.internal.persistance.sqlite.core :as ps]
            [com.blockether.vis.internal.session.snapshot :as snapshot]
            [lazytest.core :refer [defdescribe describe expect it]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [clojure.walk :as walk]
            [com.blockether.vis.internal.storage-codec :as storage-codec]
            [com.blockether.vis.internal.util :as util]
            [taoensso.nippy :as nippy]
            [reitit.ring :as reitit]))

(defn- temp-dir [prefix] (.getCanonicalPath (test-temp/temp-dir prefix)))

(defn- rows
  [store sql-params]
  (jdbc/execute! (:datasource store) sql-params {:builder-fn rs/as-unqualified-maps}))

(defn- session!
  "A new session on a trunk workspace with `title`. Returns its id."
  [store title]
  (let [root
        (temp-dir "vis-snapshot")

        trunk
        (ps/db-workspace-insert! store {:repo-id (str "repo-" title) :root root :state :active})

        sid
        (str (random-uuid))

        ds
        (:datasource store)]

    (spit (io/file root "seed.txt") "seed")
    (jdbc/execute! ds
                   ["INSERT INTO session_soul (id, channel, created_at) VALUES (?,?,?)" sid "api"
                    1])
    (jdbc/execute!
      ds
      ["INSERT INTO session_state (id, session_soul_id, workspace_id, version, title, created_at) VALUES (?,?,?,?,?,?)"
       (str (random-uuid)) sid (:id trunk) 0 title 1])
    sid))

(defn- turn!
  [store sid request status]
  (str (ps/db-store-session-turn! store
                                  {:parent-session-id sid :user-request request :status status})))

(defn- attach!
  "Store `bytes` as a user attachment of turn `tid`."
  [store tid ^bytes data]
  (jdbc/execute!
    (:datasource store)
    ["INSERT INTO session_attachment (id, session_turn_soul_id, position, media_type, filename, size_bytes, bytes, created_at) VALUES (?,?,?,?,?,?,?,?)"
     (str (random-uuid)) tid 0 "image/png" "seed.png" (alength data) data 1]))

(defn- child!
  "A managed child of `parent` with agent `status`, made by turn `team-id`."
  [store parent team-id status]
  (let [cid (session! store "Child")]
    (jdbc/execute!
      (:datasource store)
      ["INSERT INTO session_agent (session_id, parent_id, leader_id, team_id, task, status, depth, inherited_turns, spawn_key, spawn_fingerprint, checkpoint, created_at) VALUES (?,?,?,?,?,?,?,?,?,?,?,?)"
       cid parent parent team-id "Check the seed" status 1 0 "k1" "f1" (storage-codec/encode []) 1])
    cid))

(defn- entry!
  "A Council entry by `author` that pings `recipient`. Returns its id."
  [store author recipient]
  (let
    [ds
     (:datasource store)

     id
     (->
       (jdbc/execute-one!
         ds
         ["INSERT INTO council_entry (group_id, author_sid, activation_id, title, content, created_at, idempotency_key, fingerprint) VALUES (?,?,?,?,?,?,?,?) RETURNING id"
          "g1" author "a1" "Status" "Seed is fine" 1 (str "key-" author) "fp"]
         {:builder-fn rs/as-unqualified-maps})
       :id)]

    (jdbc/execute!
      ds
      ["INSERT INTO council_ping (recipient_sid, activation_id, group_id, entry_id, state) VALUES (?,?,?,?,?)"
       recipient "a1" "g1" id "pending"])
    id))

(defn- error-type [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- with-store
  "Call `f` with an in-memory store that the gateway uses."
  [f]
  (let [store (ps/db-open! :memory)]
    (try (with-redefs [lp/db-info (constantly store)]
           (f store))
         (finally (ps/db-close! store)))))

(defn- on
  "Call `f` with `store` as the gateway store: one store stands for one computer."
  [store f]
  (with-redefs [lp/db-info (constantly store)]
    (f)))

(defdescribe
  session-snapshot-test
  (describe
    "export and restore"
    (it
      "restores turns and attachment bytes under new ids"
      (with-store
        (fn [store]
          (let [sid
                (session! store "Trunk talk")

                tid
                (turn! store sid "first ask" :success)

                image
                (.getBytes "png-bytes" "UTF-8")]

            (turn! store sid "second ask" :success)
            (attach! store tid image)
            (let [data
                  (state/export-session sid)

                  manifest
                  (snapshot/info data)

                  restored
                  (state/import-session! data {})

                  new-id
                  (get restored "id")]

              (expect (= sid (get manifest "root_session_id")))
              (expect (= "python" (get-in manifest ["sessions" 0 "runtime_id"])))
              (expect (= 2 (get-in manifest ["counts" "turns"])))
              (expect (= 1 (get-in manifest ["counts" "attachments"])))
              (expect (not= sid new-id))
              (expect (= ["first ask" "second ask"]
                         (mapv :user-request (ps/db-list-session-turns store new-id))))
              (expect (= sid (get (:imported-from (ps/db-get-session store new-id)) "session_id")))
              (expect
                (=
                  [(seq image)]
                  (mapv
                    (comp seq :bytes)
                    (rows
                      store
                      ["SELECT a.bytes FROM session_attachment a JOIN session_turn_soul t ON t.id = a.session_turn_soul_id JOIN session_state s ON s.id = t.session_state_id WHERE s.session_soul_id = ?"
                       new-id])))))))))
    (it "answers nil for an unknown session"
        (with-store (fn [_store]
                      (expect (nil? (state/export-session (str (random-uuid))))))))
    (it
      "replaces known credentials in rows, BLOB columns, Council entries and text files"
      (with-store
        (fn [store]
          (let [secret
                "sk-test-0123456789abcdef"

                sid
                (session! store (str "Deploy with " secret))

                tid
                (turn! store sid (str "Use the key " secret) :success)

                image
                (.getBytes (str "png " secret) "UTF-8")

                thawed
                (fn [tree]
                  (pr-str (walk/postwalk #(if (and (bytes? %) (pos? (alength ^bytes %)))
                                            (try (storage-codec/decode %) (catch Exception _ %))
                                            %)
                                         (dissoc tree :blobs))))]

            (ps/db-store-iteration! store
                                    {:session-turn-id tid
                                     :code (str "print('" secret "')")
                                     :forms [{:src (str "print('" secret "')") :stdout secret}]})
            (attach! store tid image)
            (jdbc/execute!
              (:datasource store)
              ["INSERT INTO session_attachment (id, session_turn_soul_id, position, media_type, filename, size_bytes, bytes, created_at) VALUES (?,?,?,?,?,?,?,?)"
               (str (random-uuid)) tid 1 "application/vnd.vis+json" ".env" 30
               (.getBytes (str "TOKEN=" secret) "UTF-8") 1])
            ;; The same bytes as an image are binary and keep their content.
            (jdbc/execute!
              (:datasource store)
              ["INSERT INTO session_attachment (id, session_turn_soul_id, position, media_type, filename, size_bytes, bytes, created_at) VALUES (?,?,?,?,?,?,?,?)"
               (str (random-uuid)) tid 2 "image/png" "same.png" 30
               (.getBytes (str "TOKEN=" secret) "UTF-8") 1])
            (entry! store sid sid)
            (jdbc/execute! (:datasource store) ["UPDATE council_entry SET content = ?" secret])
            (let
              [plain
               (state/export-session sid)

               data
               (with-redefs [trajectory/run-secrets (constantly [secret])]
                 (state/export-session sid))

               new-id
               (get (state/import-session! data {}) "id")

               files
               (rows
                 store
                 ["SELECT a.media_type, a.size_bytes, a.bytes FROM session_attachment a JOIN session_turn_soul t ON t.id = a.session_turn_soul_id JOIN session_state s ON s.id = t.session_state_id WHERE s.session_soul_id = ? ORDER BY a.position"
                  new-id])]

              (expect (str/includes? (thawed (:tree (snapshot/decode plain))) secret))
              (expect (not (str/includes? (thawed (:tree (snapshot/decode data))) secret)))
              (expect (= "Deploy with [REDACTED]"
                         (get-in (snapshot/info data) ["sessions" 0 "title"])))
              (expect (= ["Use the key [REDACTED]"]
                         (mapv :user-request (ps/db-list-session-turns store new-id))))
              (expect (= (seq image) (seq (:bytes (first files)))))
              (expect (= "TOKEN=[REDACTED]" (String. ^bytes (:bytes (second files)) "UTF-8")))
              (expect (= 16 (:size_bytes (second files))))
              (expect (= (str "TOKEN=" secret)
                         (String. ^bytes (:bytes (nth files 2)) "UTF-8"))))))))
    (it
      "replaces the secret settings of the session, also in JSON text"
      (with-store
        (fn [store]
          (let [id
                "snapshot_test_token"

                secret
                "pa\"ss-0123456789"

                sid
                (session! store "Settings")

                tid
                (turn! store sid "Run" :success)]

            (toggles/register-toggle!
              {:id id :label "Token" :type :string :default "" :secret? true})
            (try (ps/db-set-scoped-setting! store "session" sid id secret)
                 (ps/db-store-iteration! store
                                         {:session-turn-id tid
                                          :code (wire/json-str {:token secret})
                                          :forms [{:src (wire/json-str {:token secret})
                                                   :stdout secret}]})
                 (let [tree (:tree (snapshot/decode (with-redefs [trajectory/run-secrets (constantly
                                                                                           [])]
                                                      (state/export-session sid))))]
                   (expect (not (str/includes? (pr-str (walk/postwalk #(if (bytes? %)
                                                                         (try (storage-codec/decode %)
                                                                              (catch Exception _ %))
                                                                         %)
                                                                      (dissoc tree :blobs)))
                                               "ss-0123456789")))
                   (expect (= [{:setting_id id :value (wire/json-str "[REDACTED]")}]
                              (:settings (first (:sessions tree)))))
                   (expect (not (str/includes? (with-redefs [trajectory/run-secrets (constantly [])]
                                                 (state/export-atif sid))
                                               "ss-0123456789"))))
                 (finally (toggles/unregister-toggle! id)))))))
    (it "replaces the token of this gateway server in both exports"
        (with-store
          (fn [store]
            (let [secret
                  "server token-0123456789"

                  sid
                  (session! store "Server token")

                  tid
                  (turn! store sid "Run" :success)]

              (ps/db-store-iteration!
                store
                {:session-turn-id tid
                 :code secret
                 :forms [{:src secret :stdout "http://localhost/?t=server%20token-0123456789"}]})
              (with-redefs [trajectory/run-secrets
                            (constantly [])

                            instance/server-state
                            (atom {:token secret})]

                (let [tree (:tree (snapshot/decode (state/export-session sid)))]
                  (expect (not (str/includes? (pr-str (walk/postwalk #(if (bytes? %)
                                                                        (try (storage-codec/decode %)
                                                                             (catch Exception _ %))
                                                                        %)
                                                                     (dissoc tree :blobs)))
                                              "token-0123456789")))
                  (expect (not (str/includes? (state/export-atif sid) "token-0123456789")))))))))
    (it
      "replaces credentials from the .env of the session workspace in both exports"
      (with-store
        (fn [store]
          (let
            [secret
             "dotenv-0123456789abcdef"

             sid
             (session! store "Env")

             root
             (:root
               (first
                 (rows
                   store
                   ["SELECT w.root FROM workspace w JOIN session_state s ON s.workspace_id = w.id WHERE s.session_soul_id = ?"
                    sid])))

             tid
             (turn! store sid (str "Run" " plain-value-0123") :success)]

            (spit (io/file root ".env") (str "API_KEY=" secret "\nNOTE=plain-value-0123\n"))
            (ps/db-store-iteration!
              store
              {:session-turn-id tid :code "print(env)" :forms [{:src "print(env)" :stdout secret}]})
            (let [snapshot-text
                  (pr-str (walk/postwalk
                            #(if (bytes? %) (try (storage-codec/decode %) (catch Exception _ %)) %)
                            (dissoc (:tree (snapshot/decode (state/export-session sid))) :blobs)))

                  atif-text
                  (state/export-atif sid)]

              (expect (not (str/includes? snapshot-text secret)))
              (expect (str/includes? snapshot-text "plain-value-0123"))
              (expect (not (str/includes? atif-text secret)))
              (expect (str/includes? atif-text "plain-value-0123")))))))
    (it "replaces credentials in the metadata of a saved record"
        (let [secret
              "sk-test-0123456789abcdef"

              blob
              (storage-codec/encode [(with-meta {:message "safe"} {:security {:key secret}})])

              tree
              (snapshot/redact {:sessions [{:record blob}] :council [] :blobs {}}
                               (trajectory/redactor [secret]))

              value
              (storage-codec/decode (:record (first (:sessions tree))))]

          (expect (= [{:message "safe"}] value))
          (expect (= {:security {:key "[REDACTED]"}} (meta (first value)))))))
  (describe
    "another machine"
    (it
      "restores a snapshot from a store that keeps columns a later schema dropped"
      ;; Regression, cross-check of `vis-agent sessions import` on a fresh install: an
      ;; older store keeps the columns that V1 dropped, so the restore failed with
      ;; "table session_attachment has no column named commentable".
      (let [source
            (ps/db-open! :memory)

            target
            (ps/db-open! :memory)

            image
            (.getBytes "png-bytes" "UTF-8")]

        (try
          (let
            [data
             (on
               source
               (fn []
                 (doseq
                   [ddl
                    ["ALTER TABLE session_attachment ADD COLUMN commentable INTEGER NOT NULL DEFAULT 0"
                     "ALTER TABLE session_turn_soul ADD COLUMN legacy_note TEXT"]]
                   (jdbc/execute! (:datasource source) [ddl]))
                 (let [sid (session! source "Old store")]
                   (attach! source (turn! source sid "ask" :success) image)
                   (state/export-session sid))))

             new-id
             (on target #(get (state/import-session! data {}) "id"))]

            (expect (= ["ask"] (mapv :user-request (ps/db-list-session-turns target new-id))))
            (expect
              (=
                [(seq image)]
                (mapv
                  (comp seq :bytes)
                  (rows
                    target
                    ["SELECT a.bytes FROM session_attachment a JOIN session_turn_soul t ON t.id = a.session_turn_soul_id JOIN session_state s ON s.id = t.session_state_id WHERE s.session_soul_id = ?"
                     new-id])))))
          (finally (ps/db-close! source) (ps/db-close! target)))))
    (it
      "restores every turn state into a separate store and lists the session first"
      (let [source
            (ps/db-open! :memory)

            target
            (ps/db-open! :memory)]

        (try
          (let [sid
                (on source #(session! source "Durable talk"))

                data
                (on source
                    (fn []
                      (doseq [[request status] [["remember ORCA-4127" :success] ["slow" :cancelled]
                                                ["broken" :error] ["still running" :running]]]
                        (turn! source sid request status))
                      ;; A week-old conversation: its turns are older than any work on the target.
                      (jdbc/execute! (:datasource source)
                                     ["UPDATE session_turn_soul SET created_at = 1000"])
                      (state/export-session sid)))

                fresh
                (on target #(session! target "Fresh work"))]

            (on target #(turn! target fresh "today" :success))
            ;; Work of a minute ago, its turn and its claim: the restore must not share
            ;; their millisecond. The first turn sets the claim time.
            (jdbc/execute! (:datasource target)
                           ["UPDATE session_turn_soul SET created_at = ?"
                            (- (System/currentTimeMillis) 60000)])
            (jdbc/execute! (:datasource target)
                           ["UPDATE session_soul SET claimed_at = ? WHERE id = ?"
                            (- (System/currentTimeMillis) 60000) fresh])
            (let [new-id (on target #(get (state/import-session! data {}) "id"))]
              (expect (= [:done :interrupted :error :interrupted]
                         (mapv :status (ps/db-list-session-turns target new-id))))
              (expect (= [new-id fresh]
                         (on target
                             #(mapv (fn [row]
                                      (get row "id"))
                                    (:sessions (state/list-sessions-page {:limit 10}))))))))
          (finally (ps/db-close! source) (ps/db-close! target)))))
    (it
      "exports a restored session again and records the session that it came from"
      (let [stores
            (vec (repeatedly 3 #(ps/db-open! :memory)))

            [a b c]
            stores]

        (try (let [sid
                   (on a #(session! a "Durable talk"))

                   _
                   (on a #(turn! a sid "remember ORCA-4127" :success))

                   on-b
                   (on b
                       #(get (state/import-session! (on a
                                                        (fn []
                                                          (state/export-session sid)))
                                                    {})
                             "id"))

                   _
                   (on b #(turn! b on-b "continued on b" :success))

                   on-c
                   (on c
                       #(get (state/import-session! (on b
                                                        (fn []
                                                          (state/export-session on-b)))
                                                    {})
                             "id"))]

               (expect (= ["remember ORCA-4127" "continued on b"]
                          (mapv :user-request (ps/db-list-session-turns c on-c))))
               (expect (= on-b (get (:imported-from (ps/db-get-session c on-c)) "session_id"))))
             (finally (run! ps/db-close! stores))))))
  (describe
    "children and Council"
    (it
      "remaps the child, fails its unfinished work and interrupts open pings"
      (with-store
        (fn [store]
          (let [sid
                (session! store "Leader")

                team
                (turn! store sid "spawn" :success)

                cid
                (child! store sid team "running")]

            (turn! store cid "child work" :running)
            (entry! store sid cid)
            (let [data
                  (state/export-session sid)

                  manifest
                  (snapshot/info data)

                  new-root
                  (get (state/import-session! data {}) "id")

                  [agent]
                  (rows store
                        ["SELECT session_id, team_id, status FROM session_agent WHERE parent_id = ?"
                         new-root])

                  new-child
                  (:session_id agent)]

              (expect (= 2 (get-in manifest ["counts" "sessions"])))
              (expect (= 1 (get-in manifest ["counts" "council_entries"])))
              (expect (= "failed" (:status agent)))
              (expect (not= cid new-child))
              (expect (= (str (:id (first (ps/db-list-session-turns store new-root))))
                         (:team_id agent)))
              (expect (= [:interrupted] (mapv :status (ps/db-list-session-turns store new-child))))
              (expect
                (=
                  [{:author_sid new-root :recipient_sid new-child :state "interrupted"}]
                  (rows
                    store
                    ["SELECT e.author_sid, p.recipient_sid, p.state FROM council_entry e JOIN council_ping p ON p.entry_id = e.id WHERE e.author_sid = ?"
                     new-root]))))))))
    (it "keeps entries that ping a session outside the tree out of the snapshot"
        (with-store (fn [store]
                      (let [sid
                            (session! store "Leader")

                            other
                            (session! store "Other")]

                        (entry! store sid other)
                        (expect (= 0
                                   (get-in (snapshot/info (state/export-session sid))
                                           ["counts" "council_entries"]))))))))
  (describe
    "restore keys and refusals"
    (it "answers the first restore again for the same key"
        (with-store (fn [store]
                      (let [sid
                            (session! store "Trunk talk")

                            _
                            (turn! store sid "ask" :success)

                            data
                            (state/export-session sid)

                            first-id
                            (get (state/import-session! data {:key "k-405"}) "id")]

                        (expect (= first-id (get (state/import-session! data {:key "k-405"}) "id")))
                        (expect (not= first-id (get (state/import-session! data {}) "id")))))))
    (it "refuses bytes that are not a snapshot or that were changed"
        (with-store
          (fn [store]
            (let [sid
                  (session! store "Trunk talk")

                  _
                  (turn! store sid "ask" :success)

                  ^bytes data
                  (state/export-session sid)

                  changed
                  (aclone data)

                  last-index
                  (dec (alength changed))]

              (aset-byte changed last-index (unchecked-byte (bit-xor (aget changed last-index) 1)))
              (expect (= :session/invalid-snapshot
                         (error-type #(state/import-session! (.getBytes "not a snapshot") {}))))
              (expect (= :session/invalid-snapshot
                         (error-type #(state/import-session! changed {}))))))))
    (it "refuses a snapshot above the size limit"
        (with-store (fn [store]
                      (let [sid (session! store "Trunk talk")]
                        (turn! store sid "ask" :success)
                        (with-redefs [snapshot/max-bytes (constantly 64)]
                          (expect (= :session/snapshot-too-large
                                     (error-type #(state/export-session sid)))))))))))

(defrecord Foreign [a])

(defn- recoded
  "Snapshot `data` again with its tree changed by `f`."
  [data f]
  (snapshot/encode (f (:tree (snapshot/decode data))) {:vis-version "test" :now 1}))

(defn- version-one
  "Build a legacy snapshot from the same tree and replace its manifest digest."
  [data tree]
  (let [^bytes payload (nippy/freeze tree)
        head (assoc (snapshot/info data)
               "format_version" 1
               "payload_sha256" (util/sha256-hex payload))
        ^bytes manifest (.getBytes (wire/json-str head) java.nio.charset.StandardCharsets/UTF_8)
        ^bytes magic (.getBytes "VISSNAP\u0000" java.nio.charset.StandardCharsets/US_ASCII)]
    (-> (java.nio.ByteBuffer/allocate (int (+ 16 (alength manifest) (alength payload))))
        (.put magic)
        (.putInt 1)
        (.putInt (alength manifest))
        (.put manifest)
        (.put payload)
        (.array))))

(defn- session-count [store] (count (rows store ["SELECT id FROM session_soul"])))

(defdescribe
  session-snapshot-edge-test
  (describe
    "refusals before any write"
    (it "refuses a newer format version with unsupported-version"
        (with-store (fn [store]
                      (let [sid (session! store "Trunk talk")]
                        (turn! store sid "ask" :success)
                        (let [^bytes data (state/export-session sid)]
                          (aset-byte data 11 (byte (inc snapshot/format-version)))
                          (expect (= :session/unsupported-version
                                     (error-type #(state/import-session! data {}))))
                          (expect (= 1 (session-count store))))))))
    (it "converts a version 1 snapshot before importing its rows"
        (with-store
          (fn [store]
            (let [sid (session! store "Version one")
                  tid (turn! store sid "ask" :success)
                  _ (ps/db-store-iteration! store {:session-turn-id tid :code "print(1)"
                                                    :forms [{:src "print(1)" :stdout "1"}]})
                  data (state/export-session sid)
                  tree (:tree (snapshot/decode data))
                  path [:sessions 0 :turns 0 :iterations 0 :tool_calls]
                  original (storage-codec/decode (get-in tree path))
                  legacy (version-one data (assoc-in tree path (nippy/freeze original)))
                  restored (:tree (snapshot/decode legacy))]
              (expect (= 1 (get (snapshot/info legacy) "format_version")))
              (expect (= original (storage-codec/decode (get-in restored path))))
              (state/import-session! legacy {})
              (expect (= 2 (session-count store)))))))
    (it "refuses a record or a Java class that Nippy does not allow"
        (with-store
          (fn [store]
            (let [sid
                  (session! store "Trunk talk")

                  _
                  (turn! store sid "ask" :success)

                  data
                  (state/export-session sid)]

              (doseq [value [(->Foreign 1) (java.util.concurrent.atomic.AtomicLong. 5)]]
                (expect (= :session/invalid-snapshot
                           (error-type #(state/import-session!
                                          (version-one data (assoc (:tree (snapshot/decode data)) :extra value))
                                          {})))))
              (expect (= 1 (session-count store)))))))
    (it
      "refuses a repeated session, a cycle and a root with a parent"
      (with-store
        (fn [store]
          (let [sid
                (session! store "Leader")

                team
                (turn! store sid "spawn" :success)

                cid
                (child! store sid team "completed")

                data
                (state/export-session sid)

                broken
                [#(update %
                          :sessions
                          (fn [ss]
                            (conj (vec ss) (first ss))))
                 #(update %
                          :sessions
                          (fn [ss]
                            (mapv (fn [s]
                                    (if (= cid (:id (:soul s))) (assoc s :parent-id cid) s))
                                  ss))) #(update-in % [:sessions 0] assoc :parent-id cid)]]

            (doseq [f broken]
              (expect (= :session/invalid-snapshot
                         (error-type #(state/import-session! (recoded
                                                               data
                                                               (comp f
                                                                     (fn [t]
                                                                       (update t :sessions vec))))
                                                             {})))))
            (expect (= 2 (session-count store)))))))
    (it "writes nothing when the restore fails in the middle"
        (with-store (fn [store]
                      (let [sid
                            (session! store "Trunk talk")

                            tid
                            (turn! store sid "ask" :success)]

                        (attach! store tid (.getBytes "png-bytes" "UTF-8"))
                        (let [data (recoded (state/export-session sid) #(assoc % :blobs {}))]
                          (expect (= :session/invalid-snapshot
                                     (error-type #(state/import-session! data {}))))
                          (expect (= 1 (session-count store)))))))))
  (describe
    "session shapes"
    (it "restores a session without turns with its settings"
        (with-store
          (fn [store]
            (let [sid (session! store "Empty")]
              (jdbc/execute!
                (:datasource store)
                ["INSERT INTO session_setting (owner_id, setting_id, value) VALUES (?,?,?)" sid
                 "verbosity" "\"short\""])
              (let [new-id (get (state/import-session! (state/export-session sid) {}) "id")]
                (expect (= [] (vec (ps/db-list-session-turns store new-id))))
                (expect (= [{:setting_id "verbosity" :value "\"short\""}]
                           (rows store
                                 ["SELECT setting_id, value FROM session_setting WHERE owner_id = ?"
                                  new-id]))))))))
    ;; A snapshot from before `session_agent.worked_ms` has the times of a child only in `runs`
    ;; and `finished_at`. Without the fill, each ended child of the restored session shows no time.
    (it
      "gives a child of a snapshot from before worked_ms the time of its ended tasks"
      (with-store
        (fn [store]
          (let [sid
                (session! store "Leader")

                team
                (turn! store sid "spawn" :success)

                cid
                (child! store sid team "completed")]

            (jdbc/execute!
              (:datasource store)
              ["UPDATE session_agent SET runs = ?, resumed_at = ?, finished_at = ? WHERE session_id = ?"
               "[{\"start\":1,\"end\":60001,\"status\":\"failed\"}]" 90001 120001 cid])
            (let
              [older
               (fn []
                 (recoded (state/export-session sid)
                          (fn [tree]
                            (update tree
                                    :sessions
                                    (fn [ss]
                                      (mapv #(update %
                                                     :agent
                                                     (fn [a]
                                                       (some-> a
                                                               (dissoc :worked_ms :started_at))))
                                            ss))))))

               new-root
               (get (state/import-session! (older) {}) "id")

               ;; A child that was cancelled in the queue started no work.
               idle-root
               (do
                 (jdbc/execute!
                   (:datasource store)
                   ["UPDATE session_agent SET status = 'cancelled', started_at = NULL WHERE session_id = ?"
                    cid])
                 (get (state/import-session! (state/export-session sid) {}) "id"))

               ;; Cross-check 2026-11-22: the import ended a queued child before it filled the
               ;; start, so the child got the start of a task that never ran.
               queued-root
               (do (jdbc/execute! (:datasource store)
                                  ["UPDATE session_agent SET status = 'queued' WHERE session_id = ?"
                                   cid])
                   (get (state/import-session! (older) {}) "id"))

               times
               (fn [root]
                 (rows store
                       ["SELECT worked_ms, started_at FROM session_agent WHERE parent_id = ?"
                        root]))]

              (expect (= [{:worked_ms 90000 :started_at 90001}] (times new-root))
                      "A task of an older snapshot started at its hand-off")
              (expect (= [nil] (mapv :started_at (times idle-root)))
                      "A task without an iteration stays without a start")
              (expect (= [nil] (mapv :started_at (times queued-root)))
                      "A queued task of an older snapshot did not start"))))))
    (it "restores a child alone as an independent session"
        (with-store
          (fn [store]
            (let [sid
                  (session! store "Leader")

                  team
                  (turn! store sid "spawn" :success)

                  cid
                  (child! store sid team "completed")]

              (turn! store cid "child work" :success)
              (let [data
                    (state/export-session cid)

                    new-id
                    (get (state/import-session! data {}) "id")]

                (expect (= 1 (get-in (snapshot/info data) ["counts" "sessions"])))
                (expect (nil? (get-in (snapshot/info data) ["sessions" 0 "parent_id"])))
                (expect (= []
                           (rows store
                                 ["SELECT session_id FROM session_agent WHERE session_id = ?"
                                  new-id])))
                (expect (= [{:parent_state_id nil}]
                           (rows store
                                 ["SELECT parent_state_id FROM session_soul WHERE id = ?"
                                  new-id]))))))))
    (it
      "stores a shared attachment once and restores it to each turn"
      (with-store
        (fn [store]
          (let [sid
                (session! store "Trunk talk")

                image
                (.getBytes "same-png-bytes" "UTF-8")]

            (attach! store (turn! store sid "first" :success) image)
            (attach! store (turn! store sid "second" :success) image)
            (let [data
                  (state/export-session sid)

                  manifest
                  (snapshot/info data)

                  new-id
                  (get (state/import-session! data {}) "id")]

              (expect (= 2 (get-in manifest ["counts" "attachments"])))
              (expect (= (alength image) (get-in manifest ["sizes" "attachment_bytes"])))
              (expect
                (=
                  [(seq image) (seq image)]
                  (mapv
                    (comp seq :bytes)
                    (rows
                      store
                      ["SELECT a.bytes FROM session_attachment a JOIN session_turn_soul t ON t.id = a.session_turn_soul_id JOIN session_state s ON s.id = t.session_state_id WHERE s.session_soul_id = ?"
                       new-id])))))))))
    (it "keeps a model preference whose provider this machine does not configure"
        (with-store
          (fn [store]
            (let [sid (session! store "Pinned")]
              (jdbc/execute!
                (:datasource store)
                ["UPDATE session_soul SET llm_pref_provider = ?, llm_pref_model = ? WHERE id = ?"
                 "provider-not-here" "model-not-here" sid])
              (let [new-id (get (state/import-session! (state/export-session sid) {}) "id")]
                (expect
                  (= [{:llm_pref_provider "provider-not-here" :llm_pref_model "model-not-here"}]
                     (rows
                       store
                       ["SELECT llm_pref_provider, llm_pref_model FROM session_soul WHERE id = ?"
                        new-id]))))))))
    (it "keeps 4-byte Unicode in titles and content"
        (with-store
          (fn [store]
            (let [title
                  "Zażółć 🎉 𝄞"

                  sid
                  (session! store title)]

              (turn! store sid "Ask 😀 about 𝔘𝔫𝔦𝔠𝔬𝔡𝔢" :success)
              (let [data
                    (state/export-session sid)

                    new-id
                    (get (state/import-session! data {}) "id")]

                (expect (= title (get-in (snapshot/info data) ["sessions" 0 "title"])))
                (expect (= ["Ask 😀 about 𝔘𝔫𝔦𝔠𝔬𝔡𝔢"]
                           (mapv :user-request (ps/db-list-session-turns store new-id))))
                (expect (= [{:title title}]
                           (rows store
                                 ["SELECT title FROM session_state WHERE session_soul_id = ?"
                                  new-id]))))))))))

;; `vis-agent sessions export --snapshot` and `sessions import` call the gateway over HTTP.
;; These run the command-line half against the real router, so a wrong route, query name
;; or body encoding fails here.

(defn- cli-fn
  [sym]
  @(requiring-resolve (symbol "com.blockether.vis.internal.session.cli" (name sym))))

(defn- through-router
  "Call `f` with `gateway-client/request!` answered by the real gateway router."
  [f]
  (let [server
        (fn [sym]
          (requiring-resolve (symbol "com.blockether.vis.internal.gateway.server" (name sym))))

        app
        ((server 'wrap-scoped-params) (reitit/ring-handler ((server 'router) nil [])) [])]

    (with-redefs [gateway-client/request!
                  (fn [method path {:keys [body]}]
                    (let [[uri query] (str/split path #"\?" 2)]
                      (app {:request-method method
                            :uri uri
                            :query-string query
                            :body (when (bytes? body) (java.io.ByteArrayInputStream. body))})))]
      (f))))

(defdescribe
  session-snapshot-command-line-test
  (it
    "moves a session to another store through export --snapshot and import"
    (let [here
          (ps/db-open! :memory)

          there
          (ps/db-open! :memory)

          file
          (io/file (temp-dir "vis-snapshot-cli") "nested" "work.vissnap")

          project
          (temp-dir "vis-snapshot project & co")]

      (try (through-router
             (fn []
               (let [sid (session! here "Trunk talk")]
                 (turn! here sid "first ask" :success)
                 (on here
                     #(expect (= 1
                                 (get-in ((cli-fn 'export-snapshot!) sid (.getPath file))
                                         ["counts" "turns"]))))
                 (on there
                     (fn []
                       (let [opts {:root project :key "move-1"}
                             restored
                             ((cli-fn 'import-session-file!) (.getPath file) opts "/elsewhere")
                             new-id (get restored "id")]

                         (expect (= ["first ask"]
                                    (mapv :user-request (ps/db-list-session-turns there new-id))))
                         (expect (= project (get-in restored ["workspace" "root"])))
                         (expect
                           (= new-id
                              (get
                                ((cli-fn 'import-session-file!) (.getPath file) opts "/elsewhere")
                                "id")))))))))
           (finally (ps/db-close! here) (ps/db-close! there)))))
  (it "stops with the gateway message for a file that is not a snapshot"
      (with-store (fn [_store]
                    (let [file (io/file (temp-dir "vis-snapshot-cli") "bad.vissnap")]
                      (spit file "not a snapshot")
                      (through-router
                        #(let [e
                               (try ((cli-fn 'import-session-file!) (.getPath file) {} "/elsewhere")
                                    nil
                                    (catch clojure.lang.ExceptionInfo e e))] (expect
                                                                               (:vis/user-error
                                                                                 (ex-data e)))
                           (expect (re-find #"(?i)snapshot" (ex-message e)))))))))
  (it "restores into the folder of the command unless a group or a root names one"
      ;; Without this default, `sessions import` on another computer restored into the
      ;; gateway folder, not the project that the person was in.
      (let [query (cli-fn 'import-query)]
        (expect (= "?root=%2Fhome%2Fana%2Fshop" (query {} "/home/ana/shop")))
        (expect (= "?group_id=g1" (query {:group "g1"} "/home/ana/shop")))
        (expect (= "?root=%2Ftmp%2Fmy+shop+%26+co&key=k%3D1"
                   (query {:root "/tmp/my shop & co" :key "k=1"} "/home/ana/shop"))))))

(defdescribe
  atif-round-trip-test
  (it
    "keeps conversation records, warm costs, and child trajectories through HTTP import"
    (with-store
      (fn [store]
        (through-router
          (fn []
            (let [sid
                  (session! store "ATIF talk")

                  tid
                  (turn! store sid "Check the seed" :success)

                  cid
                  (child! store sid tid "completed")

                  ctid
                  (turn! store cid "Read the seed" :success)

                  _
                  (ps/db-store-iteration! store
                                          {:session-turn-id ctid
                                           :code ""
                                           :assistant-prose "The seed is ready."
                                           :cost-usd 0.125})

                  _
                  (ps/db-store-iteration!
                    store
                    {:session-turn-id tid
                     :code "print(value)"
                     :thinking "Check the value."
                     :assistant-prose "The check did not finish."
                     :tokens {"input" 10 "output" 2}
                     :cost-usd 0.25
                     :forms
                     [{:src "print(value)" :stdout "partial" :error {:message "Test failure"}}]
                     :request-health {:cache-warms
                                      [{:model "warm-model"
                                        :provider "test"
                                        :created-at 2
                                        :cost-usd 0.0625
                                        :tokens
                                        {"input" 10 "output" 1 "cached" 9 "cache_created" 1}}]}})

                  exported
                  (gateway-client/export-atif! sid)

                  original
                  (wire/parse-json (:body exported))

                  path
                  "/v1/sessions/actions/import?key=atif-round-trip"

                  restore
                  #(gateway-client/request! :post
                                            path
                                            {:body (.getBytes ^String (:body exported) "UTF-8")})

                  response
                  (restore)

                  new-id
                  (get (wire/parse-json (:body response)) "id")

                  copied
                  (wire/parse-json (:body (gateway-client/export-atif! new-id)))

                  [user warm agent]
                  (get copied "steps")

                  child
                  (first (get copied "subagent_trajectories"))]

              (expect (= 200 (:status exported)))
              (expect (= (state/export-atif sid) (:body exported)))
              (expect (= "application/json" (get-in exported [:headers "Content-Type"])))
              (expect (= 201 (:status response)))
              (expect (not= sid new-id))
              (expect (= new-id (get (wire/parse-json (:body (restore))) "id")))
              (expect (= "Check the seed" (get user "message")))
              (expect (= {"prompt_tokens" 10
                          "completion_tokens" 1
                          "cached_tokens" 9
                          "cost_usd" 0.0625
                          "extra" {"cache_creation_tokens" 1}}
                         (get warm "metrics")))
              (expect (= "warm-model" (get warm "model_name")))
              (expect (= {"is_cache_warm" true "provider" "test"} (get warm "extra")))
              (expect (= "Check the value." (get agent "reasoning_content")))
              (expect (= "The check did not finish." (get agent "message")))
              (expect (= "print(value)" (get-in agent ["tool_calls" 0 "arguments" "code"])))
              (expect (= "Test failure" (get-in agent ["tool_calls" 0 "extra" "error" "message"])))
              (expect (= (get-in original ["steps" 2 "observation" "results" 0 "content"])
                         (get-in agent ["observation" "results" 0 "content"])))
              (expect (= ["Read the seed" "The seed is ready."]
                         (mapv #(get % "message") (get child "steps"))))
              (expect (= 0.4375
                         (get-in copied ["final_metrics" "total_cost_usd"])
                         (reduce +
                                 (keep #(get-in % ["metrics" "cost_usd"])
                                       (concat (get copied "steps") (get child "steps"))))))))))))
  (it
    "rejects bad ATIF and imports a foreign tool without running it"
    (with-store
      (fn [_]
        (through-router
          (fn []
            (let [import!
                  #(gateway-client/request! :post
                                            "/v1/sessions/actions/import"
                                            {:body (.getBytes ^String % "UTF-8")})

                  bad
                  (import! "{\"schema_version\":\"ATIF-v1.8\", ")

                  invalid
                  (import! "{\"schema_version\":\"ATIF-v1.8\",\"steps\":[]}")

                  imported
                  (import! (wire/json-str {:schema-version "ATIF-v1.8"
                                           :agent {:name "harbor"}
                                           :steps [{:step-id 1 :source "user" :message "Check it"}
                                                   {:step-id 2
                                                    :source "agent"
                                                    :message "Done"
                                                    :tool-calls [{:tool-call-id "call-1"
                                                                  :function-name "read_file"
                                                                  :arguments {"name" "seed.txt"}}]
                                                    :observation {:results [{:source-call-id
                                                                             "call-1"
                                                                             :content "Seed"}]}}]}))

                  sid
                  (get (wire/parse-json (:body imported)) "id")

                  agent
                  (get-in (wire/parse-json (state/export-atif sid)) ["steps" 1])]

              (expect (= 400 (:status bad) (:status invalid)))
              (expect (str/includes? (:body bad) "not valid JSON"))
              (expect (= 404 (:status (gateway-client/export-atif! (str (random-uuid))))))
              (expect (= 201 (:status imported)))
              (expect (= "read_file" (get-in agent ["tool_calls" 0 "function_name"])))
              (expect (= "read_file {\"name\":\"seed.txt\"}"
                         (get-in agent ["tool_calls" 0 "arguments" "code"])))
              (expect (= "Seed" (get-in agent ["observation" "results" 0 "content"]))))))))))

(defdescribe
  atif-legacy-cost-test
  (it "keeps costs that older Vis exports recorded only in the final total"
      (with-store
        (fn [_]
          (let [old
                {:schema-version "ATIF-v1.8"
                 :agent {:name "vis"}
                 :steps [{:step-id 1 :source "user" :message "Check it"}
                         {:step-id 2 :source "agent" :message "Done" :metrics {:cost-usd 0.125}}]
                 :final-metrics {:total-cost-usd 0.1875}}

                restored
                (state/import-session! (.getBytes (wire/json-str old) "UTF-8") {})

                exported
                (wire/parse-json (state/export-atif (get restored "id")))

                second-import
                (state/import-session! (.getBytes (wire/json-str exported) "UTF-8") {})

                exported-again
                (wire/parse-json (state/export-atif (get second-import "id")))]

            (expect (= (get-in exported ["steps" 2]) (get-in exported-again ["steps" 2])))
            (expect (= 0.1875 (get-in exported ["final_metrics" "total_cost_usd"])))
            (expect (= 0.0625 (get-in exported ["steps" 2 "metrics" "cost_usd"])))
            (expect (true? (get-in exported ["steps" 2 "extra" "is_unattributed_cost"]))))))))

(defdescribe
  atif-restored-metadata-test
  (it
    "keeps exported text and metadata stable across repeated imports"
    (with-store
      (fn [_]
        (let [attachment
              {:filename "report.txt" :media-type "text/plain" :size-bytes 50}

              clipped
              (str (apply str (repeat 20000 "x")) "\n… [123 more characters cut]")

              data
              {:schema-version "ATIF-v1.8"
               :agent {:name "vis" :model-name "session-model"}
               :steps
               [{:step-id 1 :source "user" :message "Check it" :extra {:attachments [attachment]}}
                {:step-id 2
                 :source "agent"
                 :message "Done"
                 :model-name "step-model"
                 :reasoning-content clipped
                 :extra {:is-final true :attachments [attachment]}
                 :tool-calls [{:tool-call-id "first"
                               :function-name "py3"
                               :arguments {:code clipped}
                               :extra {:stdout-chars 20123}}]
                 :observation {:results [{:source-call-id "first" :content clipped}]}}
                {:step-id 3 :source "agent" :message "" :extra {:is-final false}}]}

              round-trip
              (fn [doc]
                (let [restored (state/import-session! (.getBytes (wire/json-str doc) "UTF-8") {})]
                  (wire/parse-json (state/export-atif (get restored "id")))))

              restored
              (round-trip data)

              [user a b]
              (get restored "steps")

              [next-user next-a next-b]
              (get (round-trip restored) "steps")

              select-step
              #(dissoc % "timestamp")]

          (expect (= ["session-model" [(wire/->wire attachment)] [(wire/->wire attachment)] true
                      false clipped clipped 20123 clipped]
                     [(get-in restored ["agent" "model_name"]) (get-in user ["extra" "attachments"])
                      (get-in a ["extra" "attachments"]) (get-in a ["extra" "is_final"])
                      (get-in b ["extra" "is_final"]) (get a "reasoning_content")
                      (get-in a ["tool_calls" 0 "arguments" "code"])
                      (get-in a ["tool_calls" 0 "extra" "stdout_chars"])
                      (get-in a ["observation" "results" 0 "content"])]))
          (expect (= (mapv select-step [user a b])
                     (mapv select-step [next-user next-a next-b]))))))))
