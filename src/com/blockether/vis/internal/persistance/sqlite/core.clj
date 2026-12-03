(ns ^{:clj-kondo/config '{:linters {:unused-public-var {:level :off}}}}
    com.blockether.vis.internal.persistance.sqlite.core
  "SQLite store - V1 schema implementation.

   Implements the persistence facade's `Store` protocol: `backend`, at the end
   of this file, hands the facade every op through `store-implementation`,
   which clj-kondo cannot expand, so the ns-level config above silences
   `:unused-public-var` for the whole file. The call surface is verified
   through the storage facade tests.

   Tables (V1__schema.sql):
     session_soul, session_state,
     session_turn_soul, session_turn_state,
     session_turn_iteration, llm_routing_event,
     extension_aggregate

   Connection lifecycle:
     (db-open! db-spec)   -> {:datasource ds :path ...}
     (db-close! store)    -> idempotent dispose"
  (:require [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.util :as util :refer [now-ms]]
            [com.blockether.vis.internal.foundation.shell-log :as shell-log]
            [com.blockether.vis.internal.janitor :as janitor]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.activity.event :as activity-event]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [charred.api :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.internal.persistance.sqlite.aggregate-json :as aggregate-json]
            [com.blockether.vis.internal.persistance.sqlite.maintenance :as maintenance]
            [com.blockether.vis.internal.persistance.sqlite.migration :as migration]
            [com.blockether.vis.internal.attachment.codec :as attachment-codec]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as attachment-storage]
            [com.blockether.vis.internal.native-libs :as native-libs]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.codec :refer
             [ds ->id ->uuid ->ref ->kw ->kw-back ->date new-uuid new-id normalize-status ->json
              <-json]]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [honey.sql :as sql]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [com.blockether.vis.internal.storage-codec :as storage-codec])
  (:import (com.zaxxer.hikari HikariConfig HikariDataSource HikariPoolMXBean SQLExceptionOverride
                              SQLExceptionOverride$Override)
           (java.io File RandomAccessFile)
           (java.nio.channels FileLock)
           (java.nio.file Files FileSystems LinkOption Paths)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)
           (java.sql SQLException)
           (java.util.concurrent.atomic AtomicLong)
           (javax.sql DataSource)
           (org.sqlite SQLiteConfig
                       SQLiteConfig$JournalMode
                       SQLiteConfig$SynchronousMode
                       SQLiteConfig$TransactionMode
                       SQLiteDataSource)))

;; Helpers

(defonce ^:private sqlite-write-lock (Object.))

(defn- run-statement!
  "Run the statement thunk `run`. On a shared-cache memory store, hold the Vis write lock.
   There, a writer that overlaps a reader or another writer fails at once with
   SQLITE_LOCKED, and the busy timeout does not wait. WAL-backed files keep concurrent
   statements.

   A statement that names a column or a table the store does not have fails with
   `migration/newer-store-error` when a newer Vis migrated the store (#455)."
  [db-info run]
  (try (if (= :memory (:mode db-info)) (locking sqlite-write-lock (run)) (run))
       (catch SQLException e
         (throw (or (when (re-find #"no such (column|table)" (str (ex-message e)))
                      (try (migration/newer-store-error (ds db-info) e)
                           (catch Throwable t (.addSuppressed e t) nil)))
                    e)))))

(defn- query-sql!
  [db-info statement]
  (run-statement!
    db-info
    ;; Do not let next.jdbc's connection-bound navigation callbacks leave the store.
    #(mapv (fn [row] (with-meta row nil))
           (jdbc/execute! (ds db-info) statement {:builder-fn rs/as-unqualified-lower-maps}))))

(defn- statement-weight
  "Retained size of a formatted read for [[read-statement]]. A blob or a long text
   parameter weighs more than the cache holds, so it is never kept."
  ^long [_ statement]
  (if (some #(or (bytes? %) (and (string? %) (< 4096 (count ^String %)))) (rest statement))
    Long/MAX_VALUE
    (+ 256 (* 2 (util/string-chars statement)))))

(def ^:private read-statement
  ;; The store reads a few dozen distinct queries again and again. Formatting one
  ;; cost more than running it, and an equal query formats to the same statement.
  (util/bounded-memoize sql/format 1024 (* 4 1024 1024) statement-weight))

(defn query!
  "Run a HoneySQL map and return rows with unqualified lower-case keys."
  [db-info q]
  (query-sql! db-info (read-statement q)))

(defn- query-map!
  "Build result values from JDBC rows without first building a map for each row.
   `f` must return a value that does not retain the JDBC row."
  [db-info f q]
  (run-statement!
    db-info
    #(into [] (map f) (jdbc/plan (ds db-info) (read-statement q)))))

(defn query-one! [db-info q] (first (query! db-info q)))

(defn execute! [db-info q] (run-statement! db-info #(jdbc/execute! (ds db-info) (sql/format q))))

(defn- ->segments-json
  "Timed transcript lines as the JSON its column holds, or nil when a recording has
   none: `{:start :end :text}` per line, in seconds, which is what a player needs to
   highlight the sentence that is sounding and to seek to one somebody clicked."
  [segments]
  (when (seq segments) (->json (mapv #(select-keys % [:start :end :text]) segments))))

(defn- <-segments-json
  "The column back as `{:start :end :text}` lines. `<-json` never keywordizes, so the
   keys are restored HERE rather than at every read site."
  [value]
  (not-empty (some->> value
                      <-json
                      (mapv #(update-keys % keyword)))))

(defn- ->blob
  "Serialize a value to a versioned JSON frame for a BLOB column."
  ^bytes [v]
  (storage-codec/encode v))

(defn- <-blob
  "Read the value in a BLOB column."
  [^bytes bs]
  (storage-codec/decode bs))

;; Error translation + bootstrap error normalization

(defn- causal-chain
  "Walk `(.getCause e)` until a fixed point or cycle is hit. Returns the
   chain in causal order (innermost first), bounded so a self-referential
   cause graph can't loop forever."
  [^Throwable e]
  (loop [acc
         []

         cur
         e

         seen
         #{}]

    (cond (nil? cur) (reverse acc)
          (contains? seen cur) (reverse acc)
          (>= (count acc) 16) (reverse acc)
          :else (recur (conj acc cur) (.getCause cur) (conj seen cur)))))

(def ^:private migration-checksum-mismatch-user-message
  (str "Database schema mismatch: the canonical V1 history could not be auto-repaired. "
       "Flyway repair normally realigns checksum and consolidated-migration metadata while "
       "preserving every application row; no database content was deleted."))

(defn- migration-checksum-mismatch?
  "True when any throwable in the causal chain looks like Flyway's
   migration checksum validation failure."
  [^Throwable e]
  (boolean (some (fn [^Throwable t]
                   (let [^String m (or (ex-message t) "")]
                     (or (.contains m "Migration checksum mismatch")
                         (.contains m "Migrations have failed validation"))))
                 (causal-chain e))))

(defn- maybe-wrap-db-open-error
  "Normalize known SQLite bootstrap failures into caller-facing user
   errors. Unknown failures pass through unchanged so fatal startup
   behavior remains unchanged."
  [^Throwable e]
  (if (migration-checksum-mismatch? e)
    (ex-info migration-checksum-mismatch-user-message
             {:vis/user-error true :type :vis/db-migration-checksum-mismatch}
             e)
    e))

(defn- sqlite-cantopen-message?
  "True when any link in the cause chain looks like a SQLite open failure."
  [^Throwable e]
  (boolean (some (fn [^Throwable t]
                   (let [^String m (or (ex-message t) "")]
                     (or (.contains m "[SQLITE_CANTOPEN]")
                         (.contains m "unable to open database file")
                         (.contains m "Unable to open the database file"))))
                 (causal-chain e))))

(defn db-error->user-message
  "Translate SQLite persistence exceptions into actionable user text.
   Return nil for non-SQLite errors so the facade can try other adapters
   or fall back to `(ex-message e)`."
  [^Throwable e]
  (when (sqlite-cantopen-message? e)
    (let [home
          (paths/vis-home)

          dbpath
          (str home "/vis.mdb/vis.db")

          dbdir
          (str home "/vis.mdb")

          dirf
          (File. dbdir)

          filef
          (File. dbpath)]

      (str
        "Vis database is unavailable. "
        "Expected file: " dbpath
        ". "
        (cond
          (not (.exists filef))
          "The file is missing - likely deleted while Vis was running. Restart Vis to recreate it."
          (not (.canWrite dirf)) (str "The directory " dbdir " is not writable by this process.")
          :else "The handle was lost mid-session. Restart Vis to reconnect.")))))

;; Schema install
;;
;; The Flyway runner and canonical V*__schema.sql files live in this
;; package under
;; `resources/db/sqlite/migration/`. We only point Flyway at that
;; classpath location. No schema DDL or repair DDL lives in Clojure.
;; The runner repairs drifted checksums and history left by V2+ files that were
;; consolidated back into the single canonical V1, and additively tops up columns
;; a store created by an older canonical V1 is missing (the DDL text still comes
;; from V1__schema.sql); it never recreates the DB.

(def ^:private MIGRATIONS "classpath:db/sqlite/migration")

(def ^:private project-folder-name-sql
  "Name each project that carries its whole folder path as its name by the last
   path segment. A project that a person named keeps its name."
  "UPDATE project
   SET name = substr(workspace_root,
                     length(rtrim(workspace_root, replace(workspace_root, '/', ''))) + 1)
   WHERE name = workspace_root
     AND trim(substr(workspace_root,
                     length(rtrim(workspace_root, replace(workspace_root, '/', ''))) + 1)) <> ''")

(def ^:private activity-search-id-keys
  "Presentation keys whose values are opaque identifiers, not text that a person searches."
  #{:id :argument-key :read-key :handle-id :group-token})

(defn- activity-search-text?
  "True when a text in the presentation value `x` holds `needle`, a lowercase query. It
   stops at the first match and skips identifiers."
  [x ^String needle]
  (cond (string? x) (str/includes? (str/lower-case ^String x) needle)
        (map? x) (reduce-kv (fn [_ k v]
                              (if (and (not (contains? activity-search-id-keys k))
                                       (activity-search-text? v needle))
                                (reduced true)
                                false))
                            false
                            x)
        (coll? x) (reduce (fn [_ v]
                            (if (activity-search-text? v needle) (reduced true) false))
                          false
                          x)
        :else false))

(defn- activity-search-match?
  "True when one presentation text of the invocation `row` holds `needle`, a lowercase
   query. Identifiers and JSON keys do not match."
  [row ^String needle]
  (activity-search-text? (:rows (activity/presentation (assoc activity/empty-state :rows [row])))
                         needle))

(def ^:private ^:const activity-search-chunk-rows
  "Most stored rows that one search task decodes and matches."
  256)

(def ^:private ^:const activity-search-chunk-bytes
  "Stored payload bytes after which a search task takes no more rows, so a history with
   long outputs also uses more cores."
  65536)

(defn- activity-search-chunks
  "The stored `rows` in order, as search tasks of bounded rows and payload bytes."
  [rows]
  (lazy-seq (when (seq rows)
              (loop [chunk
                     []

                     bytes
                     0

                     rows
                     rows]

                (if (and (seq rows)
                         (< (count chunk) (long activity-search-chunk-rows))
                         (< bytes (long activity-search-chunk-bytes)))
                  (recur (conj chunk (first rows))
                         (+ bytes (alength ^bytes (:payload (first rows))))
                         (rest rows))
                  (cons chunk (activity-search-chunks rows)))))))

(defn- activity-search-records
  "The decoded payloads of `rows` that match the query `q`: at most `limit`, and one more
   that only marks more pages. Chunks of rows decode in parallel, in order, only until the
   page is full."
  [rows q limit]
  (let [needle
        (str/lower-case q)

        matches
        (fn [chunk]
          (into []
                (comp (map #(<-blob (:payload %))) (filter #(activity-search-match? % needle)))
                chunk))

        chunks
        (activity-search-chunks rows)]

    (into []
          (comp cat (take (inc (long limit))))
          (if (next chunks) (pmap matches chunks) (map matches chunks)))))

(defn- activity-search-column?
  "True while an older store still has `activity_invocation.search_text`. The column is
   NOT NULL, so a new row gives it an empty text until `drop-activity-search-text!` drops it."
  [db-info]
  (boolean (seq (query-sql! db-info
                            [(str
                               "SELECT 1 AS present FROM pragma_table_info('activity_invocation')"
                               " WHERE name = 'search_text'")]))))

(def ^:private activity-search-blank-sql
  "Empty the search text of the invocations in one rowid range."
  (str "UPDATE activity_invocation SET search_text = '' "
       "WHERE rowid > ? AND rowid <= ? AND search_text <> ''"))

(def ^:private activity-search-blank-rows
  "Rowids in one short transaction of the search text rewrite."
  2000)

(defn- drop-activity-search-text!
  "Drop `activity_invocation.search_text`. Activity search matches the decoded payloads
   of one history, so the plain copy of each presentation is not necessary: it held
   2.4 GB of a 17 GB store. The text is emptied first in short transactions, so the
   DROP that builds the table again holds the write lock for seconds, not for a minute.
   Answer `:low-disk` when there is no space for that copy."
  [^DataSource ds]
  (let [db-info {:datasource ds :conn ds}]
    (when (activity-search-column? db-info)
      (let [top (long (or (:top (jdbc/execute-one!
                                  ds
                                  ["SELECT max(rowid) AS top FROM activity_invocation"]
                                  {:builder-fn rs/as-unqualified-lower-maps}))
                          0))]
        (loop [after 0]
          (when (< after top)
            (let [to (+ after (long activity-search-blank-rows))]
              (jdbc/execute! ds [activity-search-blank-sql after to])
              (recur to)))))
      (migration/drop-column! ds MIGRATIONS "activity_invocation" "search_text"))))

(defn- retired-store-rewrite!
  "A store rewrite that a later rewrite made unnecessary. It keeps its place in
   `store-rewrites`, so the count in `PRAGMA user_version` keeps its meaning."
  [_ds]
  nil)

(defn- form-with-activity-reference
  "`form` with only the id of its durable Activity history. The history holds the
   state, counts, and rows; [[with-activity-pages]] reads them back."
  [form]
  (if-let [aid (and (map? form) (get-in form [:activity :history :id]))]
    (assoc form :activity {:history {:id aid}})
    form))

(defn- forms-without-code-source
  "`forms` without the source of a single form that repeats the iteration `code`.
   [[forms-with-code-source]] gives it back from the `code` column."
  [forms code]
  (let [form (first forms)]
    (if (and (= 1 (count forms)) (map? form) (some? code) (= code (:src form)))
      [(dissoc form :src)]
      forms)))

(defn- forms-with-code-source
  "`forms` with the source that [[forms-without-code-source]] left in the `code` column."
  [forms code]
  (let [form (first forms)]
    (if (and (= 1 (count forms)) (map? form) (some? code) (not (contains? form :src)))
      [(assoc form :src code)]
      forms)))

(defn- activity-page-projection
  "The page projection of `history` over its ordered `records` after a sequence.
   `records` holds at most one record past `limit`; that record only marks more pages."
  [history records after limit]
  (let [metadata
        (<-blob (:metadata history))

        page
        (fn [selected more?]
          (assoc (activity/presentation (assoc metadata :rows selected))
            :history {:id (:id history)
                      :revision (:revision history)
                      :total (reduce + 0 (vals (:counts metadata)))
                      :after after
                      :next-after (when more? (:sequence (peek selected)))}))

        total
        (count records)

        n
        (min (long limit) total)

        prefix
        (fn [k]
          (page (into [] (take k) records) (> total (long k))))

        fits?
        (fn [projection]
          (<= (activity/byte-size projection) (long activity-contract/page-byte-target)))

        whole
        (prefix n)]

    ;; A single invocation is indivisible: byte targets only split between records.
    ;; The longest prefix that fits, found by halving: one projection per probe, where
    ;; dropping one record at a time projected the page again for each record.
    (if (or (<= n 1) (fits? whole))
      whole
      (loop [lo
             1

             hi
             n]

        (if (<= (- hi lo) 1)
          (prefix lo)
          (let [mid (quot (+ lo hi) 2)]
            (if (fits? (prefix mid)) (recur mid hi) (recur lo mid))))))))

(defn- activity-page-rows
  "The stored rows of one bounded keyset page of the Activity `history` row, without an
   owner check. Holds one row past `limit`, which only marks more pages. A search holds
   each later row: [[activity-search-records]] matches their payloads."
  [db history {:keys [after limit q] :or {after 0 limit activity-contract/page-row-limit}}]
  (query! db
          (cond-> {:select [:payload]
                   :from [:activity_invocation]
                   :where [:and [:= :history_id (:id history)] [:> :sequence after] [:= :visible 1]]
                   :order-by [[:sequence :asc]]}
            (str/blank? q)
            (assoc :limit (inc (long limit))))))

(def ^:private activity-first-records-sql
  "The visible records of each history up to one past the page row limit, in order.
   The caller appends the `IN` list of history ids."
  "SELECT history_id, payload FROM (
     SELECT history_id, sequence, payload,
            row_number() OVER (PARTITION BY history_id ORDER BY sequence) AS n
     FROM activity_invocation WHERE visible = 1 AND history_id IN (")

(defn- activity-first-pages
  "The first Activity page of each history id in `aids`, keyed by id. Two queries
   for each 500 ids, so a long transcript does not pay one query for each form."
  [db-info aids]
  (reduce
    (fn [result batch]
      (let [in-list
            (str/join "," (repeat (count batch) "?"))

            histories
            (query-sql! db-info
                        (into [(str "SELECT * FROM activity_history WHERE id IN (" in-list ")")]
                              batch))

            records
            (group-by :history_id
                      (query-sql! db-info
                                  (into [(str activity-first-records-sql
                                              in-list
                                              ")) WHERE n <= ? ORDER BY history_id, n")]
                                        (conj (vec batch)
                                              (inc (long activity-contract/page-row-limit))))))]

        (reduce (fn [result history]
                  (assoc result
                    (:id history) (activity-page-projection
                                    history
                                    (mapv #(<-blob (:payload %)) (get records (:id history)))
                                    0
                                    activity-contract/page-row-limit)))
                result
                histories)))
    {}
    (partition-all 500 aids)))

(defn- activity-page-needed
  "The history id of `form` when its Activity rows live only in that history."
  [form]
  (when (and (map? form) (map? (:activity form)) (not (contains? (:activity form) :rows)))
    (some-> (get-in form [:activity :history :id])
            str)))

(defn- with-activity-pages
  "`iterations` with the Activity that [[form-with-activity-reference]] left in its
   history. A settled history no longer changes, so its first page is the form's snapshot.
   A form whose history is gone has no Activity: a projection needs its state and counts."
  [db-info iterations]
  (let [aids (into [] (comp (mapcat :forms) (keep activity-page-needed) (distinct)) iterations)]
    (if (empty? aids)
      (vec iterations)
      (let [pages (activity-first-pages db-info aids)
            hydrate (fn [form]
                      (if-let [aid (activity-page-needed form)]
                        (if-let [page (get pages aid)]
                          (assoc form :activity page)
                          (dissoc form :activity))
                        form))]

        (mapv (fn [iteration]
                (cond-> iteration
                  (:forms iteration)
                  (update :forms #(mapv hydrate %))))
              iterations)))))

(def ^:private activity-rows-batch-sql
  "The next batch of iterations with tool calls after a rowid, for the Activity row rewrite."
  "SELECT rowid AS row_id, tool_calls FROM session_turn_iteration
   WHERE rowid > ? AND tool_calls IS NOT NULL ORDER BY rowid LIMIT 200")

(def ^:private activity-rows-update-sql
  "Replace the tool calls of one iteration unless another write changed them."
  "UPDATE session_turn_iteration SET tool_calls = ? WHERE rowid = ? AND tool_calls = ?")

(defn- drop-stored-activity-rows!
  "Drop the copy of Activity rows that older stores kept inside each iteration's tool calls.
   A form keeps its copy unless its history gives back the same rows: older Vis versions
   grouped and shortened rows differently. Each batch commits, so an interrupted rewrite
   continues at the next open."
  [^DataSource ds]
  (let [opts
        {:builder-fn rs/as-unqualified-lower-maps}

        db-info
        {:datasource ds :conn ds}

        stored-aid
        (fn [form]
          (when (and (map? form) (contains? (:activity form) :rows))
            (some-> (get-in form [:activity :history :id])
                    str)))]

    (loop [after 0]
      (let [rows (jdbc/execute! ds [activity-rows-batch-sql after] opts)]
        (when (seq rows)
          (let [decoded (mapv #(assoc % :forms (<-blob (:tool_calls %))) rows)
                aids (into [] (comp (mapcat :forms) (keep stored-aid) (distinct)) decoded)
                pages (if (seq aids) (activity-first-pages db-info aids) {})
                replayable (fn [form]
                             (let [aid (stored-aid form)]
                               (if (and aid
                                        (contains? pages aid)
                                        (= (get-in form [:activity :rows]) (:rows (get pages aid))))
                                 (form-with-activity-reference form)
                                 form)))
                changed (keep (fn [{:keys [row_id tool_calls forms]}]
                                (let [kept (mapv replayable forms)]
                                  (when (not= kept forms) [(->blob kept) row_id tool_calls])))
                              decoded)]

            (when (seq changed)
              (jdbc/with-transaction [tx ds]
                                     (with-open [ps (jdbc/prepare tx [activity-rows-update-sql])]
                                       (jdbc/execute-batch! ps (vec changed))))))
          (recur (:row_id (peek rows))))))))

(defn- store-request-roots!
  "`health` with its root list stored once in `request_roots` and named by its digest.
   Each request of a session repeats the same list: it was 61% of the request health."
  [db-info health]
  (if-let [roots (not-empty (:roots health))]
    (let [data (->blob roots)
          digest (util/sha256-hex data)]

      (execute! db-info
                {:insert-into :request_roots
                 :values [{:digest digest :roots data}]
                 :on-conflict [:digest]
                 :do-nothing true})
      (-> health
          (dissoc :roots)
          (assoc :roots-digest digest)))
    health))

(defn- request-roots
  "The root lists of `digests`, keyed by digest. One query for each 500 digests."
  [db-info digests]
  (into {}
        (comp (partition-all 500)
              (mapcat #(query! db-info
                               {:select [:digest :roots]
                                :from :request_roots
                                :where [:in :digest (vec %)]}))
              (map (juxt :digest (comp <-blob :roots))))
        (distinct digests)))

(defn- health-with-roots
  "`health` with the root list that [[store-request-roots!]] stored once."
  [health roots-by-digest]
  (if-let [digest (:roots-digest health)]
    (-> health
        (dissoc :roots-digest)
        (assoc :roots (get roots-by-digest digest [])))
    health))

(defn- with-request-roots
  "`iterations` with the root lists of their request health."
  [db-info iterations]
  (let [digests (into [] (keep #(get-in % [:request-health :roots-digest])) iterations)]
    (if (empty? digests)
      (vec iterations)
      (let [roots-by-digest (request-roots db-info digests)]
        (mapv
          #(cond-> % (:request-health %) (update :request-health health-with-roots roots-by-digest))
          iterations)))))

(def ^:private request-health-batch-sql
  "The next batch of iterations with request health after a rowid."
  (str "SELECT rowid AS row_id, request_health FROM session_turn_iteration "
       "WHERE rowid > ? AND request_health IS NOT NULL ORDER BY rowid LIMIT 500"))

(def ^:private request-health-update-sql
  "Replace the request health of one iteration unless another write changed it."
  "UPDATE session_turn_iteration SET request_health = ? WHERE rowid = ? AND request_health = ?")

(defn- store-request-roots-once!
  "Store the root list of each older request health once, in `request_roots`. Each
   batch commits, so an interrupted rewrite continues at the next open."
  [^DataSource ds]
  (let [opts {:builder-fn rs/as-unqualified-lower-maps}]
    (loop [after 0]
      (let [rows (jdbc/execute! ds [request-health-batch-sql after] opts)]
        (when (seq rows)
          (jdbc/with-transaction [tx ds]
                                 (let [db-info {:datasource tx :conn tx}]
                                   (doseq [{:keys [row_id request_health]} rows
                                           :let [health (<-blob request_health)]
                                           :when (seq (:roots health))]

                                     (jdbc/execute! tx
                                                    [request-health-update-sql
                                                     (->blob (store-request-roots! db-info health))
                                                     row_id request_health]))))
          (recur (:row_id (peek rows))))))))

(def ^:private form-source-batch-sql
  "The next batch of iterations with tool calls after a rowid, with their code."
  (str "SELECT rowid AS row_id, code, tool_calls FROM session_turn_iteration "
       "WHERE rowid > ? AND tool_calls IS NOT NULL ORDER BY rowid LIMIT 200"))

(defn- drop-code-form-sources!
  "Drop the source of each single form that repeats its iteration `code`, and store the
   tool calls of older stores with zstd: some had no compression or LZ4. Each batch
   commits, so an interrupted rewrite continues at the next open."
  [^DataSource ds]
  (let [opts {:builder-fn rs/as-unqualified-lower-maps}]
    (loop [after 0]
      (let [rows (jdbc/execute! ds [form-source-batch-sql after] opts)]
        (when (seq rows)
          (let [changed (keep (fn [{:keys [row_id code tool_calls]}]
                                (let [forms (<-blob tool_calls)
                                      kept (forms-without-code-source forms code)
                                      data (->blob kept)]

                                  (when (or (not= kept forms)
                                            (< (alength ^bytes data) (alength ^bytes tool_calls)))
                                    [data row_id tool_calls])))
                              rows)]
            (when (seq changed)
              (jdbc/with-transaction [tx ds]
                                     (with-open [ps (jdbc/prepare tx [activity-rows-update-sql])]
                                       (jdbc/execute-batch! ps (vec changed))))))
          (recur (:row_id (peek rows))))))))

(defn- drop-log-table!
  "Drop the `log` table of older stores. Diagnostics go only to the log files in
   `~/.vis/logs/`. Each index is dropped in its own statement, so that no one write
   holds the database lock for long."
  [^DataSource ds]
  (doseq [{:keys [name]} (jdbc/execute!
                           ds
                           [(str "SELECT name FROM sqlite_master"
                                 " WHERE type = 'index' AND tbl_name = 'log' AND sql IS NOT NULL")]
                           {:builder-fn rs/as-unqualified-lower-maps})]
    (jdbc/execute! ds [(str "DROP INDEX IF EXISTS \"" name "\"")]))
  (jdbc/execute! ds ["DROP TABLE IF EXISTS log"]))

(defn- drop-improve-tables!
  "Drop the `improve_record` and `improve` tables of older stores. The Improve workflow
   is removed. Each table is dropped in its own statement, so that no one write holds
   the database lock for long."
  [^DataSource ds]
  (jdbc/execute! ds ["DROP TABLE IF EXISTS improve_record"])
  (jdbc/execute! ds ["DROP TABLE IF EXISTS improve"]))

(defn- drop-council-machine-table!
  "Drop the `council_machine` table of older stores. It held the machine name of the removed
   Council Rooms."
  [^DataSource ds]
  (jdbc/execute! ds ["DROP TABLE IF EXISTS council_machine"]))

;; Team clocks
;;
;; A team is the agents that worked in one turn of a leader. Its clock is the time in which at
;; least one of them worked. The store keeps it, so no reader adds the tasks of the agents again.

(defn- turn-at
  "The id of the last turn of `marks` that started at `ms` or before, or nil. `marks` are the
   turns of a leader as `[created-ms turn-id]` pairs, oldest first."
  [marks ms]
  (some->> marks
           (take-while #(<= (long (first %)) (long ms)))
           last
           second))

(defn- derived-turn-ids
  "The leader turns of an agent from before `session_agent.turn_ids`: the turn that started it
   (`team`), then the turn of each task that started at one of `starts`. A ping resumes an agent
   only while its leader runs a turn, so a task belongs to the last turn that started before it."
  [marks team starts]
  (into [team] (comp (keep #(turn-at marks %)) (remove #{team}) (distinct)) starts))

(defn- task-starts
  "The start in epoch ms of each task of an agent: `runs` is the decoded JSON of its earlier
   tasks, and `resumed-at` the start of its follow-up task."
  [runs resumed-at]
  (filterv number? (conj (mapv #(get % "start") runs) resumed-at)))

(def ^:private end-statuses
  "The statuses that end a task of an agent."
  #{"completed" "failed" "cancelled" "budget_limited"})

(def ^:private runs-with-ended-task
  "The SQL value of `session_agent.runs` with the task that ended as its last item. SQLite reads
   the old row values, so this goes into the write that starts the next task. A task without an
   iteration starts at its end, so it adds no time."
  [:json_insert [:coalesce :runs "[]"] "$[#]"
   [:json_object "start" [:coalesce :started_at :finished_at :resumed_at :created_at] "end"
    [:coalesce :finished_at :started_at :resumed_at :created_at] "status" :status "outcome"
    :outcome]])

(defn- busy-since
  "The start in epoch ms of the work that agent `row` does now, or nil. An agent works from the
   first model iteration of its task (`started_at`) to the end of that task, so a task that
   waits in the queue is no work."
  [{:keys [started_at finished_at status]}]
  (when (and (number? started_at) (nil? finished_at) (contains? #{"queued" "running"} status))
    (long started_at)))

(defn- agent-spans
  "The work of an agent row as `[start end]` pairs in epoch ms: its earlier tasks, then its
   current task from its first model iteration. The current end is nil while the agent works
   (`busy-since`). A task without an iteration or without an end time has no span."
  [{:keys [started_at finished_at] :as row} runs]
  (let [earlier (into []
                      (keep (fn [run]
                              (let [from (get run "start")
                                    to (get run "end")]

                                (when (and (number? from) (number? to)) [(long from) (long to)]))))
                      runs)]
    (cond (busy-since row) (conj earlier [(long started_at) nil])
          (and (number? started_at) (number? finished_at))
          (conj earlier [(long started_at) (max (long started_at) (long finished_at))])
          :else earlier)))

(defn- team-clock
  "The clock of a team from the work `spans` of its agents. `:worked_ms` is the time of the
   work that ended, with each overlap counted one time. `:busy_since` is the start of the work
   that still continues, or nil. Nil for a team without work."
  [spans]
  (when-let [spans (seq (sort-by first spans))]
    (let [merged (reduce (fn [out [start end]]
                           (let [[from to :as prior] (peek out)]
                             (if (and prior (or (nil? to) (<= (long start) (long to))))
                               (conj (pop out)
                                     [from (when (and to end) (max (long to) (long end)))])
                               (conj out [start end]))))
                         []
                         spans)
          open (when (nil? (second (peek merged))) (peek merged))]

      {:worked_ms (transduce (map (fn [[start end]]
                                    (max 0 (- (long end) (long start)))))
                             +
                             0
                             (cond-> merged
                               open
                               pop))
       :busy_since (first open)})))

(defn- refresh-teams!
  "Store the clock of each team of leader `leader-id` from its agent rows. This is the one
   writer of `session_team`. Each write that changes when an agent worked calls it in the same
   transaction. It writes only a clock that changed, so a repeat changes nothing."
  [tx-info leader-id]
  (let [leader
        (str leader-id)

        clocks
        (->> (query! tx-info
                     {:select [:team_id :turn_ids :status :started_at :finished_at :runs]
                      :from :session_agent
                      :where [:= :leader_id leader]})
             (reduce (fn [teams row]
                       (let [spans (agent-spans row
                                                (some-> (:runs row)
                                                        <-json))]
                         (reduce #(update %1 %2 (fnil into []) spans)
                                 teams
                                 (or (seq (some-> (:turn_ids row)
                                                  <-json))
                                     [(:team_id row)]))))
                     {})
             (into {}
                   (keep (fn [[turn spans]]
                           (when-let [clock (team-clock spans)]
                             [turn clock])))))

        stored
        (into {}
              (map (juxt :turn_id #(select-keys % [:worked_ms :busy_since])))
              (query! tx-info
                      {:select [:turn_id :worked_ms :busy_since]
                       :from :session_team
                       :where [:= :leader_id leader]}))]

    (doseq [[turn clock]
            clocks

            :when (not= clock (get stored turn))]

      (execute! tx-info
                {:insert-into :session_team
                 :values [(assoc clock
                            :leader_id leader
                            :turn_id turn)]
                 :on-conflict [:leader_id :turn_id]
                 :do-update-set [:worked_ms :busy_since]}))
    (when-let [stale (seq (remove clocks (keys stored)))]
      (execute! tx-info
                {:delete-from :session_team
                 :where [:and [:= :leader_id leader] [:in :turn_id stale]]}))))

(defn- store-agent-teams!
  "Give each subagent of an older store its leader turns (`turn_ids`), then each team its clock.
   Older stores kept neither: the gateway found the turns of a follow-up task from the turn times
   at each read. One transaction; a row that already has its turns stays as it is."
  [^DataSource ds]
  (jdbc/with-transaction
    [tx ds]
    (let [db-info
          {:datasource tx :conn tx}

          marks
          (memoize (fn [leader]
                     (mapv (juxt :created_at :id)
                           (query! db-info
                                   {:select [:ts.id :ts.created_at]
                                    :from [[:session_turn_soul :ts]]
                                    :join [[:session_state :st] [:= :st.id :ts.session_state_id]]
                                    :where [:= :st.session_soul_id leader]
                                    :order-by [[:ts.created_at :asc] [:ts.position :asc]]}))))]

      (doseq [{:keys [session_id leader_id team_id runs resumed_at]}
              (query! db-info
                      {:select [:session_id :leader_id :team_id :runs :resumed_at]
                       :from :session_agent
                       :where [:and [:= :turn_ids nil] [:<> :runs nil]]})

              :let [turns
                    (derived-turn-ids (marks leader_id)
                                      team_id
                                      (task-starts (<-json runs) resumed_at))]
              :when (next turns)]

        (execute! db-info
                  {:update :session_agent
                   :set {:turn_ids (->json turns)}
                   :where [:and [:= :session_id session_id] [:= :turn_ids nil]]}))
      (doseq [{:keys [leader_id]} (query! db-info
                                          {:select-distinct [:leader_id] :from :session_agent})]
        (refresh-teams! db-info leader_id)))))

(defn- store-team-clocks!
  "Store the clock of each team again. A store from before `session_agent.started_at` kept
   clocks that counted the time in the queue as work. One transaction."
  [^DataSource ds]
  (jdbc/with-transaction [tx ds]
                         (let [db-info {:datasource tx :conn tx}]
                           (doseq [{:keys [leader_id]} (query! db-info
                                                               {:select-distinct [:leader_id]
                                                                :from :session_agent})]
                             (refresh-teams! db-info leader_id)))))

(defn- queue-attachment-compaction!
  "Let each stored payload of at least `attachment-codec/min-bytes` wait for one
   compaction. A store from before the storage codec compacted only images, so its
   other payloads were never compressed."
  [^DataSource ds]
  (jdbc/execute! ds
                 [(str "UPDATE session_attachment SET compaction_pending = 1 "
                       "WHERE bytes IS NOT NULL AND storage_codec = ? AND length(bytes) >= ?")
                  attachment-codec/raw (long attachment-codec/min-bytes)]))

(defn- move-attachment-bytes-last!
  "Build `session_attachment` again with `bytes` as its last column. In an older store
   each column after the payload BLOB made a read of the row metadata read the whole
   payload: on a 3.4 GB store, one scan of `created_at` read 3.4 GB in 20 s."
  [^DataSource ds]
  (migration/reorder-table! ds MIGRATIONS "session_attachment"))

(defn- requeue-unpacked-attachments!
  "Let each stored `raw` payload that is not a PNG or a JPEG wait for one more
   compaction. A native build of the first storage codec failed its zstd check
   after it took the row, so a compressible payload stayed `raw`. A PNG or a JPEG
   kept its own result, because its zstd frame did not save enough to be checked.
   Another pass costs one zstd frame for each payload."
  [^DataSource ds]
  (jdbc/execute! ds
                 [(str "UPDATE session_attachment SET compaction_pending = 1 "
                       "WHERE bytes IS NOT NULL AND storage_codec = ? AND length(bytes) >= ? "
                       "AND COALESCE(media_type, '') NOT IN ('image/png', 'image/jpeg')")
                  attachment-codec/raw (long attachment-codec/min-bytes)]))

(defn- store-attachment-lengths!
  "Give each stored `raw` payload its byte length as its size. An older writer kept the
   size that the caller declared, so a row could claim 48 MiB for five bytes and a
   size check refused it. A `zstd` row got its size from its bytes already."
  [^DataSource ds]
  (jdbc/execute! ds
                 [(str "UPDATE session_attachment SET size_bytes = length(bytes) "
                       "WHERE bytes IS NOT NULL AND storage_codec = ? "
                       "AND size_bytes IS NOT length(bytes)") attachment-codec/raw]))

(defn- queue-unmeasured-recordings!
  "Let each stored `raw` recording that has no duration and waveform wait for one more
   compaction. A compactor before [[com.blockether.vis.internal.attachment.audio-compact]]
   kept a recording as it arrived, so a client loaded all of it before it showed a player."
  [^DataSource ds]
  (jdbc/execute! ds
                 [(str "UPDATE session_attachment SET compaction_pending = 1 "
                       "WHERE bytes IS NOT NULL AND storage_codec = ? AND length(bytes) >= ? "
                       "AND media_type LIKE 'audio/%' "
                       "AND id NOT IN (SELECT attachment_id FROM session_attachment_audio)")
                  attachment-codec/raw (long attachment-codec/min-bytes)]))

(defn- store-upload-kinds!
  "Give each file that a person sent its own kind. An older store wrote the kind
   image for every file that a person sent, also for a recording or a PDF."
  [^DataSource ds]
  (doseq [{:keys [id media_type]}
          (jdbc/execute! ds
                         [(str "SELECT id, media_type FROM session_attachment "
                               "WHERE kind = 'image' AND session_turn_iteration_id IS NULL "
                               "AND tool_call_id IS NULL AND media_type NOT LIKE 'image/%'")]
                         {:builder-fn rs/as-unqualified-lower-maps})]
    (jdbc/execute! ds
                   ["UPDATE session_attachment SET kind = ? WHERE id = ?"
                    (attachments/stored-kind media_type) id])))

(declare sqlite-write-tx!)

(defn- store-council-workspaces! [ds]
  (sqlite-write-tx! {:datasource ds}
                    #(migration/migrate-council-workspaces! (:conn %))))

(def ^:private store-rewrites
  "One-time data rewrites of older stores, in order. `PRAGMA user_version` counts the
   rewrites that a store has already done. Append new rewrites; never reorder them."
  [retired-store-rewrite! drop-stored-activity-rows! drop-log-table! drop-improve-tables!
   drop-council-machine-table! store-agent-teams! store-team-clocks! queue-attachment-compaction!
   move-attachment-bytes-last! requeue-unpacked-attachments! store-attachment-lengths!
   drop-activity-search-text! store-request-roots-once! drop-code-form-sources!
   queue-unmeasured-recordings! store-upload-kinds! store-council-workspaces!])

(defn- rewrites-done
  "The count of the store rewrites that this store has already done."
  ^long [^DataSource ds]
  (long (:user_version (jdbc/execute-one! ds
                                          ["PRAGMA user_version"]
                                          {:builder-fn rs/as-unqualified-lower-maps}))))

(defn- rewrite-older-store!
  "Run each store rewrite that this store has not done yet, and record each one.
   A rewrite that needs more disk space stays due. A stopped run starts again at
   the next open. Return true if at least one rewrite completed."
  [^DataSource ds]
  (let [done (rewrites-done ds)]
    (loop [n done]
      (if-let [rewrite! (get store-rewrites n)]
        (if (= :low-disk (rewrite! ds))
          (> n done)
          (let [next-n (inc n)]
            (jdbc/execute! ds [(str "PRAGMA user_version = " next-n)])
            (recur next-n)))
        (> n done)))))

(defn- install-schema!
  ([ds] (install-schema! ds {}))
  ([^DataSource ds opts]
   (migration/migrate! ds MIGRATIONS opts)
   ;; The store rewrites run later, in the janitor. A client reads the team clocks before that,
   ;; so the open stores them again itself: no reader gets a clock that counts the queue.
   (when (<= (rewrites-done ds) (.indexOf ^java.util.List store-rewrites store-team-clocks!))
     (store-team-clocks! ds))
   ;; Council readers must see the new group IDs before the janitor runs.
   (when (<= (rewrites-done ds) (.indexOf ^java.util.List store-rewrites store-council-workspaces!))
     (store-council-workspaces! ds))
   ;; Projects show their name, never their path: rename the path-named ones once.
   (jdbc/execute! ds [project-folder-name-sql])))

(defn- claim-store!
  "Claim the store directory `dir` for this process, and answer true when another
   process already holds it. Do not claim a shared store if its values first
   need an update. A store that this process claimed before also reads as held:
   its first open already updated the store format."
  [ds ^String dir]
  (let [f
        (File. dir)

        shared?
        (and (= :held (paths/claim-state f)) (migration/shared-store? ds))]

    (paths/claim-dir! f)
    shared?))

;; Connection management
;;
;; xerial's `SQLiteConnectionPoolDataSource` is a JNDI-shaped façade
;; that opens a NEW physical SQLite connection on every
;; `getConnection()` - it does NOT pool. We replace it with HikariCP:
;; an underlying `SQLiteDataSource` configured via `SQLiteConfig`
;; (WAL with a bounded `-wal` sidecar, NORMAL sync, FK enforcement,
;; 30s busy timeout) is wrapped
;; in a `HikariDataSource` with a small fixed pool. SQLite WAL allows
;; N readers + 1 writer, so 5 connections give read concurrency
;; without amplifying writer contention. The pool keeps physical
;; connections alive for the process lifetime (no idle eviction,
;; no maxLifetime recycling - unlike a network DB, SQLite handles
;; have no equivalent of a connection drop). `db-close!` actually
;; closes the pool now, so db-dispose-connection! releases handles
;; deterministically.

(def ^:private wal-size-limit-bytes
  "Cap on the `-wal` sidecar file, in bytes (16 MiB).

   SQLite's default `journal_size_limit` is -1: a checkpoint hands the WAL pages
   back to the database but NEVER gives the FILE back, so one oversized
   transaction leaves the sidecar at its high-water mark for the life of the
   store. Measured on a developer machine: a 112.5 MB `vis.db-wal` holding 156
   live frames (624 KB) — 99% of the file was space nothing could reclaim.

   With a limit set, SQLite truncates the sidecar back to it on the first commit
   after a checkpoint resets the WAL. 16 MiB is 4x the 1000-page (~4 MB)
   autocheckpoint threshold, so steady-state writes never reach it and only a
   burst — a large attachment row — pays a single truncate."
  (* 16 1024 1024))

(defn- ensure-native-temp-dir!
  "Keep xerial's cleanup scan inside a private SQLite directory, not system temp.
   Respect an explicit org.sqlite.tmpdir; resolve the default only at runtime."
  []
  (locking org.sqlite.SQLiteJDBCLoader
    (native-libs/stage-sqlite!)
    (or (System/getProperty "org.sqlite.tmpdir")
        (let [dir
              (Paths/get (paths/vis-home) (into-array String ["native" "sqlite"]))

              attrs
              (if (contains? (.supportedFileAttributeViews (FileSystems/getDefault)) "posix")
                (into-array FileAttribute
                            [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                                     "rwx------"))])
                (make-array FileAttribute 0))]

          (Files/createDirectories dir attrs)
          (when-not (Files/isDirectory dir (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
            (throw (java.io.IOException.
                     "SQLite native temp path must be a directory, not a symlink")))
          (let [path (str (.toAbsolutePath dir))]
            (System/setProperty "org.sqlite.tmpdir" path)
            path)))))

(defn- raw-sqlite-datasource
  "Build a configured xerial `SQLiteDataSource` (the plain non-pooled
   one). All pragmas (`journal_mode=WAL`, `synchronous=NORMAL`,
   `transaction_mode=IMMEDIATE`, `foreign_keys=ON`, `busy_timeout=30000`,
   `journal_size_limit=`[[wal-size-limit-bytes]]) are set on the
   `SQLiteConfig`, so every Hikari-handed connection inherits them.

   The returned object is what we hand to Hikari as its underlying
   DataSource; callers should NOT call `getConnection` on this directly."
  ^DataSource [^String url]
  (ensure-native-temp-dir!)
  (let [cfg
        (doto (SQLiteConfig.)
          (.setJournalMode SQLiteConfig$JournalMode/WAL)
          (.setSynchronous SQLiteConfig$SynchronousMode/NORMAL)
          (.setTransactionMode SQLiteConfig$TransactionMode/IMMEDIATE)
          (.enforceForeignKeys true)
          (.setBusyTimeout 30000)
          (.setJournalSizeLimit (int wal-size-limit-bytes)))

        ds
        (SQLiteDataSource. cfg)]

    (.setUrl ds url)
    ds))

(def ^:private pool-max-size
  "One pool now serves the WHOLE process per database file (see
   `acquire-disk-pool!`), where every environment used to get its own pool of
   5. Size it for the gateway's request threads instead: SQLite WAL runs N
   concurrent readers against 1 writer, and an idle SQLite handle costs a file
   descriptor and a few KiB."
  (max 8 (min 16 (* 2 (.availableProcessors (Runtime/getRuntime))))))

(def ^:private leak-detection-ms
  "Hikari's leak-detection threshold in ms, 0 = off. Read once at runtime from
   `vis.db.leak-detection-ms`; Hikari itself rejects anything under 2000."
  (delay (try (let [v (Long/parseLong (System/getProperty "vis.db.leak-detection-ms" "0"))]
                (if (pos? v) (max 2000 v) 0))
              (catch Exception _ 0))))

(defn- ended-transaction-override
  "Evict a connection when the driver says that no transaction is active. SQLite ends a
   transaction by itself on some errors; next.jdbc then cannot roll back and keeps
   autoCommit off, and Hikari returns the connection with that state. Each later borrower
   then failed on close with `cannot rollback - no transaction is active`, and that error
   hid its real one. An evicted connection also closes without that error. Each pool gets
   a new instance: native-image refuses a top-level instance in the image heap."
  ^SQLExceptionOverride []
  (reify
    SQLExceptionOverride
      (adjudicate [_ e]
        (if (some-> (.getMessage e)
                    (str/includes? "no transaction is active"))
          SQLExceptionOverride$Override/MUST_EVICT
          SQLExceptionOverride$Override/CONTINUE_EVICT))))

(defn- pooled-datasource
  "Wrap `raw-ds` in a HikariCP pool. `pool-name` is the JMX name and
   shows up in thread names (`HikariPool-vis-rlm-disk-1`), which
   makes debugging far easier when there are multiple envs alive.

   Pool sizing for SQLite WAL:
     maximumPoolSize = `pool-max-size` - concurrent readers for the whole
                            process; writes serialize on `sqlite-write-lock`
                            and the 30s busy timeout regardless.
     minimumIdle     = 1  - keep one connection warm; cold-start cost
                            on SQLite is small, but eliminating it
                            removes one source of `[SQLITE_CANTOPEN]`
                            jitter on the very first request.
     idleTimeout     = 0  - SQLite handles are cheap to keep; the
                            pool keeps them alive and the WAL state
                            stays warm.
     maxLifetime     = 0  - no network drop concern; recycling adds
                            zero value and creates spurious opens.
     leakDetectionThreshold = OFF unless `-Dvis.db.leak-detection-ms=N`.
                              Hikari implements the detector by allocating
                              `new Exception(\"Apparent connection leak detected\")`
                              - a full stack-trace fill - on EVERY checkout, so
                              the future report has a trace to print. A JFR
                              profile of a live gateway showed it as the single
                              largest allocation site: 17 checkouts a second,
                              each paying for a leak that never happens. It is a
                              debugging aid; arm it when hunting one."
  ^HikariDataSource [^DataSource raw-ds ^String pool-name]
  (let [cfg (doto (HikariConfig.)
              (.setPoolName pool-name)
              (.setDataSource raw-ds)
              (.setMaximumPoolSize pool-max-size)
              (.setMinimumIdle 1)
              (.setConnectionTimeout 30000)
              (.setIdleTimeout 0)
              (.setMaxLifetime 0)
              (.setLeakDetectionThreshold (long @leak-detection-ms))
              (.setExceptionOverride (ended-transaction-override)))]
    (HikariDataSource. cfg)))

(def ^:private ^String DB_FILENAME "vis.db")

(def ^:private ^AtomicLong pool-counter
  ;; Monotonic suffix so multiple envs alive in the same JVM get
  ;; distinct pool names (and thread names) instead of colliding.
  (AtomicLong.))

(def ^:private ^String DB_MIGRATION_LOCK_FILENAME "vis.db.migrate.lock")

(defn- close-lock-resources!
  [{:keys [^FileLock lock ^java.nio.channels.FileChannel channel ^RandomAccessFile raf]}]
  (doseq [close! [#(when lock (.release lock)) #(when channel (.close channel))
                  #(when raf (.close raf))]]
    (try (close!) (catch Throwable _ nil))))

(def ^:private ^java.util.concurrent.ConcurrentHashMap migration-monitors
  "Per-canonical-dir IN-PROCESS mutex. A `FileLock` is JVM-WIDE: two threads of
   the SAME process locking the same region throw `OverlappingFileLockException`
   instead of blocking (the lock coordinates ACROSS processes, not within one).
   Gateway warm-pool workers can race a foreground purpose-built session; both
   open the disk env and reach `with-migration-lock!` on the same path at once
   (for example, rapid consecutive session creation). Serialize same-JVM callers
   BEFORE the cross-process file lock so they queue instead of colliding."
  (java.util.concurrent.ConcurrentHashMap.))

(defn- migration-monitor
  ^java.util.concurrent.locks.ReentrantLock [^String canonical-dir]
  (or (.get ^java.util.concurrent.ConcurrentHashMap migration-monitors canonical-dir)
      (let [m
            (java.util.concurrent.locks.ReentrantLock.)

            prev
            (.putIfAbsent ^java.util.concurrent.ConcurrentHashMap migration-monitors
                          canonical-dir
                          m)]

        (or prev m))))

(defn- with-migration-lock!
  "Serialize Flyway across JVMs (the cross-process file lock) AND within this JVM
   (the in-process monitor). The file lock alone is not enough: it is JVM-WIDE,
   so two threads of THIS process racing it throw `OverlappingFileLockException`
   rather than blocking — the in-process monitor makes same-JVM callers queue.
   Allows the database itself to stay multiprocess-open for normal SQLite WAL
   writes."
  [^String canonical-dir f]
  (let [^java.util.concurrent.locks.ReentrantLock monitor (migration-monitor canonical-dir)]
    (.lock monitor)
    (try (let [lock-file (File. canonical-dir ^String DB_MIGRATION_LOCK_FILENAME)
               raf (RandomAccessFile. lock-file "rw")
               channel (.getChannel raf)
               lock (try (.lock channel)
                         (catch Throwable t
                           (close-lock-resources! {:channel channel :raf raf})
                           (throw t)))]

           (try (f) (finally (close-lock-resources! {:lock lock :channel channel :raf raf}))))
         (finally (.unlock monitor)))))

(def ^:private POOL_DRAIN_TIMEOUT_MS 5000)

(defn- close-pool!
  "Close a Hikari pool WITHOUT yanking connections out from under their owners.

   `HikariDataSource.close` ends in `abortActiveConnections`, which tears down
   the physical connection of every LEASED entry. Measured on this stack
   (sqlite-jdbc 3.53.2.1) that abort cannot corrupt a query already inside
   `sqlite3_step` - `NativeDB.step` and `NativeDB._close` are both
   `synchronized` on the same instance, so a close waits for the step - but the
   lease owner still ends up with a dead handle for its next statement, which
   is how dispose used to fail live gateway requests.

   So: stop handing out connections, wait (bounded) for the in-flight leases to
   come back, and only then close. The SIGBUS this namespace guards against
   comes from the other end of the lifecycle - see `acquire-disk-pool!`."
  [^HikariDataSource pool]
  (try (when-not (.isClosed pool)
         (when-let [^HikariPoolMXBean mx (.getHikariPoolMXBean pool)]
           (.softEvictConnections mx)
           (util/poll (+ (now-ms) (long POOL_DRAIN_TIMEOUT_MS))
                      20
                      #(when (zero? (.getActiveConnections mx)) (reduced nil)))))
       (catch Throwable _ nil))
  (try (.close pool) (catch Throwable _ nil))
  nil)

(defn- fs-file-key
  "`(dev, ino)` identity of `file`, or nil when it does not exist yet or the
   attribute cannot be read. Two different values mean the pathname now
   resolves to a DIFFERENT file."
  [^String file]
  (try (get (Files/readAttributes ^java.nio.file.Path (Paths/get file (make-array String 0))
                                  "basic:fileKey"
                                  ^"[Ljava.nio.file.LinkOption;" (make-array LinkOption 0))
            "fileKey")
       (catch Throwable _ nil)))

(defonce ^:private disk-pools
  ;; canonical `vis.db` path -> {:pool HikariDataSource :refs long :file-key :holder}
  (atom {}))

(defonce ^:private disk-pools-monitor (Object.))

(defn- db-lock-files
  "`file` and the companions SQLite locks and maps beside it."
  [^String file]
  (mapv #(str file %) ["" "-wal" "-shm" "-journal"]))

(def ^:private ^java.util.concurrent.ConcurrentHashMap data-version-probes
  ;; pool -> the one connection that only ever reads `PRAGMA data_version`.
  (java.util.concurrent.ConcurrentHashMap.))

(def ^:private ^java.util.concurrent.ConcurrentHashMap version-reads
  ;; [pool read-key] -> [data_version answer], see `read-at-version`.
  (java.util.concurrent.ConcurrentHashMap.))

(defn- drop-data-version-probe!
  "Close the probe of `pool` and forget every answer cached against it."
  [pool]
  (when-let [^java.sql.Connection probe
             (.remove ^java.util.concurrent.ConcurrentHashMap data-version-probes ^Object pool)]
    (try (.close probe) (catch Throwable _ nil)))
  (.removeIf (.keySet version-reads)
             (reify
               java.util.function.Predicate
                 (test [_ k] (identical? pool (first k))))))

(defn- data-version
  "`PRAGMA data_version` of `pool`'s file, read on a connection that never writes,
   or nil when the probe cannot be opened. The value moves whenever any other
   connection, in this process or another one, commits to the file."
  [^HikariDataSource pool]
  (try (let [^java.sql.Connection probe
             (or (.get data-version-probes pool)
                 (let [fresh (.getConnection (.getDataSource pool))]
                   (if-let [prior (.putIfAbsent data-version-probes pool fresh)]
                     (do (.close fresh) prior)
                     fresh)))]
         (locking probe
           (with-open [st (.createStatement probe)
                       rs (.executeQuery st "PRAGMA data_version")]

             (when (.next rs) (.getLong rs 1)))))
       (catch Throwable _ nil)))

(defn db-store-version
  "Return the pool and its data version, or nil when the store has no version probe."
  [db-info]
  (let [pool (ds db-info)]
    (when (and (instance? HikariDataSource pool) (= :persistent (:mode db-info)))
      (when-let [version (data-version pool)]
        [pool version]))))

(defn- read-at-version
  "Answer `(f)` from the last answer for `read-key` while the file is unchanged.
   Only whole-store reads of a pooled disk file are cached; every other store
   runs `f`. The version is read BEFORE `f`, so a commit racing `f` makes the
   next call run `f` again instead of serving an older answer."
  [db-info read-key f]
  (let [pool (ds db-info)]
    (if-let [version (when (and (instance? HikariDataSource pool) (= :persistent (:mode db-info)))
                       (data-version pool))]
      (let [k [pool read-key]
            [seen answer] (.get version-reads k)]

        (if (= version seen)
          answer
          (let [answer (f)]
            (when (.containsKey data-version-probes pool) (.put version-reads k [version answer]))
            answer)))
      (f))))

(declare queue-store-prune!)

(defn- prune-task-id [^HikariDataSource pool] [:sqlite-prune (.getPoolName pool)])

(defn- retire-disk-pool!
  "Close one pool generation, then drop its hold on the database files: they stay
   held (`paths/held-file?`) until its last connection is gone."
  [{:keys [pool holder]}]
  (close-pool! pool)
  (locking pool (janitor/cancel! (prune-task-id pool)))
  (drop-data-version-probe! pool)
  (when holder (paths/release-held-files! holder)))

(defn- open-disk-pool!
  "Fresh pool over `file`, schema installed under the cross-process migration
   lock (a new store first gets `auto_vacuum=INCREMENTAL`), then the space
   reclaim handed to the janitor (`maintenance/vacuum-async!`, off the open
   path). Closes the pool if the migration fails so a failed open leaks
   nothing."
  ^HikariDataSource [^String path ^String file]
  (let [raw
        (raw-sqlite-datasource (str "jdbc:sqlite:" file))

        pool
        (pooled-datasource raw (str "vis-rlm-disk-" (.incrementAndGet ^AtomicLong pool-counter)))]

    (try (with-migration-lock! path
                               #(do (maintenance/use-incremental-vacuum! pool)
                                    (install-schema! pool {:shared? (claim-store! pool path)})))
         (maintenance/vacuum-async! pool
                                    file
                                    {:before #(rewrite-older-store! pool)
                                     :open? #(not (.isClosed pool))})
         (queue-store-prune! pool file)
         pool
         (catch Throwable t (try (.close pool) (catch Throwable _ nil)) (throw t)))))

(defn- acquire-disk-pool!
  "ONE Hikari pool per SQLite file per process, reference counted.

   Why it matters, from the gateway crash (`hs_err_pid61432`): a jetty `qtp`
   thread died in `_platform_memmove` five frames under `NativeDB.step`,
   copying `WALINDEX_PGSZ - WALINDEX_HDR_SIZE` (32768 - 136) bytes into the
   wal-index at `shm_base + 0x88` and faulting at the first 16 KiB page edge.
   `mmap_size` is 0 on this sqlite build, so the wal-index `-shm` is the only
   mapping sqlite holds, and that mapping had lost its backing: the file was
   shorter than the region being written.

   The wal-index node is PER PROCESS, not per connection (`lsof` on a live
   gateway: 17 descriptors on `vis.db`, ONE on `vis.db-shm`). When a process'
   connection count for the file drops to ZERO, sqlite purges that node and
   drops its DMS lock; the next opener takes the DMS lock exclusively and
   TRUNCATES `-shm` to zero before rebuilding it. Anything still holding the
   old mapping is one write away from SIGBUS. Per-environment pools plus the
   process-wide shared connection made those zero-connection transitions
   routine - the crashed gateway had reached pool generation
   `vis-rlm-disk-19` in 75 minutes (351 in an earlier 3h21m run).

   One shared pool with `minimumIdle 1`, no idle timeout and no max lifetime
   keeps at least one connection - and therefore the wal-index and its DMS
   lock - alive for as long as ANY store is open, and makes the ordinary
   open/dispose cycle stop closing connections other callers still use.

   The pool IS retired and reopened when `file` resolves to a different inode,
   the one case where the pooled handles are worthless (see
   `db-store-stale?`)."
  ^HikariDataSource [^String path ^String file]
  (let [key-now
        (fs-file-key file)

        [pool doomed]
        (locking disk-pools-monitor
          (let [entry
                (get @disk-pools file)

                ^HikariDataSource pool
                (:pool entry)

                file-key
                (:file-key entry)

                reusable?
                (and pool
                     (not (.isClosed pool))
                     ;; A MISSING file is a replacement in progress, not a
                     ;; reason to reuse: reusing would bind the caller to
                     ;; the unlinked inode and silently lose its writes.
                     (or (nil? file-key) (= key-now file-key)))]

            (if reusable?
              (do (swap! disk-pools assoc
                    file
                    (assoc entry
                      :refs (inc (long (:refs entry 0)))
                      :file-key (or file-key key-now)))
                  [pool nil])
              ;; Hold the files BEFORE the first connection opens them: from then
              ;; on one stray descriptor elsewhere in this process can drop
              ;; sqlite's locks (see `paths/held-file?`).
              (let [holder
                    [::disk-pool file (Object.)]

                    fresh
                    (do (paths/hold-files! holder (db-lock-files file))
                        (try (open-disk-pool! path file)
                             (catch Throwable t (paths/release-held-files! holder) (throw t))))]

                (swap! disk-pools assoc
                  file
                  {:pool fresh :refs 1 :file-key (fs-file-key file) :holder holder})
                [fresh entry]))))]

    ;; A retired generation drains OUTSIDE the monitor; its remaining holders
    ;; find a foreign entry on release and close nothing twice.
    (when doomed (retire-disk-pool! doomed))
    pool))

(defn- release-disk-pool!
  "Drop one reference; close only the last one. The decision is taken under the
   monitor, the (draining, therefore slow) close happens outside it."
  [^String file ^HikariDataSource pool]
  (let [doomed (locking disk-pools-monitor
                 (let [entry (get @disk-pools file)]
                   (cond (or (nil? entry) (not (identical? pool (:pool entry)))) {:pool pool} ;; an older generation nobody tracks any more
                         (<= (long (:refs entry 1)) 1) (do (swap! disk-pools dissoc file) entry)
                         :else (do (swap! disk-pools update-in [file :refs] dec) nil))))]
    (when doomed (retire-disk-pool! doomed))
    nil))

(defn- open-sqlite-at-dir
  [^String dir]
  ;; Forward slashes for the JDBC URL, the `File` ops and the migration lock
  ;; alike, whatever separators the canonical path came back with.
  (let [path (paths/unixify (.getCanonicalPath (File. dir)))]
    (.mkdirs (File. path))
    (let [file (str path "/" DB_FILENAME)
          pool (acquire-disk-pool! path file)]

      {:datasource pool
       :conn pool
       :path path
       :db-file file
       :backend :sqlite
       ;; One-shot latch so a store released twice drops ONE reference.
       :dispose-once (java.util.concurrent.atomic.AtomicBoolean. false)})))

(def ^:private ^AtomicLong mem-counter (AtomicLong.))

(defn- open-sqlite-mem
  []
  ;; Use a named shared-cache in-memory DB so every pooled connection
  ;; sees the same tables. Each call gets a unique name to isolate
  ;; tests; the pool's `minimumIdle 1` keeps the shared-cache DB
  ;; alive.
  (let [db-name
        (str "vis_mem_" (.incrementAndGet ^AtomicLong mem-counter))

        raw
        (raw-sqlite-datasource (str "jdbc:sqlite:file:" db-name "?mode=memory&cache=shared"))

        pool
        (pooled-datasource raw (str "vis-rlm-mem-" (.incrementAndGet ^AtomicLong pool-counter)))]

    (install-schema! pool)
    {:datasource pool
     :conn pool
     :path nil
     :db-file nil
     :backend :sqlite
     :owned? true
     :mode :memory
     :dispose-once (java.util.concurrent.atomic.AtomicBoolean. false)}))

(defn- stable-db-file-key
  "Filesystem IDENTITY of the SQLite file behind a store - the `(dev, ino)`
   file key, and deliberately NOT its size or mtime.

   Used to detect when the pathname stayed the same but the file was
   replaced underneath a long-lived JVM (common in dev when `~/.vis/vis.mdb`
   gets recreated while nREPL survives).

   Size and mtime used to be part of this snapshot, and they made the check
   LIE: SQLite rewrites `vis.db` in place on every WAL checkpoint, so
   ORDINARY write traffic moved both while the inode never changed.
   `db-store-stale?` then answered true for the rest of the process, and the
   facade responds to a stale store by disposing it and opening a new one -
   which is what drove the pool-generation churn (`vis-rlm-disk-351` in
   3h21m) behind the wal-index SIGBUS described in `acquire-disk-pool!`.
   Identity moves exactly when a reopen is the right answer."
  [store]
  (when-let [db-file (:db-file store)]
    (if-let [k (fs-file-key db-file)]
      {:db-file db-file :file-key k}
      {:db-file db-file :missing? true})))

(defn- with-file-key-snapshot
  [store]
  (cond-> store
    (= :persistent (:mode store))
    (assoc :file-key-snapshot (stable-db-file-key store))))

(defn db-open!
  [db-spec]
  (try
    (cond (nil? db-spec) nil
          (= :memory db-spec) (open-sqlite-mem)
          ;; `:owned? true` for both memory and persistent: we built the
          ;; Hikari pool ourselves, so we own its lifecycle. An un-closed
          ;; pool leaks daemon threads and connection handles.
          (string? db-spec) (with-file-key-snapshot (assoc (open-sqlite-at-dir db-spec)
                                                      :owned? true
                                                      :mode :persistent
                                                      :opened-path db-spec))
          (map? db-spec)
          (cond (or (:datasource db-spec) (:conn db-spec))
                (let [ds (or (:datasource db-spec) (:conn db-spec))]
                  (install-schema! ds)
                  {:datasource ds
                   :conn ds
                   :path nil
                   :db-file nil
                   :backend :sqlite
                   :owned? false
                   ;; A wrapped shared-cache memory store keeps its
                   ;; mode, so its reads take the statement lock too.
                   :mode (if (= :memory (:mode db-spec)) :memory :external)})
                (:path db-spec) (with-file-key-snapshot (assoc (open-sqlite-at-dir (:path db-spec))
                                                          :owned? true
                                                          :mode :persistent
                                                          :opened-path (:path db-spec)))
                :else (throw (ex-info "Invalid db-spec map"
                                      {:type :vis/invalid-db-spec :db-spec db-spec})))
          :else (throw (ex-info "Invalid db-spec" {:type :vis/invalid-db-spec :db-spec db-spec})))
    (catch Throwable e
      ;; A checksum drift from an in-place migration edit is self-healed
      ;; NON-DESTRUCTIVELY inside `migration/migrate!` (Flyway `repair` realigns
      ;; the recorded checksums, preserving all rows), so it should not reach
      ;; here. If some other bootstrap failure surfaces, normalize it into a
      ;; clean caller-facing error — never delete the store.
      (throw (maybe-wrap-db-open-error e)))))

(defn db-close!
  "Idempotent dispose. Releases our reference on the per-file Hikari pool when
   we own it - the pool itself is closed (after draining in-flight leases, see
   `close-pool!`) once the last holder lets go. For `:external` mode
   (caller-supplied DataSource) it's a no-op - the caller still owns the handle
   they passed in.

   Idempotent means idempotent PER STORE, enforced by the store's own
   `:dispose-once` latch: the reference is dropped exactly once however often
   the same store is disposed. `dispose-environment!` is reachable from several
   teardown paths (eviction, `delete!`, `close-all!`, the `main` finally), and
   a second release would close a pool other environments are still using."
  [store]
  (when (and store
             (:owned? store)
             (let [^java.util.concurrent.atomic.AtomicBoolean once (:dispose-once store)]
               (or (nil? once) (.compareAndSet once false true))))
    (let [^Object ds
          (:datasource store)

          file
          (:db-file store)]

      (cond (and file (instance? HikariDataSource ds)) (release-disk-pool! file ds)
            (instance? HikariDataSource ds) (close-pool! ds)
            (instance? java.io.Closeable ds) (try (.close ^java.io.Closeable ds)
                                                  (catch Throwable _ nil))
            :else nil)))
  nil)

(defn- canonical-path
  "Canonicalize for IDENTITY comparison — the store's :path went through
   open and is canonical, while a caller's spec may carry the raw form
   (`/tmp/x` vs `/private/tmp/x` through the macOS symlink, relative vs
   absolute). Comparing raw strings made every db-info call see a STALE
   store -> dispose+reopen storm; under request concurrency the
   disposals killed sibling in-flight queries (\"HikariDataSource ...
   has been closed\")."
  ^String [p]
  (try (.getCanonicalPath (java.io.File. (str p))) (catch Throwable _ (str p))))

(defn db-store-stale?
  "True when a persistent SQLite store no longer matches the requested
   db-spec or the file at the same path was REPLACED under this JVM. When
   true, the facade closes the old shared pool and opens a new one, so this
   predicate must never fire on a store that is merely being written to -
   the close lands on connections other threads are querying.

   Paths compare CANONICALIZED on both sides; the file compares by
   filesystem identity only (see `stable-db-file-key`). The path the store was
   opened with skips both canonicalizations: every `db-info` call asks with that
   same path, and two path syscalls on each call were a quarter of a session list read."
  [store db-spec]
  (when (= :persistent (:mode store))
    (or (when-let [path (cond (string? db-spec) db-spec
                              (map? db-spec) (:path db-spec))]
          (and (not= path (:opened-path store))
               (not= (canonical-path path) (canonical-path (:path store)))))
        (and (:file-key-snapshot store)
             (not= (stable-db-file-key store) (:file-key-snapshot store))))))

;; SQLite write policy

(def ^:private sqlite-write-retry-delays-ms [5 10 20 40 80 160])

(defn- sqlite-busy-cause?
  [^Throwable t]
  (let [message
        (some-> (.getMessage t)
                str/lower-case)

        code
        (when (instance? SQLException t) (.getErrorCode ^SQLException t))]

    (or (contains? #{5 6 517} code)
        (and message
             (or (str/includes? message "sqlite_busy")
                 (str/includes? message "busy_snapshot")
                 (str/includes? message "database is locked")
                 (str/includes? message "database table is locked"))))))

(defn- sqlite-busy?
  [^Throwable t]
  (loop [cause t]
    (cond (nil? cause) false
          (sqlite-busy-cause? cause) true
          :else (recur (.getCause cause)))))

(defn- sqlite-transaction!
  "Run one SQLite transaction without changing JDBC auto-commit mode.

   Xerial changes its JDBC flag before it runs `BEGIN`. If `BEGIN` fails, Hikari
   can lend that connection again with auto-commit off but no SQLite transaction.
   Explicit SQL keeps the flag unchanged and does not start another transaction
   after `COMMIT`, unlike the driver's JDBC transaction methods."
  [db-info begin f]
  (let [source (ds db-info)]
    (with-open [^java.sql.Connection conn (jdbc/get-connection source)]
      (jdbc/execute! conn [begin])
      (try (let [value (f (assoc db-info :datasource conn :conn conn))]
             (jdbc/execute! conn ["COMMIT"])
             value)
           (catch Throwable t
             (try (jdbc/execute! conn ["ROLLBACK"])
                  (catch Throwable rollback
                    ;; Do not return a connection that could still hold a transaction.
                    (.addSuppressed t rollback)
                    (when (instance? HikariDataSource source)
                      (.evictConnection ^HikariDataSource source conn))))
             (throw t))))))

(defn- sqlite-write-attempt!
  "Reserve the writer before a read can become a stale WAL snapshot. Nested
   writes reuse the caller's transaction."
  [db-info f]
  (if (:sqlite-write-tx? db-info)
    (f db-info)
    (sqlite-transaction! db-info "BEGIN IMMEDIATE" #(f (assoc % :sqlite-write-tx? true)))))

(defn- sqlite-write-tx!
  "Central SQLite write boundary. Serializes Vis writes inside this JVM,
   starts an immediate SQLite transaction, and retries the whole operation on
   stale WAL snapshots / busy lock failures. Retry must happen outside the
   transaction because SQLITE_BUSY_SNAPSHOT poisons the current transaction's
   snapshot. Each attempt holds the Vis write lock; the wait between attempts
   does not, so other writes of this process run while this one waits (#468)."
  [db-info f]
  (if (:sqlite-write-tx? db-info)
    (f db-info)
    (loop [delays sqlite-write-retry-delays-ms]
      (let [result (locking sqlite-write-lock
                     (try {:success? true :value (sqlite-write-attempt! db-info f)}
                          (catch Throwable t {:success? false :throwable t})))]
        (if (:success? result)
          (:value result)
          (let [t (:throwable result)]
            (if (and (sqlite-busy? t) (seq delays))
              (do (Thread/sleep (long (first delays))) (recur (rest delays)))
              (throw t))))))))

(defn- sqlite-read-tx!
  "Run the read `f` on one consistent snapshot, without the Vis write lock on a WAL
   file. A shared-cache memory store has no WAL, so there the read keeps the lock, as
   in [[run-statement!]]. Inside a write transaction `f` reads that transaction."
  [db-info f]
  (cond (:sqlite-write-tx? db-info) (f db-info)
        (= :memory (:mode db-info)) (locking sqlite-write-lock (sqlite-transaction! db-info "BEGIN DEFERRED" f))
        :else (sqlite-transaction! db-info "BEGIN DEFERRED" f)))

(defn db-with-read-snapshot [db-info f]
  (if (ds db-info) (sqlite-read-tx! db-info f) (f db-info)))

;; Workspace - trunk-native work units

(defn- row->workspace
  "Project a `workspace` row from SQLite into the canonical Clojure shape
   used by the workspace facade. Keys mirror `db-get-session` style
   (plain, not namespaced); the workspace ns adds `:workspace/*` aliases
   when publishing into an environment."
  [row]
  (when row
    (cond-> {:id (->uuid (:id row))
             :type :workspace
             :repo-id (:repo_id row)
             :root (:root row)
             :state (->kw-back (:state row))
             :created-at (->date (:created_at row))}
      (:discarded_at row)
      (assoc :discarded-at (->date (:discarded_at row)))

      ;; Surfaced for the workspace facade's label/focus helpers.
      ;; NULL columns are skipped so callers can
      ;; treat absence as "fall back to default" (label → session.title;
      ;; last-focused → created_at).
      (:label row)
      (assoc :label (:label row))

      (:last_focused_at_ms row)
      (assoc :last-focused-at-ms (:last_focused_at_ms row)))))

(defn db-workspace-insert!
  "Insert a workspace row. Returns the inserted record (canonical shape).

   Required: :repo-id :root
   Optional: :id (defaults to a new UUID), :label, :state (defaults to :active)"
  [db-info {:keys [id repo-id root label state]}]
  (when (ds db-info)
    (let [ws-id
          (->id (or id (new-uuid)))

          now
          (now-ms)]

      (sqlite-write-tx!
        db-info
        (fn [tx-info]
          (execute! tx-info
                    {:insert-into :workspace
                     :values [(cond-> {:id ws-id
                                       :repo_id repo-id
                                       :root root
                                       :label label
                                       :state (->kw (or state :active))
                                       :created_at now}
                                ;; While an older Vis has the store open, the retired
                                ;; `repo_root` stays, and it takes no NULL (#455).
                                (seq (query-sql! tx-info
                                                 [(str
                                                    "SELECT 1 FROM pragma_table_info('workspace')"
                                                    " WHERE name = 'repo_root'")]))
                                (assoc :repo_root root))]})
          (migration/recover-council-workspace! (:conn tx-info) root)
          (row->workspace (query-one! tx-info
                                      {:select [:*] :from :workspace :where [:= :id ws-id]})))))))

(defn db-workspace-update-state!
  "Transition `workspace-id` to `new-state` (`:active` | `:discarded`).
   Stamps `discarded_at` on :discarded. Returns the updated record."
  [db-info workspace-id new-state]
  (when (and (ds db-info) workspace-id)
    (let [id
          (->ref workspace-id)

          now
          (now-ms)

          to
          (->kw new-state)

          set
          (cond-> {:state to}
            (= "discarded" to)
            (assoc :discarded_at now))]

      (sqlite-write-tx! db-info
                        (fn [tx-info]
                          (execute! tx-info {:update :workspace :set set :where [:= :id id]})
                          (row->workspace
                            (query-one! tx-info
                                        {:select [:*] :from :workspace :where [:= :id id]})))))))

(defn db-workspace-update-label!
  "Set the human-friendly `:label` override. Pass nil to clear the
   label and fall back to the heuristic. Returns the updated record."
  [db-info workspace-id label]
  (when (and (ds db-info) workspace-id)
    (let [id (->ref workspace-id)]
      (sqlite-write-tx!
        db-info
        (fn [tx-info]
          (execute! tx-info {:update :workspace :set {:label label} :where [:= :id id]})
          (row->workspace (query-one! tx-info
                                      {:select [:*] :from :workspace :where [:= :id id]})))))))

(defn db-workspace-touch-focus!
  "Stamp `last_focused_at_ms` to now-ms on the workspace row. Called by
   `workspace/focus!`. Returns the updated record."
  [db-info workspace-id]
  (when (and (ds db-info) workspace-id)
    (let [id
          (->ref workspace-id)

          now
          (now-ms)]

      (sqlite-write-tx!
        db-info
        (fn [tx-info]
          (execute! tx-info {:update :workspace :set {:last_focused_at_ms now} :where [:= :id id]})
          (row->workspace (query-one! tx-info
                                      {:select [:*] :from :workspace :where [:= :id id]})))))))

(defn db-repo-focus-get
  "Return the `workspace_id` currently pinned as the focus pointer for
   `repo-id`. Nil when no entry exists yet."
  [db-info repo-id]
  (when (and (ds db-info) repo-id)
    (some-> (query-one! db-info
                        {:select [:workspace_id :updated_at_ms]
                         :from :repo_focus
                         :where [:= :repo_id repo-id]})
            (as-> r {:workspace-id (->uuid (:workspace_id r)) :updated-at-ms (:updated_at_ms r)}))))

(defn db-repo-focus-set!
  "Upsert the per-repo focus pointer to `workspace-id`. Updates
   `updated_at_ms` to now. Returns the new pointer map."
  [db-info repo-id workspace-id]
  (when (and (ds db-info) repo-id workspace-id)
    (let [ws-id
          (->ref workspace-id)

          now
          (now-ms)]

      (sqlite-write-tx! db-info
                        (fn [tx-info]
                          ;; SQLite UPSERT: INSERT ... ON CONFLICT REPLACE the row.
                          (execute! tx-info
                                    {:insert-into :repo_focus
                                     :values
                                     [{:repo_id repo-id :workspace_id ws-id :updated_at_ms now}]
                                     :on-conflict :repo_id
                                     :do-update-set {:workspace_id ws-id :updated_at_ms now}})
                          {:workspace-id (->uuid ws-id) :updated-at-ms now})))))

(defn db-workspace-get
  [db-info workspace-id]
  (when (and (ds db-info) workspace-id)
    (row->workspace
      (query-one! db-info {:select [:*] :from :workspace :where [:= :id (->ref workspace-id)]}))))

(defn db-workspace-list-by-repo
  "List workspaces in `repo-id`, optionally filtered to a `state-set` of
   keywords (e.g. #{:active :merging}). Newest first."
  ([db-info repo-id] (db-workspace-list-by-repo db-info repo-id nil))
  ([db-info repo-id state-set]
   (when (ds db-info)
     (let [where (cond-> [:and [:= :repo_id repo-id]]
                   (seq state-set)
                   (conj [:in :state (mapv ->kw state-set)]))]
       (mapv row->workspace
             (query!
               db-info
               {:select [:*] :from :workspace :where where :order-by [[:created_at :desc]]}))))))

(defn db-workspace-for-session
  "Return the workspace pinned to `session-state-id`, or nil. Always
   non-nil after step-4 wiring (1:1 invariant); nil only during the
   transitional window where session_state may not yet have a workspace."
  [db-info session-state-id]
  (when (and (ds db-info) session-state-id)
    (let [sid (->ref session-state-id)]
      (row->workspace (query-one! db-info
                                  {:select [:w.*]
                                   :from [[:session_state :s]]
                                   :join [[:workspace :w] [:= :w.id :s.workspace_id]]
                                   :where [:= :s.id sid]})))))

(defn db-session-state-list-for-workspace
  "List session_state rows whose `workspace_id` = `workspace-id`,
   newest first. The 1:1 invariant guarantees at most one ACTIVE row
   per workspace, but historical version rows (from forks) may exist
   so the projection is a vec, not a single row. Returns canonical
   `{:id :session-soul-id :title :version :created-at …}` shape."
  [db-info workspace-id]
  (when (and (ds db-info) workspace-id)
    (let [ws-id (->ref workspace-id)]
      (mapv (fn [r]
              {:id (->uuid (:id r))
               :session-soul-id (->uuid (:session_soul_id r))
               :title (:title r)
               :version (:version r)
               :workspace-id (->uuid (:workspace_id r))
               :created-at (->date (:created_at r))})
            (query! db-info
                    {:select [:*]
                     :from :session_state
                     :where [:= :workspace_id ws-id]
                     :order-by [[:version :desc]]})))))

(defn db-session-state-set-workspace!
  "Pin `session-state-id` to `workspace-id`. Caller guarantees the
   target session_state row exists and has no other workspace pinned
   (UNIQUE on session_state.workspace_id enforces 1:1)."
  [db-info session-state-id workspace-id]
  (when (and (ds db-info) session-state-id workspace-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (execute! tx-info
                                  {:update :session_state
                                   :set {:workspace_id (->ref workspace-id)}
                                   :where [:= :id (->ref session-state-id)]})
                        {:session-state-id (->uuid session-state-id)
                         :workspace-id (->uuid workspace-id)}))))

;; Session - session_soul + session_state

(declare db-latest-session-state-id)

(defn db-store-session!
  "Create session_soul + initial session_state (version 0).
   Returns the session-soul UUID.

   Required opt: `:workspace-id` — session_state.workspace_id is NOT NULL
   after V1, enforcing the 1:1 invariant. The caller
   (loop/create-environment) calls `workspace/ensure-workspace!` to make
   the workspace row before invoking this fn.

   Session identity and LLM root defaults are first-class columns:
     session_soul.channel / external_id
     session_state.llm_root_provider / llm_root_model
     session_state.title.

   Optional `:parent-session-id` links the child to the latest state of its parent.
   Optional `:origin` is a JSON map that names the program that created the session."
  [db-info
   {:keys [channel external-id title provider model workspace-id parent-state-id claimed? owner-id
           origin parent-session-id runtime-id runtime-artifact-digest session-id]
    :or {claimed? true}}]
  (when-not workspace-id
    (throw (ex-info "db-store-session! requires :workspace-id (1:1 invariant)"
                    {:type :persistance/missing-workspace-id})))
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [soul-id
              (or session-id (new-uuid))

              state-id
              (new-uuid)

              now
              (now-ms)

              parent-state-id
              (if parent-session-id
                (or (db-latest-session-state-id tx-info parent-session-id)
                    (throw (ex-info "The bound parent session does not exist"
                                    {:status 404 :type :session-not-found})))
                parent-state-id)]

          (execute! tx-info
                    {:insert-into :session_soul
                     :values [(cond-> {:id (str soul-id)
                                       :channel (name (->kw (or channel :tui)))
                                       :external_id (some-> external-id
                                                            str)
                                       :created_at now
                                       :owner_id (or owner-id "local")
                                       ;; adoption marker (V5). Unclaimed (NULL)
                                       ;; = scaffolding, such as the session of a
                                       ;; temporary automation run, hidden from
                                       ;; every session list; claimed = a real
                                       ;; conversation. A turn does not claim it.
                                       :claimed_at (when claimed? now)}
                                runtime-id
                                (assoc :runtime_id runtime-id)

                                runtime-artifact-digest
                                (assoc :runtime_artifact_digest runtime-artifact-digest)

                                ;; child session → cross-soul link to the parent state;
                                ;; keeps the child OUT of the top-level list (queryable
                                ;; sub-tree + cascade-delete with the parent).
                                parent-state-id
                                (assoc :parent_state_id (->ref parent-state-id))

                                origin
                                (assoc :origin (->json origin)))]})
          (execute! tx-info
                    {:insert-into :session_state
                     :values [(cond-> {:id (str state-id)
                                       :session_soul_id (str soul-id)
                                       :workspace_id (->ref workspace-id)
                                       :title title
                                       :version 0
                                       :llm_root_model (or model "")
                                       :created_at now}
                                provider
                                (assoc :llm_root_provider (name (->kw provider))))]})
          soul-id)))))

(def ^:private latest-state-sql
  (str "SELECT id, title, version, llm_root_model, llm_root_provider "
       "FROM session_state WHERE session_soul_id = ? "
       "AND version = (SELECT MAX(version) FROM session_state WHERE session_soul_id = ?)"))

(defn- latest-state-for
  "Read state metadata without copying its potentially large prompt-cache BLOB."
  [db-info soul-id-s]
  ;; This hot query has a fixed shape; only its bound session id changes.
  (first (query-sql! db-info [latest-state-sql soul-id-s soul-id-s])))

(def ^:private latest-state-id-sql
  (str "SELECT id FROM session_state WHERE session_soul_id = ? "
       "AND version = (SELECT MAX(version) FROM session_state WHERE session_soul_id = ?)"))

(defn- latest-state-id-for
  [db-info soul-id-s]
  (:id (first (query-sql! db-info [latest-state-id-sql soul-id-s soul-id-s]))))

(defn- read-goal
  "Parse a stored goal. Goals before the status-only lifecycle also had a `reason`."
  [json-text]
  (some-> (json/read-json json-text)
          (dissoc "reason")))

(defn- session-row->session
  "The canonical session map of one `session_soul` row, its latest `state` and its
   project name. [[db-get-session]] and [[db-session-page-facts]] build it alike."
  [soul state project-name]
  (cond-> {:id (->uuid (:id soul))
           :type :session
           :channel (->kw-back (:channel soul))
           :runtime-id (:runtime_id soul)
           :runtime-artifact-digest (:runtime_artifact_digest soul)
           :external-id (:external_id soul)
           :title (:title state)
           :goal (some-> (:goal soul)
                         read-goal)
           :model (:llm_root_model state)
           :version (or (:version state) 0)
           :created-at (->date (:created_at soul))
           :owner-id (:owner_id soul)
           :project-id (->uuid (:project_id soul))
           :project-position (:project_position soul)
           :group-id (->uuid (:group_id soul))
           ;; The human's STAR, off the `:*` soul row already read: every list
           ;; row carries it without a second query per session (nil =
           ;; unstarred). Backend-owned, so two clients cannot disagree.
           :favorite-rank (:favorite_rank soul)
           ;; The human's ARCHIVE stamp, off the same `:*` soul row the
           ;; star came from: nil means active, a date means the session
           ;; is out of sight and read-only until it comes back.
           :archived-at (->date (:archived_at soul))
           ;; The program that created the session, or nil for a person or a client.
           :origin (some-> (:origin soul)
                           json/read-json)
           ;; The snapshot that a restore made this session from, or nil.
           :imported-from (some-> (:imported_from soul)
                                  json/read-json)}
    (:llm_root_provider state)
    (assoc :provider (->kw-back (:llm_root_provider state)))

    ;; The per-session model PIN lives on this same `session_soul` row
    ;; (`db-get-session-model-pref` reads exactly these two columns), and
    ;; the row is already selected with `:*`. Carrying it here is free and
    ;; lets a session list answer "which model does this run on?" without
    ;; an extra per-session round-trip.
    (not-empty (:llm_pref_model soul))
    (assoc :model-pref {:provider (:llm_pref_provider soul) :model (:llm_pref_model soul)})

    ;; Where a fork came from: the source session and the turn it copied last.
    (:forked_from_session_id soul)
    (assoc :forked-from
      {:session-id (->uuid (:forked_from_session_id soul))
       :turn-id (->uuid (:forked_from_turn_id soul))})

    project-name
    (assoc :project-name project-name)))

(defn db-get-session
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [id (->ref session-id)]
      (when-let [soul (query-one! db-info {:select [:*] :from :session_soul :where [:= :id id]})]
        (let [state (latest-state-for db-info id)
              project (when (:project_id soul)
                        (query-one!
                          db-info
                          {:select [:name] :from :project :where [:= :id (:project_id soul)]}))]

          (session-row->session soul state (:name project)))))))

(defn db-get-session-prompt-cache-state
  "Return the latest exact provider-prefix checkpoint stored on one session state."
  [db-info session-state-id]
  (when (and (ds db-info) session-state-id)
    (some-> (query-one! db-info
                        {:select [:prompt_cache_state]
                         :from :session_state
                         :where [:= :id (->ref session-state-id)]})
            :prompt_cache_state
            <-blob)))

(defn- prompt-cache-expiry
  "First millisecond when this checkpoint cannot be read. An invalid entry has no lifetime."
  [state]
  (let [route
        (:route state)

        provider
        (when (vector? route) (first route))

        at-ms
        (get-in state [:entry :at-ms])]

    (if (and (or (keyword? provider) (string? provider))
             (integer? at-ms)
             (<= 0 at-ms Long/MAX_VALUE))
      (long (min Long/MAX_VALUE (+' at-ms (:ttl-ms (svar/provider-prompt-cache provider)) 1)))
      0)))

(defn- prompt-cache-columns
  "Write the checkpoint and its expiry together."
  [state]
  {:prompt_cache_state (when (some? state) (->blob state))
   :prompt_cache_expires_at (when (some? state) (prompt-cache-expiry state))})

(defn db-set-session-prompt-cache-state!
  "Overwrite one session state's exact provider-prefix checkpoint. Nil clears it."
  [db-info session-state-id state]
  (when (and (ds db-info) session-state-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (execute! tx-info
                                  {:update :session_state
                                   :set (prompt-cache-columns state)
                                   :where [:= :id (->ref session-state-id)]})
                        state))))

(defn- prune-prompt-cache-batch!
  "Clear up to `limit` expired checkpoints. Backfill old rows in a smaller batch."
  [db now limit]
  (let
    [legacy
     (query-sql!
       db
       ["SELECT id, prompt_cache_state FROM session_state
                         WHERE prompt_cache_state IS NOT NULL AND prompt_cache_expires_at IS NULL
                         ORDER BY rowid LIMIT ?"
        (min 4 (long limit))])

     ;; Read and decode old checkpoints without holding the write lock.
     backfill
     (mapv (fn [{:keys [id prompt_cache_state]}]
             [id prompt_cache_state
              (try (prompt-cache-expiry (<-blob prompt_cache_state)) (catch Exception _ 0))])
           legacy)

     expired
     (query-sql!
       db
       ["SELECT id FROM session_state
                         WHERE prompt_cache_state IS NOT NULL AND prompt_cache_expires_at <= ?
                         ORDER BY prompt_cache_expires_at LIMIT ?"
        now (- limit (count backfill))])]

    (when (or (seq backfill) (seq expired))
      (sqlite-write-tx!
        db
        (fn [tx]
          (doseq [[id blob expiry] backfill]
            (if (<= (long expiry) (long now))
              (query-sql!
                tx
                ["UPDATE session_state
                                               SET prompt_cache_state = NULL
                                               WHERE id = ? AND prompt_cache_expires_at IS NULL
                                               AND prompt_cache_state = ?"
                 id blob])
              (query-sql!
                tx
                ["UPDATE session_state
                                               SET prompt_cache_expires_at = ?
                                               WHERE id = ? AND prompt_cache_expires_at IS NULL
                                               AND prompt_cache_state = ?"
                 expiry id blob])))
          (when (seq expired)
            (execute! tx
                      {:update :session_state
                       :set (prompt-cache-columns nil)
                       :where [:and [:in :id (mapv :id expired)]
                               [:<= :prompt_cache_expires_at now]]}))))
      (+ (count backfill) (count expired)))))

(defn db-resolve-session-id
  [db-info selector]
  (cond (nil? selector) nil
        (= :latest selector) (when (ds db-info)
                               (when-let [row (query-one! db-info
                                                          {:select [:id]
                                                           :from :session_soul
                                                           :order-by [[:created_at :desc]]
                                                           :limit 1})]
                                 (->uuid (:id row))))
        (and (vector? selector) (= :id (first selector))) (->uuid (second selector))
        (uuid? selector) selector
        (string? selector) (->uuid selector)
        :else nil))

(defn db-list-sessions
  "Top-level sessions, newest-first.

   `channel` filters by the `session_soul.channel` column; pass `:all`
   (or nil) for the CROSS-CHANNEL view — every channel's sessions in one
   list. This is the shared view web + TUI use so a conversation started
   in one surface is visible and resumable from the other."
  [db-info channel]
  (when (ds db-info)
    (let [ch
          (some-> channel
                  ->kw
                  name)

          all?
          (or (nil? ch) (= "all" ch))]

      (read-at-version
        db-info
        [::list-sessions (if all? "all" ch)]
        #(query-map!
           db-info
           (fn [row]
             {:id (->uuid (:id row))
              :channel (->kw-back (:channel row))
              :external-id (:external_id row)
              :title (:state_title row)
              :goal (some-> (:goal row)
                            read-goal)
              :version (:version row)
              :fork-count (or (:fork_count row) 0)
              :created-at (->date (:created_at row))
              :runtime-id (:runtime_id row)
              ;; When the session became a conversation here: a restore or a fork sets it.
              :claimed-at (->date (:claimed_at row))
              :owner-id (:owner_id row)
              :project-id (->uuid (:project_id row))
              :project-position (:project_position row)
              :project-name (:project_name row)
              ;; The group is named by ID ONLY. A group's name and its palette token
              ;; belong to the GROUP (`db-get-session-group`), never to a row: a copy
              ;; stamped here goes stale the moment the group is renamed or recoloured,
              ;; while the rows carrying it sit in a window nobody read again.
              :group-id (->uuid (:group_id row))
              :favorite-rank (:favorite_rank row)
              :archived-at (->date (:archived_at row))})
           {:select [:cs.id :cs.channel :cs.external_id :cs.created_at :cs.claimed_at :cs.runtime_id
                     :cs.owner_id :cs.project_id :cs.project_position :cs.group_id
                     :cs.favorite_rank :cs.archived_at :cs.goal [:p.name :project_name]
                     [:s.title :state_title] :s.version
                     [{:select [[[:count :*]]]
                       :from [[:session_state :child]]
                       :where [:and [:= :child.session_soul_id :cs.id]
                               [:not= :child.parent_state_id nil]]} :fork_count]]
            :from [[:session_soul :cs]]
            :join [[:session_state :s] [:= :s.session_soul_id :cs.id]]
            :left-join [[:project :p] [:= :p.id :cs.project_id]]
            :where (into [:and
                          ;; TOP-LEVEL only — child souls (parent_state_id set)
                          ;; hang off their parent's sub-tree, never the session list.
                          [:= :cs.parent_state_id nil]
                          ;; ADOPTION filter: hide unclaimed warm-pool
                          ;; scaffolding (NULL claimed_at) - only real
                          ;; conversations reach the cross-channel list.
                          [:not= :cs.claimed_at nil]
                          [:= :s.version
                           {:select [[[:max :s2.version]]]
                            :from [[:session_state :s2]]
                            :where [:= :s2.session_soul_id :cs.id]}]]
                         (when-not all? [[:= :cs.channel ch]]))
            :order-by [[:cs.project_position :asc] [:cs.created_at :desc]]})))))

(def ^:private transcript-hits-per-session
  "Snippets kept per matching session. The old shape collapsed a session to ONE
   `MAX()`-picked snippet per side, so a session with 40 hits still showed one
   arbitrary (lexicographically largest!) line. Now the newest few real hits
   travel."
  6)

(def ^:private transcript-hit-scan-limit
  "Newest matching transcript ROWS RANKED per side before the per-session cap.
   Ranking is id-only (no `snippet()`), so even a stop-word query that matches
   tens of thousands of rows costs a few tens of milliseconds."
  20000)

(def ^:private transcript-hit-sessions-limit
  "Sessions (newest hit first) that get snippets rendered. Bounds the second,
   snippet-producing pass to `transcript-hits-per-session` × this many rows."
  200)

(defn- raw-query!
  "Run a raw `[sql & params]` vector — for the SQL HoneySQL cannot express
   (FTS5 `MATCH`, `snippet()`). Rows come back with unqualified lower-case keys."
  [db-info sql-vec]
  (jdbc/execute! (ds db-info) sql-vec {:builder-fn rs/as-unqualified-lower-maps}))

(defn- fts-match-expr
  "FTS5 MATCH expression for a human `query`: every alphanumeric token QUOTED
   (so punctuation can never be read as FTS syntax) and AND-ed, with the LAST
   token turned into a PREFIX term so search stays useful mid-typing — `dia`
   finds `dialogs`. A ONE-character token is left exact: `d*` would expand to a
   doclist of nearly every document and cost more than the scan it replaced.
   nil when the query tokenizes to nothing (`???`)."
  [query]
  (let [tokens
        (->> (str/split (str query) #"[^\p{Alnum}_]+")
             (remove str/blank?)
             vec)

        last-i
        (dec (count tokens))]

    (when (seq tokens)
      (str/join " "
                (map-indexed (fn [i t]
                               (str "\"" t "\"" (when (and (= i last-i) (< 1 (count t))) "*")))
                             tokens)))))

(def ^:private snippet-hit-marker
  "Sentinel FTS5 wraps around a matched term inside `snippet()`. Its PRESENCE is
   how we tell a column that really matched from one whose snippet is just its
   leading text — `snippet()` happily returns the head of an unmatched column."
  "\u0001")

(defn- hit-snippet
  "The snippet to SHOW for a hit row, WITH the band that snippet came from:
   `{:side :request|:reply|:thinking :snippet str-or-nil}`.

   The reply side asks SQLite for one snippet per indexed column — assistant
   prose (0) then thinking (1) — and the FIRST column that really matched wins,
   so a term present in both renders the answer rather than the reasoning aside,
   and a term found ONLY in the reasoning is tagged `:thinking` and ranks below
   every answer. Marker stripped, blank → nil."
  [side row]
  (let [request?
        (= :request side)

        bands
        (if request? [:request] [:reply :thinking])

        cols
        (if request? [(:snip row)] [(:s0 row) (:s1 row)])

        matched
        (fn [pred]
          (first (keep-indexed (fn [i c]
                                 (when (pred c) i))
                               cols)))

        idx
        (or (matched #(and % (str/includes? % snippet-hit-marker))) (matched some?) 0)]

    {:side (nth bands idx side)
     :snippet (some-> (nth cols idx nil)
                      (str/replace snippet-hit-marker "")
                      str/trim
                      not-empty)}))

(defn- council-later-sql
  "SQL for the later Council entries of turn `alias` as one JSON array, in arrival order."
  [alias]
  (str "(SELECT json_group_array(json_object('entry-id', id, 'thread-id', COALESCE(thread_id, id), "
       "'content', content, 'title', title, 'author-session-id', author_sid, 'source', source, "
       "'reply-required', reply_required = 1)) "
       "FROM (SELECT later.* FROM session_turn_council_entry tce "
       "JOIN council_entry later ON later.id = tce.council_entry_id "
       "WHERE tce.session_turn_soul_id = " alias ".id ORDER BY tce.position))"))

(defn- transcript-hit-sql
  "FTS query for ONE side (`:request` from visible request text, `:reply` from
   assistant prose/thinking): session soul id, FTS rowid, the row's `created_at`
   and the `snippet()` window(s) that say WHY it matched — newest first, in ONE
   statement.

   Newest-first is `rowid DESC` — insertion order — deliberately NOT `created_at`:
   ordering on a non-indexed column would force a sort of every match.

   The DESC walk, the scan cap AND the snippets live in a SUBQUERY over the FTS
   table ALONE, before any join. Both halves of that are measured:

   FTS5 can only serve `ORDER BY rowid DESC` from its own index when nothing else
   is in the query; ordering the joined result instead made SQLite spool EVERY
   match into a temp B-tree and sort it (`USE TEMP B-TREE FOR ORDER BY`), so a
   stop word paid for all 75k of its hits to hand back 20k — 240ms of a 300ms
   search.

   And `snippet()` used to be a SECOND pass that repeated the MATCH and
   intersected it with the ranked rowids (`… MATCH ? AND rowid IN (…)`). SQLite
   re-runs that MATCH once PER rowid, and a PREFIX term longer than the
   `prefix='2 3'` indexes — `star*`, which is what a human actually types — has
   to be re-expanded across the term index on every one of those seeks: 0.75ms a
   row, ~800ms of snippets for one query against a 2.2GB store, against 5ms for
   the same 400 rows under an exact term. That single pass was most of the wait
   the app reported as a search that hangs with nothing to show. Snippeting the
   ordered scan instead expands the prefix ONCE for the whole query (~150ms for
   `star*`, ~270ms for a stop word) and needs no second statement at all.

   The cap therefore counts matches BEFORE the claimed/unforked filter rather
   than after: beyond `transcript-hit-scan-limit` newest hits the tail is a
   depth heuristic either way, and the per-session cap decides what is shown.
   Scoped searches check session membership inside that scan, before its cap."
  ([side chan-sql] (transcript-hit-sql side chan-sql false))
  ([side chan-sql scoped?]
   (let [fts
         (case side
           :request
           "transcript_request_fts"

           :reply
           "transcript_reply_fts")

         ;; The reply side asks for one window per indexed column — assistant prose
         ;; (0) then thinking (1) — so `hit-snippet` can tell an answer from the
         ;; reasoning aside. `char(1)` is the marker that proves a column really
         ;; matched; the request side has one column and needs none.
         snips
         (case side
           :request
           (str "snippet(" fts ", 0, '', '', '…', 20) AS snip")

           :reply
           (str "snippet("
                fts
                ", 0, char(1), '', '…', 20) AS s0, "
                "snippet("
                fts
                ", 1, char(1), '', '…', 20) AS s1"))

         cols
         (case side
           :request
           "f.snip AS snip"

           :reply
           "f.s0 AS s0, f.s1 AS s1")

         joins
         (case side
           :request
           (str "JOIN session_turn_soul ts ON ts.rowid = f.rid "
                "JOIN session_state s ON s.id = ts.session_state_id ")

           :reply
           (str "JOIN session_turn_iteration it ON it.rowid = f.rid "
                "JOIN session_turn_state tst ON tst.id = it.session_turn_state_id "
                "JOIN session_turn_soul ts ON ts.id = tst.session_turn_soul_id "
                "JOIN session_state s ON s.id = ts.session_state_id "))

         at
         (case side
           :request
           "ts.created_at"

           :reply
           "it.created_at")]

     (str "SELECT cs.id AS sid, f.rid AS rid, ts.request_kind, ts.council_entry_id, "
          "ce.thread_id AS council_thread_id, ce.content AS council_content, "
          "ce.title AS council_title, ce.author_sid AS council_author_sid, "
          "ce.source AS council_source, ce.reply_required AS council_reply_required, "
          (council-later-sql "ts") " AS council_later_json, "
          cols
          ", "
          at
          " AS at "
          "FROM (SELECT rowid AS rid, "
          snips
          " FROM "
          fts
          " WHERE "
          fts
          " MATCH ? "
          (when scoped?
            (str "AND EXISTS (SELECT 1 FROM "
                 (case side
                   :request
                   "session_turn_soul st JOIN session_state ss ON ss.id = st.session_state_id "

                   :reply
                   (str "session_turn_iteration si "
                        "JOIN session_turn_state sts ON sts.id = si.session_turn_state_id "
                        "JOIN session_turn_soul st ON st.id = sts.session_turn_soul_id "
                        "JOIN session_state ss ON ss.id = st.session_state_id "))
                 "WHERE " (case side
                            :request
                            "st"

                            :reply
                            "si")
                 ".rowid = " fts
                 ".rowid " "AND ss.session_soul_id IN (SELECT value FROM json_each(?))) "))
          "ORDER BY rowid DESC LIMIT "
          transcript-hit-scan-limit
          ") f "
          joins
          "JOIN session_soul cs ON cs.id = s.session_soul_id "
          "LEFT JOIN council_entry ce ON ce.id = ts.council_entry_id "
          "WHERE cs.parent_state_id IS NULL AND cs.claimed_at IS NOT NULL"
          chan-sql
          " ORDER BY f.rid DESC"))))

(defn- turn-council-entry
  "The Council entry of a turn row; `:entries` lists every entry when the turn took several."
  [row]
  (when-let [id (:council_entry_id row)]
    (let [entry {:entry-id id
                 :thread-id (or (:council_thread_id row) id)
                 :content (:council_content row)
                 :title (:council_title row)
                 :author-session-id (:council_author_sid row)
                 :source (:council_source row)
                 :reply-required (= 1 (:council_reply_required row))}
          later (some->> (some-> (:council_later_json row) (json/read-json :key-fn keyword) seq)
                         (map #(update % :reply-required (fn [v] (or (true? v) (= 1 v))))))]
      (cond-> entry
        later (assoc :entries (into [entry] later))))))

(defn- transcript-hit-rows
  "FTS hits on ONE side, FAIRLY capped: up to `transcript-hits-per-session`
   snippets for EACH of the newest `transcript-hit-sessions-limit` matching
   sessions — not the newest N rows overall, which is what starved older
   sessions down to a single snippet.

   ONE statement does it (`transcript-hit-sql`): the ranked walk and the
   `snippet()` windows arrive together, and the snippet is also what SPLITS the
   reply side into `:reply` (the answer) and `:thinking` (the reasoning aside) —
   see `hit-snippet`. The caps are applied here, on rows already in hand."
  [db-info side ch match session-ids-json]
  (let [chan-sql
        (if ch " AND cs.channel = ?" "")

        params
        (cond-> [match]
          session-ids-json
          (conj session-ids-json)

          ch
          (conj ch))

        ranked
        (raw-query! db-info
                    (into [(transcript-hit-sql side chan-sql (some? session-ids-json))] params))

        ;; `ranked` is newest-first, so first appearance order = sessions ordered
        ;; by their newest hit.
        sids
        (into #{} (take transcript-hit-sessions-limit) (distinct (map :sid ranked)))

        kept
        (->> ranked
             (filter #(contains? sids (:sid %)))
             (reduce (fn [acc r]
                       (let [sid
                             (:sid r)

                             n
                             (long (get-in acc [:counts sid] 0))]

                         (if (>= n (long transcript-hits-per-session))
                           acc
                           (-> acc
                               (assoc-in [:counts sid] (inc n))
                               (update :rows conj r)))))
                     {:counts {} :rows []})
             :rows)]

    (mapv (fn [row]
            (let [hit (hit-snippet side row)
                  council (turn-council-entry row)]
              (cond-> {:sid (str (:sid row)) :side (:side hit side) :at (:at row) :snippet (:snippet hit)
                       :request-kind (->kw-back (:request_kind row))}
                council (assoc :council council))))
          kept)))

(defn- title-hit-rows
  "Sessions whose own TITLE contains `needle`, shaped exactly like
   `transcript-hit-rows` so a name and a transcript line rank in ONE table.

   SUBSTRING, case-insensitive (`instr`), not the FTS prefix match the transcript
   uses: a title is one short line a human wrote, and someone hunting for it types
   the middle of a word as readily as its start. `instr` also needs no `LIKE`
   escaping, so a query holding `%` or `_` means itself.

   The title travels as the hit's snippet only to carry the match; the caller
   keeps title hits out of the snippet list, which is about transcript text."
  [db-info ch needle session-ids-json]
  (let [sql
        (str "SELECT cs.id AS sid, s.title AS title, cs.created_at AS at "
             "FROM session_soul cs "
             "JOIN session_state s ON s.session_soul_id = cs.id "
             "WHERE cs.parent_state_id IS NULL AND cs.claimed_at IS NOT NULL "
             "AND s.title IS NOT NULL AND instr(lower(s.title), ?) > 0 "
             "AND s.version = (SELECT MAX(s2.version) FROM session_state s2 "
             "WHERE s2.session_soul_id = cs.id)"
             (if ch " AND cs.channel = ?" "")
             (when session-ids-json " AND cs.id IN (SELECT value FROM json_each(?))")
             " ORDER BY cs.created_at DESC LIMIT "
             transcript-hit-sessions-limit)

        params
        (cond-> [(str/lower-case (str needle))]
          ch
          (conj ch)

          session-ids-json
          (conj session-ids-json))]

    (mapv (fn [row]
            {:sid (str (:sid row)) :side :title :at (:at row) :snippet (:title row)})
          (raw-query! db-info (into [sql] params)))))

(def ^:private transcript-hit-side-rank
  "Ordering band of ONE search hit, best first — the ONE table every surface is
   ranked by, computed here and shipped to clients as `:rank`.

   A search is someone looking for a SESSION, and its TITLE is the one line a
   human wrote to name it, so a name hit outranks anything found inside the chat.
   Inside the chat what the USER wrote outranks the assistant's ANSWER, and the
   answer outranks its THINKING: the request is the thing they remember typing,
   the answer is what it caused, and the reasoning aside is not what either of
   them said."
  {:title 0 :request 1 :reply 2 :thinking 3})

(def ^:private turn-state-reply-at-sql
  "End of the last iteration of settled turn state `f`, or NULL. Read the time
   through the iteration index, without transcript data."
  (str "CASE WHEN f.status <> 'running' THEN "
       "(SELECT MAX(i.created_at) FROM session_turn_iteration i "
       "WHERE i.session_turn_state_id = f.id) END"))

(def ^:private turn-reply-at-sql
  "End of the newest state of turn soul `ts`, or NULL. Select the newest version
   before checking its status, so a running retry cannot expose an older reply."
  (str "(SELECT " turn-state-reply-at-sql
       " FROM session_turn_state f "
       "WHERE f.session_turn_soul_id = ts.id ORDER BY f.version DESC LIMIT 1)"))

(defn- session-activity-at
  "When each of `sids` LAST MOVED, epoch ms, keyed by soul-id string.

   The same instant a list read reports as `modified_at` (`db-session-turn-stats`
   `:latest-turn-at`): the end of the newest agent reply (`turn-reply-at-sql`),
   falling back to the soul's own creation for a session nothing has answered in.
   Search ORDERS by this (`search-rows->sessions`), which is why it must come from the
   same place the row's own date does — an order computed from anything else
   paints a list whose dates do not descend.

   ONE grouped statement over the matched ids only: ~6ms for 292 sessions on a
   2.2 GB store, against the ~40ms whole-store stats scan a listing pays."
  [db-info sids]
  (if (empty? sids)
    {}
    (let [sql (str "SELECT cs.id AS sid, COALESCE(MAX(" turn-reply-at-sql
                   "), cs.created_at) AS at " "FROM session_soul cs "
                   "LEFT JOIN session_state ss ON ss.session_soul_id = cs.id "
                   "LEFT JOIN session_turn_soul ts ON ts.session_state_id = ss.id "
                   "WHERE cs.id IN (" (str/join "," (repeat (count sids) "?"))
                   ") " "GROUP BY cs.id")]
      (into {}
            (map (fn [row]
                   [(str (:sid row)) (long (or (:at row) 0))]))
            (raw-query! db-info (into [sql] sids))))))

(defn- search-rows->sessions
  "Fold per-row hits into one entry per session soul, FRESHEST SESSION FIRST.

   Ordering happens HERE, on the server, and travels as the vector's own order so
   no client invents one: sessions are sorted by when each LAST MOVED
   (`activity`, soul-id string -> epoch ms), newest first. A search is someone
   looking for a conversation they had, and the newest is nearly always the one
   they mean.

   `transcript-hit-side-rank` still decides `:rank` — title, then the user's
   request, then the assistant's reply, then its thinking — and it breaks a tie
   between two sessions that last moved at the same instant. Inside a session the
   same bands order the hits, so the per-session cap
   (`transcript-hits-per-session`) keeps the user's words before the assistant's
   and the reasoning aside last.

   `:hits` carries TRANSCRIPT snippets only — a title hit is reported by
   `:in-title?` and by the rank, not as a fake chat line. `:request-snippet` /
   `:reply-snippet` stay as the FIRST hit of each side so single-snippet callers
   keep working, the reply snippet falling back to a thinking hit when that is
   all there was."
  [rows activity]
  (->> rows
       (filter :snippet)
       (group-by :sid)
       (mapv
         (fn [[sid hits]]
           (let [at
                 (fn [h]
                   (long (or (:at h) 0)))

                 band
                 (fn [h]
                   (long (get transcript-hit-side-rank (:side h) 2)))

                 ordered
                 (vec (sort-by (juxt band (comp - at)) hits))

                 kept
                 (vec (take transcript-hits-per-session (remove #(= :title (:side %)) ordered)))

                 side?
                 (fn [& sides]
                   (boolean (some (comp (set sides) :side) ordered)))

                 side-snip
                 (fn [& sides]
                   (some #(when ((set sides) (:side %)) (:snippet %)) ordered))]

             {:id (->uuid sid)
              :activity (long (get activity (str sid) 0))
              :rank (reduce min 9 (map band ordered))
              :in-title? (side? :title)
              :in-request? (side? :request)
              :in-reply? (side? :reply)
              :in-thinking? (side? :thinking)
              :request-snippet (side-snip :request)
              :reply-snippet (side-snip :reply :thinking)
              :hits (mapv (fn [h]
                            (-> h (dissoc :sid) (update :at ->date)))
                          kept)})))
       ;; Freshest first; the band and then the id keep the order TOTAL, so the
       ;; same store answers the same query the same way every time.
       (sort-by (juxt (comp - long :activity) (comp long :rank) (comp str :id)))
       (mapv #(dissoc % :activity))))

(defn db-search-session-matches
  "Sessions whose TITLE or TRANSCRIPT text matches `query`, RANKED, each carrying
   WHERE it hit and up to `transcript-hits-per-session` MATCH SNIPPETS:

   `{:id uuid :rank 0-3 :in-title? bool :in-request? bool :in-reply? bool
     :in-thinking? bool :request-snippet str-or-nil :reply-snippet str-or-nil
     :hits [{:side :request|:reply|:thinking :snippet str :at Date
              :request-kind :user|:council :council optional-entry}]}`

   `:in-title?` = the session's own name matched (`title-hit-rows`, substring);
   `:in-request?` = the visible request or Council entry matched;
   `:in-reply?` = the assistant's ANSWER (`llm_assistant_prose`) matched;
   `:in-thinking?` = its reasoning aside (`llm_thinking`) matched — the weakest
   band, since it is what neither of them said. Any of the four can be true
   together.

   The RESULT ORDER IS THE ANSWER, and the answer is FRESHNESS: sessions come
   back newest-first by the instant each one last moved (`session-activity-at`
   — the same fact a list read prints as `modified_at`), so a result list reads
   like the session list it filters and the dates only ever fall as you scan
   down. Someone hunting a conversation looks for the one they were in, not for
   the strongest lexical band: a title match from a year ago must not sit above
   this morning's session. `:rank` still travels — it breaks a tie between two
   sessions that last moved at the same instant, orders the hits INSIDE a
   session, and tells a surface WHERE the query hit without it re-deciding
   anything. See `transcript-hit-side-rank`.

   Transcript matching is served by the V1 FTS5 indexes (`transcript_request_fts` /
   `transcript_reply_fts`) — single-digit milliseconds instead of the ~400ms full
   `LIKE '%q%'` scan of the whole corpus, which is what made TUI/app session search
   feel frozen. It is token PREFIX matching (`dia` finds `dialogs`); a query with
   NO alphanumeric token at all (`???`) still searches TITLES, which are matched
   as a plain substring.

   This is the SERVER-side half of session search: the assistant text never
   crosses the wire, only these snippet windows. `channel` filters like
   `db-list-sessions` (`:all`/nil = cross-channel). Optional `session-ids` restricts
   both title and transcript matching before their scan and session budgets.
   Nil means all sessions; an empty collection or blank query returns `[]`."
  ([db-info channel query] (db-search-session-matches db-info channel query nil))
  ([db-info channel query session-ids]
   (let [q (some-> query
                   str
                   str/trim)]
     (if (or (not (ds db-info)) (str/blank? q) (and (some? session-ids) (empty? session-ids)))
       []
       (let [ch (some-> channel
                        ->kw
                        name)
             ch (when-not (or (nil? ch) (= "all" ch)) ch)
             session-ids-json (when (some? session-ids) (wire/json-str (mapv str session-ids)))
             match (fts-match-expr q)
             rows (cond-> (title-hit-rows db-info ch q session-ids-json)
                    match
                    (into (transcript-hit-rows db-info :request ch match session-ids-json))

                    match
                    (into (transcript-hit-rows db-info :reply ch match session-ids-json)))
             sids (into #{} (map :sid) rows)]

         (search-rows->sessions rows (session-activity-at db-info sids)))))))

(defn db-search-session-ids
  "Soul ids whose TRANSCRIPT text matches `query`.

   Thin id-only projection of `db-search-session-matches` (see it for the
   where-it-hit tags and snippets). `channel` filters like `db-list-sessions`
   (`:all`/nil = cross-channel). Blank query returns `[]`."
  [db-info channel query]
  (mapv :id (db-search-session-matches db-info channel query)))

(def ^:private session-turn-stats-select-sql
  "SELECT s.session_soul_id AS sid, s.turn_count AS n, s.answer_count AS answers,
          s.last_status, s.latest_turn_at AS latest FROM session_turn_stats s")

(def ^:private listed-session-turn-stats-sql
  (str session-turn-stats-select-sql
       " JOIN session_soul cs ON cs.id = s.session_soul_id"
       " WHERE cs.parent_state_id IS NULL AND cs.claimed_at IS NOT NULL"))

(defn- turn-stats-row
  [row]
  (let [status (:last_status row)]
    {:turn-count (long (or (:n row) 0))
     :answer-count (long (or (:answers row) 0))
     :latest-turn-interrupted? (= (normalize-status :interrupted) status)
     :latest-turn-failed? (= (normalize-status :error) status)
     :latest-turn-at (->date (:latest row))}))

(defn- grouped-session-turn-stats
  [db-info cache-key sql]
  (if (ds db-info)
    (read-at-version db-info
                     cache-key
                     #(into {}
                            (map (fn [row]
                                   [(str (:sid row)) (turn-stats-row row)]))
                            (query-sql! db-info [sql])))
    {}))

(defn db-session-turn-stats
  "Counts, clocks, and the newest turn's verdict. `:latest-turn-at` is the end of the
   newest agent reply, nil before any reply. answer-count counts settled
   human turns (done, error, or interrupted), excluding Council, in-flight turns
   and superseded retries. The newest human turn's persisted status distinguishes
   failed and interrupted runs from ordinary idle sessions."
  ([db-info]
   (grouped-session-turn-stats db-info ::session-turn-stats session-turn-stats-select-sql))
  ([db-info session-id]
   (when (and (ds db-info) session-id)
     (turn-stats-row (first (query-sql! db-info
                                        [(str session-turn-stats-select-sql
                                              " WHERE s.session_soul_id = ?")
                                         (->ref session-id)]))))))

(defn db-listed-session-turn-stats
  [db-info]
  (grouped-session-turn-stats db-info ::listed-session-turn-stats listed-session-turn-stats-sql))

(defn- session-usage-scope
  "Honeysql `[from join where]` fragments selecting the CURRENT chain of the
   session soul `soul-id-s`: every turn soul across the session's states, each
   pinned to its HIGHEST `session_turn_state.version`. Retried/superseded turn
   versions are excluded, so a usage rollup counts what the transcript shows
   rather than every attempt ever written."
  [soul-id-s]
  [[[:session_turn_state :sts]]
   [[:session_turn_soul :ts] [:= :ts.id :sts.session_turn_soul_id] [:session_state :ss]
    [:= :ss.id :ts.session_state_id]]
   [:and [:= :ss.session_soul_id soul-id-s]
    ;; Only the root state contains a copied parent transcript. A fork copy keeps
    ;; its source `created_at`, which is before the fork's root state, so it
    ;; never counts. Later folds restart local turn positions, but every turn in
    ;; those states is child work.
    [:or [:not= :ss.parent_state_id nil] [:>= :ts.created_at :ss.created_at]]
    [:= :sts.version
     {:select [[[:max :s2.version]]]
      :from [[:session_turn_state :s2]]
      :where [:= :s2.session_turn_soul_id :sts.session_turn_soul_id]}]]])

;; ── whole-session usage tally ────────────────────────────────────────────────
;;
;; TOOL and FOLD counts come from the JSON `tool_calls` BLOB. The writer stores
;; them in `tool_call_count`, `tool_failure_count` and `fold_count` with the BLOB,
;; so a usage read is one SUM. A row from an earlier Vis has NULL counts: the
;; reader thaws its BLOB one time and writes the counts back. The counts are
;; derived data, so a lost or skipped write-back only costs a thaw again.

(def ^:private empty-tally {:tools {} :folds 0 :failures 0})

(defn- forms-tally
  "ONE iteration's `{:tools {tool n} :folds n :failures n}` tally over decoded
   tool-call `forms`. Tools are keyed by `:vis/tool-name`; folds are engine-recorded
   `:vis/fold-count` values, independent of source text and printed receipts.
   A tool call fails on an error, a timeout or `:success? false`."
  [forms]
  (reduce (fn [tally form]
            (let [tool
                  (str (:vis/tool-name form))

                  folds
                  (long (or (:vis/fold-count form) 0))]

              (cond-> tally
                (not (str/blank? tool))
                (update-in [:tools tool] (fnil inc 0))

                (and (not (str/blank? tool))
                     (or (:error form) (:timeout? form) (false? (:success? form))))
                (update :failures inc)

                (pos? (long folds))
                (update :folds + folds))))
          empty-tally
          forms))

(defn- tally-columns
  "The count columns of an iteration row with `forms`."
  [forms]
  (let [tally (forms-tally forms)]
    {:tool_call_count (long (reduce + 0 (vals (:tools tally))))
     :tool_failure_count (long (:failures tally))
     :fold_count (long (:folds tally))}))

(defn- write-back-tally-columns!
  "Store counts of rows that had none. Best effort: a read-only or busy store keeps NULL."
  [db-info rows]
  (when (seq rows)
    (try (run-statement!
           db-info
           #(jdbc/with-transaction [tx (ds db-info)]
              (jdbc/execute-batch!
                tx
                (str "UPDATE session_turn_iteration SET tool_call_count = ?, "
                     "tool_failure_count = ?, fold_count = ? WHERE id = ? AND fold_count IS NULL")
                (mapv (fn [{:keys [id tool_call_count tool_failure_count fold_count]}]
                        [tool_call_count tool_failure_count fold_count id])
                      rows)
                {})))
         (catch Throwable _ nil))))

(defn- usage-tally
  "`{:calls n :failures n :folds n}` over the iteration rows of the scope `join`/`where`.
   Sums the stored counts. Thaws only rows with NULL counts, in chunks of 200, and
   writes their counts back."
  [db-info join where]
  (let [scope
        {:from [[:session_turn_iteration :qti]]
         :join (into [[:session_turn_state :sts] [:= :sts.id :qti.session_turn_state_id]] join)}

        ;; ONE statement, so the sums and the NULL rows come from one snapshot. With
        ;; two, a concurrent write-back between them hid a row from both.
        stored
        (query-one! db-info
                    (assoc scope
                      :select [[[:sum [:case [:<> :qti.fold_count nil] :qti.tool_call_count]] :calls]
                               [[:sum [:case [:<> :qti.fold_count nil] :qti.tool_failure_count]]
                                :failures] [[:sum :qti.fold_count] :folds]
                               [[:group_concat
                                 [:case [:and [:= :qti.fold_count nil] [:<> :qti.tool_calls nil]]
                                  :qti.id]] :missing]]
                      :where where))

        missing
        (if-let [ids (:missing stored)] (str/split ids #",") [])

        counted
        (into []
              (mapcat (fn [chunk]
                        (map (fn [row]
                               (assoc (tally-columns (<-blob (:tool_calls row))) :id (:id row)))
                             (query! db-info
                                     {:select [:qti.id :qti.tool_calls]
                                      :from [[:session_turn_iteration :qti]]
                                      :where [:in :qti.id (vec chunk)]}))))
              (partition-all 200 missing))]

    (write-back-tally-columns! db-info counted)
    (reduce (fn [acc row]
              (-> acc
                  (update :calls + (:tool_call_count row))
                  (update :failures + (:tool_failure_count row))
                  (update :folds + (:fold_count row))))
            {:calls (long (or (:calls stored) 0))
             :failures (long (or (:failures stored) 0))
             :folds (long (or (:folds stored) 0))}
            counted)))

(defn db-session-fold-count
  "Successful fold operations in the current chain of session `session-id`.
   The same count as `:fold-count` of [[db-session-usage-stats]], without the
   rest of the report."
  [db-info session-id]
  (if (and (ds db-info) session-id)
    (let [[_ join where] (session-usage-scope (->ref session-id))]
      (:folds (usage-tally db-info join where)))
    0))

(defn- session-request-health
  [db-info join where]
  (let [scope
        {:from [[:session_turn_iteration :qti]]
         :join (into [[:session_turn_state :sts] [:= :sts.id :qti.session_turn_state_id]] join)}

        measured
        (query-one! db-info
                    (assoc scope
                      :select [:qti.input_tokens :qti.request_health [:ts.position :turn]
                               [:qti.position :iteration] :qti.created_at]
                      :where (conj where [:> :qti.input_tokens 0])
                      :order-by [[:ts.position :desc] [:qti.position :desc]]
                      :limit 1))]

    (when measured
      (let [through
            [:or [:< :ts.position (:turn measured)]
             [:and [:= :ts.position (:turn measured)] [:<= :qti.position (:iteration measured)]]]

            ordinal
            (query-one! db-info
                        (assoc scope
                          :select [[[:count :qti.id] :n]]
                          :where (conj where through)))

            latest
            (query-one! db-info
                        {:select [[[:max :ts.position] :turn]]
                         :from [[:session_turn_state :sts]]
                         :join join
                         :where where})

            newer
            (query-one! db-info
                        (assoc scope
                          :select [[[:count :qti.id] :n]]
                          :where (conj where [:not through])))]

        (merge (let [health (<-blob (:request_health measured))]
                 (health-with-roots health (request-roots db-info (keep :roots-digest [health]))))
               {:last-request-tokens (long (:input_tokens measured))
                :call (long (:n ordinal))
                :turn (long (:turn measured))
                :iteration (long (:iteration measured))
                :measured-at (long (:created_at measured))
                :stale (or (> (long (:turn latest)) (long (:turn measured)))
                           (pos? (long (:n newer))))})))))

(defn- session-usage-stats
  "ONE session's whole-life USAGE rollup, or nil when the session has no turns:

   With `include-empty?`, an empty session returns zero usage and no turn dates.

   `{:turn-count :iteration-count :duration-ms :input-tokens
     :input-regular-tokens :input-cache-write-tokens :input-cache-read-tokens
     :prompt-cache-reusable-tokens :prompt-cache-reused-tokens
     :prompt-cache-sample-count :prompt-cache-estimated-sample-count
     :prompt-cache-rebuild-count :prompt-cache-expired-count :output-tokens
     :output-reasoning-tokens :cost-usd :first-turn-at :last-turn-at :provider
      :model :tool-call-count :tool-failure-count :fold-count :health}`

   `:health` describes the latest measured request in the same current chain.
   Provider input is authoritative; budget and prompt provenance exist only for
   calls that recorded them. It never reconstructs old instructions from disk.

   Token, cost and cache facts are ONE skinny SQL aggregate over the session's
   `session_turn_iteration` rows — the LLM calls themselves — and never over the
   turn rollups. A rollup is written when a turn ENDS, so reading it dropped the
   tokens and the cost of every interrupted and every still-running turn out of
   the session total for good, and left the two cache percentages measured over
   two different populations. Turn COUNT and wall-clock duration stay on the turn
   states, the only rows that know them.

   TOOL and FOLD counts come from each iteration's JSON `tool_calls` BLOB:
   tools are keyed by `:vis/tool-name`; `:vis/fold-count` records successful fold
   operations independently of stdout. The writer stores them in count columns,
   so `usage-tally` sums them and thaws only rows from an earlier Vis. It is still
   an ON-DEMAND single-session read and never part of `list-sessions`.

   Only the TOTALS survive the blob pass: per-tool and per-error rankings had no
   reader left on any channel, so they are not computed."
  [db-info session-id include-empty?]
  (when (and (ds db-info) session-id)
    (let [soul-id-s
          (->ref session-id)

          [from join where]
          (session-usage-scope soul-id-s)

          agg
          ;; Only what a TURN knows about itself.
          (query-one! db-info
                      {:select [[[:count :sts.id] :turns] [[:sum :sts.duration_ms] :duration_ms]
                                [[:min :ts.created_at] :first_at] [[:max :ts.created_at] :last_at]]
                       :from from
                       :join join
                       :where where})

          calls
          ;; Money and cache facts over the calls themselves, so an interrupted
          ;; or a live turn still counts and both cache percentages share ONE
          ;; population. The per-request denominator could never live on
          ;; session_turn_state anyway: eligibility is decided independently for
          ;; each LLM call.
          (query-one!
            db-info
            {:select [[[:count :qti.id] :iterations] [[:sum :qti.input_tokens] :input_tokens]
                      [[:sum :qti.input_regular_tokens] :input_regular_tokens]
                      [[:sum :qti.input_cache_write_tokens] :input_cache_write_tokens]
                      [[:sum :qti.input_cache_read_tokens] :input_cache_read_tokens]
                      [[:sum :qti.output_tokens] :output_tokens]
                      [[:sum :qti.output_reasoning_tokens] :output_reasoning_tokens]
                      [[:sum :qti.cost_usd] :cost_usd]
                      [[:sum :qti.prompt_cache_reusable_tokens] :prompt_cache_reusable_tokens]
                      [[:sum [:min :qti.prompt_cache_reusable_tokens :qti.input_cache_read_tokens]]
                       :prompt_cache_reused_tokens]
                      [[:sum [:case [:> :qti.prompt_cache_reusable_tokens 0] 1 :else 0]]
                       :prompt_cache_sample_count]
                      [[:sum
                        [:case
                         [:and [:> :qti.prompt_cache_reusable_tokens 0]
                          [:in :qti.prompt_cache_continuity ["rewrite" "cache-context-changed"]]] 1
                         :else 0]] :prompt_cache_estimated_sample_count]
                      [[:sum [:case [:= :qti.prompt_cache_continuity "rewrite"] 1 :else 0]]
                       :prompt_cache_rebuild_count]
                      [[:sum [:case [:= :qti.prompt_cache_continuity "expired"] 1 :else 0]]
                       :prompt_cache_expired_count]]
             :from [[:session_turn_iteration :qti]]
             :join (into [[:session_turn_state :sts] [:= :sts.id :qti.session_turn_state_id]] join)
             :where where})]

      (when (or include-empty? (pos? (long (or (:turns agg) 0))))
        (let [latest
              ;; The newest turn that HAS a model. A turn's row is inserted when
              ;; the turn STARTS and only stamped with provider/model when it
              ;; finishes, so a plain "newest turn" pick reads NULL for as long as
              ;; a session is live — exactly when a client is looking at it — and
              ;; the rollup then reported no model at all. Skip unstamped rows.
              (query-one! db-info
                          {:select [:sts.llm_root_provider :sts.llm_root_model]
                           :from from
                           :join join
                           :where (conj where [:<> :sts.llm_root_model nil])
                           :order-by [[:ts.created_at :desc]]
                           :limit 1})

              ;; Stored counts; only rows from an earlier Vis thaw a BLOB.
              counts
              (usage-tally db-info join where)

              health
              (session-request-health db-info join where)

              folds
              (long (or (:folds counts) 0))]

          (cond-> {:turn-count (long (or (:turns agg) 0))
                   :iteration-count (long (or (:iterations calls) 0))
                   :duration-ms (long (or (:duration_ms agg) 0))
                   :input-tokens (long (or (:input_tokens calls) 0))
                   :input-regular-tokens (long (or (:input_regular_tokens calls) 0))
                   :input-cache-write-tokens (long (or (:input_cache_write_tokens calls) 0))
                   :input-cache-read-tokens (long (or (:input_cache_read_tokens calls) 0))
                   :prompt-cache-reusable-tokens (long (or (:prompt_cache_reusable_tokens calls) 0))
                   :prompt-cache-reused-tokens (long (or (:prompt_cache_reused_tokens calls) 0))
                   :prompt-cache-sample-count (long (or (:prompt_cache_sample_count calls) 0))
                   :prompt-cache-estimated-sample-count
                   (long (or (:prompt_cache_estimated_sample_count calls) 0))
                   :prompt-cache-rebuild-count (long (or (:prompt_cache_rebuild_count calls) 0))
                   :prompt-cache-expired-count (long (or (:prompt_cache_expired_count calls) 0))
                   :output-tokens (long (or (:output_tokens calls) 0))
                   :output-reasoning-tokens (long (or (:output_reasoning_tokens calls) 0))
                   :cost-usd (double (or (:cost_usd calls) 0))
                   :tool-call-count (long (:calls counts))
                   :tool-failure-count (long (:failures counts))
                   :fold-count folds}
            health
            (assoc :health health)

            (:first_at agg)
            (assoc :first-turn-at (long (:first_at agg)))

            (:last_at agg)
            (assoc :last-turn-at (long (:last_at agg)))

            (:llm_root_provider latest)
            (assoc :provider (str (:llm_root_provider latest)))

            (:llm_root_model latest)
            (assoc :model (str (:llm_root_model latest)))))))))

(defn db-session-usage-stats
  ([db-info session-id] (session-usage-stats db-info session-id false))
  ([db-info session-id include-empty?] (session-usage-stats db-info session-id include-empty?)))

(defn- session-descendants-sql
  "Find descendants by state links and, for usage, agent links. `UNION` stops
   cycles and counts a session once. Only state links cascade on delete."
  [agent-links?]
  (str
    "WITH RECURSIVE root(id) AS (VALUES (?)), tree(id) AS (
      SELECT id FROM root
      UNION
      SELECT child.id FROM tree t
        CROSS JOIN session_state parent ON parent.session_soul_id = t.id
        CROSS JOIN session_soul child ON child.parent_state_id = parent.id"
    (when agent-links?
      "
      UNION
      SELECT a.session_id FROM tree t
        CROSS JOIN session_agent a ON a.parent_id = t.id")
    "), descendants(id) AS (
      SELECT t.id FROM tree t WHERE t.id <> (SELECT id FROM root))"))

(defn- extension-descendants-sql
  [agent-links?]
  (str
    (session-descendants-sql agent-links?)
    ", extensions(id) AS (
      SELECT d.id FROM descendants d
        WHERE NOT EXISTS (SELECT 1 FROM session_agent a WHERE a.session_id = d.id))"))

(def ^:private subagent-usage-sql
  "Sum the current turns of descendant agents. Do not count copied turns.

   `CROSS JOIN` fixes the join order, because SQLite never reorders it. With a
   plain `JOIN`, the planner scanned all of `session_turn_iteration` first:
   34 s on a 16 GB store for a leader with 72 children, 5 ms with this order.
   The query must start from the small tree and use an index at each step."
  (str
    (session-descendants-sql true)
    ", agents(id, status, inherited_turns) AS (
      SELECT a.session_id, a.status, a.inherited_turns FROM descendants d
        CROSS JOIN session_agent a ON a.session_id = d.id)
    SELECT (SELECT COUNT(*) FROM agents) AS agents,
           (SELECT COUNT(*) FROM agents WHERE status IN ('queued', 'running')) AS active,
           COUNT(qti.id) AS iterations,
          SUM(qti.input_tokens) AS input_tokens,
          SUM(qti.output_tokens) AS output_tokens,
          SUM(qti.cost_usd) AS cost_usd
      FROM agents sa
     CROSS JOIN session_state ss ON ss.session_soul_id = sa.id
     CROSS JOIN session_turn_soul ts ON ts.session_state_id = ss.id
     CROSS JOIN session_turn_state sts ON sts.session_turn_soul_id = ts.id
     CROSS JOIN session_turn_iteration qti ON qti.session_turn_state_id = sts.id
    WHERE (ss.parent_state_id IS NOT NULL OR ts.position > sa.inherited_turns)
      AND sts.version = (SELECT MAX(s2.version) FROM session_turn_state s2
                          WHERE s2.session_turn_soul_id = sts.session_turn_soul_id)"))

(defn db-session-subagent-usage
  "Usage of EVERY subagent below `session-id`, at any depth, summed in ONE SQL
   query: `{:agent-count :active-count :iteration-count :input-tokens
   :output-tokens :cost-usd}`, or nil when the session has no subagents.

   It is one indexed query for the whole tree, not one query for each child. It
   reads no tool-call blob. The session's own usage stays in
   `db-session-usage-stats`."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [row (first (query-sql! db-info [subagent-usage-sql (->ref session-id)]))]
      (when (pos? (long (or (:agents row) 0)))
        {:agent-count (long (:agents row))
         :active-count (long (or (:active row) 0))
         :iteration-count (long (or (:iterations row) 0))
         :input-tokens (long (or (:input_tokens row) 0))
         :output-tokens (long (or (:output_tokens row) 0))
         :cost-usd (double (or (:cost_usd row) 0))}))))

(def ^:private extension-usage-sql
  "Use the same indexed join order as `subagent-usage-sql`."
  (str
    (extension-descendants-sql true)
    "
   SELECT (SELECT COUNT(*) FROM extensions) AS sessions,
          COUNT(qti.id) AS iterations,
          SUM(qti.input_tokens) AS input_tokens,
          SUM(qti.output_tokens) AS output_tokens,
          SUM(qti.cost_usd) AS cost_usd
     FROM extensions e
     CROSS JOIN session_state ss ON ss.session_soul_id = e.id
     CROSS JOIN session_turn_soul ts ON ts.session_state_id = ss.id
     CROSS JOIN session_turn_state sts ON sts.session_turn_soul_id = ts.id
     CROSS JOIN session_turn_iteration qti ON qti.session_turn_state_id = sts.id
    WHERE (ss.parent_state_id IS NOT NULL OR ts.created_at >= ss.created_at)
      AND sts.version = (SELECT MAX(s2.version) FROM session_turn_state s2
                          WHERE s2.session_turn_soul_id = sts.session_turn_soul_id)"))

(defn db-session-extension-usage
  "Sum the usage of extension children at all depths, or return nil if there are none."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [row (first (query-sql! db-info [extension-usage-sql (->ref session-id)]))]
      (when (pos? (long (or (:sessions row) 0)))
        {:session-count (long (:sessions row))
         :iteration-count (long (or (:iterations row) 0))
         :input-tokens (long (or (:input_tokens row) 0))
         :output-tokens (long (or (:output_tokens row) 0))
         :cost-usd (double (or (:cost_usd row) 0))}))))

(defn db-find-session-by-external
  [db-info channel external-id]
  (when (and (ds db-info) external-id)
    (let [ch
          (name (->kw channel))

          ext
          (str external-id)]

      (when-let [row (query-one! db-info
                                 {:select [:id]
                                  :from :session_soul
                                  :where [:and [:= :channel ch] [:= :external_id ext]]})]
        (->uuid (:id row))))))

(defn db-latest-session-state-id
  "Return the latest `session_state.id` UUID for the soul behind
   `session-id` (which is the soul id). Used by the iteration
   loop to bind `TURN_SESSION_STATE_ID` so the agent can reference
   the exact `session_state` row this turn was attached to.
   Returns nil when the session is unknown or the env has no
   datasource."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [soul-id-s (->ref session-id)]
      (some-> (latest-state-id-for db-info soul-id-s)
              ->uuid))))

(def ^:private session-workspace-roots-sql
  (str "SELECT s.session_soul_id AS sid, w.root AS root FROM session_state s "
       "JOIN (SELECT session_soul_id, MAX(version) AS version FROM session_state "
       "GROUP BY session_soul_id) latest ON latest.session_soul_id = s.session_soul_id "
       "AND latest.version = s.version JOIN workspace w ON w.id = s.workspace_id"))

(defn db-session-workspace-roots
  "The workspace root of the latest state of each session, keyed by string session id.
   One read gives what [[db-latest-session-state-id]] and [[db-workspace-for-session]]
   give for one session. A session without a workspace or a root has no entry."
  [db-info]
  (if (ds db-info)
    (into {}
          (keep (fn [{:keys [sid root]}]
                  (when (and sid (seq root)) [(str sid) root])))
          (query-sql! db-info [session-workspace-roots-sql]))
    {}))

(defn db-update-session-title!
  [db-info session-id title]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (let [soul-id-s (->ref session-id)]
                          (when-let [state (latest-state-for tx-info soul-id-s)]
                            (execute! tx-info
                                      {:update :session_state
                                       :set {:title title}
                                       :where [:= :id (:id state)]})))))))

(defn db-claim-session!
  "Mark an unclaimed warm-pool soul as a real conversation. Idempotent."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (execute! tx-info
                                  {:update :session_soul
                                   :set {:claimed_at (now-ms)}
                                   :where [:and [:= :id (->ref session-id)]
                                           [:= :claimed_at nil]]})))))

(defn db-delete-session-tree!
  [db-info session-soul-id]
  (when (and (ds db-info) session-soul-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [id
              (str (->id session-soul-id))

              tree
              (query-sql! tx-info
                          [(str (extension-descendants-sql false)
                                " SELECT t.id, e.id AS extension_id FROM tree t"
                                " LEFT JOIN extensions e ON e.id = t.id") id])

              ;; The delete takes the agent rows of this session and of its children. Their
              ;; leader keeps the clocks of its teams, so those follow the rows that stay.
              leaders
              (into []
                    (comp (map :leader_id) (remove #{id}))
                    (query! tx-info
                            {:select-distinct [:leader_id]
                             :from :session_agent
                             :where [:or [:= :session_id id] [:= :parent_id id]]}))

              result
              (execute! tx-info {:delete-from :session_soul :where [:= :id id]})

              deleted?
              (pos? (long (or (:next.jdbc/update-count (first result)) 0)))]

          (run! #(refresh-teams! tx-info %) leaders)
          {:extension-session-ids (into [] (keep :extension_id) tree)
           :deleted-session-ids (if deleted? (mapv :id tree) [])})))))

;; Projects (cross-channel) + movable project sessions + ownership  (V6/V7)

(defn- row->project
  "Project a `project` row (with an optional `session_count` aggregate) into the
   canonical Clojure shape."
  [row]
  {:id (->uuid (:id row))
   :owner-id (:owner_id row)
   :name (:name row)
   :color (:color row)
   :position (:position row)
   :created-at (->date (:created_at row))
   :archived-at (->date (:archived_at row))
   :workspace-root (:workspace_root row)
   :session-count (or (:session_count row) 0)})

(def ^:private project-select-cols
  [:p.id :p.owner_id :p.name :p.color :p.position :p.workspace_root :p.created_at :p.archived_at
   [{:select [[[:count :*]]] :from [[:session_soul :ss]] :where [:= :ss.project_id :p.id]}
    :session_count]])

(defn db-get-project
  "Return one `project` (canonical shape, with live `:session-count`) or nil."
  [db-info project-id]
  (when (and (ds db-info) project-id)
    (some-> (query-one! db-info
                        {:select project-select-cols
                         :from [[:project :p]]
                         :where [:= :p.id (->id project-id)]})
            row->project)))

(defn db-list-projects
  "List `project`s for `owner-id` (default \"local\"), each with a live
   `:session-count`, ordered by (position, created_at). Projects are
   CROSS-CHANNEL by construction — every channel sees the same set.

   `:archived` says which projects answer, in the ONE archive vocabulary
   sessions and session groups also read: `:exclude` (the default) hides the
   archived ones, `:include` returns both, `:only` returns the archive alone."
  [db-info {:keys [owner-id archived]}]
  (when (ds db-info)
    (let [owner (or owner-id "local")]
      (mapv row->project
            (query! db-info
                    {:select project-select-cols
                     :from [[:project :p]]
                     :where (into [:and [:= :p.owner_id owner]]
                                  (case (or archived :exclude)
                                    :include
                                    nil

                                    :only
                                    [[:not= :p.archived_at nil]]

                                    [[:= :p.archived_at nil]]))
                     :order-by [[:p.position :asc] [:p.created_at :asc]]})))))

(defn db-get-project-by-root
  "Return the `project` bound to canonical workspace `root` for `owner-id`
   (default \"local\"), or nil. Backs the TUI's launch-dir -> project (tab set)
   resolution. `root` matches the stored `project.workspace_root` exactly
   (callers pass a canonical path)."
  [db-info owner-id root]
  (when (and (ds db-info) (not (str/blank? (str root))))
    (some-> (query-one! db-info
                        {:select project-select-cols
                         :from [[:project :p]]
                         :where [:and [:= :p.owner_id (or owner-id "local")]
                                 [:= :p.workspace_root (str root)]]})
            row->project)))

(defn db-create-project!
  "Create a `project` (always cross-channel). `:name` is required (non-blank).
   `:owner-id` defaults to \"local\". `:position`, when omitted, appends after
   the owner's current projects. Returns the created project (canonical shape)."
  [db-info {:keys [name color owner-id position workspace-root]}]
  (when (str/blank? (str name))
    (throw (ex-info "db-create-project! requires a non-blank :name"
                    {:type :persistance/invalid-project-name})))
  (when (ds db-info)
    (let [project-id (sqlite-write-tx!
                       db-info
                       (fn [tx-info]
                         (let [pid (new-uuid)
                               now (now-ms)
                               owner (or owner-id "local")
                               pos (or position
                                       (inc (long (or (:maxpos (query-one!
                                                                 tx-info
                                                                 {:select [[[:max :position]
                                                                            :maxpos]]
                                                                  :from :project
                                                                  :where [:= :owner_id owner]}))
                                                      -1))))]

                           (execute! tx-info
                                     {:insert-into :project
                                      :values [(cond-> {:id (str pid)
                                                        :owner_id owner
                                                        :name (str name)
                                                        :position pos
                                                        :created_at now}
                                                 color
                                                 (assoc :color color)

                                                 (not (str/blank? (str workspace-root)))
                                                 (assoc :workspace_root (str workspace-root)))]})
                           pid)))]
      (db-get-project db-info project-id))))

(defn- move-project-workspaces!
  "Carry the workspaces of the checkout at `from` to the checkout at `to`, grouped
   by `repo-id`."
  [tx-info from to repo-id]
  (execute! tx-info
            {:update :workspace
             :set (cond-> {:root to}
                    repo-id
                    (assoc :repo_id repo-id))
             :where [:= :root from]}))

(defn- move-owned-automations!
  "Move the extension automations of root `from` to root `to` with their project:
   owner, target and a later `updated_at`, so the scheduler reads them again. The
   id, Pause and runs stay. A leftover row at `to` with the same owner gives way (#456)."
  [tx-info from to]
  (execute! tx-info
            {:delete-from :automation
             :where [:and [:= :owner_root to]
                     [:in [:composite :owner_extension :owner_key]
                      {:select [:owner_extension :owner_key]
                       :from :automation
                       :where [:= :owner_root from]}]]})
  (execute! tx-info
            {:update :automation
             :set {:owner_root to
                   :definition [:json_set :definition "$.target.root" to]
                   :updated_at [:max (now-ms) [:+ :updated_at 1]]}
             :where [:= :owner_root from]}))

(defn db-update-project!
  "Patch a `project`: any of `:name` (non-blank), `:color`, `:position`,
   `:archived?` (true stamps `archived_at`=now, false clears it) and
   `:workspace-root`. A changed `:workspace-root` moves the project's sessions in
   the same transaction (see `move-project-workspaces!`); `:repo-id` is the
   grouping id of the new root. Returns the updated project (canonical shape) or
   nil when nothing to change."
  [db-info project-id {:keys [name color position archived? workspace-root repo-id] :as opts}]
  (when (and (ds db-info) project-id (seq opts))
    (when (and (contains? opts :name) (str/blank? (str name)))
      (throw (ex-info "db-update-project! :name must be non-blank"
                      {:type :persistance/invalid-project-name})))
    (let [set-map (cond-> {}
                    (contains? opts :name)
                    (assoc :name (str name))

                    (contains? opts :color)
                    (assoc :color color)

                    (contains? opts :position)
                    (assoc :position position)

                    (contains? opts :archived?)
                    (assoc :archived_at (when archived? (now-ms)))

                    (contains? opts :workspace-root)
                    (assoc :workspace_root workspace-root))]
      (when (seq set-map)
        (sqlite-write-tx! db-info
                          (fn [tx-info]
                            (let [where [:= :id (->id project-id)]
                                  from (when (contains? opts :workspace-root)
                                         (:workspace_root (query-one! tx-info
                                                                      {:select [:workspace_root]
                                                                       :from :project
                                                                       :where where})))]

                              (execute! tx-info {:update :project :set set-map :where where})
                              (when (and (not (str/blank? (str from)))
                                         (not (str/blank? (str workspace-root)))
                                         (not= from (str workspace-root)))
                                (move-project-workspaces! tx-info from (str workspace-root) repo-id)
                                (move-owned-automations! tx-info from (str workspace-root))))))
        (db-get-project db-info project-id)))))

(defn db-delete-project!
  "Delete a `project`. Member souls are scattered back to project-less by the
   `ON DELETE SET NULL` FK - conversations are NEVER deleted. The extension
   automations of its root go in the same transaction, with their runs (#456)."
  [db-info project-id]
  (when (and (ds db-info) project-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [where
              [:= :id (->id project-id)]

              root
              (:workspace_root (query-one! tx-info
                                           {:select [:workspace_root] :from :project :where where}))

              deleted
              (execute! tx-info {:delete-from :project :where where})]

          (when-not (str/blank? (str root))
            (execute! tx-info {:delete-from :automation :where [:= :owner_root root]}))
          deleted)))))

(defn db-set-session-project!
  "Assign the soul behind `session-id` to `project-id`; a nil `project-id` clears
   membership (removes it from its project AND resets its now-meaningless
   `project_position` to 0, so no stale ordinal is left behind). Moving INTO a
   project the soul does NOT already belong to APPENDS it (its `project_position`
   becomes max+1 within that project) so project sessions stay MOVABLE;
   re-assigning a soul ALREADY in the project is idempotent and keeps its current
   position. A move to ANOTHER project also clears `group_id`: a group nests under
   ONE project, so a band it left can never keep holding it.
   Returns the soul id."
  [db-info session-id project-id]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [pid
              (when project-id (->id project-id))

              cur
              (:project_id (query-one! tx-info
                                       {:select [:project_id]
                                        :from :session_soul
                                        :where [:= :id (->id session-id)]}))

              member?
              (and pid (= (str cur) (str pid)))

              set-map
              (cond
                ;; already a member -> idempotent, keep its order
                member? {:project_id (->ref project-id)}
                ;; joining a project -> append after its last member, leaving any
                ;; group of the project it came from behind
                pid {:project_id (->ref project-id)
                     :group_id (->ref nil)
                     :project_position (inc (long (or (:maxpos (query-one!
                                                                 tx-info
                                                                 {:select [[[:max :project_position]
                                                                            :maxpos]]
                                                                  :from :session_soul
                                                                  :where [:= :project_id pid]}))
                                                      -1)))}
                ;; leaving all projects -> clear pointer, stale ordinal and group
                :else {:project_id (->ref nil) :project_position 0 :group_id (->ref nil)})]

          (execute! tx-info
                    {:update :session_soul :set set-map :where [:= :id (->id session-id)]}))))
    session-id))

(defn- reorder-members-in-tx!
  "Within an open write transaction, renumber every soul in `pid` to a gap-free
   0-based `project_position`, leading with the members named in `session-ids`.
   Unnamed members retain their relative order after those names. Two parking
   phases avoid transient collisions with the unique project-position index."
  [tx-info pid session-ids]
  (let [members
        (mapv (comp str :id)
              (query! tx-info
                      {:select [:id]
                       :from :session_soul
                       :where [:= :project_id pid]
                       :order-by [[:project_position :asc] [:created_at :desc]]}))

        member?
        (set members)

        wanted
        (distinct (filter member? (map str session-ids)))

        wanted-set
        (set wanted)

        ordered
        (into (vec wanted) (remove wanted-set members))]

    (doseq [[pos sid] (map-indexed vector ordered)]
      (execute! tx-info
                {:update :session_soul
                 :set {:project_position (- (inc (long pos)))}
                 :where [:and [:= :id (->id sid)] [:= :project_id pid]]}))
    (doseq [[pos sid] (map-indexed vector ordered)]
      (execute! tx-info
                {:update :session_soul
                 :set {:project_position pos}
                 :where [:and [:= :id (->id sid)] [:= :project_id pid]]}))
    (count ordered)))

(defn db-reorder-project-sessions!
  "Persist a manual order for the sessions inside `project-id`. `session-ids` is
   the desired leading order; any members not named are kept and appended in their
   current order. Every member receives a gap-free, 0-based `project_position`.
   Only souls already belonging to `project-id` are touched. Returns the member
   count."
  [db-info project-id session-ids]
  (when (and (ds db-info) project-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (reorder-members-in-tx! tx-info (->id project-id) session-ids)))))

(defn db-adopt-and-reorder-project-sessions!
  "Persist a manual tab order for `project-id` in one atomic transaction. Named
   sessions with no project are adopted first; sessions owned by another project
   remain guests and are never stolen. Every target-project member is then
   renumbered exactly as in `db-reorder-project-sessions!`. Returns the member
   count."
  [db-info project-id session-ids]
  (when (and (ds db-info) project-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [pid
              (->id project-id)

              wanted
              (vec (distinct (map str session-ids)))

              loose?
              (if (seq wanted)
                (set (map (comp str :id)
                          (query! tx-info
                                  {:select [:id]
                                   :from :session_soul
                                   :where [:and [:in :id (mapv ->id wanted)]
                                           [:= :project_id nil]]})))
                #{})

              loose
              (filterv loose? wanted)]

          (when (seq loose)
            (let [maxpos (long (or (:maxpos (query-one! tx-info
                                                        {:select [[[:max :project_position]
                                                                   :maxpos]]
                                                         :from :session_soul
                                                         :where [:= :project_id pid]}))
                                   -1))]
              (doseq [[offset sid] (map-indexed vector loose)]
                (execute! tx-info
                          {:update :session_soul
                           :set {:project_id (->ref project-id)
                                 :project_position (+ maxpos 1 (long offset))}
                           :where [:and [:= :id (->id sid)] [:= :project_id nil]]}))))
          (reorder-members-in-tx! tx-info pid session-ids))))))

;; Session groups - the human's own groups INSIDE one project  (V8)

(defn- row->session-group
  "Project a `session_group` row (with an optional `session_count` aggregate)
   into the canonical Clojure shape."
  [row]
  {:id (->uuid (:id row))
   :project-id (->uuid (:project_id row))
   :name (:name row)
   :color (:color row)
   :active-at (->date (:active_at row))
   :created-at (->date (:created_at row))
   ;; The human's ARCHIVE of this whole division; nil while the group is active.
   :archived-at (->date (:archived_at row))
   :session-count (or (:session_count row) 0)})

(def ^:private session-group-activity
  "When a group LAST MOVED, epoch ms: the newest turn or session creation among its
   sessions (the instant `session-activity-at` gives a session), and never earlier
   than the group's own creation. A new, empty group is therefore the freshest one."
  [:max :g.created_at
   [:coalesce
    {:select [[[:max [:coalesce :ts.created_at :cs.created_at]]]]
     :from [[:session_soul :cs]]
     :left-join [[:session_state :st] [:= :st.session_soul_id :cs.id] [:session_turn_soul :ts]
                 [:= :ts.session_state_id :st.id]]
     :where [:= :cs.group_id :g.id]} 0]])

(def ^:private session-group-select-cols
  [:g.id :g.project_id :g.name :g.color :g.created_at :g.archived_at
   [session-group-activity :active_at]
   [{:select [[[:count :*]]] :from [[:session_soul :ss]] :where [:= :ss.group_id :g.id]}
    :session_count]])

(defn db-get-session-group
  "Return one `session_group` (canonical shape, with live `:session-count`) or nil."
  [db-info group-id]
  (when (and (ds db-info) group-id)
    (some-> (query-one! db-info
                        {:select session-group-select-cols
                         :from [[:session_group :g]]
                         :where [:= :g.id (->id group-id)]})
            row->session-group)))

(defn db-list-session-groups
  "List the `session_group`s of `project-id`, each with a live `:session-count`,
   by name, case-insensitive. Activity never moves a group. Returns `[]` when there are
   none - a project without groups is the normal case, not an error.

   `:archived` says which groups answer, in the ONE archive vocabulary sessions
   and projects also read: `:exclude` (the default) hides the archived ones,
   `:include` returns both, `:only` returns the archive alone.

   `project-id` `:all` lists the groups of EVERY project in one read, each
   project's groups in the same order. The head of the session list carries the
   live ones, so a client paints every project's groups without one read for each
   project; the answer is held while the store file is unchanged."
  [db-info project-id {:keys [archived]}]
  (if (and (ds db-info) project-id)
    (let [all? (= :all project-id)
          read #(mapv row->session-group
                      (query! db-info
                              {:select session-group-select-cols
                               :from [[:session_group :g]]
                               :where (into (if all? [:and] [:and [:= :g.project_id (->id project-id)]])
                                            (case (or archived :exclude)
                                              :include
                                              nil

                                              :only
                                              [[:not= :g.archived_at nil]]

                                              [[:= :g.archived_at nil]]))
                               :order-by [[[:lower :g.name] :asc] [:g.name :asc] [:g.rowid :asc]]}))]
      (if all? (read-at-version db-info [:session-groups (or archived :exclude)] read) (read)))
    []))

(defn db-archived-session-group-ids
  "The ids (as strings) of every ARCHIVED `session_group`, across every project.

   The sessions window reads this once per listing: a session inside an archived
   group is out of sight without carrying a stamp of its own, so unarchiving the
   group brings back exactly the set that was visible before."
  [db-info]
  (if (ds db-info)
    (into #{}
          (map (comp str :id))
          (query! db-info {:select [:id] :from :session_group :where [:not= :archived_at nil]}))
    #{}))

(defn db-create-session-group!
  "Create a `session_group` inside `project-id`. `:name` is required (non-blank)
   and is unique within the project - a group is addressed by the name a human
   typed. `:color` is a palette TOKEN (\"blue\", \"amber\", ...), never a hex
   string, and defaults to \"slate\". Returns the created group (canonical shape)."
  [db-info project-id {:keys [name color]}]
  (when (str/blank? (str name))
    (throw (ex-info "db-create-session-group! requires a non-blank :name"
                    {:type :persistance/invalid-group-name})))
  (when (and (ds db-info) project-id)
    (let [group-id (sqlite-write-tx!
                     db-info
                     (fn [tx-info]
                       (let [gid (new-uuid)
                             now (now-ms)]

                         (execute! tx-info
                                   {:insert-into :session_group
                                    :values [{:id (str gid)
                                              :project_id (->ref project-id)
                                              :name (str/trim (str name))
                                              :color (or (not-empty (str/trim (str color))) "slate")
                                              :created_at now}]})
                         gid)))]
      (db-get-session-group db-info group-id))))

(defn db-update-session-group!
  "Patch a `session_group`: any of `:name` (non-blank), `:color` (palette token)
   and `:archived?` (true stamps `archived_at`=now, false clears it).
   Returns the updated group (canonical shape) or nil when there was nothing to
   change."
  [db-info group-id {:keys [name color archived?] :as opts}]
  (when (and (ds db-info) group-id (seq opts))
    (when (and (contains? opts :name) (str/blank? (str name)))
      (throw (ex-info "db-update-session-group! :name must be non-blank"
                      {:type :persistance/invalid-group-name})))
    (when (and (contains? opts :color) (str/blank? (str color)))
      (throw (ex-info "db-update-session-group! :color must be a palette token"
                      {:type :persistance/invalid-group-color})))
    (let [set-map (cond-> {}
                    (contains? opts :name)
                    (assoc :name (str/trim (str name)))

                    (contains? opts :color)
                    (assoc :color (str/trim (str color)))

                    ;; Archiving a group never stamps its sessions: the members keep
                    ;; their own state, so unarchiving brings back exactly the set
                    ;; that was visible before.
                    (contains? opts :archived?)
                    (assoc :archived_at (when archived? (now-ms))))]
      (when (seq set-map)
        (sqlite-write-tx!
          db-info
          (fn [tx-info]
            (execute! tx-info
                      {:update :session_group :set set-map :where [:= :id (->id group-id)]})))
        (db-get-session-group db-info group-id)))))

(defn db-delete-session-group!
  "Delete a `session_group`. Its members are scattered back to ungrouped inside
   the same project by the `ON DELETE SET NULL` FK - conversations are NEVER
   deleted, and they keep their project."
  [db-info group-id]
  (when (and (ds db-info) group-id)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (execute! tx-info
                                  {:delete-from :session_group :where [:= :id (->id group-id)]})))))

(defn db-set-session-group!
  "Move the soul behind `session-id` into `group-id`; a nil `group-id` clears
   membership and leaves the soul ungrouped inside its project. A group nests
   under ONE project, so joining a group of another project ADOPTS the soul into
   that project too (appending its `project_position`, exactly as
   `db-set-session-project!` does). An unknown `group-id` changes nothing.
   Returns the soul id."
  [db-info session-id group-id]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [group
              (when group-id
                (query-one!
                  tx-info
                  {:select [:id :project_id] :from :session_group :where [:= :id (->id group-id)]}))

              cur
              (:project_id (query-one! tx-info
                                       {:select [:project_id]
                                        :from :session_soul
                                        :where [:= :id (->id session-id)]}))

              adopt?
              (and group (not= (str cur) (str (:project_id group))))

              set-map
              (cond
                ;; leaving every group -> only the pointer goes, the project stays
                (nil? group-id) {:group_id (->ref nil)}
                ;; unknown group -> nothing to join
                (nil? group) nil
                ;; joining a group of ANOTHER project -> adopt + append there
                adopt? {:group_id (->ref group-id)
                        :project_id (:project_id group)
                        :project_position
                        (inc (long (or (:maxpos (query-one!
                                                  tx-info
                                                  {:select [[[:max :project_position] :maxpos]]
                                                   :from :session_soul
                                                   :where [:= :project_id (:project_id group)]}))
                                       -1)))}
                :else {:group_id (->ref group-id)})]

          (when set-map
            (execute! tx-info
                      {:update :session_soul :set set-map :where [:= :id (->id session-id)]})))))
    session-id))

(defn db-session-group-session-ids
  "Ids of every soul filed under `group-id`, newest first, as STRINGS.

   MEMBERSHIP, not a navigator's visible list: an untitled or turn-less
   conversation is a member too. One indexed read (`idx_session_soul_group`) -
   a caller that walks the whole store and filters in memory pays a scan of
   every session, once per group."
  [db-info group-id]
  (if (and (ds db-info) group-id)
    (mapv #(str (:id %))
          (query! db-info
                  {:select [:id]
                   :from :session_soul
                   :where [:= :group_id (->id group-id)]
                   :order-by [[:created_at :desc]]}))
    []))

(defn db-project-session-ids
  "Ids of every soul belonging to `project-id`, in the project's own tab order,
   as STRINGS. Membership like `db-session-group-session-ids`, served by
   `idx_session_soul_project`."
  [db-info project-id]
  (if (and (ds db-info) project-id)
    (mapv #(str (:id %))
          (query! db-info
                  {:select [:id]
                   :from :session_soul
                   :where [:= :project_id (->id project-id)]
                   :order-by [[:project_position :asc]]}))
    []))

;; Read marks - how far a reader has read each conversation (the "NEW" badge).

(defn db-session-read-marks
  "How far `reader-id` has read, as `{session-id-string seen-answers}`.

   ONE indexed pass over that reader's own rows (the table's primary key), never
   a query per session: a listing decorates a whole window out of this map. An id
   MISSING from it is a conversation this reader has never been shown, which is
   what makes a first sight distinguishable from an unread answer."
  [db-info reader-id]
  (if (and (ds db-info) (not (str/blank? (str reader-id))))
    (into {}
          (map (fn [row]
                 [(str (:session_id row)) (long (or (:seen_answers row) 0))]))
          (query! db-info
                  {:select [:session_id :seen_answers]
                   :from :session_read_mark
                   :where [:= :reader_id (str reader-id)]}))
    {}))

(defn db-seed-session-read-marks!
  "Record a FIRST SIGHT for `reader-id`: each `{session-id seen-answers}` of
   `marks` is written only where that reader has no mark yet, so a conversation
   the gateway has just shown for the first time reads as READ instead of badging
   its whole history. An existing watermark is never moved. Returns the ids
   actually seeded."
  [db-info reader-id marks]
  (if (and (ds db-info) (not (str/blank? (str reader-id))) (seq marks))
    (let [held
          (db-session-read-marks db-info reader-id)

          fresh
          (into []
                (comp (remove (fn [[sid _]]
                                (contains? held (str sid))))
                      (map (fn [[sid seen]]
                             {:reader_id (str reader-id)
                              :session_id (->ref sid)
                              :seen_answers (max 0 (long (or seen 0)))
                              :seen_at (now-ms)})))
                marks)]

      (when (seq fresh)
        (sqlite-write-tx! db-info
                          (fn [tx-info]
                            (execute! tx-info
                                      {:insert-into :session_read_mark
                                       :values fresh
                                       :on-conflict [:reader_id :session_id]
                                       :do-nothing true}))))
      (mapv :session_id fresh))
    []))

(defn db-mark-session-read!
  "Move `reader-id`'s watermark on `session-id` to `seen-answers`: that many
   settled answers are read, so no surface badges the session until the next one
   lands. Idempotent, and never moves BACKWARDS - a device reporting a stale
   count cannot raise NEW again on a conversation the reader has already read.
   Returns the watermark the store now holds, or nil when there is no store."
  [db-info reader-id session-id seen-answers]
  (when (and (ds db-info) session-id (not (str/blank? (str reader-id))))
    (let [seen
          (max 0 (long (or seen-answers 0)))

          now
          (now-ms)]

      (sqlite-write-tx! db-info
                        (fn [tx-info]
                          (execute! tx-info
                                    {:insert-into :session_read_mark
                                     :values [{:reader_id (str reader-id)
                                               :session_id (->ref session-id)
                                               :seen_answers seen
                                               :seen_at now}]
                                     :on-conflict [:reader_id :session_id]
                                     :do-update-set {:seen_answers [:max
                                                                    :session_read_mark.seen_answers
                                                                    :excluded.seen_answers]
                                                     :seen_at :excluded.seen_at}})))
      (get (db-session-read-marks db-info reader-id) (str session-id) seen))))

;; Fork - branch a session at a point

(defn db-list-session-states
  "List every `session_state` row for the soul behind `session-id`,
   oldest version first. Each row maps to
   `{:state-id :version :parent-state-id :title :provider :model :created-at
     :turn-count}` - the raw fork tree of one session soul.

   The trunk is `:version 0` with `:parent-state-id nil`. A fork is any row
   whose `:parent-state-id` points at another `:state-id` in the same vector;
   group-by `:parent-state-id` to walk the tree.

   `:turn-count` is the number of `session_turn_soul` rows hanging off that specific
   state - cheap to compute, useful when triaging which branch is active.

   Returns `[]` (never nil) when the session is unknown or the env has no
   datasource."
  [db-info session-id]
  (if (and (ds db-info) session-id)
    (let [soul-id-s
          (->ref session-id)

          rows
          (query! db-info
                  {:select [:cs.id :cs.version :cs.parent_state_id :cs.title :cs.llm_root_provider
                            :cs.llm_root_model :cs.created_at
                            [{:select [[[:count :*]]]
                              :from :session_turn_soul
                              :where [:= :session_turn_soul.session_state_id :cs.id]} :turn_count]]
                   :from [[:session_state :cs]]
                   :where [:= :cs.session_soul_id soul-id-s]
                   :order-by [[:cs.version :asc]]})]

      (mapv (fn [row]
              (cond-> {:state-id (->uuid (:id row))
                       :version (:version row)
                       :parent-state-id (some-> (:parent_state_id row)
                                                ->uuid)
                       :title (:title row)
                       :created-at (->date (:created_at row))
                       :turn-count (or (:turn_count row) 0)}
                (:llm_root_provider row)
                (assoc :provider (->kw-back (:llm_root_provider row)))

                (:llm_root_model row)
                (assoc :model (:llm_root_model row))))
            rows))
    []))

(defn db-list-session-turn-states
  "List every `session_turn_state` row (i.e. every retry version) for the soul behind
   `session-turn-id`, oldest version first. Each row maps to
   `{:state-id :version :forked-from-session-turn-state-id :status :prior-outcome
     :provider :model :created-at :iteration-count}`.

   Version 0 with `:forked-from-session-turn-state-id nil` is the original run; any
   higher version is a retry, with `:forked-from-session-turn-state-id` pointing at
   the previous `:state-id`. `:iteration-count` is the number of `iteration`
   rows attached to that specific state - retries get their own iteration
   trace.

   Returns `[]` (never nil) when the turn is unknown or the env has no
   datasource."
  [db-info session-turn-id]
  (if (and (ds db-info) session-turn-id)
    (let [soul-id-s
          (->ref session-turn-id)

          rows
          (query! db-info
                  {:select [:qst.id :qst.version :qst.forked_from_session_turn_state_id :qst.status
                            :qst.prior_outcome :qst.llm_root_provider :qst.llm_root_model
                            :qst.created_at
                            [{:select [[[:count :*]]]
                              :from :session_turn_iteration
                              :where [:= :session_turn_iteration.session_turn_state_id :qst.id]}
                             :session_turn_iteration_count]]
                   :from [[:session_turn_state :qst]]
                   :where [:= :qst.session_turn_soul_id soul-id-s]
                   :order-by [[:qst.version :asc]]})]

      (mapv (fn [row]
              (cond-> {:state-id (->uuid (:id row))
                       :version (:version row)
                       :forked-from-session-turn-state-id (some->
                                                            (:forked_from_session_turn_state_id row)
                                                            ->uuid)
                       :status (->kw-back (:status row))
                       :created-at (->date (:created_at row))
                       :iteration-count (or (:session_turn_iteration_count row) 0)}
                (:prior_outcome row)
                (assoc :prior-outcome (->kw-back (:prior_outcome row)))

                (:llm_root_provider row)
                (assoc :provider (->kw-back (:llm_root_provider row)))

                (:llm_root_model row)
                (assoc :model (:llm_root_model row))))
            rows))
    []))

(defn db-fork-session!
  "Fork a session. Creates a new session_state with
   parent_state_id pointing to the current latest state.
   The forked state gets a '(fork)' suffix when no title is supplied.
   The parent state gets a '[forked]' suffix to mark the divergence point.
   Returns the new state UUID.

   Required opt: `:workspace-id` — every session_state must be pinned to
   exactly one workspace. Callers (screen handlers, cli) call
   `workspace/ensure-workspace!` first and pass the returned id here."
  [db-info session-id {:keys [provider model title workspace-id]}]
  (when-not workspace-id
    (throw (ex-info "db-fork-session! requires :workspace-id (1:1 invariant)"
                    {:type :persistance/missing-workspace-id})))
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [soul-id-s (->ref session-id)]
          (when-let [current (latest-state-for tx-info soul-id-s)]
            (let [new-id (new-uuid)
                  now (now-ms)
                  parent-title (:title current)
                  fork-title (or title (str parent-title " (fork)"))
                  new-version (inc (long (:version current)))]

              (execute! tx-info
                        {:insert-into :session_state
                         :values [(cond-> {:id (str new-id)
                                           :session_soul_id soul-id-s
                                           :parent_state_id (:id current)
                                           :workspace_id (->ref workspace-id)
                                           :title fork-title
                                           :version new-version
                                           :llm_root_model (or model (:llm_root_model current))
                                           :created_at now}
                                    (or provider (:llm_root_provider current))
                                    (assoc :llm_root_provider
                                      (name (->kw (or provider (:llm_root_provider current))))))]})
              ;; Mark parent state as forked (idempotent)
              (when (and parent-title (not (str/includes? parent-title "[forked]")))
                (execute! tx-info
                          {:update :session_state
                           :set {:title (str parent-title " [forked]")}
                           :where [:= :id (:id current)]}))
              new-id)))))))

;; State resolution

(defn- latest-state-id
  [db-info session-id]
  (when (ds db-info)
    (let [soul-id-s (->ref session-id)]
      (latest-state-id-for db-info soul-id-s))))

(defn- session-state-chain
  "Return active branch state ids from root to latest leaf."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (when-let [leaf-id (latest-state-id db-info session-id)]
      (loop [state-id leaf-id
             acc []]

        (if state-id
          (if-let [row (query-one! db-info
                                   {:select [:id :parent_state_id]
                                    :from :session_state
                                    :where [:= :id state-id]})]
            (recur (:parent_state_id row) (conj acc (:id row)))
            (vec (reverse acc)))
          (vec (reverse acc)))))))

;; Runtime-value serialization helpers
;;
;; These live above any code that calls them (db-update-session-turn! snapshots
;; CTX through `freeze-safe`; the iteration writer does the same for per-form
;; results). Keep this block here — do not push it back down past consumers, or
;; you'll be tempted to `(declare freeze-safe)` again.

(defn- runtime-object?
  "True when `v` is runtime state rather than durable data.
   Never dereference it: that can block, execute code or expose live resources."
  [v]
  (or (fn? v) (instance? clojure.lang.IDeref v) (instance? java.util.concurrent.Future v)))

(defn- freeze-safe
  "Prepare `v` for JSON serialization.

   Rules:
   - Realized collections (vectors, sets, maps, lists) -> walk recursively, freeze.
   - Lazy seqs -> `{:vis/ref :expr}`. A lazy seq IS a computation. Its durable
     form is the source code that produces it, not a materialized snapshot.
     Re-eval from :expr to reconstruct.
   - Functions, dereferenceable state and futures -> `{:vis/ref :expr}`.
   - Plain scalars (strings, numbers, keywords, etc.) -> pass through
     at ANY depth. The depth limit is a safety against runaway recursion
     into self-referential collections; clipping scalars makes legitimate
     data (the canonical IR a tool render produces, deeply nested under
     forms-vec → channel → :result) lose its leaf text.

   Default depth raised to 32 — the per-form channel sink writes a
   canonical IR whose natural depth (forms → channel → :result → :ir →
   block → inline → inline-child → leaf) already eats 7 levels; the old
   depth-8 cap turned tool badges (`[:strong {} [:span {} \"LS\"]]`) into
   `[:strong {} [:vis/ref :depth-exceeded ...]]` after persistance, and
   restored bubbles painted no badge text."
  ([v] (freeze-safe v 32))
  ([v ^long depth]
   (cond
     (nil? v) nil
     (runtime-object? v) {:vis/ref :expr}
     (instance? clojure.lang.LazySeq v) {:vis/ref :expr}
     (map? v) (if (zero? depth)
                {:vis/ref :depth-exceeded}
                (persistent!
                  (reduce-kv (fn [m k val]
                               (assoc! m (freeze-safe k (dec depth)) (freeze-safe val (dec depth))))
                             (transient {})
                             v)))
     (vector? v) (if (zero? depth) {:vis/ref :depth-exceeded} (mapv #(freeze-safe % (dec depth)) v))
     (set? v)
     (if (zero? depth) {:vis/ref :depth-exceeded} (into #{} (map #(freeze-safe % (dec depth))) v))
     (list? v)
     (if (zero? depth) {:vis/ref :depth-exceeded} (doall (map #(freeze-safe % (dec depth)) v)))
     ;; A NON-lazy seq (ArraySeq from `sort`, Cons, ChunkedCons) is already
     ;; realized DATA — walk it like a list. Only LazySeq (caught above) is
     ;; a computation whose durable form is the source in :expr.
     (seq? v)
     (if (zero? depth) {:vis/ref :depth-exceeded} (doall (map #(freeze-safe % (dec depth)) v)))
     :else v)))

;; Per-session model preference (session_soul.llm_pref_provider + llm_pref_model)

(defn db-get-session-goal
  "Read the canonical string-keyed goal, or nil. Goals belong to a soul, not a fold."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (some-> (query-one! db-info
                        {:select [:goal] :from :session_soul :where [:= :id (->ref session-id)]})
            :goal
            read-goal)))

(defn db-compare-session-goal!
  "Replace a goal only if the persisted goal revision still matches. Missing sessions refuse."
  [db-info session-id revision goal]
  (locking sqlite-write-lock
    (pos?
      (long
        (or
          (:next.jdbc/update-count
            (first
              (jdbc/execute!
                (ds db-info)
                ["UPDATE session_soul SET goal = ? WHERE id = ? AND COALESCE(json_extract(goal, '$.revision'), 0) = ?"
                 (->json goal) (->ref session-id) revision])))
          0)))))

(defn db-get-session-model-pref
  "The persisted model preference for a session (soul id) as
   `{:provider p :model m}`, or nil for the router default. Channel-neutral:
   web + TUI route through the same value."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [row
          (query-one! db-info
                      {:select [:llm_pref_provider :llm_pref_model]
                       :from :session_soul
                       :where [:= :id (->ref session-id)]})

          m
          (:llm_pref_model row)]

      (when m {:provider (:llm_pref_provider row) :model m}))))

(defn db-set-session-model-pref!
  "Persist (or clear, with both nil/blank) the PROVIDER + MODEL preference for
   a session (soul id). Lives on the stable soul, so it survives turn
   forks/retries."
  [db-info session-id provider model]
  (when (and (ds db-info) session-id)
    (let [m
          (some-> model
                  str
                  str/trim
                  not-empty)

          p
          (some-> provider
                  str
                  str/trim
                  not-empty)]

      (execute! db-info
                {:update :session_soul
                 :set {:llm_pref_provider (when m p) :llm_pref_model m}
                 :where [:= :id (->ref session-id)]}))
    nil))

(defn- setting-table
  [scope]
  (case scope
    "session"
    :session_setting

    "group"
    :group_setting))

(defn db-scoped-settings
  "Read explicit settings for a durable session or organizational group."
  [db-info scope target-id]
  (into {}
        (map (fn [row]
               [(:setting_id row) (json/read-json (:value row))]))
        (when (and (ds db-info) target-id)
          (query! db-info
                  {:select [:setting_id :value]
                   :from (setting-table scope)
                   :where [:= :owner_id (->ref target-id)]}))))

(defn db-set-scoped-setting!
  "Update one key atomically; unrelated concurrent writes cannot be lost."
  [db-info scope target-id setting-id value]
  (when (ds db-info)
    (if (nil? value)
      (execute! db-info
                {:delete-from (setting-table scope)
                 :where [:and [:= :owner_id (->ref target-id)] [:= :setting_id setting-id]]})
      (execute! db-info
                {:insert-into (setting-table scope)
                 :values
                 [{:owner_id (->ref target-id) :setting_id setting-id :value (wire/json-str value)}]
                 :on-conflict [:owner_id :setting_id]
                 :do-update-set [:value]})))
  value)

(defn db-edit-scoped-settings!
  "Apply `edit` to an owner's map inside one transaction; exceptions write nothing.
   `edit` receives the transaction store and current explicit values."
  [db-info scope target-id edit]
  (sqlite-write-tx! db-info
                    (fn [tx]
                      (let [before
                            (db-scoped-settings tx scope target-id)

                            after
                            (edit tx before)]

                        (doseq [id
                                (distinct (concat (keys before) (keys after)))

                                :when (not= (find before id) (find after id))]

                          (db-set-scoped-setting! tx scope target-id id (get after id)))
                        after))))

;; The human's star (session_soul.favorite_rank)

(defn db-set-session-favorite!
  "Star (`true`) or unstar (`false`) the soul behind `session-id`. Returns the
   rank the session now holds - a long while starred, nil once it is not.

   The star is a RANK, not a boolean, because the clients pin starred sessions
   to the top of the list and that band needs a TOTAL order: two stars sharing a
   wall-clock millisecond would tie, and a tie is exactly how a deterministic
   order dies. The rank is allocated MAX+1 INSIDE the write transaction, so two
   devices starring at the same moment still get two different ranks. Ranks are
   only ever compared, so the gaps unstarring leaves behind cost nothing.

   Starring an ALREADY starred soul keeps its rank: the star is a state the
   human sets, not an event, so a retried request or a second tap racing the
   first must not reshuffle a band nobody touched."
  [db-info session-id is-favorite]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [id
              (->ref session-id)

              cur
              (:favorite_rank (query-one!
                                tx-info
                                {:select [:favorite_rank] :from :session_soul :where [:= :id id]}))

              rank
              (cond (not is-favorite) nil
                    (some? cur) (long cur)
                    :else (inc (long (or (:maxrank (query-one! tx-info
                                                               {:select [[[:max :favorite_rank]
                                                                          :maxrank]]
                                                                :from :session_soul}))
                                         0))))]

          (execute! tx-info {:update :session_soul :set {:favorite_rank rank} :where [:= :id id]})
          rank)))))

;; The human's archive (session_soul.archived_at)

(defn db-set-session-archived!
  "Archive (`true`) or unarchive (`false`) the soul behind `session-id`. Returns
   the stamp the session now carries - a date while archived, nil once it is not.

   The archive is a STATE the human sets, not an event, so archiving an ALREADY
   archived soul keeps its original stamp: a retried request or a second tap
   racing the first must not re-date an archive nobody touched. Archiving never
   touches the session's turns - the conversation is kept, only hidden."
  [db-info session-id archived?]
  (when (and (ds db-info) session-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [id
              (->ref session-id)

              cur
              (:archived_at (query-one!
                              tx-info
                              {:select [:archived_at] :from :session_soul :where [:= :id id]}))

              stamp
              (cond (not archived?) nil
                    (some? cur) (long cur)
                    :else (now-ms))]

          (execute! tx-info {:update :session_soul :set {:archived_at stamp} :where [:= :id id]})
          (->date stamp))))))

;; Turn - session_turn_soul + session_turn_state

(defn- compaction-pending
  [^bytes data]
  (if (>= (alength data) (long attachment-codec/min-bytes)) 1 0))

(defn- attachment-payload-cols
  "Payload columns for ONE attachment row: EXTERNAL (`:storage_uri` set,
   `:bytes` nil) when the map carries a `:storage-uri` (the storage-offload rail
   already wrote the bytes to a backend), else INLINE (`:bytes` = decoded
   base64, `:storage_uri` nil). Returns nil for an inline entry whose base64
   fails to decode, and for one whose decoded payload is past
   `attachments/max-stored-attachment-bytes` - the caller skips it (never aborts
   the enclosing insert), because a pathological artifact must cost its own row
   and nothing more: SQLite refuses a bound value over `SQLITE_MAX_LENGTH` with
   `[SQLITE_TOOBIG]`, which would take the whole iteration down with it.
   Satisfies the table's exactly-one(bytes, storage_uri) CHECK either way."
  [att]
  (if-let [uri (:storage-uri att)]
    {:storage_uri uri :bytes nil :size_bytes (long (or (:size att) 0))}
    (let [^String base64 (str (:base64 att))
          limit (long attachments/max-stored-attachment-bytes)]

      (when (<= (.length base64) (* 4 (quot (+ limit 2) 3)))
        (when-let [^bytes data (try (.decode (java.util.Base64/getDecoder) base64)
                                    (catch IllegalArgumentException _ nil))]
          (when (<= (alength data) limit)
            {:bytes data
             :storage_uri nil
             ;; The bytes decide the size: a declared size can be stale or wrong.
             :size_bytes (alength data)
             ;; Store the original bytes first. The compactor shrinks them later.
             :compaction_pending (compaction-pending data)}))))))

(defn- attachment-live-view-cols
  "Stable identity carried only by a filed live-view attachment."
  [att]
  (cond-> {}
    (:view-id att)
    (assoc :view_id (str (:view-id att)))

    (get-in att [:owner :invocation-id])
    (assoc :live_invocation_id
      (get-in att [:owner :invocation-id]) :live_activity_id
      (get-in att [:owner :activity-id]))))

(defn- turn-session-soul-id
  "The SESSION soul a turn belongs to, resolved `session_turn_soul -> session_state
   -> session_soul_id`. Versioning is a SESSION-wide question - a re-attached name
   is the next cut of that artifact no matter which turn, iteration or branch
   emitted it - and the turn row only knows its state, so the writer takes this
   one hop before allocating. nil when the turn is unknown (no scope, version 1)."
  [db-info soul-id-s]
  (:session_soul_id (first (query! db-info
                                   {:select [:ss.session_soul_id]
                                    :from [[:session_turn_soul :ts]]
                                    :join [[:session_state :ss] [:= :ts.session_state_id :ss.id]]
                                    :where [:= :ts.id soul-id-s]
                                    :limit 1}))))

(defn- max-attachment-version
  "Highest `version` already stored for `filename` anywhere in the session owning
   `session-soul-id`, or 0 when that name is new. One indexed probe against
   `idx_attachment_version`, narrowed by the same soul join the session-wide
   lister uses."
  [db-info session-soul-id filename]
  (or (some-> (first (query! db-info
                             {:select [[[:max :a.version] :v]]
                              :from [[:session_attachment :a]]
                              :join [[:session_turn_soul :ts] [:= :a.session_turn_soul_id :ts.id]
                                     [:session_state :ss] [:= :ts.session_state_id :ss.id]]
                              :where [:and [:= :ss.session_soul_id session-soul-id]
                                      [:= :a.filename filename]]}))
              :v
              long)
      0))

(defn- version-allocator
  "A stateful `filename -> version` allocator for ONE insert batch.

   THE rule the whole feature rests on: attaching the SAME name again is the next
   VERSION of that artifact, never a new artifact. The first cut of a name is 1;
   every later cut is `1 + max` over the session. The batch remembers what it
   just handed out, so two same-named artifacts inside a single tool call become
   version N and N+1 rather than colliding on the stale database maximum.

   An anonymous attachment (no filename) has no identity to chain to and is
   always version 1."
  [db-info soul-id-s]
  (let [session-soul-id
        (turn-session-soul-id db-info soul-id-s)

        handed-out
        (volatile! {})]

    (fn [filename]
      (if (or (nil? session-soul-id) (nil? filename) (= "" filename))
        1
        (let [prev
              (or (get @handed-out filename)
                  (max-attachment-version db-info session-soul-id filename))

              v
              (inc (long prev))]

          (vswap! handed-out assoc filename v)
          v)))))

(defn- set-transcription-status!
  "Store a terminal result without words. Return true only if it changed."
  [db id status]
  (let [[result] (execute! db
                           {:insert-into :session_attachment_transcription_status
                            :values [{:attachment_id id :status status}]
                            :on-conflict [:attachment_id]
                            :do-update-set {:fields [:status]
                                            :where [:<> :session_attachment_transcription_status.status
                                                    :excluded.status]}})]
    (pos? (long (:next.jdbc/update-count result)))))

(defn- store-turn-attachments!
  "Insert one `session_attachment` row per validated INBOUND user image attached
   to the turn - INLINE web/API uploads AND terminal-drop disk images alike.
   Each attachment is `{:media-type :base64 :size? :filename? :kind?}` (INLINE),
   or `{:media-type :storage-uri :size? :filename? :kind?}` when the offload rail
   parked its bytes in a storage backend. User rows leave
   `session_turn_iteration_id`/`tool_call_id` NULL - that NULL iteration IS what
   marks their `source` as `user`. Skips any inline entry whose base64 fails to
   decode - never aborts the enclosing turn insert. Returns the IDs of recordings
   stored with words or a terminal transcription outcome."
  [tx-info soul-id-s attachments now]
  (let [next-version (version-allocator tx-info soul-id-s)]
    (into []
          (keep (fn [[position att]]
                  (when-let [payload (attachment-payload-cols att)]
                    (let [id (str (new-uuid))
                          status (:transcription-status att)]
                      (execute! tx-info
                                {:insert-into :session_attachment
                                 :values [(merge {:id id
                                                  :session_turn_soul_id soul-id-s
                                                  :session_turn_iteration_id nil
                                                  :tool_call_id nil
                                                  :position position
                                                  :kind (or (some-> (:kind att)
                                                                    name)
                                                            "image")
                                                  :media_type (str (:media-type att))
                                                  :filename (:filename att)
                                                  :reference (:reference att)
                                                  :version (next-version (:filename att))
                                                  :audience (attachments/normalize-audience (:audience att))
                                                  ;; The recording's own words, transcribed once on
                                                  ;; the way in - see the column's comment in V1.
                                                  :transcription (not-empty (str (:transcription att)))
                                                  ;; ...and the timed lines they were spoken in.
                                                  :transcription_segments (->segments-json
                                                                            (:transcription-segments att))
                                                  :created_at now}
                                                 payload)]})
                      (when (attachments/audio-media-type? (:media-type att))
                        (cond (not (str/blank? (:transcription att))) id
                              (attachments/terminal-transcription-status? status)
                              (when (set-transcription-status! tx-info id status) id)))))))
          (map-indexed vector attachments))))

(defn db-store-queued-turn-attachments!
  "Insert one `session_attachment` row per image of a queued message that the human
   sent into running turn `session-turn-soul-id` (`→ Send now`). The rows stay on
   that turn's user rail (NULL iteration) and carry `queued_turn_id`, so the turn's
   own request images never include them. An entry that carries an `:id` is inserted
   under it, because the step record names the row by that id. Skips an entry whose
   payload fails to decode. Returns the ids it inserted, in order."
  [db-info session-turn-soul-id queued-turn-id attachments]
  (if-not (and (ds db-info)
               session-turn-soul-id
               (not (str/blank? (str queued-turn-id)))
               (seq attachments))
    []
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [soul-id-s
              (->ref session-turn-soul-id)

              next-version
              (version-allocator tx-info soul-id-s)

              now
              (now-ms)]

          (into []
                (keep
                  (fn [[position att]]
                    (when-let [payload (attachment-payload-cols att)]
                      (let [id (or (not-empty (some-> (:id att)
                                                      str))
                                   (str (new-uuid)))]
                        (execute! tx-info
                                  {:insert-into :session_attachment
                                   :values [(merge {:id id
                                                    :session_turn_soul_id soul-id-s
                                                    :session_turn_iteration_id nil
                                                    :tool_call_id nil
                                                    :queued_turn_id (str queued-turn-id)
                                                    :position position
                                                    :kind (or (some-> (:kind att)
                                                                      name)
                                                              "image")
                                                    :media_type (str (:media-type att))
                                                    :filename (:filename att)
                                                    :reference (:reference att)
                                                    :version (next-version (:filename att))
                                                    :audience (attachments/normalize-audience
                                                                (:audience att))
                                                    :created_at now}
                                                   payload)]})
                        id))))
                (map-indexed vector attachments)))))))

(defn- insert-council-later-entries!
  "Store the later Council entries `entry-ids` of turn `turn-id`, in arrival order."
  [tx-info turn-id entry-ids]
  (when (seq entry-ids)
    (execute! tx-info
              {:insert-into :session_turn_council_entry
               :values (vec (map-indexed (fn [i id]
                                      {:session_turn_soul_id turn-id
                                       :position (+ 2 (long i))
                                       :council_entry_id id})
                                    entry-ids))})))

(defn db-store-session-turn!
  "Create session_turn_soul + initial session_turn_state (version 0).

   `:attachments` - EVERY validated image attached to the turn `[{:media-type
   :base64 :size :filename}]`, both INLINE (web/API) uploads and terminal-drop
   disk images - persist as `session_attachment` BLOB rows (user rail: NULL
   iteration) so resume + history re-render survive a restart even after the source file moves or is
   deleted.

   `:request-kind` is explicit provenance (`:user` by default or `:council`).
   Council turns require `:council-entry-id`: the immutable entry owns the actual
   request content, author and kind. The user-request remains the model instruction.
   `:council-later-entry-ids` names the other entries that the turn took, in arrival order.

   Returns the session-turn-soul UUID."
  [db-info
   {:keys [parent-session-id session-turn-id user-request status attachments request-kind
           council-entry-id council-later-entry-ids]}]
  (when (ds db-info)
    (let [[tid finished-recordings]
          (sqlite-write-tx!
            db-info
            (fn [tx-info]
              (let [soul-id
                    (or session-turn-id (new-uuid))

                    state-id
                    (new-uuid)

                    now
                    (now-ms)

                    state-id-s
                    (latest-state-id tx-info parent-session-id)

                    turn-position
                    (or (:next_position (query-one! tx-info
                                                    {:select [[[:coalesce [:+ [:max :position] 1] 1]
                                                               :next_position]]
                                                     :from :session_turn_soul
                                                     :where [:= :session_state_id state-id-s]}))
                        1)

                    user-request-s
                    (or user-request "")]

                ;; Before the turn row: its request index reads them. The foreign key is deferred.
                (insert-council-later-entries! tx-info (str soul-id) council-later-entry-ids)
                (execute! tx-info
                          {:insert-into :session_turn_soul
                           :values [{:id (str soul-id)
                                     :session_state_id state-id-s
                                     :position turn-position
                                     :user_request user-request-s
                                     :request_kind (name (or request-kind :user))
                                     :council_entry_id council-entry-id
                                     :created_at now}]})
                (execute! tx-info
                          {:insert-into :session_turn_state
                           :values [{:id (str state-id)
                                     :session_turn_soul_id (str soul-id)
                                     :version 0
                                     :status (normalize-status (or status :running))
                                     :created_at now}]})
                (let [finished-recordings (store-turn-attachments! tx-info (str soul-id) attachments now)]
                  (when session-turn-id
                    ;; A queued launch remains recoverable until this transaction commits.
                    (execute! tx-info {:delete-from :gateway_pending_turn
                                       :where [:and [:= :turn_id (str soul-id)] [:= :kind "queued"]]}))
                  [soul-id finished-recordings]))))]
      ;; A read before the insert found only the staged attachment. Tell the
      ;; subscriber that the durable words or terminal outcome are now readable.
      ;; Measures are stored later by the compactor, not by this insert.
      (doseq [id finished-recordings]
        (persistance/notify-turn-attachment-update!
          {:session-id parent-session-id :turn-id tid :attachment-id id} :words))
      tid)))

(defn- row->attachment
  "Project ONE `session_attachment` row into the returned envelope. `:source` is
   DERIVED - a row carrying an iteration is a `tool` artifact, a NULL iteration
   is a `user` image (no enum column to drift). `:id` is the bare row uuid;
   read-back knocks the single table directly by it, no prefix, no dispatch."
  [row]
  (let [^bytes bs (attachment-codec/unpack (:bytes row) (:storage_codec row))]
    (cond-> {:id (:id row)
             :source (if (:session_turn_iteration_id row) :tool :user)
             :tool-call-id (:tool_call_id row)
             :position (:position row)
             :kind (:kind row)
             :media-type (:media_type row)
             :filename (:filename row)
             :reference (:reference row)
             ;; VERSION: same `:filename` inside a session = ONE artifact, iterated. 1 is
             ;; the first cut and the floor for anonymous rows, so a caller never has to
             ;; branch on nil to compare two versions of the same name.
             :version (long (or (:version row) 1))
             ;; AUDIENCE: who the artifact was attached FOR. "user" is stored + rendered
             ;; but never a wire image block; "model" is sent and never shown. Normalized
             ;; on read so the send-time gate never sees a legacy or NULL value.
             :audience (attachments/normalize-audience (:audience row))
             ;; TRANSCRIPTION: what a recording SAYS. Present only for audio, and only when
             ;; something could read it; every other row carries nil rather than "".
             :transcription (not-empty (str (:transcription row)))
             ;; ...and WHERE each line of them is spoken, so a player can follow the
             ;; transcript it shows. Absent when the engine reported no times.
             :transcription-segments (<-segments-json (:transcription_segments row))
             :storage-uri (:storage_uri row)
             :size (long (or (:size_bytes row) (when bs (alength bs)) 0))
             :base64 (when bs (.encodeToString (java.util.Base64/getEncoder) bs))}
      (:queued_turn_id row)
      (assoc :queued-turn-id (:queued_turn_id row))

      (:view_id row)
      (assoc :view-id (:view_id row))

      (:live_invocation_id row)
      (assoc :owner
        (cond-> {:invocation-id (:live_invocation_id row)}
          (:live_activity_id row)
          (assoc :activity-id (:live_activity_id row)))))))

(defn- with-audio
  "Add measures and terminal transcription status to stored recordings."
  [db-info rows]
  (let [ids (into []
                  (comp (filter #(str/starts-with? (str (:media-type %)) "audio/"))
                        (keep :id)
                        (map str))
                  rows)]
    (if (empty? ids)
      rows
      (let [found (into {}
                        (map (fn [{:keys [attachment_id duration peaks]}]
                               [attachment_id {:duration (double duration) :peaks (vec (<-json peaks))}]))
                        (query! db-info
                                {:select [:attachment_id :duration :peaks]
                                 :from :session_attachment_audio
                                 :where [:in :attachment_id ids]}))
            statuses (into {}
                           (map (juxt :attachment_id :status))
                           (query! db-info
                                   {:select [:attachment_id :status]
                                    :from :session_attachment_transcription_status
                                    :where [:in :attachment_id ids]}))]
        (mapv (fn [row]
                (let [id (str (:id row))
                      status (get statuses id)]
                  (cond-> (merge row (get found id))
                    (and status (str/blank? (:transcription row)))
                    (assoc :transcription-status status))))
              rows)))))

(defn- with-audio-groups
  "[[with-audio]] for each vector of rows in the map `groups`."
  [db-info groups]
  (update-vals groups #(with-audio db-info %)))

(defn db-list-turn-attachments
  "Ordered INBOUND user images persisted for one `session_turn_soul` (the `user`
   rail only - `session_turn_iteration_id IS NULL`). Returns `[{:id :source
   :position :kind :media-type :filename :size :base64}]` - `:id` is the bare row
   uuid for read-back via `db-read-attachment`, base64-encoded bytes match the
   shape the prompt assembler + web history re-render consume - or `[]` when
   none / no datasource. For user+tool combined see [[db-list-turn-all-attachments]]."
  [db-info session-turn-soul-id]
  (if-not (and (ds db-info) session-turn-soul-id)
    []
    (let [soul-id-s (->ref session-turn-soul-id)]
      (with-audio db-info
                  (mapv row->attachment
                        (query! db-info
                                {:select [:*]
                                 :from :session_attachment
                                 :where [:and [:= :session_turn_soul_id soul-id-s]
                                         [:= :session_turn_iteration_id nil] [:= :queued_turn_id nil]]
                                 :order-by [[:position :asc]]}))))))

(def ^:private turn-attachment-inline-columns
  "The columns of a `session_attachment` row whose `bytes` BLOB is read only when
   the payload is not larger than the one `?` of this list. The limit is on the
   original size, not on the stored BLOB, which a codec can make much smaller.
   `size_bytes` stays exact for a row that an old store wrote without it."
  (str "id, session_turn_soul_id, session_turn_iteration_id, tool_call_id, queued_turn_id, "
       "position, kind, media_type, filename, reference, view_id, live_invocation_id, "
       "live_activity_id, version, audience, storage_uri, transcription, transcription_segments, "
       "storage_codec, COALESCE(size_bytes, length(bytes)) AS size_bytes, "
       "CASE WHEN COALESCE(size_bytes, length(bytes)) <= ? THEN bytes END AS bytes"))

(defn- inbound-attachments
  [db-info sql params inline-limit]
  (with-audio-groups
    db-info
    (reduce (fn [m {:keys [source_id id bytes] :as row}]
            (update m
                    source_id
                    (fn [rows]
                      (cond-> (or rows [])
                        id
                        (conj (cond-> (row->attachment row)
                                (and inline-limit (nil? bytes))
                                (dissoc :base64)))))))
          {}
          (query-sql! db-info (into [sql] params)))))

(defn- attachment-columns [inline-limit] (if inline-limit turn-attachment-inline-columns "*"))

(defn- query-attachment-source
  "Select the source before filtering its payload rows. Keep a source with no match."
  [db-info sources ids join-on {:keys [inline-limit attachment-id]}]
  (inbound-attachments db-info
                       (str "WITH sources AS ("
                            sources
                            ") "
                            "SELECT sources.source_id, payload.* FROM sources LEFT JOIN (SELECT "
                            (attachment-columns inline-limit)
                            " FROM session_attachment"
                            (when attachment-id " WHERE id = ?")
                            ") AS payload ON "
                            join-on
                            " ORDER BY sources.source_id, payload.position")
                       (cond-> ids
                         inline-limit
                         (conj (long inline-limit))

                         attachment-id
                         (conj (str attachment-id)))
                       inline-limit))

(defn db-list-turns-attachments
  "User attachments by turn id, in position order. `:inline-limit` omits payloads
   over that size. `:attachment-id` selects one row; an empty vector means that
   the turn has attachments, but does not have that row."
  ([db-info ids] (db-list-turns-attachments db-info ids nil))
  ([db-info ids {:keys [inline-limit attachment-id] :as opts}]
   (let [ids (into [] (comp (keep ->ref) (distinct)) ids)]
     (if-not (and (ds db-info) (seq ids))
       {}
       (let [where (str " WHERE session_turn_soul_id IN ("
                        (str/join "," (repeat (count ids) "?"))
                        ") AND session_turn_iteration_id IS NULL AND queued_turn_id IS NULL")]
         (if attachment-id
           (query-attachment-source
             db-info
             (str "SELECT DISTINCT session_turn_soul_id AS source_id FROM session_attachment" where)
             ids
             (str
               "payload.session_turn_soul_id = sources.source_id "
               "AND payload.session_turn_iteration_id IS NULL AND payload.queued_turn_id IS NULL")
             opts)
           (inbound-attachments db-info
                                (str "SELECT session_turn_soul_id AS source_id, "
                                     (attachment-columns inline-limit)
                                     " FROM session_attachment"
                                     where
                                     " ORDER BY source_id, position")
                                (if inline-limit (cons (long inline-limit) ids) ids)
                                inline-limit)))))))

(defn db-list-queued-turn-attachments
  "Attachments by queued turn id, in position order. The oldest source wins
   before an `:attachment-id` filter is applied. Options match
   [[db-list-turns-attachments]]."
  ([db-info ids] (db-list-queued-turn-attachments db-info ids nil))
  ([db-info ids opts]
   (let [ids (into [] (comp (keep #(not-empty (str %))) (distinct)) ids)]
     (if-not (and (ds db-info) (seq ids))
       {}
       (query-attachment-source
         db-info
         (str "SELECT oldest.queued_turn_id AS source_id, oldest.session_turn_soul_id AS soul_id "
              "FROM session_attachment AS oldest WHERE oldest.rowid IN "
              "(SELECT MIN(rowid) FROM session_attachment WHERE queued_turn_id IN ("
              (str/join "," (repeat (count ids) "?"))
              ") GROUP BY queued_turn_id)")
         ids
         "payload.queued_turn_id = sources.source_id AND payload.session_turn_soul_id = sources.soul_id"
         opts)))))

(defn- pending-turn-row
  [session-id kind position {:keys [turn-id payload]} owner at]
  {:turn_id (->ref turn-id)
   :session_id (->ref session-id)
   :kind kind
   :position position
   :payload (->blob (freeze-safe payload))
   :owner_pid (:owner_pid owner)
   :owner_started_at (:owner_started_at owner)
   :updated_at at})

(declare db-put-extension-aggregate!)

(defn db-replace-session-queue!
  "Replace the queued turns and the queue hold of session `session-id` in one
   transaction. `queue` is `{:turns [{:turn-id :payload}] :hold payload-or-nil
   :sent-receipts [...] :owner {:owner_pid :owner_started_at}}`, with `:turns`
   in queue order. Store sent receipts in this transaction. Parked rows stay.
   Runtime objects in a payload become `{:vis/ref :expr}`."
  [db-info session-id {:keys [turns hold owner sent-receipts claimed-turn-id]}]
  (when (and (ds db-info) session-id)
    (let [sid
          (->ref session-id)

          at
          (now-ms)]

      (sqlite-write-tx!
        db-info
        (fn [tx]
          (doseq [receipt sent-receipts]
            (db-put-extension-aggregate! tx receipt))
          (execute! tx
                    {:delete-from :gateway_pending_turn
                     :where [:and [:= :session_id sid] [:= :kind "queued"]]})
          ;; Skip a stale registry claim after the canonical admission commits.
          (let [turns (if (and claimed-turn-id
                               (query-one! tx {:select [:id] :from :session_turn_soul
                                               :where [:= :id claimed-turn-id]}))
                        (remove #(= claimed-turn-id (:turn-id %)) turns)
                        turns)]
            (when (seq turns)
              (execute! tx
                      {:insert-into :gateway_pending_turn
                       :values (vec (map-indexed (fn [i turn]
                                                   (pending-turn-row sid "queued" i turn owner at))
                                                 turns))
                       :on-conflict [:turn_id]
                       :do-update-set [:session_id :kind :position :payload :owner_pid
                                       :owner_started_at :updated_at]})))
          (if hold
            (execute! tx
                      {:insert-into :gateway_queue_hold
                       :values
                       [{:session_id sid :payload (->blob (freeze-safe hold)) :updated_at at}]
                       :on-conflict [:session_id]
                       :do-update-set [:payload :updated_at]})
            (execute! tx {:delete-from :gateway_queue_hold :where [:= :session_id sid]})))))))

(defn db-store-parked-turn!
  "Insert or replace the parked row of turn `:turn-id` in session `session-id`. A
   parked turn stopped between two steps and waits for a gateway to resume it."
  [db-info session-id turn owner]
  (when (and (ds db-info) session-id (:turn-id turn))
    (sqlite-write-tx! db-info
                      (fn [tx]
                        (execute! tx
                                  {:insert-into :gateway_pending_turn
                                   :values
                                   [(pending-turn-row session-id "parked" 0 turn owner (now-ms))]
                                   :on-conflict [:turn_id]
                                   :do-update-set [:session_id :kind :position :payload :owner_pid
                                                   :owner_started_at :updated_at]})))))

(defn db-delete-pending-turn!
  "Delete the queued or parked row of turn `turn-id`. A missing row is a no-op."
  [db-info turn-id]
  (when (and (ds db-info) turn-id)
    (sqlite-write-tx!
      db-info
      (fn [tx]
        (execute! tx {:delete-from :gateway_pending_turn :where [:= :turn_id (->ref turn-id)]})))))

(defn db-list-pending-turns
  "Every pending gateway row: `{:turns [{:turn-id :session-id :kind :position
   :payload :owner_pid :owner_started_at}] :holds {session-id payload}}`, with
   `:turns` ordered by session and position. No datasource -> empty."
  [db-info]
  (if-not (ds db-info)
    {:turns [] :holds {}}
    {:turns (mapv (fn [row]
                    {:turn-id (:turn_id row)
                     :session-id (:session_id row)
                     :kind (:kind row)
                     :position (:position row)
                     :payload (<-blob (:payload row))
                     :owner_pid (:owner_pid row)
                     :owner_started_at (:owner_started_at row)})
                  (query! db-info
                          {:select [:*]
                           :from :gateway_pending_turn
                           :order-by [[:session_id :asc] [:kind :asc] [:position :asc]]}))
     :holds (into {}
                  (map (fn [row]
                         [(:session_id row) (<-blob (:payload row))]))
                  (query! db-info {:select [:*] :from :gateway_queue_hold}))}))

(defn db-list-iteration-attachments
  "Ordered OUTBOUND tool artifacts persisted for ONE `session_turn_iteration`
   (its id, not the soul - the `tool` rail only). Returns `[{:id :source
   :tool-call-id :position :kind :media-type :filename :size :base64}]` -
   base64-encoded inline bytes matching the shape the prompt assembler + web
   history re-render consume - ordered by `(tool_call_id, position)`, or `[]`
   when none / no datasource."
  [db-info iteration-id]
  (if-not (and (ds db-info) iteration-id)
    []
    (let [iter-id-s (->ref iteration-id)]
      (with-audio db-info
                  (mapv row->attachment
                        (query! db-info
                                {:select [:*]
                                 :from :session_attachment
                                 :where [:= :session_turn_iteration_id iter-id-s]
                                 :order-by [[:tool_call_id :asc] [:position :asc]]}))))))

(defn db-list-iterations-attachments
  "Batch variant of [[db-list-iteration-attachments]]: OUTBOUND tool artifacts
   for MANY `session_turn_iteration` ids in ONE query, grouped as
   `{iteration-id-string [{:id :source :tool-call-id :position :kind :media-type
   :filename :size :base64} …]}` (each vector ordered by `(tool_call_id,
   position)`). Missing ids are simply absent. Safe: no ids / no datasource ->
   `{}`. Lets a history replay hydrate a whole conversation's generated images
   without an N+1 per-iteration query."
  [db-info iteration-ids]
  (let [ids (->> iteration-ids
                 (keep #(some-> %
                                ->ref))
                 distinct
                 vec)]
    (if-not (and (ds db-info) (seq ids))
      {}
      (with-audio-groups
        db-info
        (reduce (fn [m row]
                  (update m (:session_turn_iteration_id row) (fnil conj []) (row->attachment row)))
                {}
              (query! db-info
                      {:select [:*]
                       :from :session_attachment
                       :where [:in :session_turn_iteration_id ids]
                       :order-by [[:session_turn_iteration_id :asc] [:tool_call_id :asc]
                                  [:position :asc]]}))))))

(def ^:private attachment-meta-select
  "Every `session_attachment` column EXCEPT the `bytes` BLOB, plus a computed
   `has_bytes` flag. A metadata read - the wire descriptors, a transcript
   projection, the byte endpoint's own index lookup - must never pay for the
   payload: `SELECT *` over a 20-figure iteration reads megabytes off disk and
   then base64-ENCODES every one of them into a String the caller throws away."
  [:id :session_turn_soul_id :session_turn_iteration_id :tool_call_id :queued_turn_id :position
   :kind :media_type :filename :reference :view_id :live_invocation_id :live_activity_id :version
   :audience :storage_uri :size_bytes :transcription :transcription_segments
   [[:case [:= :bytes nil] 0 :else 1] :has_bytes]])

(defn- row->attachment-meta
  "[[row->attachment]] for a bytes-free row: the same envelope minus `:base64`,
   with `:has-bytes` in its place so a caller can still tell an inline blob from
   an external `:storage-uri` without reading either. `:size` stays exact -
   `size_bytes` is written on insert, never derived from the blob at read time."
  [row]
  (let [flag (:has_bytes row)]
    (-> (row->attachment row)
        (dissoc :base64)
        (assoc :has-bytes (if (number? flag) (pos? (long flag)) (true? flag))))))

(defn db-list-iteration-attachments-meta
  "[[db-list-iteration-attachments]] WITHOUT the bytes - the same rows in the
   same `(tool_call_id, position)` order, `:base64` replaced by `:has-bytes`.
   THE lister for everything that only NUMBERS or DESCRIBES an iteration's
   artifacts; the one blob a caller actually serves is then read by id with
   [[db-read-attachment]], so serving image N costs one blob and not all N."
  [db-info iteration-id]
  (if-not (and (ds db-info) iteration-id)
    []
    (let [iter-id-s (->ref iteration-id)]
      (with-audio db-info
                  (mapv row->attachment-meta
                        (query! db-info
                                {:select attachment-meta-select
                                 :from :session_attachment
                                 :where [:= :session_turn_iteration_id iter-id-s]
                                 :order-by [[:tool_call_id :asc] [:position :asc]]}))))))

(defn db-list-iterations-attachments-meta
  "Batch variant of [[db-list-iteration-attachments-meta]]: bytes-free rows for
   MANY `session_turn_iteration` ids in ONE query, grouped as
   `{iteration-id-string [{:id :source :tool-call-id :position :kind :media-type
   :filename :audience :size :has-bytes :storage-uri} …]}`. Missing ids are
   simply absent. Safe: no ids / no datasource -> `{}`. A transcript page reads
   every iteration's artifact LIST this way and stays byte-free."
  [db-info iteration-ids]
  (let [ids (->> iteration-ids
                 (keep #(some-> %
                                ->ref))
                 distinct
                 vec)]
    (if-not (and (ds db-info) (seq ids))
      {}
      (with-audio-groups
        db-info
        (reduce
          (fn [m row]
            (update m (:session_turn_iteration_id row) (fnil conj []) (row->attachment-meta row)))
          {}
        (query-sql!
          db-info
          (into
            [(str
               "SELECT id, session_turn_soul_id, session_turn_iteration_id, "
               "tool_call_id, position, kind, media_type, filename, view_id, live_invocation_id, live_activity_id, "
               "version, audience, storage_uri, size_bytes, transcription, "
               "transcription_segments, "
               "CASE WHEN bytes IS NULL THEN 0 ELSE 1 END AS has_bytes "
               "FROM session_attachment WHERE session_turn_iteration_id IN ("
               (str/join "," (repeat (count ids) "?"))
               ") ORDER BY session_turn_iteration_id ASC, tool_call_id ASC, position ASC")]
            ids)))))))

(defn db-list-turn-all-attachments
  "EVERY attachment hanging off one TURN - user images AND tool artifacts
   together - in ONE indexed filter (`session_turn_soul_id = ?`), the roll-up
   that single-table unification makes trivial. Tool rows denormalize the soul,
   so both rails answer the same `WHERE`. Returns `[{:id :source :tool-call-id
   :position :kind :media-type :filename :size :base64}]` ordered by `(source,
   position)` so user images lead, then tool artifacts - or `[]` when none / no
   datasource. Callers split by `:source` (`:user` / `:tool`) as needed."
  [db-info session-turn-soul-id]
  (if-not (and (ds db-info) session-turn-soul-id)
    []
    (let [soul-id-s (->ref session-turn-soul-id)]
      (->> (query! db-info
                   {:select [:*]
                    :from :session_attachment
                    :where [:= :session_turn_soul_id soul-id-s]
                    :order-by [[:position :asc]]})
           (mapv row->attachment)
           ;; user (no iteration) first, then tool, stable within each by position
           (sort-by (juxt #(if (= :user (:source %)) 0 1) :position))
           (with-audio db-info)))))

(defn db-list-session-attachments
  "EVERY attachment across a whole SESSION - user images AND tool artifacts -
   scoped to the active branch's state chain (root->leaf). ONE join through
   `session_turn_soul` scopes `session_attachment` by the session's states;
   both rails answer because tool rows denormalize the soul. Returns [{:id
   :source :turn-soul-id :iteration-id :tool-call-id :position :kind :media-type
   :filename :size :storage-uri :base64}] ordered by (turn position, source
   [user first], position) so callers split by `:source` (`:user` / `:tool`) or
   slice per `:turn-soul-id` - or `[]` when none / no datasource. The
   whole-session roll-up sibling of [[db-list-turn-all-attachments]] (one turn)
   and [[db-list-iteration-attachments]] (one iteration); replaces the
   introspection reader's hand-rolled per-turn N+1 walk."
  [db-info session-id]
  (let [state-ids (session-state-chain db-info session-id)]
    (if-not (and (ds db-info) (seq state-ids))
      []
      (let [rank (zipmap state-ids (range))]
        (->> (query! db-info
                     {:select [:a.* [:ts.position :turn_position]
                               [:ts.session_state_id :turn_state_id]]
                      :from [[:session_attachment :a]]
                      :join [[:session_turn_soul :ts] [:= :a.session_turn_soul_id :ts.id]]
                      :where [:in :ts.session_state_id state-ids]})
             (sort-by (fn [r]
                        [(get rank (:turn_state_id r) Long/MAX_VALUE) (or (:turn_position r) 0)
                         (if (:session_turn_iteration_id r) 1 0) (or (:position r) 0)]))
             (mapv (fn [row]
                     (assoc (row->attachment row)
                       :turn-soul-id (:session_turn_soul_id row)
                       :iteration-id (:session_turn_iteration_id row))))
             (with-audio db-info))))))

(def ^:private session-attachment-meta-select
  "[[attachment-meta-select]] qualified to the `a` alias, plus the turn columns
   the whole-session roll-up orders by. Same rule: never the `bytes` BLOB — a
   session-wide INDEX must not read a session's worth of payload off disk."
  (into [[:a.id :id] [:a.session_turn_soul_id :session_turn_soul_id]
         [:a.session_turn_iteration_id :session_turn_iteration_id] [:a.tool_call_id :tool_call_id]
         [:a.queued_turn_id :queued_turn_id] [:a.position :position] [:a.kind :kind]
         [:a.media_type :media_type] [:a.filename :filename] [:a.reference :reference]
         [:a.view_id :view_id] [:a.live_invocation_id :live_invocation_id]
         [:a.live_activity_id :live_activity_id] [:a.version :version] [:a.audience :audience]
         [:a.storage_uri :storage_uri] [:a.transcription :transcription]
         [:a.transcription_segments :transcription_segments] [:a.size_bytes :size_bytes]
         [[:case [:= :a.bytes nil] 0 :else 1] :has_bytes]]
        [[:ts.position :turn_position] [:ts.session_state_id :turn_state_id]]))

(defn db-list-session-attachments-meta
  "[[db-list-session-attachments]] WITHOUT the bytes — the same rows in the same
   order, `:base64` replaced by `:has-bytes`. THE lister for a whole-session
   artifact INDEX: a client that wants to know everything a session produced
   asks once and pays metadata, then fetches the one blob it renders by id."
  [db-info session-id]
  (let [state-ids (session-state-chain db-info session-id)]
    (if-not (and (ds db-info) (seq state-ids))
      []
      (let [rank (zipmap state-ids (range))]
        (->> (query! db-info
                     {:select session-attachment-meta-select
                      :from [[:session_attachment :a]]
                      :join [[:session_turn_soul :ts] [:= :a.session_turn_soul_id :ts.id]]
                      :where [:in :ts.session_state_id state-ids]})
             (sort-by (fn [r]
                        [(get rank (:turn_state_id r) Long/MAX_VALUE) (or (:turn_position r) 0)
                         (if (:session_turn_iteration_id r) 1 0) (or (:position r) 0)]))
             (mapv (fn [row]
                     (assoc (row->attachment-meta row)
                       :turn-soul-id (:session_turn_soul_id row)
                       :iteration-id (:session_turn_iteration_id row))))
             (with-audio db-info))))))

(defn db-read-attachment
  "Read ONE persisted attachment by its bare row id (as returned by the
   `db-list-*-attachments` listers). There is exactly ONE `session_attachment`
   table, so this is a single indexed lookup - no source prefix, no dispatch, no
   cross-table fallback. `:source` is derived from the row (`:tool` when it
   carries an iteration, else `:user`). Returns `{:id :source :tool-call-id
   :position :kind :media-type :filename :size :storage-uri :base64}` (
   `:tool-call-id` nil for user images) or nil when the id is absent / no
   datasource. The read-back twin of the listers: a tool re-fetches an artifact
   it (or an earlier turn, or the user) produced."
  [db-info attachment-id]
  (when-let [id-s (and (ds db-info) (->ref attachment-id))]
    (when-let [row (query-one! db-info
                               {:select [:*] :from :session_attachment :where [:= :id id-s]})]
      (first (with-audio db-info [(row->attachment row)])))))

(defn db-read-attachment-bytes
  "Read the inline payload of one attachment without building an envelope."
  [db-info attachment-id]
  (when-let [id-s (and (ds db-info) (->ref attachment-id))]
    (when-let [{:keys [bytes storage_codec]} (query-one! db-info
                                                         {:select [:bytes :storage_codec]
                                                          :from :session_attachment
                                                          :where [:= :id id-s]})]
      (attachment-codec/unpack bytes storage_codec))))

(def ^:private latest-turn-state-sql
  (str "SELECT * FROM session_turn_state WHERE session_turn_soul_id = ? "
       "AND version = (SELECT MAX(version) FROM session_turn_state "
       "WHERE session_turn_soul_id = ?)"))

(defn- latest-session-turn-state
  [db-info session-turn-soul-id-s]
  (first (query-sql! db-info
                     [latest-turn-state-sql session-turn-soul-id-s session-turn-soul-id-s])))

(defn db-checkpoint-session-turn-ctx!
  "Save a newer fold checkpoint on the named running turn version, without settling it.
   Returns false after a retry, terminal write, or newer checkpoint has won."
  [db-info session-turn-id state-id ctx]
  (if-not (and (ds db-info) session-turn-id state-id)
    false
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (let [state
                              (latest-session-turn-state tx-info (->ref session-turn-id))

                              saved
                              (<-blob (:ctx state))]

                          (if (and (= (->ref state-id) (:id state))
                                   (= "running" (:status state))
                                   (> (long (get ctx "session_summaries_revision" 0))
                                      (long (get saved "session_summaries_revision" 0))))
                            (pos? (long (or (:next.jdbc/update-count
                                              (first (execute! tx-info
                                                               {:update :session_turn_state
                                                                :set {:ctx (->blob (freeze-safe
                                                                                     ctx))}
                                                                :where [:= :id (:id state)]})))
                                            0)))
                            false))))))

(defn- preserve-fold-checkpoint
  "A terminal snapshot may predate a fold checkpoint that committed while it was built."
  [saved ctx]
  (if (> (long (get saved "session_summaries_revision" 0))
         (long (get ctx "session_summaries_revision" 0)))
    (merge ctx (select-keys saved ["session_summaries" "session_summaries_revision"]))
    ctx))

(defn db-retry-session-turn!
  "Create a new session_turn_state (version N+1) for an existing session_turn_soul.
   Used when re-running a turn with a different provider/model or settings.
   Returns the new session-turn-state UUID."
  [db-info session-turn-soul-id {:keys [status provider model]}]
  (when (ds db-info)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (let [soul-id-s
                              (->ref session-turn-soul-id)

                              current
                              (latest-session-turn-state tx-info soul-id-s)

                              new-id
                              (new-uuid)

                              now
                              (now-ms)]

                          (when current
                            (execute! tx-info
                                      {:insert-into :session_turn_state
                                       :values
                                       [(cond-> {:id (str new-id)
                                                 :session_turn_soul_id soul-id-s
                                                 :forked_from_session_turn_state_id (:id current)
                                                 :version (inc (long (:version current)))
                                                 :status (normalize-status (or status :running))
                                                 :llm_root_model model
                                                 :created_at now}
                                          provider
                                          (assoc :llm_root_provider (name (->kw provider))))]})
                            new-id))))))

(defn db-update-session-turn!
  "Settle the latest running session_turn_state exactly once.

   Terminal writes compare-and-set from `running`; a late worker cannot replace the
   outcome already chosen by a watchdog, cancellation backstop, or another terminal
   path. Only keys present in `opts` are changed, so a sparse forced terminal does
   not erase counters or metadata already on the row. Returns true when this call
   settled the row, false when the row is absent or already terminal.

   When `:prior-outcome` is provided (one of `:complete`, `:cancelled`,
   `:error`), it lands in the dedicated `prior_outcome` column so the next turn's handover digest can read
   it without scanning every iteration. The column is bounded by a
   CHECK constraint at the schema level."
  [db-info session-turn-id
   {:keys [content iteration-count duration-ms status tokens cost prior-outcome ctx error]
    :as opts}]
  (if-not (and (ds db-info) session-turn-id)
    false
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [soul-id-s
              (->ref session-turn-id)

              state
              (latest-session-turn-state tx-info soul-id-s)]

          (if-not state
            false
            (let [columns
                  (cond-> {:status (normalize-status (or status :done))}
                    (contains? opts :iteration-count)
                    (assoc :iteration_count (long (or iteration-count 0)))

                    (contains? opts :duration-ms)
                    (assoc :duration_ms (long (or duration-ms 0)))

                    ;; Phase B canonical columns. :input is TOTAL
                    ;; (Anthropic-additive raw values summed at the
                    ;; canonical-normalizer boundary in svar 0.6+).
                    ;; The :input-regular subset follows the invariant:
                    ;;   regular = input - cache-write - cache-read
                    (contains? opts :tokens)
                    (assoc :input_tokens
                      (long (or (get tokens "input") 0)) :input_regular_tokens
                      (long (or (get tokens "input_regular")
                                (max 0
                                     (- (long (or (get tokens "input") 0))
                                        (long (or (get tokens "cache_created") 0))
                                        (long (or (get tokens "cached") 0))))))
                      :input_cache_write_tokens
                      (long (or (get tokens "cache_created") 0)) :input_cache_read_tokens
                      (long (or (get tokens "cached") 0)) :output_tokens
                      (long (or (get tokens "output") 0)) :output_reasoning_tokens
                      (long (or (get tokens "reasoning") 0)))

                    (contains? opts :cost)
                    (assoc :total_cost_usd (double (or (get cost "total_cost") 0.0)))

                    (get cost "model")
                    (assoc :llm_root_model (str (get cost "model")))

                    (get cost "provider")
                    (assoc :llm_root_provider (name (->kw (get cost "provider"))))

                    (some? content)
                    ;; The shared column codec, like every other JSON column
                    ;; here: raw `write-json-str` throws on a value charred
                    ;; refuses (int map keys, NaN) and takes the whole final
                    ;; outcome row — the settled answer — down with it.
                    (assoc :content_json (->json content))

                    prior-outcome
                    (assoc :prior_outcome (name prior-outcome))

                    ;; Keep a fold that committed after the terminal snapshot was captured.
                    (some? ctx)
                    (assoc :ctx
                      (->blob (freeze-safe (preserve-fold-checkpoint (<-blob (:ctx state)) ctx))))

                    ;; First-class STRUCTURED terminal error (queryable),
                    ;; JSON-encoded like ctx — an error is not an answer.
                    (some? error)
                    (assoc :error (->blob (freeze-safe error))))

                  result
                  (execute! tx-info
                            {:update :session_turn_state
                             :set columns
                             :where [:and [:= :id (:id state)] [:= :status "running"]]})]

              (pos? (long (or (:next.jdbc/update-count (first result)) 0))))))))))

;; Extra workflow persistence removed.

;; Iteration - session_turn_iteration table

(defn- require-iteration-code!
  [opts]
  (when-not (contains? opts :code)
    (throw (ex-info "db-store-iteration! requires flat :code"
                    {:type :vis.persistence/iteration-code-required :keys (keys opts)})))
  (:code opts))

(defn- prepare-iteration-columns
  "Prepare the session_turn_iteration payload. The canonical per-form vec
   lives JSON-encoded in `:forms`; callers MUST pass it (or omit it when the
   iteration executed nothing). There is no flat output path.

   `:duration-ms` is the Python sandbox eval wall time for this iteration's
   block; persisted into the named `eval_duration_ms` column. The LLM
   call wall time arrives as `:llm-full-duration-ms` and lands on
   `llm_full_duration_ms`.

   Preflight-only iterations (every form a synthetic
   `(vis/preflight-error ...)` source) blank the `:code` column so
   resumed bubbles don't render the synthetic source as success. The
   model-facing `:forms` envelopes keep the rejection text so context
   carry still teaches the next iter."
  [{:keys [forms duration-ms prompt-cache-reusable-tokens prompt-cache-continuity] :as opts}]
  (let [code
        (require-iteration-code! opts)

        preflight-only?
        (and (seq forms)
             (every? (fn [f]
                       (let [s (some-> (:src f)
                                       str
                                       clojure.string/triml)]
                         (and s (clojure.string/starts-with? s "(vis/preflight-error"))))
                     forms))

        code-out
        (if preflight-only? "" (str code))

        ;; The counts come from the same vector as the BLOB.
        stored-forms
        (freeze-safe (mapv form-with-activity-reference (forms-without-code-source forms code-out)))]

    (cond-> {:code code-out}
      (some? (:presentation-content opts))
      (assoc :presentation_content (->blob (content/answer-content (:presentation-content opts))))

      (some? (:presentation-status opts))
      (assoc :presentation_status (name (:presentation-status opts)))

      (some? (:presentation-repair opts))
      (assoc :presentation_repair
        (->blob (select-keys (:presentation-repair opts) [:api-usage :duration-ms])))

      (seq forms)
      (assoc :tool_calls (->blob stored-forms))

      true
      (merge (tally-columns stored-forms))

      (some? duration-ms)
      (assoc :eval_duration_ms (long duration-ms))

      (some? prompt-cache-reusable-tokens)
      (assoc :prompt_cache_reusable_tokens (long prompt-cache-reusable-tokens))

      (some? prompt-cache-continuity)
      (assoc :prompt_cache_continuity (name prompt-cache-continuity)))))

(defn- routing-summary-columns
  [routing]
  (let [selected
        (:selected routing)

        actual
        (:actual routing)]

    (cond-> {}
      (:provider selected)
      (assoc :llm_selected_provider (name (:provider selected)))

      (:model selected)
      (assoc :llm_selected_model (:model selected))

      (:provider actual)
      (assoc :llm_actual_provider (name (:provider actual)))

      (:model actual)
      (assoc :llm_actual_model (:model actual))

      (contains? routing :fallback?)
      (assoc :is_llm_fallback (if (:fallback? routing) 1 0)))))

(defn- routing-event-row
  [iteration-id-s now position event]
  (let [event-type (:event/type event)]
    (cond-> {:id (or (:event/id event) (new-id))
             :session_turn_iteration_id iteration-id-s
             :position position
             :event_type (str event-type)
             :event_json (->json event)
             :created_at now}
      (:provider event)
      (assoc :provider (name (:provider event)))

      (:model event)
      (assoc :model (:model event))

      (:from-provider event)
      (assoc :from_provider (name (:from-provider event)))

      (:from-model event)
      (assoc :from_model (:from-model event))

      (:to-provider event)
      (assoc :to_provider (name (:to-provider event)))

      (:to-model event)
      (assoc :to_model (:to-model event))

      (:status event)
      (assoc :status (long (:status event)))

      (:reason event)
      (assoc :reason (name (:reason event)))

      (:error event)
      (assoc :error (str (:error event)))

      (:attempt event)
      (assoc :attempt (long (:attempt event)))

      (:delay-ms event)
      (assoc :delay_ms (long (:delay-ms event)))

      (:elapsed-ms event)
      (assoc :elapsed_ms (long (:elapsed-ms event)))

      (:at-ms event)
      (assoc :at_ms (long (:at-ms event))))))

(defn- store-iteration-attachments!
  "Insert one `session_attachment` row per OUTBOUND artifact a tool call produced
   inside this iteration (the canonical case: an `attach` payload from
   `py3`). Each attachment is `{:tool-call-id? :media-type :base64
   :filename? :size? :kind?}` (INLINE), or `{... :storage-uri ...}` when the
   offload rail parked its bytes in a storage backend.

   Every row carries BOTH the owning iteration AND its turn soul (denormalized so
   a per-turn roll-up is one indexed filter); the set iteration IS what marks
   their `source` as `tool`. Grain is `(iteration, tool_call_id, position)` - so
   `position` is a 0-based ordinal RESET per `tool_call_id` group (one call may
   emit several figures, even same-named), matching the table's `UNIQUE`
   constraint. A `nil` tool-call-id (a whole-iteration artifact) forms its own
   group. Skips any inline entry whose base64 fails to decode - never aborts the
   enclosing iteration insert.

   IDENTITY COMES WITH THE ARTIFACT: an entry that already carries an `:id` is
   inserted under it, because the producer was handed that id the moment the
   bytes were captured (`mpl-capture/record-attachment!`) and may already have
   addressed the artifact by it, and the same holds for a stamped `:version`.
   Only an entry with neither gets a fresh uuid and the allocator's next cut."
  [tx-info soul-id-s iteration-id-s attachments now]
  (let [next-version (version-allocator tx-info soul-id-s)]
    (doseq [[_call-id group] (group-by :tool-call-id (or attachments []))]
      (doseq [[position att] (map-indexed vector group)]
        (when-let [payload (attachment-payload-cols att)]
          (execute! tx-info
                    {:insert-into :session_attachment
                     :values [(merge {:id (or (not-empty (some-> (:id att)
                                                                 str))
                                              (str (new-uuid)))
                                      :session_turn_soul_id soul-id-s
                                      :session_turn_iteration_id iteration-id-s
                                      :tool_call_id (some-> (:tool-call-id att)
                                                            str)
                                      :position position
                                      :kind (or (some-> (:kind att)
                                                        name)
                                                "image")
                                      :media_type (str (:media-type att))
                                      :filename (:filename att)
                                      ;; Same rule, computed at the sink when the
                                      ;; producer was told which cut this is.
                                      :version (or (:version att) (next-version (:filename att)))
                                      :audience (attachments/normalize-audience (:audience att))
                                      :transcription (not-empty (str (:transcription att)))
                                      :transcription_segments (->segments-json
                                                                (:transcription-segments att))
                                      :created_at now}
                                     (attachment-live-view-cols att)
                                     payload)]}))))))

(defn- turn-attachment-address
  "The session, turn and attachment IDs of a stored user attachment."
  [db id]
  (when-let [{:keys [session_id turn_id attachment_id]}
             (query-one! db
                         {:select [[:s.session_soul_id :session_id] [:t.id :turn_id] [:a.id :attachment_id]]
                          :from [[:session_attachment :a]]
                          :join [[:session_turn_soul :t] [:= :a.session_turn_soul_id :t.id]
                                 [:session_state :s] [:= :t.session_state_id :s.id]]
                          :where [:and [:= :a.id id] [:= :a.session_turn_iteration_id nil]
                                  [:= :a.queued_turn_id nil]]})]
    {:session-id session_id :turn-id turn_id :attachment-id attachment_id}))

(defn db-set-turn-attachment-transcription!
  "Write the words a recording turned out to hold onto the row that already holds
   the recording, addressed by `(turn soul, position)` on the user rail
   (`session_turn_iteration_id IS NULL`).

   The transcript lands LATER than the row it belongs to: staging a recording only
   STARTS the words, and the turn is written down without waiting for an hour of
   speech. This is how they still reach the row - so a resumed session, the history
   re-render and every player have them, instead of a column that stays NULL forever
   because the pass that made the words ended.

   `position` is the attachment's index in the vector [[db-store-session-turn!]] was
   handed, which is exactly the `position` it stored. Blank words are refused rather
   than written, because an empty string reads as a recording nobody found speech in.

   Changed words invalidate the owning session's exact provider prefix, so the next
   request rebuilds it from durable history. Repeating the same words is a no-op.

   `segments` is the same words cut into the timed lines a player follows, written
   beside them; a run that produced no times leaves the column as it was.

   Returns a map when the row exists and has the requested words. Its `:changed`
   address is present only if the write changed the words or segments."
  [db-info session-turn-soul-id position transcription segments]
  (when (and (ds db-info) session-turn-soul-id position (not (str/blank? (str transcription))))
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [where
              [:and [:= :session_turn_soul_id (->ref session-turn-soul-id)]
               [:= :session_turn_iteration_id nil] [:= :queued_turn_id nil] [:= :position position]]

              segments-json
              (->segments-json segments)

              row
              (query-one! tx-info
                          {:select [:id :transcription :transcription_segments]
                           :from :session_attachment
                           :where where})]

          (when row
            {:changed
             (when (or (not= (str transcription) (:transcription row))
                       (and segments-json (not= segments-json (:transcription_segments row))))
               (execute! tx-info
                         {:update :session_attachment
                          :set (cond-> {:transcription (str transcription)}
                                 segments-json
                                 (assoc :transcription_segments segments-json))
                          :where where})
               ;; A prefix captured before these words existed cannot replay them.
               ;; Rebuild the next request from durable history in every session state.
               (execute! tx-info
                         {:update :session_state
                          :set {:prompt_cache_state nil :prompt_cache_expires_at nil}
                          :where [:= :session_soul_id
                                  {:select [:s.session_soul_id]
                                   :from [[:session_state :s]]
                                   :join [[:session_turn_soul :t] [:= :t.session_state_id :s.id]]
                                   :where [:= :t.id (->ref session-turn-soul-id)]}]})
               (turn-attachment-address tx-info (:id row)))}))))))

(defn db-set-turn-attachment-transcription-status!
  "Store a terminal result on an inbound recording that has no words yet.
   Return its address only after the outcome changed."
  [db-info tid position status]
  (when (and (ds db-info) tid (some? position) (attachments/terminal-transcription-status? status))
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (when-let [{:keys [id media_type transcription]}
                   (query-one! tx-info
                               {:select [:id :media_type :transcription]
                                :from :session_attachment
                                :where [:and [:= :session_turn_soul_id (->ref tid)]
                                        [:= :session_turn_iteration_id nil] [:= :queued_turn_id nil]
                                        [:= :position position]]})]
          (when (and (attachments/audio-media-type? media_type)
                     (str/blank? transcription)
                     (set-transcription-status! tx-info id status))
            (turn-attachment-address tx-info id)))))))

(defn db-append-iteration-attachment!
  "Append ONE artifact to an EXISTING iteration - a late artifact that the engine
   files after its block ended (a live view that a human stops later).

   Same table, same grain and the SAME version rule as
   [[store-iteration-attachments!]]: re-using a `:filename` is the NEXT CUT of
   that artifact, never a stranger beside it, so the gallery threads the
   versions. The row joins the
   iteration's `NULL` tool-call group (the one group no tool call owns) at the
   end of it, which keeps the table's `(iteration, tool_call_id, position)`
   UNIQUE constraint.

   The owning turn soul is read off the ITERATION itself, through the turn state
   its row points at: a live view a human stops long after the block ended files
   the FIRST artifact that iteration ever gets, and reading the soul off a
   sibling row would drop it for having no siblings.

   `att` is `{:media-type :base64 :filename? :kind? :audience?}`. Returns
   `{:id :version :position :turn-id}` for the stored row, or nil when the iteration is
   unknown or the payload does not decode."
  [db-info iteration-id att]
  (when (and (ds db-info) iteration-id)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [iter-id-s
              (->ref iteration-id)

              soul-id-s
              (:session_turn_soul_id (first (query! tx-info
                                                    {:select [:sts.session_turn_soul_id]
                                                     :from [[:session_turn_iteration :it]]
                                                     :join [[:session_turn_state :sts]
                                                            [:= :sts.id :it.session_turn_state_id]]
                                                     :where [:= :it.id iter-id-s]
                                                     :limit 1})))

              payload
              (attachment-payload-cols att)]

          (when (and soul-id-s payload)
            (let [version
                  ((version-allocator tx-info soul-id-s) (:filename att))

                  position
                  (inc (long (or (:p (first (query! tx-info
                                                    {:select [[[:max :position] :p]]
                                                     :from :session_attachment
                                                     :where [:and
                                                             [:= :session_turn_iteration_id
                                                              iter-id-s] [:= :tool_call_id nil]]})))
                                 -1)))

                  id
                  (str (new-uuid))]

              (execute! tx-info
                        {:insert-into :session_attachment
                         :values [(merge {:id id
                                          :session_turn_soul_id soul-id-s
                                          :session_turn_iteration_id iter-id-s
                                          :tool_call_id nil
                                          :position position
                                          :kind (or (some-> (:kind att)
                                                            name)
                                                    "doc")
                                          :media_type (str (:media-type att))
                                          :filename (:filename att)
                                          :version version
                                          :audience (attachments/normalize-audience
                                                      (or (:audience att) "user"))
                                          :created_at (now-ms)}
                                         (attachment-live-view-cols att)
                                         payload)]})
              {:id id :version version :position position :turn-id soul-id-s})))))))

(defn db-council-source
  "Resolve immutable execution identities from trusted host coordinates, never client fields.
   Missing execution coordinates stay nil; session_id is the session soul identity."
  [db sid source]
  (let [source
        (walk/keywordize-keys source)

        state-id
        (latest-state-id db sid)

        tid
        (:session_turn_soul_id source)

        turn
        (when (or tid (get-in source [:scope :turn]))
          (query-one! db
                      {:select [:ts.id :ts.session_state_id]
                       :from [[:session_turn_soul :ts]]
                       :join [[:session_state :ss] [:= :ss.id :ts.session_state_id]]
                       :where [:and [:= :ss.session_soul_id sid]
                               (if tid
                                 [:= :ts.id tid]
                                 [:and [:= :ts.session_state_id state-id]
                                  [:= :ts.position (get-in source [:scope :turn])]])]}))

        turn-state
        (when turn (latest-session-turn-state db (:id turn)))]

    (cond-> (assoc (select-keys source [:operation_id :tool_call_id])
              :session_id sid
              :scope (:scope source))
      state-id
      (assoc :session_state_id state-id)

      turn
      (assoc :session_state_id
        (:session_state_id turn) :session_turn_soul_id
        (:id turn) :session_turn_state_id
        (:id turn-state)))))

(defn- link-council-iteration!
  "Attach the final iteration identity to publications made during its execution."
  [db opts tid turn-state-id iteration-id]
  (doseq [id
          (distinct (map :entry_id (:council-publications opts)))

          :let [row
                (query-one! db {:select [:source_ref] :from [:council_entry] :where [:= :id id]})

                source
                (<-blob (:source_ref row))]
          :when (and (= tid (:session_turn_soul_id source))
                     (= turn-state-id (:session_turn_state_id source)))]

    (execute! db
              {:update :council_entry
               :set {:source_ref (->blob (assoc source :session_turn_iteration_id iteration-id))}
               :where [:= :id id]})))

#_{:clojure-lsp/ignore [:clojure-lsp/unused-public-var]}

(defn db-store-iteration!
  "Store one iteration row in a single SQLite transaction.

   The executed tool-call records travel on the iteration row's
   `tool_calls` BLOB; there is no sandbox-var sidecar persistence.
   Cross-turn references go through `:session/facts` and introspect-iter /
   introspect-turn (DB reads against `session_turn_iteration.tool_calls`).

   Returns the iteration UUID."
  ;; `:duration-ms` is consumed by `prepare-iteration-columns` and lands in
  ;; `eval_duration_ms`; kept off the outer :keys to stop clj-kondo's
  ;; unused-binding lint while staying documented here.
  [db-info
   {:keys [session-turn-id thinking assistant-prose answer llm-full-duration-ms error llm-routing
           cache-created-tokens llm-returned-empty-code? tokens cost-usd attachments]
    :as opts}]
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [iteration-id
              (new-uuid)

              iteration-id-s
              (str iteration-id)

              now
              (now-ms)

              session-turn-soul-id-s
              (when session-turn-id (->ref session-turn-id))

              ;; Need session_turn_state_id (iteration FK points to session_turn_state)
              session-turn-state
              (when session-turn-soul-id-s
                (latest-session-turn-state tx-info session-turn-soul-id-s))

              session-turn-state-id-s
              (:id session-turn-state)

              ;; Compute position (1-indexed within this session_turn_state).
              ;; Next position is `MAX(position)+1` (monotonic and survives
              ;; row deletions), aliased as `:next_position` so the SQL
              ;; column name and the Clojure key line up. The
              ;; `UNIQUE (session_turn_state_id, position)` constraint
              ;; rejects any duplicate.
              position
              (or (:next_position
                    (query-one! tx-info
                                {:select [[[:coalesce [:+ [:max :position] 1] 1] :next_position]]
                                 :from :session_turn_iteration
                                 :where [:= :session_turn_state_id session-turn-state-id-s]}))
                  1)

              routing
              llm-routing

              ;; 1. Iteration row - includes the single-form code payload inline.
              ;;    Hard cut: callers pass :code + :forms (JSON vector of per-form envelopes).
              iteration-cols
              (prepare-iteration-columns opts)]

          (execute!
            tx-info
            {:insert-into :session_turn_iteration
             :values [(cond-> (merge {:id iteration-id-s
                                      :session_turn_state_id session-turn-state-id-s
                                      :position position
                                      :status (normalize-status (cond answer :done
                                                                      error :error
                                                                      (:error iteration-cols) :error
                                                                      :else :done))
                                      :llm_thinking (str/trim (or thinking ""))
                                      :llm_assistant_prose (if (some? (:presentation-content opts))
                                                             (content/text-projection
                                                               (:presentation-content opts))
                                                             (str/trim (or assistant-prose "")))
                                      :llm_assistant_raw (when (some? (:presentation-content opts))
                                                           (or assistant-prose ""))
                                      :llm_full_duration_ms (long (or llm-full-duration-ms 0))
                                      :is_llm_returned_empty_code (if llm-returned-empty-code? 1 0)
                                      :created_at now
                                      :finished_at now}
                                     iteration-cols)
                        ;; Token / cost columns - omitted when nil so the
                        ;; row keeps NULL (the schema marks them nullable
                        ;; for exactly this reason: an LLM call that
                        ;; failed before returning usage produces no
                        ;; tokens, no cost, no fake zeros).
                        ;; Phase B canonical columns. :input is TOTAL,
                        ;; details (regular / cache-write / cache-read)
                        ;; are subsets obeying the canonical invariant.
                        (some? (get tokens "input"))
                        (assoc :input_tokens (long (get tokens "input")))

                        ;; :input-regular derived from invariant when absent
                        ;; on per-iter rows. The invariant is enforced at the
                        ;; canonical boundary in svar 0.6+, so this is a safe
                        ;; compute even when the accumulator did not surface it.
                        true
                        (assoc :input_regular_tokens
                          (long (or (get tokens "input_regular")
                                    (max 0
                                         (- (long (or (get tokens "input") 0))
                                            (long (or cache-created-tokens 0))
                                            (long (or (get tokens "cached") 0)))))))

                        (some? cache-created-tokens)
                        (assoc :input_cache_write_tokens (long cache-created-tokens))

                        (some? (get tokens "cached"))
                        (assoc :input_cache_read_tokens (long (get tokens "cached")))

                        (some? (get tokens "output"))
                        (assoc :output_tokens (long (get tokens "output")))

                        (some? (get tokens "reasoning"))
                        (assoc :output_reasoning_tokens (long (get tokens "reasoning")))

                        (some? cost-usd)
                        (assoc :cost_usd (double cost-usd))

                        (:council-input opts)
                        (assoc :council_input (->blob (:council-input opts)))

                        (seq (:council-publications opts))
                        (assoc :council_publications (->blob (:council-publications opts)))

                        (seq (:user-input opts))
                        (assoc :user_input (->blob (:user-input opts)))

                        (and (:request-health opts)
                             (or (pos? (long (or (get tokens "input") 0)))
                                 (seq (get-in opts [:request-health :cache-warms]))))
                        (assoc :request_health
                          (->blob (store-request-roots! tx-info (:request-health opts))))

                        (seq routing)
                        (merge (routing-summary-columns routing)))]})
          (store-iteration-attachments! tx-info
                                        session-turn-soul-id-s
                                        iteration-id-s
                                        attachments
                                        now)
          (doseq [[idx event] (map-indexed vector (:trace routing))]
            (execute! tx-info
                      {:insert-into :llm_routing_event
                       :values [(routing-event-row iteration-id-s now idx event)]}))
          (link-council-iteration! tx-info
                                   opts
                                   session-turn-soul-id-s
                                   session-turn-state-id-s
                                   iteration-id-s)
          iteration-id)))))

;; Read helpers

(defn- row->turn
  [row]
  (cond-> {:id (->uuid (:soul_id row))
           :type :turn
           :session-state-id (->uuid (:session_state_id row))
           :position (:position row)
           :user-request (:user_request row)
           :request-kind (->kw-back (:request_kind row))
           :status (->kw-back (:status row))
           :created-at (->date (:soul_created_at row))
           :iteration-count (long (or (:iteration_count row) 0))
           :duration-ms (long (or (:duration_ms row) 0))
           ;; Phase B canonical token shape. `:input-tokens` is TOTAL;
           ;; the detail keys are subsets obeying the invariant.
           :input-tokens (long (or (:input_tokens row) 0))
           :input-regular-tokens (long (or (:input_regular_tokens row) 0))
           :input-cache-write-tokens (long (or (:input_cache_write_tokens row) 0))
           :input-cache-read-tokens (long (or (:input_cache_read_tokens row) 0))
           :output-tokens (long (or (:output_tokens row) 0))
           :output-reasoning-tokens (long (or (:output_reasoning_tokens row) 0))
           :total-cost (double (or (:total_cost_usd row) 0.0))}
    ;; Turn rows carry no `title` column; `:name` is not populated
    ;; here. UI/display layers should use `:user-request` for a
    ;; turn label or read the session-level title via `:title`
    ;; on the session map.
    ;; (intentionally no `(:title row)` branch)
    (:council_entry_id row)
    (assoc :council
      (turn-council-entry row))

    (:content_json row)
    (assoc :content (json/read-json (:content_json row)))

    ;; First-class structured terminal error (JSON BLOB) for a failed turn —
    ;; channels render the error CARD from this instead of re-deriving it.
    (:error row)
    (assoc :error (<-blob (:error row)))

    (:llm_root_provider row)
    (assoc :provider (->kw-back (:llm_root_provider row)))

    (:llm_root_model row)
    (assoc :model (:llm_root_model row))))

(defn- session-turn-soul+state-query
  "HoneySQL fragment joining session_turn_soul + latest session_turn_state."
  [where-clause]
  ;; `:qs.title` intentionally absent: `session_turn_soul` has
  ;; no `title` column. Display layers fall back to `:user_request`
  ;; or the session-level title.
  {:select [:qs.id :qs.session_state_id :qs.position :qs.user_request :qs.request_kind
            :qs.council_entry_id [:ce.thread_id :council_thread_id] [:ce.content :council_content]
            [:ce.title :council_title] [:ce.author_sid :council_author_sid]
            [:ce.source :council_source] [:ce.reply_required :council_reply_required]
            [[:raw (council-later-sql "qs")] :council_later_json]
            [:qs.created_at :soul_created_at] [:qs.id :soul_id] :qst.status :qst.content_json
            :qst.iteration_count :qst.duration_ms
            ;; Phase B canonical columns on session_turn_state.
            :qst.input_tokens :qst.input_regular_tokens :qst.input_cache_write_tokens
            :qst.input_cache_read_tokens :qst.output_tokens :qst.output_reasoning_tokens
            :qst.total_cost_usd :qst.llm_root_provider :qst.llm_root_model :qst.error]
   :from [[:session_turn_soul :qs]]
   :join [[:session_turn_state :qst] [:= :qst.session_turn_soul_id :qs.id]]
   :left-join [[:council_entry :ce] [:= :ce.id :qs.council_entry_id]]
   :where [:and where-clause
           [:= :qst.version
            {:select [[[:max :version]]]
             :from [[:session_turn_state :qst2]]
             :where [:= :qst2.session_turn_soul_id :qs.id]}]]})

(defn db-list-session-turns-by-status
  [db-info status]
  (if (ds db-info)
    (mapv row->turn
          (query! db-info
                  (session-turn-soul+state-query [:= :qst.status (normalize-status status)])))
    []))

(defn- attach-prior-outcome
  [row->turn-map]
  ;; Surface :prior-outcome on the turn map when the column has a value.
  ;; NULL columns surface as an absent key on the returned map.
  (fn [row]
    (cond-> (row->turn-map row)
      (:prior_outcome row)
      (assoc :prior-outcome (keyword (:prior_outcome row))))))

(defn db-list-session-turns
  [db-info session-id]
  (if (and (ds db-info) session-id)
    (let [state-ids
          (session-state-chain db-info session-id)

          state-rank
          (zipmap state-ids (range))]

      (if (seq state-ids)
        (mapv (attach-prior-outcome row->turn)
              (sort-by (fn [r]
                         [(get state-rank (:session_state_id r) Long/MAX_VALUE) (or (:position r) 0)
                          (or (:soul_created_at r) 0)])
                       (query! db-info
                               (-> (session-turn-soul+state-query [:in :qs.session_state_id
                                                                   state-ids])
                                   (update :select conj :qst.prior_outcome)))))
        []))
    []))

(defn db-list-session-turns-meta
  "Payload-free latest turn metadata in the same state-chain order as db-list-session-turns.
   Returns identity, position, status, creation time and request kind only."
  [db-info session-id]
  (if (and (ds db-info) session-id)
    (let [state-ids
          (session-state-chain db-info session-id)

          state-rank
          (zipmap state-ids (range))]

      (if (seq state-ids)
        (mapv (fn [row]
                {:id (->uuid (:id row))
                 :position (:position row)
                 :status (->kw-back (:status row))
                 :created-at (->date (:soul_created_at row))
                 :request-kind (->kw-back (:request_kind row))})
              (sort-by (fn [row]
                         [(get state-rank (:session_state_id row) Long/MAX_VALUE)
                          (or (:position row) 0) (or (:soul_created_at row) 0)])
                       (query! db-info
                               (-> (session-turn-soul+state-query [:in :qs.session_state_id
                                                                   state-ids])
                                   (assoc :select [:qs.id :qs.session_state_id :qs.position
                                                   :qs.request_kind
                                                   [:qs.created_at :soul_created_at] :qst.status])
                                   (dissoc :left-join)))))
        []))
    []))

(def ^:private session-turn-chain-sql
  (str "WITH RECURSIVE chain(id, parent_state_id, depth) AS ("
       "SELECT id, parent_state_id, 0 FROM session_state WHERE id = (" latest-state-id-sql ") "
       "UNION ALL SELECT s.id, s.parent_state_id, c.depth + 1 "
       "FROM chain c JOIN session_state s ON s.id = c.parent_state_id) "))

(def ^:private session-turn-tail-sql
  (let [eligible (str "FROM chain c CROSS JOIN session_turn_soul q ON q.session_state_id = c.id "
                      "WHERE EXISTS (SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id = q.id) ")]
    (str session-turn-chain-sql
         ", total(n) AS (SELECT COUNT(*) " eligible "), "
         "page AS (SELECT q.id, c.depth, q.position, q.created_at " eligible
         "ORDER BY c.depth, q.position DESC, q.created_at DESC LIMIT MAX(0, ?)) "
         "SELECT total.n, MAX(0, total.n - MAX(0, ?)) AS start, page.id "
         "FROM total LEFT JOIN page ON TRUE ORDER BY page.depth DESC, page.position, page.created_at")))

(defn db-session-turn-window
  "Select only the turn IDs in an oldest-first display window, with its total and offset."
  [db-info session-id limit offset]
  (if (and (ds db-info) session-id)
    (let [sid (->ref session-id)
          rows (query-sql!
                 db-info
                 (if (nil? offset)
                   ;; Count exactly, but sort only a bounded tail instead of numbering every turn.
                   [session-turn-tail-sql sid sid limit limit]
                   [(str session-turn-chain-sql
                         ", ordered AS (SELECT q.id, ROW_NUMBER() OVER "
                         "(ORDER BY c.depth DESC, q.position, q.created_at) - 1 AS ordinal "
                         "FROM chain c JOIN session_turn_soul q ON q.session_state_id = c.id "
                         "WHERE EXISTS (SELECT 1 FROM session_turn_state s WHERE s.session_turn_soul_id = q.id)), "
                         "total(n) AS (SELECT COUNT(*) FROM ordered), "
                         "bounds(n, start, lim) AS (SELECT n, "
                         "COALESCE(MIN(MAX(0, ?), n), MAX(0, n - MAX(0, ?))), MIN(n, MAX(0, ?)) FROM total) "
                         "SELECT bounds.n, bounds.start, ordered.id FROM bounds LEFT JOIN ordered "
                         "ON ordinal >= start AND ordinal < start + lim ORDER BY ordinal")
                    sid sid offset limit limit]))]
      {:total (:n (first rows)) :offset (:start (first rows))
       :turns (into [] (keep (fn [row] (when-let [id (:id row)] {:id (->uuid id)}))) rows)})
    {:total 0 :offset 0 :turns []}))

(defn db-read-session-turn
  "Read one latest canonical turn belonging to the session's state chain, or nil.
   The ID predicate is applied in SQL; no other turn payload is loaded."
  [db-info session-id turn-id]
  (when (and (ds db-info) session-id turn-id)
    (let [state-ids (session-state-chain db-info session-id)]
      (when (seq state-ids)
        (some->> (query-one! db-info
                             (-> (session-turn-soul+state-query [:and [:= :qs.id (str turn-id)]
                                                                 [:in :qs.session_state_id
                                                                  state-ids]])
                                 (update :select conj :qst.prior_outcome)))
                 ((attach-prior-outcome row->turn)))))))

(defn db-read-session-turns
  "Read the latest canonical turns of `turn-ids` in the session's state chain, keyed by
   string turn ID. Like `db-read-session-turn`, but one chain read and one SQL read
   for each 500 IDs. A missing turn has no key."
  [db-info session-id turn-ids]
  (let [ids (into [] (comp (keep ->ref) (distinct)) turn-ids)]
    (if (and (ds db-info) session-id (seq ids))
      (let [state-ids (session-state-chain db-info session-id)
            ->turn (attach-prior-outcome row->turn)]

        (if (seq state-ids)
          (reduce (fn [m row]
                    (let [k (->ref (:id row))]
                      (if (contains? m k) m (assoc m k (->turn row)))))
                  {}
                  (mapcat (fn [chunk]
                            (query! db-info
                                    (-> (session-turn-soul+state-query
                                          [:and [:in :qs.id (vec chunk)]
                                           [:in :qs.session_state_id state-ids]])
                                        (update :select conj :qst.prior_outcome))))
                          (partition-all 500 ids)))
          {}))
      {})))

(defn- fork-activity-histories!
  "Copy the durable Activity histories that `forms` (one copied iteration's stored
   form vector) reference, under `new-soul-id`, with fresh history ids. Returns
   `{old-history-id new-history-id}`; the caller rewrites the copied forms with it.

   Bounded SQL `INSERT ... SELECT` per history: the invocation rows never enter
   the heap. Histories are session-owned (`db-activity-page` rejects another
   soul) and cascade with their soul, so a fork must own its own copy to keep the
   forms' Activity readable after the source is deleted (Blockether/vis#212)."
  [tx-info new-soul-id forms]
  (into {}
        (for [old-id
              (distinct (keep #(get-in % [:activity :history :id]) forms))

              :let [old-s
                    (str old-id)]
              :when (query-one! tx-info
                                {:select [:id] :from :activity_history :where [:= :id old-s]})
              :let [new-id
                    (str (new-uuid))]]

          (do (execute! tx-info
                        {:insert-into
                         [[:activity_history [:id :session_soul_id :revision :metadata]]
                          {:select [[[:lift new-id]] [[:lift new-soul-id]] :revision :metadata]
                           :from :activity_history
                           :where [:= :id old-s]}]})
              (execute! tx-info
                        (let [columns (cond-> [:id :sequence :state :visible :payload]
                                        (activity-search-column? tx-info)
                                        (conj :search_text))]
                          {:insert-into [[:activity_invocation (into [:history_id] columns)]
                                         {:select (into [[[:lift new-id]]] columns)
                                          :from :activity_invocation
                                          :where [:= :history_id old-s]}]}))
              [old-id new-id]))))

(defn- fork-iteration-tool-calls
  "The copied iteration's `tool_calls` BLOB with every form's Activity history id
   remapped through `history-id-map`; the original bytes when nothing is remapped."
  [tool-calls history-id-map]
  (if (empty? history-id-map)
    tool-calls
    (->blob (mapv (fn [form]
                    (if-let [new-id (get history-id-map (get-in form [:activity :history :id]))]
                      (assoc-in form [:activity :history :id] new-id)
                      form))
                  (<-blob tool-calls)))))

(defn- fork-user-input
  "The copied iteration's `user_input` BLOB with each stored file id moved to its
   copy in the fork through `att-id-map`, so the fork's step record names rows of
   the fork's own session. The original bytes when nothing is remapped."
  [user-input att-id-map]
  (let [entries (some-> user-input
                        <-blob)]
    (if (and (sequential? entries) (seq att-id-map))
      (->blob (mapv (fn [entry]
                      (cond-> entry
                        (seq (:attachments entry))
                        (update :attachments
                                (fn [files]
                                  (mapv (fn [file]
                                          (if-let [new-id (get att-id-map (:id file))]
                                            (assoc file :id new-id)
                                            file))
                                        files)))))
                    entries))
      user-input)))

(defn db-routing-locked?
  [db sid]
  (= 1
     (:locked (when (ds db)
                (first (query-sql! db
                                   ["SELECT locked FROM session_routing_policy WHERE session_id = ?"
                                    (str sid)]))))))

(defn db-lock-routing!
  [db sid locked?]
  (when (ds db)
    (execute! db
              {:insert-into :session_routing_policy
               :values [{:session_id (str sid) :locked (if locked? 1 0)}]
               :on-conflict [:session_id]
               :do-update-set [:locked]})))

(def ^:private agent-columns
  [:session_id :parent_id :leader_id :team_id :task :role :status :iteration_budget :iterations_used
   :inherited_turns :allowed_models :fallback_model :files :spawn_key :spawn_fingerprint :created_at
   :resumed_turns :resumed_at :title :result :outcome :finished_at :ordinal :after :runs :worked_ms
   :turn_ids :started_at])

(defn- agent-row
  [row]
  (when row
    (let [files
          (some-> (:files row)
                  <-json
                  (update-keys keyword))

          active-files
          (not-empty (dissoc files :spawn_files))

          ordinal
          (:ordinal row)

          after
          (some-> (:after row)
                  <-json)

          runs
          (some->> (:runs row)
                   <-json
                   (mapv #(into {}
                                (keep (fn [[k v]]
                                        (when (some? v) [(keyword k) v])))
                                %)))

          turns
          (some-> (:turn_ids row)
                  <-json)]

      ;; A child without a file grant or role has no such key: the agent contract allows no null.
      ;; The contract names a task by its id, such as a2, never by its stored ordinal.
      (cond-> (-> row
                  (dissoc :files :ordinal :after :runs :turn_ids)
                  (update :allowed_models
                          (fn [value]
                            (some->> (<-json value)
                                     (mapv #(update-keys % keyword)))))
                  (update :fallback_model
                          #(some-> %
                                   <-json
                                   (update-keys keyword))))
        (nil? (:role row))
        (dissoc :role)

        ;; A child without a title, result, outcome or end time has no such key either.
        :always
        (as-> r (apply dissoc
                  r
                  (filter #(nil? (get r %))
                          [:title :result :outcome :finished_at :fallback_model :started_at])))

        ;; A reader adds only the time since busy_since, as for a team clock.
        (busy-since row)
        (assoc :busy_since (busy-since row))

        active-files
        (assoc :files active-files)

        (contains? files :spawn_files)
        (with-meta {:spawn-files (some-> (:spawn_files files) (update-keys keyword))})

        ordinal
        (assoc :id (str "a" ordinal))

        (seq after)
        (assoc :after (mapv #(str "a" %) after))

        (seq runs)
        (assoc :runs runs)

        (seq turns)
        (assoc :turn_ids (vec turns))))))

(defn db-agent-info
  "Managed-child metadata, without its potentially large context snapshot."
  [db sid]
  (when (ds db)
    (agent-row (query-one!
                 db
                 {:select agent-columns :from :session_agent :where [:= :session_id (str sid)]}))))

(defn db-agent-list
  "One team's persisted children, or all children for a batched session list."
  [db leader-id]
  (if (ds db)
    (mapv agent-row
          (query! db
                  (cond-> {:select agent-columns
                           :from :session_agent
                           ;; Children of one spawn batch can share a millisecond; the task number
                           ;; keeps their spawn order.
                           :order-by [[:created_at :asc] [:ordinal :asc] [:session_id :asc]]}
                    leader-id
                    (assoc :where [:= :leader_id (str leader-id)]))))
    []))

(defn db-agent-team-counts
  "The team summary of each leader in `leader-ids`, keyed by string leader id:
   `{:active n :total m}`. `active` counts the queued and running children. One grouped
   SQL read serves all ids; a leader without children has no key."
  [db leader-ids]
  (let [ids (into [] (comp (keep ->ref) (distinct)) leader-ids)]
    (if (and (ds db) (seq ids))
      (into {}
            (map (fn [row]
                   [(->ref (:leader_id row))
                    {:active (long (or (:active row) 0)) :total (long (or (:total row) 0))}]))
            (query! db
                    {:select [:leader_id [[:count :*] :total]
                              [[:sum [:case [:in :status ["queued" "running"]] 1 :else 0]] :active]]
                     :from :session_agent
                     :where [:in :leader_id ids]
                     :group-by [:leader_id]}))
      {})))

(defn db-team-clocks
  "The stored clock of each team of leader `leader-id`, keyed by the id of its leader turn:
   `{:worked_ms n}`, with `:busy_since` in epoch ms while an agent of the team works. One
   read of `session_team`; `refresh-teams!` wrote the values."
  [db leader-id]
  (if (ds db)
    (into {}
          (map (fn [{:keys [turn_id worked_ms busy_since]}]
                 [turn_id
                  (cond-> {:worked_ms (long worked_ms)}
                    busy_since
                    (assoc :busy_since (long busy_since)))]))
          (query! db
                  {:select [:turn_id :worked_ms :busy_since]
                   :from :session_team
                   :where [:= :leader_id (str leader-id)]}))
    {}))

(def ^:private page-facts-batch-size "Session ids that one page-facts SQL read binds." 500)

(defn- by-column
  "`rows` keyed by the string value of `column`. The first row wins."
  [column rows]
  (reduce (fn [m row]
            (let [k (some-> (get row column)
                            ->ref)]
              (if (or (nil? k) (contains? m k)) m (assoc m k row))))
          {}
          rows))

(defn- page-facts-chunk
  "[[db-session-page-facts]] for at most [[page-facts-batch-size]] string ids."
  [db-info ids]
  (let [souls
        (query! db-info {:select [:*] :from :session_soul :where [:in :id ids]})

        states
        (by-column :session_soul_id
                   (query! db-info
                           {:select [:s.id :s.session_soul_id :s.title :s.version :s.llm_root_model
                                     :s.llm_root_provider :s.workspace_id]
                            :from [[:session_state :s]]
                            :where [:and [:in :s.session_soul_id ids]
                                    [:= :s.version
                                     {:select [[[:max :s2.version]]]
                                      :from [[:session_state :s2]]
                                      :where [:= :s2.session_soul_id :s.session_soul_id]}]]}))

        project-names
        (let [pids (into [] (comp (keep :project_id) (distinct)) souls)]
          (if (seq pids)
            (into {}
                  (map (juxt :id :name))
                  (query! db-info {:select [:id :name] :from :project :where [:in :id pids]}))
            {}))

        workspaces
        (let [wids (into [] (comp (keep :workspace_id) (distinct)) (vals states))]
          (if (seq wids)
            (by-column :id (query! db-info {:select [:*] :from :workspace :where [:in :id wids]}))
            {}))

        agents
        (by-column :session_id
                   (query!
                     db-info
                     {:select agent-columns :from :session_agent :where [:in :session_id ids]}))

        teams
        (db-agent-team-counts db-info ids)

        locked
        (into #{}
              (comp (filter #(= 1 (:locked %))) (map (comp ->ref :session_id)))
              (query! db-info
                      {:select [:session_id :locked]
                       :from :session_routing_policy
                       :where [:in :session_id ids]}))]

    (into {}
          (map
            (fn [soul]
              (let [k
                    (->ref (:id soul))

                    state
                    (get states k)]

                [k
                 {:session (session-row->session soul state (get project-names (:project_id soul)))
                  :state-id (some-> (:id state)
                                    ->uuid)
                  :workspace (row->workspace (get workspaces
                                                  (some-> (:workspace_id state)
                                                          ->ref)))
                  :agent (agent-row (get agents k))
                  :team (get teams k)
                  :routing-locked? (contains? locked k)}])))
          souls)))

(defn db-session-page-facts
  "The per-row facts of a session list page, keyed by string session id:
   `{:session :state-id :workspace :agent :team :routing-locked?}`. Each value equals the
   single reads `db-get-session`, `db-latest-session-state-id`, the state's workspace,
   `db-agent-info`, `db-agent-team-counts` and `db-routing-locked?`. Seven SQL reads serve
   each 500 ids, so a page costs no read per row. An unknown session has no key."
  [db-info session-ids]
  (let [ids (into [] (comp (keep ->ref) (distinct)) session-ids)]
    (if (and (ds db-info) (seq ids))
      (into {}
            (mapcat #(page-facts-chunk db-info (vec %)))
            (partition-all page-facts-batch-size ids))
      {})))

(defn db-agent-checkpoint
  [db sid]
  (<-blob (:checkpoint (query-one! db
                                   {:select [:checkpoint]
                                    :from :session_agent
                                    :where [:= :session_id (str sid)]}))))

(defn db-agent-update!
  "Change the row of child `sid`. The first end of a task stores its end time and adds its time
   to `worked_ms` in the same write, so no reader adds the earlier tasks again, and a repeated
   end changes neither. The time of a task is from its first model iteration (`started_at`) to
   its end, so a task that never started adds nothing. A status that ends a task ends it now when
   the change gives no end time: a cancelled task stops at its cancel. A change with its own
   `:worked_ms` restores a row as given. A change of when the agent worked also stores the clocks
   of its teams (`refresh-teams!`). `:budget-attempt` limits the write to the same exhausted
   attempt and status."
  [db sid changes]
  (let [end
        (when-not (contains? changes :worked_ms)
          (or (:finished_at changes) (when (end-statuses (:status changes)) (now-ms))))

        clock?
        (some #(contains? changes %) [:status :resumed_at :started_at :finished_at :runs :turn_ids])

        file-change? (contains? changes :files)
        files (:files changes)
        budget-attempt (:budget-attempt changes)

        changes
        (cond-> (select-keys changes
                             [:status :resumed_turns :resumed_at :result :outcome :started_at
                              :finished_at :worked_ms])
          ;; SQLite reads the old row values: only a task without an end gets this end and
          ;; adds its time, so a repeated end changes nothing.
          end
          (assoc :finished_at
            [:coalesce :finished_at [:inline (long end)]] :worked_ms
            [:+ :worked_ms
             [:case [:and [:= :finished_at nil] [:<> :started_at nil]]
              [:max [:inline 0] [:- [:inline (long end)] :started_at]] :else [:inline 0]]])

          (contains? changes :runs)
          (assoc :runs
            (some-> (not-empty (:runs changes))
                    ->json))

          (contains? changes :turn_ids)
          (assoc :turn_ids
            (some-> (not-empty (:turn_ids changes))
                    ->json)))]

    (when (or (seq changes) file-change?)
      (sqlite-write-tx!
        db
        (fn [tx-info]
          (let [where (cond-> [:and [:= :session_id (str sid)]]
                        budget-attempt
                        (into (cons [:>= :iterations_used :iteration_budget]
                                    (map (fn [[k v]] [:= k v]) budget-attempt))))
                changes (if file-change?
                          (let [old (-> (query-one! tx-info {:select [:files]
                                                            :from :session_agent :where where})
                                        :files <-json)
                                ;; Old rows have only the active grant. Keep it as the default
                                ;; before the first change, including a nil grant.
                                spawn-files (get old "spawn_files" old)]
                            (assoc changes :files (->json (assoc files :spawn_files spawn-files))))
                          changes)]
            (execute! tx-info {:update :session_agent :set changes :where where}))
          (when clock?
            (some->> (query-one! tx-info
                                 {:select [:leader_id]
                                  :from :session_agent
                                  :where [:= :session_id (str sid)]})
                     :leader_id
                     (refresh-teams! tx-info)))))))
  (db-agent-info db sid))

(def ^:private agent-schema (document/schema-document "agents"))

(def ^:private max-active-children (long (get agent-schema "x-vis-max-active-children")))

(defn db-agent-claim-iteration!
  "Reserve one child model iteration atomically. A follow-up from a Council ping can pass
   the active cap; only a new spawn counts against it. The first iteration of a task starts its
   work (`started_at`) and the clocks of its teams."
  [db sid]
  (sqlite-write-tx!
    db
    (fn [tx-info]
      (let [now
            (long (now-ms))

            before
            (query-one! tx-info
                        {:select [:leader_id :started_at :status]
                         :from :session_agent
                         :where [:= :session_id (str sid)]})

            ;; A turn of an ended child without a ping is a new task: the task that ended goes
            ;; into runs, and the new task starts at this iteration.
            ended
            [:in :status (vec end-statuses)]

            first?
            (or (nil? (:started_at before)) (contains? end-statuses (:status before)))

            claimed?
            (pos? (long (or (:next.jdbc/update-count
                              (first (execute!
                                       tx-info
                                       {:update :session_agent
                                        :set {:iterations_used [:+ :iterations_used 1]
                                              :status "running"
                                              :claimed_at now
                                              :runs [:case ended runs-with-ended-task :else :runs]
                                              :started_at [:case ended [:inline now] :else
                                                           [:coalesce :started_at [:inline now]]]
                                              :finished_at [:case ended nil :else :finished_at]}
                                        :where [:and [:= :session_id (str sid)]
                                                [:not-in :status ["cancelled" "budget_limited"]]
                                                [:< :iterations_used :iteration_budget]]})))
                            0)))]

        (when (and claimed? first?) (refresh-teams! tx-info (:leader_id before)))
        claimed?))))

(defn db-agent-end-orphan!
  "End the task of child `sid` that a dead process left queued or running. The status becomes
   `failed`, and the task ends at the start of its last model iteration, so the time without a
   process is not work. A task without an iteration ends at its hand-off and adds no time.
   Answers the new row."
  [db sid]
  (let [start
        [:coalesce :started_at :resumed_at :created_at]

        end
        [:max start [:coalesce :claimed_at [:inline 0]]]]

    (sqlite-write-tx!
      db
      (fn [tx-info]
        (execute! tx-info
                  {:update :session_agent
                   :set {:status "failed"
                         :finished_at [:coalesce :finished_at end]
                         :worked_ms [:+ :worked_ms
                                     [:case [:and [:= :finished_at nil] [:<> :started_at nil]]
                                      [:- end start] :else [:inline 0]]]}
                   :where [:and [:= :session_id (str sid)] [:in :status ["queued" "running"]]]})
        (some->> (query-one!
                   tx-info
                   {:select [:leader_id] :from :session_agent :where [:= :session_id (str sid)]})
                 :leader_id
                 (refresh-teams! tx-info)))))
  (db-agent-info db sid))

(defn db-agent-extend-budget!
  "Add `iterations` to one child budget atomically. The budget has no upper limit. The status
   stays: a `budget_limited` or `cancelled` child stays idle until a follow-up ping. Answers the new
   row, or nil when the child is missing."
  [db sid iterations]
  (let [n (long iterations)]
    (when (pos? (long (or (:next.jdbc/update-count
                            (first (execute! db
                                             {:update :session_agent
                                              :set {:iteration_budget [:+ :iteration_budget n]}
                                              :where [:= :session_id (str sid)]})))
                          0)))
      (db-agent-info db sid))))

(defn- resumed-turn-ids
  "The `turn_ids` JSON of agent row `child` for a follow-up task that starts at `now`: its
   leader turns so far, then the newest turn of its leader. Nil for an agent that worked only in
   the turn that started it."
  [tx-info {:keys [leader_id team_id turn_ids runs resumed_at]} now]
  (let [marks
        (->> (db-list-session-turns-meta tx-info leader_id)
             (keep (fn [turn]
                     (when-let [at (:created-at turn)]
                       [(inst-ms at) (str (:id turn))])))
             (sort-by first))

        starts
        (task-starts (some-> runs
                             <-json)
                     resumed_at)

        ;; A row from before turn_ids that the store rewrite did not reach yet.
        so-far
        (or (seq (some-> turn_ids
                         <-json))
            (if (next starts) (derived-turn-ids marks team_id starts) [team_id]))

        newest
        (turn-at marks now)

        turns
        (cond-> (vec so-far)
          (and newest (not (some #{newest} so-far)))
          (conj newest))]

    (when (not= [team_id] turns) (->json turns))))

(defn db-agent-resume!
  "Queue one idle child for a follow-up task from a Council ping of its parent. One write
   transaction checks that the child is idle and has iterations left. A cancelled child resumes too:
   the caller checks that its leader runs a turn. A follow-up
   can pass the active cap. `turns` is the turn count before the task. The newest turn of the
   leader joins the `turn_ids` of the child. Answers the new row, or nil when the child cannot
   resume."
  [db sid turns now]
  (when (sqlite-write-tx!
          db
          (fn [tx-info]
            (let [child
                  (query-one! tx-info
                              {:select [:leader_id :team_id :turn_ids :runs :resumed_at]
                               :from :session_agent
                               :where [:= :session_id (str sid)]})

                  resumed?
                  (and child
                       (pos?
                         (long
                           (or (:next.jdbc/update-count
                                 (first
                                   (execute! tx-info
                                             {:update :session_agent
                                              ;; The follow-up task has no result yet. The task that ended goes
                                              ;; into runs first: SQLite reads the old row values. A task
                                              ;; without an iteration or an end time adds no time, as in
                                              ;; worked_ms.
                                              :set {:runs [:case [:in :status (vec end-statuses)]
                                                           runs-with-ended-task :else :runs]
                                                    :status "queued"
                                                    :resumed_turns (long turns)
                                                    :resumed_at (long now)
                                                    ;; The iterations of the earlier task are not of
                                                    ;; this task.
                                                    :started_at nil
                                                    :claimed_at nil
                                                    :result nil
                                                    :outcome nil
                                                    :finished_at nil
                                                    :turn_ids (resumed-turn-ids tx-info child now)}
                                              :where [:and [:= :session_id (str sid)]
                                                      [:not-in :status ["queued" "running"]]
                                                      [:< :iterations_used :iteration_budget]]})))
                               0))))]

              (when resumed? (refresh-teams! tx-info (:leader_id child)))
              resumed?)))
    (db-agent-info db sid)))

(defn- insert-rows!
  "Insert `rows` into `table` with one prepared statement. Each row has the same columns,
   like the rows of one `SELECT *`. A fork of a large session copies thousands of rows, and
   one statement for each row took most of its time. Call it in a write transaction."
  [tx-info table rows]
  (when-let [columns (some-> (first rows)
                             keys
                             vec)]
    (let [statement (str "INSERT INTO "
                         (name table)
                         " ("
                         (str/join ", " (map name columns))
                         ") VALUES ("
                         (str/join ", " (repeat (count columns) "?"))
                         ")")
          params (mapv (fn [row]
                         (mapv row columns))
                       rows)]

      (run-statement! tx-info
                      #(with-open [ps (jdbc/prepare (ds tx-info) [statement])] (jdbc/execute-batch!
                                                                                 ps
                                                                                 params))))))

(defn- turn-copy-rows
  "One transcript turn as raw rows: its soul, its latest state, that state's iterations in
   order and the turn's attachments. A fork and a session snapshot copy these rows."
  [tx-info turn-id]
  (let [turn-s
        (->ref turn-id)

        state
        (query-one! tx-info
                    {:select [:*]
                     :from :session_turn_state
                     :where [:and [:= :session_turn_soul_id turn-s]
                             [:= :version
                              {:select [[[:max :version]]]
                               :from :session_turn_state
                               :where [:= :session_turn_soul_id turn-s]}]]})]

    {:soul (query-one! tx-info {:select [:*] :from :session_turn_soul :where [:= :id turn-s]})
     :state state
     :iterations (if state
                   (query! tx-info
                           {:select [:*]
                            :from :session_turn_iteration
                            :where [:= :session_turn_state_id (:id state)]
                            :order-by [[:position :asc]]})
                   [])
     :attachments
     (query! tx-info
             {:select [:*] :from :session_attachment :where [:= :session_turn_soul_id turn-s]})
     :council-later-entry-ids
     (mapv :council_entry_id
           (query! tx-info
                   {:select [:council_entry_id]
                    :from :session_turn_council_entry
                    :where [:= :session_turn_soul_id turn-s]
                    :order-by [[:position :asc]]}))}))

(defn- insert-turn-copy!
  "Insert a copy of one turn's `rows` from [[turn-copy-rows]] as turn `position` of the
   session state `state-id`, with fresh ids. Answers the new turn id.

   `opts`:
     :now                the copy time; a copy stays older than it
     :notice             (fn [new-turn-id] block) settles a copied running turn
     :copy-histories!    (fn [forms] {old-history-id new-history-id}) copies the
                         Activity histories that one iteration's forms name
     :council-entry-ids  old to new Council entry ids, or nil to keep the ids; a turn
                         keeps its entries in the map, the first of them starts it,
                         and a turn with none becomes a user turn"
  [tx-info {:keys [soul state iterations attachments council-later-entry-ids]} state-id position
   {:keys [now notice copy-histories! council-entry-ids]}]
  (let [new-turn-id
        (str (new-uuid))

        new-ts-id
        (str (new-uuid))

        iter-id-map
        (into {}
              (map (fn [it]
                     [(:id it) (str (new-uuid))]))
              iterations)

        ;; Each copy gets its new id first: a copied step record (`user_input`) names its
        ;; stored files by id.
        att-id-map
        (into {}
              (map (fn [a]
                     [(:id a) (str (new-uuid))]))
              attachments)

        ;; A copy keeps the Council entries that it can map; the first one starts the turn.
        entry-ids
        (when (:council_entry_id soul)
          (cond->> (cons (:council_entry_id soul) council-later-entry-ids)
            council-entry-ids (keep council-entry-ids)
            true vec))

        entry-id
        (first entry-ids)]

    (when soul
      (insert-council-later-entries! tx-info new-turn-id (rest entry-ids)))
    (when soul
      (execute! tx-info
                {:insert-into :session_turn_soul
                 :values [(cond-> (assoc soul
                                    :id new-turn-id
                                    :session_state_id state-id
                                    :position (long position)
                                    ;; Usage counts only turns created at or after the
                                    ;; copy's root state, so a fork copy stays before it.
                                    :created_at (min (long (:created_at soul)) (dec (long now))))
                            (and council-entry-ids (:council_entry_id soul))
                            (assoc :council_entry_id
                              entry-id :request_kind
                              (if entry-id "council" "user")))]}))
    (when state
      (execute! tx-info
                {:insert-into :session_turn_state
                 :values [(cond-> (assoc state
                                    :id new-ts-id
                                    :session_turn_soul_id new-turn-id
                                    :version 0
                                    :forked_from_session_turn_state_id nil)
                            ;; The copy runs nothing: a turn that still runs in the source is
                            ;; settled here the way a cancel settles it, or every client paints
                            ;; the copy as live. The notice names what ended the copy.
                            (= "running" (:status state))
                            (assoc :status
                              (normalize-status :interrupted) :prior_outcome
                              "cancelled" :content_json
                              (->json (conj (vec (<-json (:content_json state)))
                                            (notice new-turn-id)))))]}))
    (insert-rows! tx-info
                  :session_turn_iteration
                  (mapv (fn [it]
                          (let [history-id-map (copy-histories! (<-blob (:tool_calls it)))]
                            (assoc it
                              :id (get iter-id-map (:id it))
                              :session_turn_state_id new-ts-id
                              :tool_calls (fork-iteration-tool-calls (:tool_calls it)
                                                                     history-id-map)
                              :user_input (fork-user-input (:user_input it) att-id-map))))
                        iterations))
    ;; Attachments: user-rail rows (nil iteration) always copy; tool-rail rows copy only
    ;; when their iteration was copied (latest state), with the iteration FK remapped.
    ;; Skip tool rows from older versions.
    (insert-rows! tx-info
                  :session_attachment
                  (into []
                        (keep (fn [a]
                                (let [it-id (:session_turn_iteration_id a)]
                                  (when (or (nil? it-id) (contains? iter-id-map it-id))
                                    (assoc a
                                      :id (get att-id-map (:id a))
                                      :session_turn_soul_id new-turn-id
                                      :session_turn_iteration_id (some-> it-id
                                                                         iter-id-map))))))
                        attachments))
    new-turn-id))

(defn db-fork-session-at-turn!
  "Fork a session UP TO AND INCLUDING the turn whose `session_turn_soul` id is
   `:through-turn-id`, into a new independent session by default.

   Unlike [[db-fork-session!]] (which adds a new `session_state` UNDER the same
   soul, so the soul's latest-leaf chain keeps ALL prior turns), this mints a
   fresh `session_soul` + root `session_state` (version 0, `parent_state_id`
   NULL) and DEEP-COPIES every transcript turn from the start through
   `:through-turn-id` into it — each turn's `session_turn_soul`, its LATEST
   `session_turn_state`, that state's `session_turn_iteration` rows, and the
   turn's `session_attachment` rows (ids remapped). The SOURCE session is left
   completely untouched; the fork is a separate tab/session whose history is
   exactly those turns and which continues fresh from there. It keeps the session
   settings and the routing lock of the source. A copied turn that still
   runs in the source is settled as interrupted: the fork runs nothing. The fork keeps
   the source session and its last copied turn as its origin.

   Optional `:agent` metadata creates a managed child instead: it persists lineage,
   budget and a complete model-input checkpoint, hides the child from the leader
   list and copies model preferences. The caller validates delegation ownership and
   supplies a fresh shared-root workspace. The checkpoint is the child's handoff and
   the base of each of its requests, so a child copies no turn, file or Activity.

   Copies rows generically (`SELECT *` → re-insert with remapped id/FK columns),
   so it stays correct as columns evolve. Required opt: `:workspace-id`. Returns
   the new SESSION SOUL UUID (for `resume-session`, which resolves sessions by
   `session_soul.id`), or nil when `:through-turn-id`
   is not a turn of the source session (or the env has no datasource).

   Optional `:prompt-cache-fork` takes the source's prefix checkpoint and the last
   copied turn position, and returns the fork's checkpoint or nil. Without it, the
   fork has no checkpoint.

   Instead of `:workspace-id`, `:create-workspace-id!` can create it inside the
   write transaction. Optional `:before-commit!` receives that transaction, the
   fork ID, the source and destination turn ID pairs, and a whole-fork flag.
   If it throws, SQLite rolls back the fork and its new workspace. A SQLite
   retry can call it again with a different fork ID."
  [db-info session-id {:keys [title workspace-id create-workspace-id! through-turn-id
                             agent prompt-cache-fork before-commit!]}]
  (when-not (or workspace-id create-workspace-id!)
    (throw (ex-info "db-fork-session-at-turn! requires :workspace-id (1:1 invariant)"
                    {:type :persistance/missing-workspace-id})))
  (when-not through-turn-id
    (throw (ex-info "db-fork-session-at-turn! requires :through-turn-id"
                    {:type :persistance/missing-through-turn-id})))
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [soul-id-s
              (->ref session-id)

              src-soul
              (query-one! tx-info
                          {:select [:channel :owner_id :runtime_id :runtime_artifact_digest :llm_pref_provider :llm_pref_model]
                           :from :session_soul
                           :where [:= :id soul-id-s]})

              current
              (latest-state-for tx-info soul-id-s)

              turns
              (db-list-session-turns tx-info session-id)

              through-s
              (str through-turn-id)

              ;; Transcript-ordered turns from the start THROUGH the picked one.
              cut
              (reduce (fn [acc t]
                        (let [acc' (conj acc t)]
                          (if (= (str (:id t)) through-s) (reduced acc') acc')))
                      []
                      turns)]

          ;; Only fork when the picked turn actually belongs to the session
          ;; (`reduce` without a hit returns ALL turns — reject that case).
          (when (and src-soul current (seq cut) (= (str (:id (peek cut))) through-s))
            (let [new-soul-id
                  (str (new-uuid))

                  new-state-id
                  (str (new-uuid))

                  now
                  (now-ms)

                  fork-title
                  (or title (str (:title current) " (fork)"))

                  ;; A fork keeps the source's provider prefix checkpoint, cut to the last
                  ;; copied turn: its next request then reuses the cached prefix.
                  prompt-cache-state
                  (when (and prompt-cache-fork (not agent))
                    (some-> (query-one! tx-info
                                        {:select [:prompt_cache_state]
                                         :from :session_state
                                         :where [:= :id (:id current)]})
                            :prompt_cache_state
                            <-blob))

                  ;; The checkpoint must describe the last copied turn, and the fork numbers
                  ;; that turn the same: the next request then follows it directly.
                  fork-cache
                  (when (= (count cut) (:position (peek cut)))
                    (some-> prompt-cache-state
                            (prompt-cache-fork (count cut))))

                  workspace-id
                  (or workspace-id (create-workspace-id! tx-info))

                  remap
                  (when before-commit! (volatile! []))]

              ;; A task that waits for others is not active yet.
              (when (and agent
                         (not (contains? #{"waiting" "blocked"} (:status agent)))
                         (>= (long (:n (query-one! tx-info
                                                   {:select [[[:count :*] :n]]
                                                    :from :session_agent
                                                    :where [:and [:= :leader_id (:leader_id agent)]
                                                            [:in :status ["queued" "running"]]]})))
                             max-active-children))
                (throw (ex-info (str "A leader may run at most " max-active-children " subagents.")
                                {:error :agent-limit})))
              ;; A managed fork is hidden under its parent; an ordinary fork remains a leader.
              ;; Each fork keeps the model pick of its source.
              (execute! tx-info
                        {:insert-into :session_soul
                         :values [(cond-> {:id new-soul-id
                                           :channel (:channel src-soul)
                                           :runtime_id (:runtime_id src-soul)
                                           :runtime_artifact_digest (:runtime_artifact_digest src-soul)
                                           :created_at now
                                           :owner_id (or (:owner_id src-soul) "local")
                                           :claimed_at now
                                           :forked_from_session_id soul-id-s
                                           :forked_from_turn_id through-s
                                           :llm_pref_provider (:llm_pref_provider src-soul)
                                           :llm_pref_model (:llm_pref_model src-soul)}
                                    agent
                                    (assoc :parent_state_id (:id current)))]})
              ;; Root state: version 0, no parent — the fork's own history.
              (execute! tx-info
                        {:insert-into :session_state
                         :values [(cond-> {:id new-state-id
                                           :session_soul_id new-soul-id
                                           :parent_state_id nil
                                           :workspace_id (->ref workspace-id)
                                           :title fork-title
                                           :version 0
                                           :llm_root_model (or (:llm_root_model current) "")
                                           :created_at now}
                                    (:llm_root_provider current)
                                    (assoc :llm_root_provider
                                      (name (->kw (:llm_root_provider current))))

                                    fork-cache
                                    (merge (prompt-cache-columns fork-cache)))]})
              ;; An ordinary fork keeps the session settings and the routing lock of its source.
              (doseq [[table owner]
                      {:session_setting :owner_id :session_routing_policy :session_id}

                      :let [rows (when-not agent
                                   (query! tx-info
                                           {:select [:*] :from table :where [:= owner soul-id-s]}))]
                      :when (seq rows)]

                (execute! tx-info
                          {:insert-into table :values (mapv #(assoc % owner new-soul-id) rows)}))
              ;; Deep-copy each source turn into the fork's root state. A child gets the handoff.
              (doseq [[idx turn] (map-indexed vector (when-not agent cut))]
                (let [source-id (:id turn)
                      copied-id (insert-turn-copy! tx-info
                                                   (turn-copy-rows tx-info source-id)
                                                   new-state-id
                                                   (inc (long idx))
                                                   {:now now
                                                    ;; The notice names what ended the copy.
                                                    :notice #(content/fork-notice (str % ":forked"))
                                                    :copy-histories!
                                                    #(fork-activity-histories! tx-info new-soul-id %)})]
                  (when remap (vswap! remap conj [(str source-id) copied-id]))))
              (when agent
                (execute! tx-info
                          {:insert-into :session_agent
                           :values [(assoc agent
                                      :session_id new-soul-id
                                      ;; The next task number under this parent, inside the insert
                                      ;; transaction: two spawns never get the same number.
                                      :ordinal (inc (long (or (:n (query-one!
                                                                    tx-info
                                                                    {:select [[[:max :ordinal] :n]]
                                                                     :from :session_agent
                                                                     :where [:= :parent_id
                                                                             (:parent_id agent)]}))
                                                              0)))
                                      :after (some-> (seq (:after agent))
                                                     vec
                                                     ->json)
                                      :inherited_turns 0
                                      ;; Stores keep this NOT NULL column; every child is a leader's child.
                                      :depth 1
                                      :checkpoint (->blob (:checkpoint agent))
                                      :allowed_models (->json (:allowed_models agent))
                                      :fallback_model (some-> (:fallback_model agent)
                                                              ->json)
                                      :files (some-> (:files agent)
                                                     ->json)
                                      :created_at now)]})
                (refresh-teams! tx-info (:leader_id agent)))
              (when before-commit!
                (before-commit! tx-info new-soul-id @remap (= through-s (str (:id (peek turns))))))
              ;; Return the fork's soul, never a state id.
              new-soul-id)))))))

;; Session snapshots (#405)

(defn- snapshot-histories
  "Each durable Activity history that `iterations` name, by its string id, with its
   invocation rows in order."
  [tx-info iterations]
  (into {}
        (for [it
              iterations

              id
              (distinct (keep #(get-in % [:activity :history :id]) (<-blob (:tool_calls it))))

              :let [id-s
                    (str id)

                    history
                    (query-one! tx-info
                                {:select [:*] :from :activity_history :where [:= :id id-s]})]
              :when history]

          [id-s
           {:history history
            :invocations (query! tx-info
                                 {:select [:*]
                                  :from :activity_invocation
                                  :where [:= :history_id id-s]
                                  :order-by [[:sequence :asc]]})}])))

(defn- snapshot-council
  "The Council entries that tree members wrote to tree members, in id order, with their
   pings. A thread entry stays only with its thread root, a reply only with its target."
  [tx-info tree]
  (let [entries
        (query! tx-info
                {:select [:*]
                 :from :council_entry
                 :where [:in :author_sid (vec tree)]
                 :order-by [[:id :asc]]})

        pings
        (group-by
          :entry_id
          (when (seq entries)
            (query! tx-info
                    {:select [:*] :from :council_ping :where [:in :entry_id (mapv :id entries)]})))

        kept
        (reduce (fn [kept e]
                  (if (and (every? #(contains? tree (:recipient_sid %)) (get pings (:id e)))
                           (or (nil? (:thread_id e)) (contains? kept (:thread_id e)))
                           (or (nil? (:reply_to e)) (contains? kept (:reply_to e))))
                    (conj kept (:id e))
                    kept))
                #{}
                entries)]

    {:entries (filterv #(contains? kept (:id %)) entries)
     :pings (into [] (comp (filter (comp kept key)) (mapcat val)) pings)}))

(defn- snapshot-session
  "One session of a snapshot tree as rows. `payload!` moves an attachment payload out of
   its row."
  [tx-info sid tree payload!]
  (let [soul
        (query-one! tx-info {:select [:*] :from :session_soul :where [:= :id sid]})

        state
        (query-one!
          tx-info
          {:select [:*] :from :session_state :where [:= :id (latest-state-id-for tx-info sid)]})

        agent
        (query-one! tx-info {:select [:*] :from :session_agent :where [:= :session_id sid]})

        parent
        (when-let [state-id (:parent_state_id soul)]
          (:session_soul_id (query-one! tx-info
                                        {:select [:session_soul_id]
                                         :from :session_state
                                         :where [:= :id state-id]})))

        turns
        (mapv (fn [turn]
                (update (turn-copy-rows tx-info (:id turn)) :attachments #(mapv payload! %)))
              (db-list-session-turns tx-info sid))]

    {:soul soul
     :parent-id (when (contains? tree parent) parent)
     ;; The prompt cache belongs to the provider account, the workspace to this machine.
     :state (dissoc state :prompt_cache_state :prompt_cache_expires_at :workspace_id)
     :settings (query!
                 tx-info
                 {:select [:setting_id :value] :from :session_setting :where [:= :owner_id sid]})
     :agent
     (when (and agent (contains? tree (:leader_id agent)) (contains? tree (:parent_id agent)))
       agent)
     :turns turns
     :histories (snapshot-histories tx-info (mapcat :iterations turns))}))

(defn db-export-session-tree
  "Read the session `session-id` and its managed children as plain rows for a session
   snapshot (#405), in one transaction. Answers nil for an unknown session.

   Each session holds its soul, its latest state, its explicit settings, its child row,
   its transcript turns and the Activity histories that they name. `:council` holds the
   entries that tree members wrote to tree members. `:blobs` holds each attachment
   payload once, by SHA-256; a payload in external storage is read in. The prompt cache,
   the workspace and storage handles stay out."
  [db-info session-id]
  (when (ds db-info)
    (sqlite-read-tx!
      db-info
      (fn [tx-info]
        (let [root-s (->ref session-id)]
          (when (query-one! tx-info {:select [:id] :from :session_soul :where [:= :id root-s]})
            (let [ids (into [root-s]
                            (map :session_id)
                            (query! tx-info
                                    {:select [:session_id]
                                     :from :session_agent
                                     :where [:= :leader_id root-s]
                                     :order-by [[:created_at :asc] [:session_id :asc]]}))
                  tree (set ids)
                  blobs (volatile! {})
                  payload! (fn [att]
                             (if (attachment-storage/reference-path (:storage_uri att))
                               ;; A reference names a file on this machine and has no
                               ;; bytes to carry (#450): it travels as its path.
                               att
                               (let [^bytes data
                                     (or (attachment-codec/unpack (:bytes att) (:storage_codec att))
                                         (attachment-storage/resolve-bytes (:storage_uri att)))]
                                 (when-not data
                                   (throw (ex-info "An attachment payload is not readable"
                                                   {:type :session/snapshot-incomplete
                                                    :attachment-id (:id att)})))
                                 (let [sha (util/sha256-hex data)]
                                   (vswap! blobs assoc sha data)
                                   (assoc att
                                     :bytes nil
                                     :storage_codec attachment-codec/raw
                                     :storage_uri nil
                                     :bytes_sha256 sha)))))
                  sessions (mapv #(snapshot-session tx-info % tree payload!) ids)]

              {:root-id root-s
               :sessions sessions
               :council (snapshot-council tx-info tree)
               :blobs @blobs})))))))

(defn- import-histories!
  "Insert the snapshot `histories` that `forms` name under the session `soul-id`, with
   fresh ids. Answers `{old-history-id new-history-id}`."
  [tx-info histories soul-id forms]
  (into {}
        (for [old-id
              (distinct (keep #(get-in % [:activity :history :id]) forms))

              :let [{:keys [history invocations]}
                    (get histories (str old-id))]
              :when history
              :let [new-id
                    (str (new-uuid))]]

          (do (execute! tx-info
                        {:insert-into :activity_history
                         :values [(assoc history
                                    :id new-id
                                    :session_soul_id soul-id)]})
              (doseq [batch (partition-all 500 invocations)]
                (execute! tx-info
                          {:insert-into :activity_invocation
                           :values (mapv #(assoc % :history_id new-id) batch)}))
              [old-id new-id]))))

(defn- import-council!
  "Insert the snapshot Council `entries` and `pings` into `group-id` with remapped
   sessions and entries. A ping that waited at export ends as interrupted. Answers
   `{old-entry-id new-entry-id}`."
  [tx-info {:keys [entries pings]} group-id session-ids]
  (let [rename
        (fn [text]
          (reduce-kv (fn [s old new]
                       (str/replace s old new))
                     (str text)
                     session-ids))

        entry-ids
        (reduce (fn [ids e]
                  (execute! tx-info
                            {:insert-into :council_entry
                             :values [(-> (dissoc e :id)
                                          (assoc :group_id group-id
                                                 :author_sid (get session-ids (:author_sid e))
                                                 :source_ref nil
                                                 :thread_id (some->> (:thread_id e)
                                                                     (get ids))
                                                 :reply_to (some->> (:reply_to e)
                                                                    (get ids))
                                                 :idempotency_key (rename (:idempotency_key e))))]})
                  (assoc ids
                    (:id e) (:id (query-one! tx-info
                                             {:select [[[:raw "last_insert_rowid()"] :id]]}))))
                {}
                entries)]

    (doseq [p pings]
      (execute! tx-info
                {:insert-into :council_ping
                 :values [(assoc p
                            :recipient_sid (get session-ids (:recipient_sid p))
                            :group_id group-id
                            :entry_id (get entry-ids (:entry_id p))
                            :state (if (contains? #{"pending" "delivered"} (:state p))
                                     "interrupted"
                                     (:state p))
                            :reply_entry_id (some->> (:reply_entry_id p)
                                                     (get entry-ids)))]}))
    entry-ids))

(defn- import-turn-rows
  "Snapshot turn `rows` with each attachment payload put back from `blobs`."
  [rows blobs]
  (update rows
          :attachments
          (fn [atts]
            (mapv (fn [a]
                    (if (and (nil? (:bytes_sha256 a))
                             (attachment-storage/reference-path (:storage_uri a)))
                      (dissoc a :bytes_sha256)
                      (let [^bytes data (get blobs (:bytes_sha256 a))]
                        (when-not data
                          (throw (ex-info "The snapshot misses an attachment payload"
                                          {:type :session/invalid-snapshot})))
                        (-> (dissoc a :bytes_sha256)
                            (assoc :bytes data
                                   :storage_codec attachment-codec/raw
                                   :storage_uri nil
                                   :compaction_pending (compaction-pending data))))))
                  atts))))

(defn- fit-snapshot-rows
  "The snapshot `sessions` and `council` with each row cut to the `columns` of its table in
   this store, `{table #{column}}`. An older store keeps the columns that a later V1 dropped,
   so its rows carry columns that a fresh store does not have. Attachments keep
   `:bytes_sha256`, which names their payload."
  [{:keys [sessions council]} columns]
  (let [fit
        (fn [table row]
          (some-> row
                  (select-keys (get columns table))))

        fit-all
        (fn [table rows]
          (mapv #(fit table %) rows))

        fit-turn
        (fn [turn]
          (-> turn
              (update :soul #(fit :session_turn_soul %))
              (update :state #(fit :session_turn_state %))
              (update :iterations #(fit-all :session_turn_iteration %))
              (update :attachments
                      (fn [atts]
                        (mapv #(select-keys %
                                            (conj (get columns :session_attachment) :bytes_sha256))
                              atts)))))

        fit-history
        (fn [h]
          (-> h
              (update :history #(fit :activity_history %))
              (update :invocations #(fit-all :activity_invocation %))))]

    {:sessions (mapv (fn [s]
                       (-> s
                           (update :agent #(fit :session_agent %))
                           (update :turns #(mapv fit-turn %))
                           (update :histories #(update-vals (or % {}) fit-history))))
                     sessions)
     :council (-> council
                  (update :entries #(fit-all :council_entry %))
                  (update :pings #(fit-all :council_ping %)))}))

(defn- store-columns
  "The column names of each of `tables` in this store, `{table #{column}}`."
  [tx-info tables]
  (into {}
        (map (fn [table]
               [table
                (into #{}
                      (map (comp keyword :name))
                      (query-sql! tx-info
                                  ["SELECT name FROM pragma_table_info(?)" (name table)]))]))
        tables))

(defn db-import-session-tree!
  "Write a session tree that [[db-export-session-tree]] read, with new ids, in one
   transaction (#405). Answers `{:root new-root-id :sessions {old-id new-id}}`.

   `opts`:
     :owner-id       the owner of the new sessions
     :imported-from  the JSON map that each new session records, with its source id
     :key            a second import with this key answers `{:root id :existing? true}`
     :workspace-for  (fn [tx-info old-session-id] workspace-id) for each session state
     :place!         (fn [tx-info new-root-id]) files the new root in a group or project
     :council-group  (fn [tx-info new-root-id] group-id) for the copied Council entries

   A child that was queued or running becomes failed, and a running turn interrupted, so
   the restored parent can resume the child."
  [db-info {:keys [blobs] :as tree}
   {:keys [owner-id imported-from key workspace-for place! council-group]}]
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [{:keys [sessions council]}
              (fit-snapshot-rows tree
                                 (store-columns
                                   tx-info
                                   [:session_turn_soul :session_turn_state :session_turn_iteration
                                    :session_attachment :session_agent :activity_history
                                    :activity_invocation :council_entry :council_ping]))

              owner
              (or owner-id "local")

              existing
              (when key
                (:id (query-one! tx-info
                                 {:select [:id]
                                  :from :session_soul
                                  :where [:and [:= :owner_id owner]
                                          [:= [:json_extract :imported_from "$.key"] key]]})))]

          (if existing
            {:root existing :existing? true}
            (let [now
                  (now-ms)

                  root-old
                  (:id (:soul (first sessions)))

                  ids
                  (into {}
                        (map (fn [s]
                               [(:id (:soul s)) (str (new-uuid))]))
                        sessions)

                  state-ids
                  (into {}
                        (map (fn [s]
                               [(:id (:soul s)) (str (new-uuid))]))
                        sessions)]

              (doseq [{:keys [soul state settings parent-id atif-imported-model]}
                      sessions

                      :let [old-sid
                            (:id soul)

                            new-sid
                            (get ids old-sid)]]

                (execute! tx-info
                          {:insert-into :session_soul
                           :values [(cond-> {:id new-sid
                                             :channel (:channel soul)
                                             :created_at (:created_at soul)
                                             :claimed_at now
                                             :owner_id owner
                                             :llm_pref_provider (:llm_pref_provider soul)
                                             :llm_pref_model (:llm_pref_model soul)
                                             :goal (:goal soul)
                                             :origin (:origin soul)
                                             :imported_from (->json (cond-> (assoc imported-from
                                                                              "session_id" old-sid)
                                                                      atif-imported-model
                                                                      (assoc "atif_model_name"
                                                                        atif-imported-model)

                                                                      (and key (= old-sid root-old))
                                                                      (assoc "key" key)))}
                                      (:runtime_id soul)
                                      (assoc :runtime_id (:runtime_id soul))

                                      (:runtime_artifact_digest soul)
                                      (assoc :runtime_artifact_digest (:runtime_artifact_digest soul))

                                      parent-id
                                      (assoc :parent_state_id (get state-ids parent-id)))]})
                (execute! tx-info
                          {:insert-into :session_state
                           :values [{:id (get state-ids old-sid)
                                     :session_soul_id new-sid
                                     :parent_state_id nil
                                     :workspace_id (->ref (workspace-for tx-info old-sid))
                                     :title (:title state)
                                     :version 0
                                     :llm_root_provider (:llm_root_provider state)
                                     :llm_root_model (or (:llm_root_model state) "")
                                     :created_at (:created_at soul)}]})
                (when (seq settings)
                  (execute! tx-info
                            {:insert-into :session_setting
                             :values (mapv #(assoc % :owner_id new-sid) settings)})))
              (when place! (place! tx-info (get ids root-old)))
              (let [entry-ids
                    (import-council! tx-info
                                     council
                                     (when council-group (council-group tx-info (get ids root-old)))
                                     ids)

                    turn-ids
                    (into {}
                          (for [{:keys [soul turns histories]}
                                sessions

                                :let [new-sid
                                      (get ids (:id soul))]
                                [idx rows]
                                (map-indexed vector turns)]

                            [(:id (:soul rows))
                             (insert-turn-copy!
                               tx-info
                               (import-turn-rows rows blobs)
                               (get state-ids (:id soul))
                               (inc (long idx))
                               {:now now
                                :notice #(content/notice (str % ":imported")
                                                         "turn_imported"
                                                         "Stopped by a session export.")
                                :copy-histories! #(import-histories! tx-info histories new-sid %)
                                :council-entry-ids entry-ids})]))]

                (doseq [{:keys [soul agent]}
                        sessions

                        :when agent
                        :let [team
                              (:team_id agent)

                              ;; A snapshot from before turn_ids: the turn times of its leader
                              ;; give the turns of each follow-up task.
                              turns
                              (if (contains? agent :turn_ids)
                                (some-> (:turn_ids agent)
                                        <-json)
                                (let [starts (task-starts (some-> (:runs agent)
                                                                  <-json)
                                                          (:resumed_at agent))]
                                  (when (next starts)
                                    (derived-turn-ids (->> sessions
                                                           (filter #(= (:leader_id agent)
                                                                       (:id (:soul %))))
                                                           (mapcat :turns)
                                                           (map (comp (juxt :created_at :id) :soul))
                                                           (sort-by first))
                                                      team
                                                      starts))))

                              turns
                              (mapv #(get turn-ids % %) turns)]]

                  (execute! tx-info
                            {:insert-into :session_agent
                             :values [(assoc agent
                                        :session_id (get ids (:id soul))
                                        :parent_id (get ids (:parent_id agent))
                                        :leader_id (get ids (:leader_id agent))
                                        :team_id (get turn-ids team team)
                                        :turn_ids (when (next turns) (->json turns)))]})
                  ;; A snapshot from before worked_ms: the row gets the time of its ended tasks.
                  (when-not (contains? agent :worked_ms)
                    (execute! tx-info
                              {:update :session_agent
                               :set {:worked_ms
                                     [:raw (migration/column-fill "session_agent" "worked_ms")]}
                               :where [:= :session_id (get ids (:id soul))]}))
                  ;; A snapshot from before started_at: a task started at its hand-off.
                  (when-not (contains? agent :started_at)
                    (execute! tx-info
                              {:update :session_agent
                               :set {:started_at
                                     [:raw (migration/column-fill "session_agent" "started_at")]}
                               :where [:= :session_id (get ids (:id soul))]}))
                  ;; No process runs the task of the snapshot. The fills above read its status
                  ;; as the snapshot had it.
                  (execute! tx-info
                            {:update :session_agent
                             :set {:status "failed"}
                             :where [:and [:= :session_id (get ids (:id soul))]
                                     [:in :status ["queued" "running"]]]}))
                (doseq [leader (distinct (keep #(get ids (:leader_id (:agent %))) sessions))]
                  (refresh-teams! tx-info leader)))
              {:root (get ids root-old) :sessions ids})))))))

(defn- normalize-routing-event
  "THE one adapter between `event_json` (parsed with STRING keys — `<-json`
   never keywordizes) and the INTERNAL svar routing-event shape (keyword keys,
   keyword `:event/type`/`:reason`) that live traces use. DB-loaded events must
   render exactly like live ones; this is svar-telemetry internal shape, it
   never crosses the Python boundary."
  [event]
  (if-not (map? event)
    event
    (let [kv (into {}
                   (map (fn [[k v]]
                          [(if (string? k) (keyword k) k) v]))
                   event)]
      (cond-> kv
        (string? (:event/type kv))
        (assoc :event/type (keyword (:event/type kv)))

        (string? (:reason kv))
        (assoc :reason (keyword (:reason kv)))))))

(defn- row-routing-summary
  [row trace]
  (let [selected
        (cond-> {}
          (:llm_selected_provider row)
          (assoc :provider (->kw-back (:llm_selected_provider row)))

          (:llm_selected_model row)
          (assoc :model (:llm_selected_model row)))

        actual
        (cond-> {}
          (:llm_actual_provider row)
          (assoc :provider (->kw-back (:llm_actual_provider row)))

          (:llm_actual_model row)
          (assoc :model (:llm_actual_model row)))]

    (cond-> {}
      (seq selected)
      (assoc :selected selected)

      (seq actual)
      (assoc :actual actual)

      (some? (:is_llm_fallback row))
      (assoc :fallback? (= 1 (long (:is_llm_fallback row))))

      (seq trace)
      (assoc :trace trace))))

(defn- row->routing-event
  [row]
  (normalize-routing-event
    (or (<-json (:event_json row))
        (cond-> {:event/type (some-> (:event_type row)
                                     keyword)}
          (:provider row)
          (assoc :provider (->kw-back (:provider row)))

          (:model row)
          (assoc :model (:model row))

          (:from_provider row)
          (assoc :from-provider (->kw-back (:from_provider row)))

          (:from_model row)
          (assoc :from-model (:from_model row))

          (:to_provider row)
          (assoc :to-provider (->kw-back (:to_provider row)))

          (:to_model row)
          (assoc :to-model (:to_model row))

          (:status row)
          (assoc :status (:status row))

          (:reason row)
          (assoc :reason (->kw-back (:reason row)))

          (:error row)
          (assoc :error (:error row))

          (:attempt row)
          (assoc :attempt (:attempt row))

          (:delay_ms row)
          (assoc :delay-ms (:delay_ms row))

          (:elapsed_ms row)
          (assoc :elapsed-ms (:elapsed_ms row))

          (:at_ms row)
          (assoc :at-ms (:at_ms row))))))

(defn- routing-events-for-state
  [db-info state-id-s]
  (try (reduce
         (fn [events row]
           (update events (:session_turn_iteration_id row) (fnil conj []) (row->routing-event row)))
         {}
         (query! db-info
                 {:select [:llm_routing_event.*]
                  :from :llm_routing_event
                  :join [:session_turn_iteration
                         [:= :session_turn_iteration.id
                          :llm_routing_event.session_turn_iteration_id]]
                  :where [:= :session_turn_iteration.session_turn_state_id state-id-s]
                  :order-by [[:llm_routing_event.position :asc]]}))
       (catch SQLException _ {})))

(defn- attach-routing
  [iteration routing]
  (if (seq routing)
    (cond-> iteration
      (:selected routing)
      (assoc :llm-selected (:selected routing))

      (:actual routing)
      (assoc :llm-actual (:actual routing))

      (contains? routing :fallback?)
      (assoc :llm-fallback? (:fallback? routing))

      (seq (:trace routing))
      (assoc :llm-routing-trace (vec (:trace routing))))
    iteration))

(defn- row->iteration
  [row]
  ;; DB column is `tool_calls`; the in-memory iteration key stays `:forms`
  ;; (the executed tool-call records the resume/replay path reads).
  (let [forms-vec (<-blob (:tool_calls row))]
    (cond-> {:id (->uuid (:id row))
             :type :iteration
             :position (:position row)
             :status (->kw-back (:status row))
             :created-at (->date (:created_at row))}
      (some? (:code row))
      (assoc :code (:code row))

      (some? forms-vec)
      (assoc :forms (forms-with-code-source forms-vec (:code row)))

      (:council_input row)
      (assoc :council-input (<-blob (:council_input row)))

      (:council_publications row)
      (assoc :council-publications (<-blob (:council_publications row)))

      (:user_input row)
      (assoc :user-input (<-blob (:user_input row)))

      (some? (:request_health row))
      (assoc :request-health (<-blob (:request_health row)))

      (some? (:eval_duration_ms row))
      (assoc :duration-ms (:eval_duration_ms row))

      (some? (:llm_full_duration_ms row))
      (assoc :llm-full-duration-ms (:llm_full_duration_ms row))

      (some? (:llm_thinking row))
      (assoc :thinking (:llm_thinking row))

      (some? (:presentation_content row))
      (assoc :presentation-content (<-blob (:presentation_content row)))

      (some? (:presentation_status row))
      (assoc :presentation-status (->kw-back (:presentation_status row)))

      (some? (:presentation_repair row))
      (assoc :presentation-repair (<-blob (:presentation_repair row)))

      (some? (:llm_assistant_raw row))
      (assoc :assistant-prose (:llm_assistant_raw row))

      (and (nil? (:llm_assistant_raw row)) (not (str/blank? (str (:llm_assistant_prose row)))))
      (assoc :assistant-prose (:llm_assistant_prose row))

      (some? (:finished_at row))
      (assoc :finished-at (->date (:finished_at row)))

      ;; `:provider` / `:model` on the iteration map mirror what actually
      ;; answered (post-fallback). They are aliases of the typed
      ;; `llm_actual_*` columns; consumers that want the router's
      ;; pre-call selection should read `:llm-selected-provider/model`.
      (some? (:llm_actual_provider row))
      (assoc :provider (->kw-back (:llm_actual_provider row)))

      (some? (:llm_actual_model row))
      (assoc :model (:llm_actual_model row))

      (some? (:llm_selected_provider row))
      (assoc :llm-selected-provider (->kw-back (:llm_selected_provider row)))

      (some? (:llm_selected_model row))
      (assoc :llm-selected-model (:llm_selected_model row))

      (some? (:llm_actual_provider row))
      (assoc :llm-actual-provider (->kw-back (:llm_actual_provider row)))

      (some? (:llm_actual_model row))
      (assoc :llm-actual-model (:llm_actual_model row))

      (some? (:is_llm_fallback row))
      (assoc :llm-fallback? (= 1 (long (:is_llm_fallback row))))

      (some? (:is_llm_returned_empty_code row))
      (assoc :returned-empty-code? (= 1 (long (:is_llm_returned_empty_code row))))

      ;; Token / cost columns - ALWAYS present on the read side, with
      ;; sane numeric defaults (0 tokens, $0.00 cost) when the column
      ;; is NULL. Callers can assume `(:input-tokens it)` is a long
      ;; and `(:cost-usd it)` is a double without `or`-padding at
      ;; every use site. The schema CHECK still rejects negative
      ;; values; absent = zero by convention.
      ;; Phase B canonical token shape. `:input-tokens` is TOTAL,
      ;; details (`:input-regular`, `:input-cache-write`,
      ;; `:input-cache-read`) are subsets obeying the invariant
      ;; (regular + write + read = total). `:output-reasoning` is a
      ;; subset of `:output-tokens`.
      true
      (assoc :input-tokens (long (or (:input_tokens row) 0)))

      true
      (assoc :input-regular-tokens (long (or (:input_regular_tokens row) 0)))

      true
      (assoc :input-cache-write-tokens (long (or (:input_cache_write_tokens row) 0)))

      true
      (assoc :input-cache-read-tokens (long (or (:input_cache_read_tokens row) 0)))

      (some? (:prompt_cache_reusable_tokens row))
      (assoc :prompt-cache-reusable-tokens (long (:prompt_cache_reusable_tokens row)))

      (some? (:prompt_cache_continuity row))
      (assoc :prompt-cache-continuity (keyword (:prompt_cache_continuity row)))

      true
      (assoc :output-tokens (long (or (:output_tokens row) 0)))

      true
      (assoc :output-reasoning-tokens (long (or (:output_reasoning_tokens row) 0)))

      true
      (assoc :cost-usd (double (or (:cost_usd row) 0.0))))))

(defn- iterations-for-state-id
  "Iteration views for one concrete `session_turn_state.id`, position-ordered."
  [db-info state-id-s]
  (let [rows
        (query! db-info
                {:select [:*]
                 :from :session_turn_iteration
                 :where [:= :session_turn_state_id state-id-s]
                 :order-by [[:position :asc]]})

        traces
        (when (seq rows) (routing-events-for-state db-info state-id-s))]

    (with-request-roots db-info
                        (with-activity-pages db-info
                                            (mapv (fn [row]
                                                    (let [trace
                                                          (get traces (:id row) [])

                                                          routing
                                                          (row-routing-summary row trace)]

                                                      (attach-routing (row->iteration row)
                                                                      routing)))
                                                  rows)))))

(defn db-list-session-turn-iterations
  "List the latest state's iterations for canonical turn soul `session-turn-id`."
  [db-info session-turn-id]
  (if (and (ds db-info) session-turn-id)
    (if-let [state (latest-session-turn-state db-info (->ref session-turn-id))]
      (iterations-for-state-id db-info (:id state))
      [])
    []))

(defn db-list-session-turns-iterations
  "Batch latest-state iteration views, keyed by string turn ID.

  Nil IDs are ignored and duplicates are read once. Missing or empty turns map
  to empty vectors. Iteration order and routing match the single-turn reader;
  at most two SQL reads are needed regardless of the number of requested turns.

  `opts` `:request-health? false` leaves out `:request-health`. A transcript does not
  show it, and its decode was half the cost of mapping the rows.
  `:activity? false` leaves out the separate Activity history read.
  `:usage-only? true` reads only counters, tool calls, and routing."
  ([db-info session-turn-ids] (db-list-session-turns-iterations db-info session-turn-ids nil))
  ([db-info session-turn-ids {:keys [request-health? activity? usage-only?]
                              :or {request-health? true activity? true}}]
   (let [ids (into [] (comp (keep ->ref) (distinct)) session-turn-ids)]
     (if (and (ds db-info) (seq ids))
       (let [where-sql (str " WHERE s.session_turn_soul_id IN ("
                            (str/join "," (repeat (count ids) "?"))
                            ") AND s.version = (SELECT MAX(latest.version) "
                            "FROM session_turn_state latest "
                            "WHERE latest.session_turn_soul_id = s.session_turn_soul_id)")
             rows (query-sql! db-info
                              (into [(str
                                       "SELECT "
                                       (if usage-only?
                                         (str "i.id, i.position, i.status, i.tool_calls, "
                                              "i.input_tokens, i.input_cache_write_tokens, i.input_cache_read_tokens, "
                                              "i.output_tokens, i.output_reasoning_tokens, i.cost_usd, "
                                              "i.llm_selected_provider, i.llm_selected_model, "
                                              "i.llm_actual_provider, i.llm_actual_model, i.is_llm_fallback")
                                         "i.*")
                                       ", s.session_turn_soul_id AS turn_id "
                                       "FROM session_turn_iteration i "
                                       "JOIN session_turn_state s ON s.id = i.session_turn_state_id"
                                       where-sql
                                       " ORDER BY i.position ASC")]
                                    ids))
             traces
             (when (seq rows)
               (try (reduce
                      (fn [events row]
                        (update events
                                (:session_turn_iteration_id row)
                                (fnil conj [])
                                (row->routing-event row)))
                      {}
                      (query-sql!
                        db-info
                        (into
                          [(str
                             "SELECT e.* FROM llm_routing_event e "
                             "JOIN session_turn_iteration i ON i.id = e.session_turn_iteration_id "
                             "JOIN session_turn_state s ON s.id = i.session_turn_state_id"
                             where-sql
                             " ORDER BY e.position ASC")]
                          ids)))
                    (catch SQLException _ {})))]

         (reduce (fn [result [row iteration]]
                   (update result (:turn_id row) conj iteration))
                 (zipmap ids (repeat []))
                 (map vector
                      rows
                      (with-request-roots
                        db-info
                        (cond->> (mapv (fn [row]
                                         (attach-routing (row->iteration (cond-> row
                                                                           (not request-health?)
                                                                           (dissoc :request_health)))
                                                         (row-routing-summary row
                                                                              (get traces (:id row) []))))
                                       rows)
                          activity? (with-activity-pages db-info))))))
       {}))))

(def ^:private iteration-read-batch-size
  "Bound SQL parameters while selecting history before materializing payloads."
  500)

(defn db-list-session-turns-iterations-meta
  "Byte-free latest-state iteration metadata, keyed by string turn ID.

   Read identity, position, status, creation time, actual provider/model and replay revision.
   A SQL-only slash-prefix check marks local-command candidates for exact tag verification.
   Never return code or select/thaw forms, thinking, council data or attachments. Nil
   IDs are ignored, duplicates read once, and missing/empty turns map to [].
   Queries bind at most 500 turn IDs each; rows remain position-ordered per turn."
  [db-info session-turn-ids]
  (let [ids (into [] (comp (keep ->ref) (distinct)) session-turn-ids)]
    (if (and (ds db-info) (seq ids))
      (reduce (fn [result batch]
                (reduce (fn [result row]
                          (update result
                                  (:turn_id row)
                                  conj
                                  (cond-> {:id (->uuid (:id row))
                                           :position (:position row)
                                           :status (->kw-back (:status row))
                                           :created-at (->date (:created_at row))
                                            :replay-revision (:replay_revision row)
                                           :local-command-candidate?
                                           (= 1 (long (or (:local_command_candidate row) 0)))}
                                    (some? (:llm_actual_provider row))
                                    (assoc :provider (->kw-back (:llm_actual_provider row)))

                                    (some? (:llm_actual_model row))
                                    (assoc :model (:llm_actual_model row)))))
                        result
                        (query-sql!
                          db-info
                          (into [(str "SELECT i.id, i.position, i.status, i.created_at, "
                                      "i.llm_actual_provider, i.llm_actual_model, "
                                      "CASE WHEN i.llm_actual_provider IS NULL AND "
                                      "ltrim(i.code, char(9)||char(10)||char(13)||' ') LIKE '/%' "
                                      "THEN 1 ELSE 0 END AS local_command_candidate, "
                                      "s.session_turn_soul_id AS turn_id, "
                                      "COALESCE(r.revision, (SELECT revision FROM session_turn_replay_revision WHERE id = -1)) AS replay_revision "
                                      "FROM session_turn_iteration i "
                                      "JOIN session_turn_state s ON s.id = i.session_turn_state_id "
                                      "LEFT JOIN session_turn_replay_revision r ON r.turn_state_id = s.id "
                                      "WHERE s.session_turn_soul_id IN ("
                                      (str/join "," (repeat (count batch) "?"))
                                      ") AND s.version = (SELECT MAX(latest.version) "
                                      "FROM session_turn_state latest "
                                      "WHERE latest.session_turn_soul_id = s.session_turn_soul_id) "
                                      "ORDER BY i.position ASC")]
                                batch))))
              (zipmap ids (repeat []))
              (partition-all iteration-read-batch-size ids))
      {})))

(defn db-list-session-turns-council-inputs
  "Read only the saved Council input from the latest iterations of these turns."
  [db-info session-turn-ids position]
  (let [ids (into [] (comp (keep ->ref) (distinct)) session-turn-ids)]
    (when (ds db-info)
      (reduce (fn [result batch]
                (reduce (fn [m row]
                          (update m (:turn_id row) (fnil conj [])
                                  {:position (:position row)
                                   :council-input (<-blob (:council_input row))}))
                        result
                        (query! db-info
                                {:select [:i.position :i.council_input [:s.session_turn_soul_id :turn_id]]
                                 :from [[:session_turn_iteration :i]]
                                 :join [[:session_turn_state :s] [:= :s.id :i.session_turn_state_id]]
                                 :where (cond-> [:and [:in :s.session_turn_soul_id (vec batch)]
                                                 [:is-not :i.council_input nil]
                                                 [:= :s.version {:select [[[:max :latest.version]]]
                                                                  :from [[:session_turn_state :latest]]
                                                                  :where [:= :latest.session_turn_soul_id
                                                                          :s.session_turn_soul_id]}]]
                                          position (conj [:= :i.position position]))
                                 :order-by [:i.position]})))
              {}
              (partition-all iteration-read-batch-size ids)))))

(defn db-list-iterations
  "Load only the explicitly selected iteration payloads, keyed by string ID.

   Exact IDs may address previous retry states. Nil, duplicate and missing IDs
   add no rows; nil datasource returns {}. Payloads use the canonical iteration
   decoder, without fetching attachment bytes or routing-event history. Each
   query binds at most 500 IDs. Select metadata before calling this reader.
   `:activity? false` leaves out the separate Activity history read."
  ([db-info iteration-ids] (db-list-iterations db-info iteration-ids nil))
  ([db-info iteration-ids {:keys [activity? request-health?] :or {activity? true request-health? true}}]
   (let [ids (into [] (comp (keep ->ref) (distinct)) iteration-ids)]
     (if (and (ds db-info) (seq ids))
       (let [by-id (reduce (fn [result batch]
                             (reduce
                               (fn [result row]
                                 (assoc result (:id row) (row->iteration (cond-> row
                                                                           (not request-health?)
                                                                           (dissoc :request_health)))))
                               result
                               (query-sql!
                                 db-info
                                 (into [(str
                                          "SELECT i.* FROM session_turn_iteration i WHERE i.id IN ("
                                          (str/join "," (repeat (count batch) "?"))
                                          ")")]
                                       batch))))
                           {}
                           (partition-all iteration-read-batch-size ids))]
         (zipmap (keys by-id)
                 (with-request-roots db-info
                                     (cond->> (vals by-id)
                                       activity?
                                       (with-activity-pages db-info)))))
       {}))))

(defn db-latest-turn-request-usage
  "Last positive-input request in the turn's latest state, or nil.

   Reads only position and input tokens; iteration payloads and routing traces
   are intentionally excluded. Retried states never contribute old usage."
  [db-info session-turn-id]
  (when (and (ds db-info) session-turn-id)
    (let [turn-id
          (->ref session-turn-id)

          row
          (first
            (query-sql!
              db-info
              [(str "SELECT i.position, i.input_tokens FROM session_turn_iteration AS i "
                    "INNER JOIN session_turn_state AS s ON s.id = i.session_turn_state_id "
                    "WHERE s.session_turn_soul_id = ? AND s.version = "
                    "(SELECT MAX(version) FROM session_turn_state WHERE session_turn_soul_id = ?) "
                    "AND i.input_tokens > 0 ORDER BY i.position DESC LIMIT 1") turn-id turn-id]))]

      (when row {:position (:position row) :input-tokens (long (:input_tokens row))}))))

(def ^:private previous-request-usage-sql
  ;; Walk the state chain from the newest state and stop at the first state with a hit.
  ;; Each step reads only index rows of one state. A plain join lets SQLite scan every
  ;; iteration row.
  (str "WITH RECURSIVE walk(next_state_id, hit) AS ( "
       "  SELECT (SELECT id FROM session_state WHERE session_soul_id = ? ORDER BY version DESC LIMIT 1), NULL "
       "  UNION ALL "
       "  SELECT ss.parent_state_id, "
       "    (SELECT i.rowid FROM session_turn_soul q "
       "     CROSS JOIN session_turn_iteration i ON i.rowid = ( "
       "       SELECT j.rowid FROM session_turn_iteration j "
       "       WHERE j.session_turn_state_id = ( "
       "         SELECT t.id FROM session_turn_state t WHERE t.session_turn_soul_id = q.id ORDER BY t.version DESC LIMIT 1) "
       "       AND j.input_tokens > 0 ORDER BY j.position DESC LIMIT 1) "
       "     WHERE q.session_state_id = ss.id AND q.id <> ? "
       "     ORDER BY q.position DESC LIMIT 1) "
       "  FROM walk w CROSS JOIN session_state ss ON ss.id = w.next_state_id "
       "  WHERE w.hit IS NULL) "
       "SELECT q.id, q.position, i.position AS iteration, i.input_tokens "
       "FROM walk w CROSS JOIN session_turn_iteration i ON i.rowid = w.hit "
       "CROSS JOIN session_turn_state s ON s.id = i.session_turn_state_id "
       "CROSS JOIN session_turn_soul q ON q.id = s.session_turn_soul_id "
       "WHERE w.hit IS NOT NULL "))

(defn db-previous-session-request-usage
  "Find the newest positive input count in the latest turn states of the active chain."
  [db-info session-id current-turn-id]
  (when (and (ds db-info) session-id)
    (let [sid (->ref session-id)]
      (when-let [row
                 (first (query-sql! db-info [previous-request-usage-sql sid (str current-turn-id)]))]
        {:last-request-tokens (long (:input_tokens row))
         :last-request-turn-id (->uuid (:id row))
         :last-request-turn-position (:position row)
         :last-request-iteration (:iteration row)}))))

(defn db-latest-turn-prose
  "The newest nonblank assistant prose in the latest state of turn `session-turn-id`, or nil.
   Reads one text column of one row, so a team row does not load the whole turn. The writer
   trims prose, so a blank one is empty."
  [db-info session-turn-id]
  (when (and (ds db-info) session-turn-id)
    (let [turn-id (->ref session-turn-id)]
      (:llm_assistant_prose
        (first (query-sql!
                 db-info
                 [(str
                    "SELECT i.llm_assistant_prose FROM session_turn_iteration AS i "
                    "INNER JOIN session_turn_state AS s ON s.id = i.session_turn_state_id "
                    "WHERE s.session_turn_soul_id = ? AND s.version = "
                    "(SELECT MAX(version) FROM session_turn_state WHERE session_turn_soul_id = ?) "
                    "AND i.llm_assistant_prose <> '' ORDER BY i.position DESC LIMIT 1") turn-id
                  turn-id]))))))

(defn db-latest-session-notes
  [db-info earliest-by-session]
  (when (and (ds db-info) (seq earliest-by-session))
    (into {}
          (keep (fn [{:keys [sid prose]}] (when prose [sid prose])))
          (query-sql!
            db-info
            [(str "WITH RECURSIVE chain(sid, since, id, parent_id, depth) AS ("
                  "SELECT wanted.key, wanted.value, s.id, s.parent_state_id, 0 "
                  "FROM json_each(?) wanted JOIN session_state s ON s.id = ("
                  "SELECT id FROM session_state WHERE session_soul_id = wanted.key ORDER BY version DESC LIMIT 1) "
                  "UNION ALL SELECT c.sid, c.since, s.id, s.parent_state_id, c.depth + 1 "
                  "FROM chain c JOIN session_state s ON s.id = c.parent_id), "
                  "latest AS (SELECT c.sid, q.id, ROW_NUMBER() OVER (PARTITION BY c.sid "
                  "ORDER BY c.depth, q.position DESC, q.created_at DESC) AS rank "
                  "FROM chain c JOIN session_turn_soul q ON q.session_state_id = c.id "
                  "WHERE q.created_at >= c.since AND EXISTS (SELECT 1 FROM session_turn_state s "
                  "WHERE s.session_turn_soul_id = q.id)) "
                  "SELECT sid, (SELECT i.llm_assistant_prose FROM session_turn_iteration i "
                  "WHERE i.session_turn_state_id = (SELECT s.id FROM session_turn_state s "
                  "WHERE s.session_turn_soul_id = latest.id ORDER BY s.version DESC LIMIT 1) "
                  "AND i.llm_assistant_prose <> '' ORDER BY i.position DESC LIMIT 1) AS prose "
                  "FROM latest WHERE rank = 1")
             (wire/json-str earliest-by-session)]))))

(defn db-turn-published-after
  "True when an iteration after `position` in the latest state of turn `session-turn-id` published
   a Council message. Reads at most one row and no iteration payload. The writer stores no column
   for an iteration without a publication."
  [db-info session-turn-id position]
  (boolean
    (when (and (ds db-info) session-turn-id)
      (let [turn-id (->ref session-turn-id)]
        (seq (query-sql!
               db-info
               [(str "SELECT 1 FROM session_turn_iteration AS i "
                     "INNER JOIN session_turn_state AS s ON s.id = i.session_turn_state_id "
                     "WHERE s.session_turn_soul_id = ? AND s.version = "
                     "(SELECT MAX(version) FROM session_turn_state WHERE session_turn_soul_id = ?) "
                     "AND i.council_publications IS NOT NULL AND i.position > ? LIMIT 1") turn-id
                turn-id (long position)]))))))

;; `db-list-iteration-vars`, `db-latest-var-registry`, `db-var-history*`,
;; `db-store-dependency!`, `db-list-dependencies`, `db-restore-blocks`,
;; and `latest-visible-definition-rows` were retired together with the
;; `definition_*` sidecar tables.
;; Executed tool-call records live on `session_turn_iteration.tool_calls`;
;; cross-turn references flow through `:session/facts` and `introspect-iter` /
;; `introspect-turn` (DB reads against that BLOB).

(defn db-turn-history
  "Per-turn history rows with canonical typed `:content`."
  [db-info session-id]
  (let [turns (db-list-session-turns db-info session-id)]
    (mapv (fn [idx turn]
            (let [turn-ref (:id turn)
                  iteration-count (count (db-list-session-turn-iterations db-info turn-ref))]

              (cond-> {:turn-pos idx
                       :session-turn-id (:id turn)
                       :created-at (:created-at turn)
                       :user-request (:user-request turn)
                       :status (:status turn)
                       :iteration-count iteration-count}
                (seq (:content turn))
                (assoc :content (:content turn)))))
          (range)
          turns)))

;; Extension aggregate sidecars

(defn- extension-aggregate-sql-row
  [opts id now]
  (let [row {:id id
             :extension_id (str (:extension-id opts))
             :aggregate_key (aggregate-json/encode (:aggregate-key opts))
             :kind (aggregate-json/encode (:kind opts))
             :index_data (->json (:index-data opts))
             :content (if (= aggregate-json/python-state-kind (->kw (:kind opts)))
                        (aggregate-json/encode (:content opts))
                        (->blob (:content opts)))
             :session_soul_id (some-> (:session-soul-id opts)
                                      ->ref)
             :session_state_id (some-> (:session-state-id opts)
                                       ->ref)
             :session_turn_state_id (some-> (:session-turn-state-id opts)
                                            ->ref)
             :session_turn_iteration_id (some-> (:iteration-id opts)
                                                ->ref)
             :session_turn_iteration_block_index (:iteration-form-index opts)
             :session_turn_iteration_block_id (some-> (:iteration-block-id opts)
                                                      str)
             :created_at now
             :updated_at now}]
    (when (str/blank? (:extension_id row))
      (throw (ex-info "extension aggregate requires extension-id"
                      {:type :extension-aggregate/missing-required :key :extension-id})))
    (when (nil? (:aggregate-key opts))
      (throw (ex-info "extension aggregate requires aggregate-key"
                      {:type :extension-aggregate/missing-required :key :aggregate-key})))
    (when (nil? (:kind opts))
      (throw (ex-info "extension aggregate requires kind"
                      {:type :extension-aggregate/missing-required :key :kind})))
    (when (and (or (:session_turn_iteration_block_index row) (:session_turn_iteration_block_id row))
               (nil? (:session_turn_iteration_id row)))
      (throw (ex-info "extension aggregate block scope requires iteration-id"
                      {:type :extension-aggregate/block-without-iteration})))
    row))

(defn- row->extension-aggregate
  [row]
  (when row
    (let [scope
          (cond-> {}
            (:session_soul_id row)
            (assoc :session-soul-id (:session_soul_id row))

            (:session_state_id row)
            (assoc :session-state-id (:session_state_id row))

            (:session_turn_state_id row)
            (assoc :session-turn-state-id (:session_turn_state_id row))

            (:session_turn_iteration_id row)
            (assoc :iteration-id (:session_turn_iteration_id row))

            (:session_turn_iteration_block_index row)
            (assoc :iteration-form-index (:session_turn_iteration_block_index row))

            (:session_turn_iteration_block_id row)
            (assoc :iteration-block-id (:session_turn_iteration_block_id row)))

          aggregate-key
          (aggregate-json/decode (:aggregate_key row))

          kind
          (aggregate-json/decode (:kind row))]

      {:id (:id row)
       :extension-id (:extension_id row)
       :aggregate-key aggregate-key
       :key aggregate-key
       :kind kind
       :scope scope
       :index-data (<-json (:index_data row))
       :content (if (= aggregate-json/python-state-kind kind)
                  (aggregate-json/decode (:content row))
                  (<-blob (:content row)))
       :created-at (->date (:created_at row))
       :updated-at (->date (:updated_at row))})))

(defn- extension-aggregate-clauses
  [opts]
  (cond-> []
    (:id opts)
    (conj [:= :id (->ref (:id opts))])

    (:extension-id opts)
    (conj [:= :extension_id (str (:extension-id opts))])

    (contains? opts :aggregate-key)
    (conj [:= :aggregate_key (aggregate-json/encode (:aggregate-key opts))])

    (contains? opts :kind)
    (conj [:= :kind (aggregate-json/encode (:kind opts))])

    (:session-soul-id opts)
    (conj [:= :session_soul_id (->ref (:session-soul-id opts))])

    (:session-state-id opts)
    (conj [:= :session_state_id (->ref (:session-state-id opts))])

    (:session-turn-state-id opts)
    (conj [:= :session_turn_state_id (->ref (:session-turn-state-id opts))])

    (:iteration-id opts)
    (conj [:= :session_turn_iteration_id (->ref (:iteration-id opts))])

    (contains? opts :iteration-form-index)
    (conj [:= :session_turn_iteration_block_index (:iteration-form-index opts)])

    (:iteration-block-id opts)
    (conj [:= :session_turn_iteration_block_id (str (:iteration-block-id opts))])

    ;; index_data JSON field filtering.
    ;; :index-data in a query is a map of {field-key expected-value} pairs.
    ;; Each pair becomes a json_extract WHERE clause. This lets extensions
    ;; run structured queries over their index sidecar without custom tables.
    ;; Example: (extension-list-aggregates env {:kind :graph/edge :index-data {:source "core/run"}})
    (and (map? (:index-data opts)) (seq (:index-data opts)))
    (into (for [[k v] (:index-data opts)]
            [:= [:json_extract :index_data (str "$.\"" (name k) "\"")] (str v)]))))

(defn- extension-aggregate-select
  [opts]
  (let [clauses (extension-aggregate-clauses opts)]
    (cond-> {:select [:*]
             :from :extension_aggregate
             :order-by [[:updated_at :desc] [:created_at :desc]]}
      (seq clauses)
      (assoc :where (into [:and] clauses))

      (pos-int? (:limit opts))
      (assoc :limit (:limit opts))

      (nat-int? (:offset opts))
      (assoc :offset (:offset opts)))))

(defn db-create-extension-aggregate!
  [db-info opts]
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [id
              (new-id)

              now
              (now-ms)]

          (execute! tx-info
                    {:insert-into :extension_aggregate
                     :values [(extension-aggregate-sql-row opts id now)]})
          (row->extension-aggregate
            (query-one! tx-info {:select [:*] :from :extension_aggregate :where [:= :id id]})))))))

(defn db-put-extension-aggregate!
  [db-info opts]
  (when (ds db-info)
    (sqlite-write-tx!
      db-info
      (fn [tx-info]
        (let [id
              (new-id)

              now
              (now-ms)

              row
              (extension-aggregate-sql-row opts id now)]

          (execute! tx-info
                    {:insert-into :extension_aggregate
                     :values [row]
                     :on-conflict [:extension_id :aggregate_key :kind :scope_key]
                     :do-update-set
                     {:index_data (:index_data row)
                      :content (:content row)
                      :session_soul_id (:session_soul_id row)
                      :session_state_id (:session_state_id row)
                      :session_turn_state_id (:session_turn_state_id row)
                      :session_turn_iteration_id (:session_turn_iteration_id row)
                      :session_turn_iteration_block_index (:session_turn_iteration_block_index row)
                      :session_turn_iteration_block_id (:session_turn_iteration_block_id row)
                      :updated_at now}})
          (row->extension-aggregate
            (query-one! tx-info
                        {:select [:*]
                         :from :extension_aggregate
                         :where [:and [:= :extension_id (:extension_id row)]
                                 [:= :aggregate_key (:aggregate_key row)] [:= :kind (:kind row)]
                                 (if (:session_soul_id row)
                                   [:= :session_soul_id (:session_soul_id row)]
                                   [:is :session_soul_id nil])
                                 (if (:session_state_id row)
                                   [:= :session_state_id (:session_state_id row)]
                                   [:is :session_state_id nil])
                                 (if (:session_turn_state_id row)
                                   [:= :session_turn_state_id (:session_turn_state_id row)]
                                   [:is :session_turn_state_id nil])
                                 (if (:session_turn_iteration_id row)
                                   [:= :session_turn_iteration_id (:session_turn_iteration_id row)]
                                   [:is :session_turn_iteration_id nil])
                                 (if (:session_turn_iteration_block_index row)
                                   [:= :session_turn_iteration_block_index
                                    (:session_turn_iteration_block_index row)]
                                   [:is :session_turn_iteration_block_index nil])
                                 (if (:session_turn_iteration_block_id row)
                                   [:= :session_turn_iteration_block_id
                                    (:session_turn_iteration_block_id row)]
                                   [:is :session_turn_iteration_block_id nil])]})))))))

(defn db-get-extension-aggregate
  [db-info opts]
  (when (ds db-info)
    (row->extension-aggregate (query-one! db-info
                                          (assoc (extension-aggregate-select opts) :limit 1)))))

(defn db-list-extension-aggregates
  [db-info opts]
  (if (ds db-info)
    (mapv row->extension-aggregate
          (query! db-info
                  (extension-aggregate-select (cond-> opts
                                                (not (:limit opts))
                                                (assoc :limit 100)))))
    []))

(defn db-delete-extension-aggregates!
  [db-info opts]
  (when (ds db-info)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (let [clauses
                              (extension-aggregate-clauses opts)

                              result
                              (jdbc/execute! (ds tx-info)
                                             (sql/format (cond-> {:delete-from :extension_aggregate}
                                                           (seq clauses)
                                                           (assoc :where (into [:and] clauses)))))]

                          (or (:next.jdbc/update-count (first result)) 0))))))

(defn- delete-shell-catalog-rows!
  "Delete inspected rows that have not changed or gained a sink."
  [tx rows]
  (let [stale (remove shell-log/active? rows)]
    (if (seq stale)
      (let [values (str/join "," (repeat (count stale) "(?, ?)"))
            sql (str "WITH stale(id, updated_at) AS (VALUES "
                     values
                     ") "
                     "DELETE FROM extension_aggregate WHERE id IN (SELECT id FROM stale) "
                     "AND (id, updated_at) IN (SELECT id, updated_at FROM stale)")]

        (:next.jdbc/update-count
          (first (query-sql! tx (into [sql] (mapcat (juxt :id :updated_at)) stale)))))
      0)))

(defn- prune-shell-catalog-batch!
  "Walk one keyset page of shell rows. Delete only the version we inspected."
  [db [after-ms after-rowid] before-ms limit]
  (let
    [batch
     (query-sql!
       db
       ["SELECT id, rowid, updated_at, session_soul_id, aggregate_key,
                           CASE WHEN json_valid(index_data) THEN index_data ->> '$.log_path' END AS log_path,
                           CASE WHEN json_valid(index_data) THEN index_data ->> '$.owner_pid' END AS owner_pid,
                           CASE WHEN json_valid(index_data) THEN index_data ->> '$.ended_at' END AS ended_at
                         FROM extension_aggregate
                         WHERE extension_id = ? AND kind = ?
                           AND (updated_at, rowid) > (?, ?) AND updated_at <= ?
                         ORDER BY updated_at, rowid LIMIT ?"
        shell-log/index-extension-id (aggregate-json/encode shell-log/index-kind) after-ms
        after-rowid before-ms limit])]
    (when (seq batch)
      (let [date-dirs (vec (paths/log-date-dirs))
            orphaned (into []
                           (comp (map #(update % :aggregate_key aggregate-json/decode))
                                 (filter #(shell-log/orphaned? date-dirs %)))
                           batch)
            deleted
            (if (seq orphaned) (sqlite-write-tx! db #(delete-shell-catalog-rows! % orphaned)) 0)]

        {:deleted deleted
         :next (when (= limit (count batch)) ((juxt :updated_at :rowid) (peek batch)))}))))

(def ^:private prune-idle-ms (* 60 60 1000))

(defn- queue-store-prune!
  "Run one pass at a time. Yield between batches and wait an hour between walks."
  [^HikariDataSource pool file]
  (let [db
        {:datasource pool}

        task-id
        (prune-task-id pool)

        open?
        #(not (.isClosed pool))]

    (letfn
      [(queue! [delay-ms walk]
         (locking pool
           (when (open?) (janitor/submit! {:id task-id :delay-ms delay-ms :run #(pass! walk)}))))
       (pass! [walk]
         (when (open?)
           (let [{:keys [cutoff cursor freed?] :or {cursor [Long/MIN_VALUE Long/MIN_VALUE]}}
                 walk

                 now
                 (now-ms)]

             (try (let [checkpoints
                        (prune-prompt-cache-batch! db now 16)

                        catalog
                        (when cursor (prune-shell-catalog-batch! db cursor (or cutoff now) 256))

                        {:keys [deleted next]}
                        catalog

                        more?
                        (or (some? checkpoints) next)

                        freed?
                        (or freed? (some? checkpoints) (pos? (long (or deleted 0))))]

                    (if more?
                      (queue! 1000 {:cutoff (or cutoff now) :cursor next :freed? freed?})
                      (do (when freed? (maintenance/vacuum-async! pool file {:open? open?}))
                          (queue! prune-idle-ms nil)))
                    (when (or checkpoints (pos? (long (or deleted 0))))
                      {:checkpoints checkpoints :shell-logs deleted}))
                  (catch Exception e (queue! prune-idle-ms walk) (throw e))))))]
      (queue! 10000 nil))))

(defn db-swap-extension-aggregate!
  [db-info opts f args]
  (when (ds db-info)
    (sqlite-write-tx! db-info
                      (fn [tx-info]
                        (let [current
                              (db-get-extension-aggregate tx-info opts)

                              next-content
                              (apply f (:content current) args)]

                          (db-put-extension-aggregate! tx-info
                                                       (assoc opts
                                                         :index-data (or (:index-data opts)
                                                                         (:index-data current))
                                                         :content next-content)))))))

;; CTX snapshots (per-turn :session/* state)

(defn db-load-latest-ctx
  "Load the CTX snapshot (JSON BLOB) from the latest session_turn_state
   that has a non-NULL ctx column, scoped to this session_state. Returns
   the decoded CTX map or nil when the session has no persisted CTX yet.
   STRING-KEYED: ctx blobs are frozen string-keyed (strings-only end to end).

   This is the resume path: on a new turn, the loop reads this back into
   the ctx-atom so the model picks up where (done …) left off. The cursor
   is intentionally NOT restored — it's iter-local and gets stamped fresh
   by the renderer."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [state-ids (session-state-chain db-info session-id)]
      (when (seq state-ids)
        (when-let [row (first (query! db-info
                                      {:select [:qts.ctx]
                                       :from [[:session_turn_state :qts]]
                                       :join [[:session_turn_soul :qs]
                                              [:= :qs.id :qts.session_turn_soul_id]]
                                       :where [:and [:in :qs.session_state_id state-ids]
                                               [:<> :qts.ctx nil]]
                                       :order-by [[:qs.position :desc] [:qts.version :desc]]
                                       :limit 1}))]
          (<-blob (:ctx row)))))))

;; Loading
;;
;; This ns is the persistence facade's SQLite backend; the facade loads it on the
;; first real DB op (see the `sqlite` delay in
;; `com.blockether.vis.internal.persistance.core`), so commands that never touch
;; the DB skip its ~480 ms of class loading on a cold JVM.
(defn db-load-ctx-history
  "Return a sorted-by-turn vec of `[turn-n ctx-map]` pairs for the session.
   Each ctx-map is the JSON-decoded `:session/turn_state.ctx` for the
   latest version of that turn. Used by introspect-* verbs to reach
   archived entries and replay any past turn snapshot through the engine's
   pure-fn introspect-spec / -task / -fact / -archived / -ctx-at helpers.

   The session_state chain is honoured (forks see ancestor snapshots
   ordered by parent_state -> child_state and then by turn position)."
  [db-info session-id]
  (when (and (ds db-info) session-id)
    (let [state-ids (session-state-chain db-info session-id)]
      (when (seq state-ids)
        (vec (for [row (query! db-info
                               {:select [:qs.position [:qts.ctx :ctx]]
                                :from [[:session_turn_state :qts]]
                                :join [[:session_turn_soul :qs]
                                       [:= :qs.id :qts.session_turn_soul_id]]
                                :where [:and [:in :qs.session_state_id state-ids] [:<> :qts.ctx nil]
                                        [:= :qts.version
                                         {:select [[[:max :version]]]
                                          :from [[:session_turn_state :qts2]]
                                          :where [:= :qts2.session_turn_soul_id
                                                  :qts.session_turn_soul_id]}]]
                                :order-by [[:qs.position :asc]]})
                   :let [decoded (<-blob (:ctx row))]
                   :when (some? decoded)]

               [(long (:position row)) decoded]))))))

(defn- fts5-quote [value] (str "\"" (str/replace (str value) "\"" "\"\"") "\""))

(declare render-search-query)

(defn- render-search-join
  [operator nodes]
  (when-not (seq nodes)
    (throw (ex-info "search boolean node needs at least one child" {:operator operator})))
  (str "(" (str/join (str " " operator " ") (map render-search-query nodes)) ")"))

(defn- render-search-query
  "Render the backend-neutral search DSL as a safely quoted FTS5 expression."
  [query]
  (cond (string? query) (let [terms (remove str/blank? (str/split (str/trim query) #"\s+"))]
                          (when-not (seq terms)
                            (throw (ex-info "search query must contain text" {:query query})))
                          (if (= 1 (count terms))
                            (fts5-quote (first terms))
                            (str "(" (str/join " AND " (map fts5-quote terms)) ")")))
        (map? query)
        (let [{:keys [term phrase prefix all any near]} query]
          (cond (contains? query :term) (fts5-quote term)
                (contains? query :phrase) (fts5-quote phrase)
                (contains? query :prefix) (str (fts5-quote prefix) "*")
                (contains? query :near)
                (let [{:keys [terms within]} near]
                  (when-not (seq terms) (throw (ex-info "search :near needs terms" {:query query})))
                  (str "NEAR(" (str/join " " (map fts5-quote terms)) ", " (long within) ")"))
                (contains? query :any) (render-search-join "OR" any)
                (contains? query :all) (let [negative? #(and (map? %) (contains? % :not))
                                             positive (remove negative? all)
                                             negative (map :not (filter negative? all))]

                                         (when-not (seq positive)
                                           (throw (ex-info "search :all needs a positive child"
                                                           {:query query})))
                                         (reduce #(str %1 " NOT " (render-search-query %2))
                                                 (render-search-join "AND" positive)
                                                 negative))
                (contains? query :not) (throw (ex-info "search :not must be a child of :all"
                                                       {:query query}))
                :else (throw (ex-info "unrecognized search-query node" {:query query}))))
        :else (throw (ex-info "search query must be a string or a DSL map" {:query query}))))

(def ^:private searchable-transcript-fields
  [{:owner-table "session_turn_soul"
    :field "user_request"
    :table "transcript_request_fts"
    :column "user_request"
    :owner-alias "ts"
    :column-index 0}
   {:owner-table "session_turn_iteration"
    :field "answer_text"
    :table "transcript_reply_fts"
    :column "llm_assistant_prose"
    :owner-alias "it"
    :column-index 0}
   {:owner-table "session_turn_iteration"
    :field "thinking_text"
    :table "transcript_reply_fts"
    :column "llm_thinking"
    :owner-alias "it"
    :column-index 1}])

(defn- search-field-sql
  [{:keys [owner-table field table owner-alias column-index]}]
  (str "SELECT '"
       owner-table
       "' AS owner_table, "
       owner-alias
       ".id AS owner_id, '"
       field
       "' AS field, snippet("
       table
       ", "
       column-index
       ", '[', ']', '…', 32) AS snippet, bm25("
       table
       ") AS rank FROM "
       table
       " JOIN "
       owner-table
       " "
       owner-alias
       " ON "
       owner-alias
       ".rowid = "
       table
       ".rowid WHERE "
       table
       " MATCH ? ORDER BY rank ASC LIMIT ?"))

(defn db-search
  "Search persisted prompts, answers, and thinking through SQLite FTS5."
  ([db-info query] (db-search db-info query nil))
  ([db-info query {:keys [limit owner-table field]}]
   (if (or (not (ds db-info))
           (and (string? query) (str/blank? query))
           (and (map? query) (empty? query)))
     []
     (let [match-query
           (render-search-query query)

           result-limit
           (max 1 (long (or limit 50)))

           sources
           (filter #(and (or (nil? owner-table) (= owner-table (:owner-table %)))
                         (or (nil? field) (= field (:field %))))
                   searchable-transcript-fields)]

       (->> sources
            (mapcat (fn [{:keys [column] :as source}]
                      (raw-query! db-info
                                  [(search-field-sql source) (str column " : (" match-query ")")
                                   result-limit])))
            (map (fn [row]
                   {:owner-table (:owner_table row)
                    :owner-id (:owner_id row)
                    :field (:field row)
                    :snippet (:snippet row)
                    :rank (:rank row)}))
            (sort-by :rank)
            (take result-limit)
            vec)))))

(defn- council-rows
  [db rows]
  (let [pings (when (seq rows)
                (group-by :entry_id
                          (query! db
                                  {:select [:entry_id :recipient_sid :state :reply_entry_id]
                                   :from [:council_ping]
                                   :where [:in :entry_id (mapv :id rows)]
                                   :order-by [:entry_id :recipient_sid]})))]
    (mapv (fn [row]
            (cond-> {:entry_id (:id row)
                     :thread_id (or (:thread_id row) (:id row))
                     :group_id (:group_id row)
                     :author_session_id (:author_sid row)
                     :content (:content row)
                     :created_at (:created_at row)
                     :source (:source row)
                     :ping (mapv :recipient_sid (get pings (:id row)))}
              (= 1 (:reply_required row))
              (assoc :reply_required
                true :replies
                (mapv (fn [ping]
                        (cond-> {:session_id (:recipient_sid ping) :state (:state ping)}
                          (:reply_entry_id ping)
                          (assoc :reply_entry_id (:reply_entry_id ping))))
                      (get pings (:id row))))

              (:reply_to row)
              (assoc :reply_to (:reply_to row))

              (:title row)
              (assoc :title (:title row))

              (:source_ref row)
              (assoc :source_ref (<-blob (:source_ref row)))))
          rows)))

(defn db-council-get
  [db id]
  (first (council-rows db (query! db {:select [:*] :from [:council_entry] :where [:= :id id]}))))

(defn db-council-get-many
  "Read a page of Council entries and their reply states in two queries."
  [db ids]
  (when (seq ids)
    (council-rows db (query! db {:select [:*] :from [:council_entry] :where [:in :id (vec ids)]}))))

(defn db-council-replay
  [db sid key]
  (when-let [row (query-one! db
                             {:select [:*]
                              :from [:council_entry]
                              :where [:and [:= :author_sid sid] [:= :idempotency_key key]]})]
    {:fingerprint (:fingerprint row) :entry (first (council-rows db [row]))}))

(defn- council-thread-request
  "Infer only from the latest addressed entry; replies and resolved requests stop inference."
  [db row]
  (let [query
        {:select [:e.id :e.author_sid :e.reply_to :p.reply_entry_id :p.state]
         :from [[:council_entry :e]]
         :join [[:council_ping :p]
                [:and [:= :p.entry_id :e.id] [:= :p.recipient_sid (:author_sid row)]]]
         :where [:and [:= :e.group_id (:group_id row)] [:not= :e.author_sid (:author_sid row)]]
         :order-by [[:e.id :desc]]
         :limit 1}

        ;; Seek continuations by thread; the root is older and uses its primary key.
        request
        (or (query-one! db (update query :where conj [:= :e.thread_id (:thread_id row)]))
            (query-one! db (update query :where conj [:= :e.id (:thread_id row)])))]

    (when (and (nil? (:reply_to request))
               (nil? (:reply_entry_id request))
               (contains? #{"pending" "delivered"} (:state request)))
      request)))

(defn db-council-insert!
  "Entry, inferred reply and frozen recipients commit together; replays recheck inside the writer."
  [db row recipients inferred-recipient]
  (sqlite-write-tx!
    db
    (fn [tx]
      (if-let [replay (db-council-replay tx (:author_sid row) (:idempotency_key row))]
        replay
        (let [implicit (when inferred-recipient (council-thread-request tx row))
              row (cond-> row
                    implicit
                    (assoc :reply_to (:id implicit)))
              recipients (if implicit [(inferred-recipient (:author_sid implicit))] recipients)
              reply-to (:reply_to row)
              recipient (when reply-to
                          (query-one! tx
                                      {:select [:*]
                                       :from [:council_ping]
                                       :where [:and [:= :entry_id reply-to]
                                               [:= :recipient_sid (:author_sid row)]]}))
              ;; A reply is terminal. A later answer stays in the thread as a continuation.
              reply-to (when-not (:reply_entry_id recipient) reply-to)
              row (cond-> row
                    (nil? reply-to)
                    (dissoc :reply_to))]

          (when (and reply-to (nil? recipient))
            (throw (ex-info "Reply author is not a request recipient" {:error :invalid-reply})))
          (execute! tx
                    {:insert-into :council_entry
                     :values [(cond-> row
                                (:source_ref row)
                                (update :source_ref ->blob))]})
          (let [id (:id (query-one! tx {:select [[[:raw "last_insert_rowid()"] :id]]}))]
            (when (seq recipients)
              (execute! tx
                        {:insert-into :council_ping
                         :values (mapv (fn [[sid activation]]
                                         {:entry_id id
                                          :group_id (:group_id row)
                                          :recipient_sid sid
                                          :activation_id activation})
                                       recipients)}))
            (when reply-to
              (execute! tx
                        {:update :council_ping
                         :set {:state "replied" :reply_entry_id id}
                         :where [:and [:= :entry_id reply-to]
                                 [:= :recipient_sid (:author_sid row)]]}))
            {:fingerprint (:fingerprint row) :entry (db-council-get tx id) :inserted? true}))))))

(defn db-council-bind-wake!
  "Claim one newly published idle ping for the runtime's selected activation."
  [db entry-id sid activation]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :council_ping
                                 :set {:activation_id activation}
                                 :where [:and [:= :entry_id entry-id] [:= :recipient_sid sid]
                                         [:in :activation_id ["council-dispatch" "council-wake" "council-held"]]]}))))

(defn db-council-hold!
  "Mark the idle ping of `entry-id` to `sid` as held (`held?`), or take the mark away.
   A held ping waits for the end of a rate limit hold. The mark is in the database,
   so a gateway that starts again finds the ping: see [[db-council-held]]."
  [db entry-id sid held?]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :council_ping
                                 :set {:activation_id (if held? "council-held" "council-wake")}
                                 :where [:and [:= :entry_id entry-id] [:= :recipient_sid sid]
                                         (if held?
                                            [:in :activation_id ["council-dispatch" "council-wake"]]
                                            [:= :activation_id "council-held"])]}))))

(defn db-council-held
  "The idle pings that a rate limit holds, oldest first: `{:session-id sid :entry entry}`."
  [db]
  (mapv (fn [row]
          {:session-id (:recipient_sid row) :entry (db-council-get db (:entry_id row))})
        (query! db
                {:select [:entry_id :recipient_sid]
                 :from [:council_ping]
                 :where [:and [:= :activation_id "council-held"] [:= :state "pending"]]
                 :order-by [:entry_id]})))

(def ^:private council-dispatch
  [:and [:= :activation_id "council-dispatch"] [:= :state "pending"]])

(defn db-council-wakes
  "List the idle pings that still need dispatch, oldest first."
  [db]
  (query! db {:select [:entry_id :recipient_sid]
              :from [:council_ping]
              :where council-dispatch
              :order-by [:entry_id :recipient_sid]}))

(defn db-council-wake-pending?
  [db entry-id sid]
  (boolean (query-one! db {:select [:entry_id]
                           :from [:council_ping]
                           :where (conj council-dispatch [:= :entry_id entry-id]
                                        [:= :recipient_sid sid])})))

(defn db-council-skip-wake!
  "Remove the dispatch mark when the session cannot start. A reply still appears in its thread."
  [db entry-id sid required?]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx {:update :council_ping
                                    :set (cond-> {:activation_id "council-wake"}
                                           required? (assoc :state "unavailable"))
                                    :where (conj council-dispatch [:= :entry_id entry-id]
                                                 [:= :recipient_sid sid])}))))

(defn db-council-page
  "Keyset pages. A thread uses a root PK seek and an indexed continuation seek, never a group scan."
  [db gid thread roots? after limit]
  (let [root
        (when (and thread (< (long after) (long thread)))
          (query-one! db
                      {:select [:*]
                       :from [:council_entry]
                       :where [:and [:= :id thread] [:= :group_id gid] [:= :thread_id nil]]}))

        rows
        (into (if root [root] [])
              (query! db
                      {:select (if roots? [:id :title :author_sid :created_at] [:*])
                       :from [:council_entry]
                       :where (cond-> [:and [:= :group_id gid] [:> :id after]]
                                roots?
                                (conj [:= :thread_id nil])

                                thread
                                (conj [:= :thread_id thread]))
                       :order-by [:id]
                       :limit (- (long limit) (if root 1 0))}))]

    (if roots?
      (mapv (fn [r]
              {:thread_id (:id r)
               :title (:title r)
               :author_session_id (:author_sid r)
               :created_at (:created_at r)})
            rows)
      (council-rows db rows))))

(defn db-council-pending
  "Normal pings are activation-scoped. Unacknowledged reply notifications survive activation changes."
  [db sid activation gid after limit]
  (mapv (fn [row]
          (cond-> (dissoc row :reply_required :reply_to :source_ref)
            (:source_ref row)
            (assoc :source_ref (<-blob (:source_ref row)))

            (= 1 (:reply_required row))
            (assoc :reply_required true)

            (:reply_to row)
            (assoc :reply_to (:reply_to row))))
        (query! db
                {:select [[:e.id :entry_id] [[:coalesce :e.thread_id :e.id] :thread_id] :e.group_id
                          [:e.author_sid :author_session_id] :e.created_at :e.source :e.source_ref
                          :e.reply_required :e.reply_to [[:substr :e.content 1 1025] :content]
                          [[:raw "length(CAST(e.content AS BLOB))"] :content_bytes]]
                 :from [[:council_ping :p]]
                 :join [[:council_entry :e] [:= :e.id :p.entry_id]]
                 :where [:and [:= :p.recipient_sid sid] [:= :p.group_id gid]
                         [:or
                          [:and [:= :e.reply_to nil] [:= :p.activation_id activation]
                           [:> :p.entry_id after]]
                          [:and [:not= :e.reply_to nil] [:= :p.state "pending"]]]]
                 :order-by [:p.entry_id]
                 :limit limit})))

(defn db-council-unanswered
  [db sid ids]
  (when (seq ids)
    (mapv :entry_id
          (query! db
                  {:select [:entry_id]
                   :from [:council_ping]
                   :where [:and [:= :recipient_sid sid] [:in :entry_id ids] [:= :reply_entry_id nil]
                           [:in :state ["pending" "delivered"]]]}))))

(defn db-council-delivered!
  [db sid ids]
  (when (seq ids)
    (sqlite-write-tx! db
                      (fn [tx]
                        (execute! tx
                                  {:update :council_ping
                                   :set {:state "delivered"}
                                   :where [:and [:= :recipient_sid sid] [:in :entry_id ids]
                                           [:= :state "pending"]]})))))

(defn db-council-interrupt!
  [db sid activation]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :council_ping
                                 :set {:state "interrupted"}
                                 :where [:and [:= :recipient_sid sid] [:= :activation_id activation]
                                         [:in :state ["pending" "delivered"]]
                                         [:in :entry_id
                                          {:select [:id]
                                           :from [:council_entry]
                                           :where [:= :reply_required 1]}]]}))))

(defn db-council-unavailable!
  [db sid id]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :council_ping
                                 :set {:state "unavailable"}
                                 :where [:and [:= :recipient_sid sid] [:= :entry_id id]
                                         [:= :state "pending"]]}))))

(def ^:private council-task-outcome
  "FROM clause: turn `t` of the ping recipient began with task `e` of its parent, and the host
   outcome `r` of that turn went to this parent. A cancelled turn pings nobody."
  (str "FROM session_turn_soul t "
       "JOIN council_entry e ON e.id = t.council_entry_id "
       "JOIN session_agent a ON a.session_id = council_ping.recipient_sid AND a.parent_id = e.author_sid "
       "JOIN council_entry r ON r.author_sid = a.session_id "
       "AND r.idempotency_key = 'agent-result:' || t.id "
       "JOIN council_ping o ON o.entry_id = r.id AND o.recipient_sid = a.parent_id "
       "WHERE t.council_entry_id = council_ping.entry_id"))

(defn db-council-settle!
  "Close each delegated task of child `sid` that has a host outcome: the ping of the task gets
   the outcome of its own turn as the reply. A reply of the child stays. A repeat changes nothing."
  [db sid]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :council_ping
                                 :set {:state "replied"
                                       :reply_entry_id [:raw (str "(SELECT max(r.id) "
                                                                  council-task-outcome
                                                                  ")")]}
                                 :where [:and [:= :recipient_sid sid] [:= :reply_entry_id nil]
                                         [:in :state ["pending" "delivered" "interrupted"]]
                                         [:raw (str "EXISTS (SELECT 1 " council-task-outcome ")")]]}))))

(defn db-task-reserve!
  "Allocate a Task number and store its public start row in one transaction."
  [db sid owner minimum row-for]
  (when (ds db)
    (sqlite-write-tx!
      db
      (fn [tx]
        (when-let [number (:host_task_number
                            (query-one! tx {:update :session_soul
                                            :set {:host_task_number [:max [:+ :host_task_number 1] minimum]}
                                            :where [:= :id sid]
                                            :returning [:host_task_number]}))]
          (let [row (row-for number)]
            (execute! tx {:insert-into :host_task_intent
                          :values [(merge owner {:session_id sid :task_id (:id row) :payload (->blob row)})]})
            number))))))

(defn db-task-stage-end!
  [db sid row]
  (execute! db {:update :host_task_intent
                :set {:ended 1 :payload (->blob row)}
                :where [:and [:= :session_id sid] [:= :task_id (:id row)]]})
  nil)

(defn db-task-published!
  [db sid id ended?]
  (let [where [:and [:= :session_id sid] [:= :task_id id]]]
    (execute! db (if ended?
                   {:delete-from :host_task_intent :where where}
                   {:update :host_task_intent :set {:started 1} :where where})))
  nil)

(defn db-task-intents
  [db]
  (when (ds db)
    (mapv #(update % :payload <-blob)
          (query! db {:select [:*] :from :host_task_intent :order-by [:session_id :rowid]}))))

(defn- activity-record
  [aid row]
  {:history_id aid
   :id (:id row)
   :sequence (:sequence row)
   :state (name (:state row))
   :visible (if (and (= :running (:state row)) (false? (:show-start row))) 0 1)
   :payload (->blob row)})

(defn db-activity-apply!
  "Persist one admitted lifecycle edge without retaining the history in heap."
  [db sid aid raw-event]
  (let [event
        (activity-event/checked (dissoc raw-event :history-owner))

        aid
        (str aid)

        sid
        (str sid)]

    (sqlite-write-tx!
      db
      (fn [tx]
        (let [history
              (query-one! tx {:select [:*] :from [:activity_history] :where [:= :id aid]})

              previous
              (query-one! tx
                          {:select [:payload]
                           :from [:activity_invocation]
                           :where [:and [:= :history_id aid] [:= :id (:invocation-id event)]]})

              row
              (<-blob (:payload previous))

              phase
              (:phase event)]

          (when (and history (not= sid (:session_soul_id history)))
            (throw (ex-info "Activity history belongs to another session" {:type :activity/owner})))
          (when (or (and (= phase :start) row)
                    (and (not= phase :start) (not= :running (:state row))))
            (throw (ex-info "Invalid Activity lifecycle transition" {:type :activity/lifecycle})))
          (when-not history
            (execute! tx
                      {:insert-into :activity_history
                       :values [(merge {:id aid
                                        :session_soul_id sid
                                        :revision 0
                                        :metadata (->blob (dissoc activity/empty-state :rows))}
                                       (select-keys (:history-owner raw-event) [:owner_pid :owner_started_at]))]}))
          (let [metadata
                (or (<-blob (:metadata history)) (dissoc activity/empty-state :rows))

                state
                (activity/reduce-event (assoc metadata :rows (if row [row] [])) event)

                record
                (activity-record aid (first (:rows state)))]

            (if row
              (execute! tx
                        {:update :activity_invocation
                         :set (dissoc record :history_id :id)
                         :where [:and [:= :history_id aid] [:= :id (:id row)]]})
              (execute! tx
                        {:insert-into :activity_invocation
                         :values [(cond-> record
                                    (activity-search-column? tx)
                                    (assoc :search_text ""))]}))
            (execute! tx
                      {:update :activity_history
                       :set {:metadata (->blob (dissoc state :rows))
                             :revision (inc (long (or (:revision history) 0)))}
                       :where [:= :id aid]})
            (dissoc state :rows)))))))

(defn db-activity-settle!
  "Close selected running invocations in bounded batches."
  [db aid outcome summary selection]
  (let [aid (str aid)]
    (sqlite-write-tx!
      db
      (fn [tx]
        (when-let [history
                   (query-one! tx {:select [:*] :from [:activity_history] :where [:= :id aid]})]
          (let [metadata (<-blob (:metadata history))]
            (if-not (pos? (long (get-in metadata [:counts :running] 0)))
              metadata
              (let [amount
                    (loop [after 0
                           amount 0]

                      (let [batch (query! tx
                                          {:select [:id :sequence :payload]
                                           :from [:activity_invocation]
                                           :where [:and [:= :history_id aid]
                                                   [:= :state [:inline "running"]]
                                                   [:> :sequence after]]
                                           :order-by [[:sequence :asc]]
                                           :limit 32})
                            selected (filter #(activity/selected-invocation? selection (:id %))
                                             batch)]

                        (if (seq batch)
                          (do (doseq [item selected]
                                (let [record (activity-record aid
                                                              (assoc (<-blob (:payload item))
                                                                :state outcome
                                                                :summary summary))]
                                  (execute! tx
                                            {:update :activity_invocation
                                             :set (dissoc record :history_id :id)
                                             :where [:and [:= :history_id aid]
                                                     [:= :id (:id item)]]})))
                              (recur (long (:sequence (peek batch))) (+ amount (count selected))))
                          amount)))
                    settled (activity/settle-count metadata outcome amount)]

                (when (pos? amount)
                  (execute! tx
                            {:update :activity_history
                             :set {:metadata (->blob settled)
                                   :revision (inc (long (:revision history)))}
                             :where [:= :id aid]}))
                settled))))))))

(defn db-activity-running-owners
  "Read only histories with a known process owner and an invocation to settle."
  [db]
  (when (ds db)
    (query! db
            {:select [:h.id :h.owner_pid :h.owner_started_at]
             :from [[:activity_history :h]]
             :where [:and [:<> :h.owner_pid nil]
                     [:exists
                      {:select [:i.id]
                       :from [[:activity_invocation :i]]
                       :where [:and [:= :i.history_id :h.id]
                               [:= :i.state [:inline "running"]]]}]]})))

(defn db-activity-page
  "A session-authorized, keyset page of complete records. Search never clips retention."
  [db sid aid {:keys [after limit q] :or {after 0 limit activity-contract/page-row-limit} :as opts}]
  (when (or (neg? (long after))
            (not (<= 1 (long limit) (long activity-contract/page-row-limit)))
            (and q (> (count q) 512)))
    (throw (ex-info "Invalid Activity page parameters" {:type :activity/invalid-page})))
  ;; One read snapshot keeps metadata/revision and its bounded row page consistent. It
  ;; takes no write lock, and the decoding and the byte trim run after it (#468).
  (when-let [[history rows] (sqlite-read-tx! db
                                             (fn [db]
                                               (when-let [history (query-one!
                                                                    db
                                                                    {:select [:*]
                                                                     :from [:activity_history]
                                                                     :where [:and [:= :id (str aid)]
                                                                             [:= :session_soul_id
                                                                              (str sid)]]})]
                                                 [history (activity-page-rows db history opts)])))]
    (activity-page-projection
      history
      (if (str/blank? q) (mapv #(<-blob (:payload %)) rows) (activity-search-records rows q limit))
      after
      limit)))

;; Automations

(defn- update-count [result] (long (or (:next.jdbc/update-count (first result)) 0)))

(defn- automation-row
  [row]
  (when row
    (-> row
        (update :enabled #(= 1 (long %)))
        (update :definition <-json))))

(defn db-automation-list
  [db]
  (mapv automation-row (query! db {:select [:*] :from [:automation] :order-by [:created_at :id]})))

(defn db-automation-stamps
  [db]
  (mapv #(update %
                 :enabled
                 (fn [enabled]
                   (= 1 (long enabled))))
        (query!
          db
          {:select [:id :enabled :updated_at] :from [:automation] :order-by [:created_at :id]})))

(defn db-automation-get
  [db id]
  (automation-row (query-one! db {:select [:*] :from [:automation] :where [:= :id id]})))

(defn db-automation-put!
  [db row]
  (let [values (-> row
                   (select-keys [:id :name :enabled :definition :webhook_secret :callback_secret
                                 :created_at :updated_at])
                   (update :enabled #(if % 1 0))
                   (update :definition ->json))]
    (sqlite-write-tx! db
                      (fn [tx]
                        (execute! tx
                                  {:insert-into :automation
                                   :values [values]
                                   :on-conflict [:id]
                                   :do-update-set (vec (remove #{:id :created_at}
                                                         (keys values)))})))
    (db-automation-get db (:id row))))

(defn db-automation-delete!
  [db id]
  (pos? (update-count (sqlite-write-tx!
                        db
                        (fn [tx]
                          (execute! tx {:delete-from :automation :where [:= :id id]}))))))

(defn db-automation-upsert-owned!
  [db {:keys [owner_extension owner_key owner_root definition] :as row}]
  (let [owner-where [:and [:= :owner_extension owner_extension] [:= :owner_key owner_key]
                     [:= :owner_root owner_root]]]
    (sqlite-write-tx!
      db
      (fn [tx]
        (let [existing (automation-row
                         (query-one! tx {:select [:*] :from [:automation] :where owner-where}))
              ;; Pause belongs to the person: a later declaration never changes it.
              definition (cond-> definition
                           existing
                           (assoc "enabled" (:enabled existing)))]

          (cond (nil? existing) (execute! tx
                                          {:insert-into :automation
                                           :values [(-> row
                                                        (select-keys [:id :name :enabled :created_at
                                                                      :updated_at :owner_extension
                                                                      :owner_key :owner_root])
                                                        (update :enabled #(if % 1 0))
                                                        (assoc :definition (->json definition)))]
                                           ;; A concurrent load inserted the same owner first: keep its row.
                                           :on-conflict [:owner_extension :owner_key :owner_root]
                                           :do-nothing true})
                (not= [(:name existing) (:definition existing)] [(:name row) definition])
                (execute! tx
                          {:update :automation
                           :set {:name (:name row)
                                 :definition (->json definition)
                                 :updated_at (max (long (:updated_at row))
                                                  (inc (long (:updated_at existing))))}
                           :where [:= :id (:id existing)]}))
          (automation-row (query-one! tx
                                      {:select [:*] :from [:automation] :where owner-where})))))))

(defn db-automation-delete-owned!
  [db extension root keep-keys]
  (update-count (sqlite-write-tx! db
                                  (fn [tx]
                                    (execute! tx
                                              {:delete-from :automation
                                               :where (cond-> [:and [:= :owner_extension extension]
                                                               [:= :owner_root root]]
                                                        (seq keep-keys)
                                                        (conj [:not-in :owner_key
                                                               (vec keep-keys)]))})))))

(defn db-automation-delete-other-owners!
  [db root keep-extensions]
  (update-count (sqlite-write-tx! db
                                  (fn [tx]
                                    (execute! tx
                                              {:delete-from :automation
                                               :where (cond-> [:and [:= :owner_root root]
                                                               [:not= :owner_extension nil]]
                                                        (seq keep-extensions)
                                                        (conj [:not-in :owner_extension
                                                               (vec keep-extensions)]))})))))

(defn- run-row [row] (when row (update row :is_silent #(= 1 (long %)))))

(defn- run-values
  [attrs]
  (cond-> attrs
    (contains? attrs :is_silent)
    (update :is_silent #(if % 1 0))))

(def ^:private run-query
  {:select [:r.* [:a.name :automation_name]]
   :from [[:automation_run :r]]
   :left-join [[:automation :a] [:= :a.id :r.automation_id]]})

(defn- newest-runs-first
  "Order the runs of the table alias `table` newest first. Runs with the same
   `created_at` keep their insertion order through the SQLite `rowid`."
  [table]
  [[(keyword (str (name table) ".created_at")) :desc]
   [(keyword (str (name table) ".rowid")) :desc]])

(defn db-automation-run [db id] (run-row (query-one! db (assoc run-query :where [:= :r.id id]))))

(defn db-automation-last-runs
  [db]
  (into {}
        (map (juxt :automation_id run-row))
        (query! db
                {:select [:r.*]
                 :from [[:automation :a]]
                 :join [[:automation_run :r]
                        [:= :r.id
                         {:select [:r2.id]
                          :from [[:automation_run :r2]]
                          :where [:= :r2.automation_id :a.id]
                          :order-by (newest-runs-first :r2)
                          :limit 1}]]})))

(defn db-automation-claim-run!
  [db row]
  (when (pos? (update-count (sqlite-write-tx! db
                                              (fn [tx]
                                                (execute! tx
                                                          {:insert-into :automation_run
                                                           :values [(run-values row)]
                                                           :on-conflict [:automation_id
                                                                         :trigger_key]
                                                           :do-nothing true})))))
    (db-automation-run db (:id row))))

(defn db-automation-runs
  "Runs newest first. Filter by `:automation-id`, `:statuses` and `:session-id`."
  [db {:keys [automation-id statuses session-id limit]}]
  (let [clauses (cond-> []
                  automation-id
                  (conj [:= :r.automation_id automation-id])

                  (seq statuses)
                  (conj [:in :r.status (vec statuses)])

                  session-id
                  (conj [:= :r.session_id session-id]))]
    (mapv run-row
          (query! db
                  (cond-> (assoc run-query
                            :order-by (newest-runs-first :r)
                            :limit (or limit 50))
                    (seq clauses)
                    (assoc :where (into [:and] clauses)))))))

(defn db-automation-update-run!
  [db id statuses attrs]
  (when (pos? (update-count (sqlite-write-tx! db
                                              (fn [tx]
                                                (execute! tx
                                                          {:update :automation_run
                                                           :set (run-values attrs)
                                                           :where (cond-> [:and [:= :id id]]
                                                                    (seq statuses)
                                                                    (conj [:in :status
                                                                           (vec statuses)]))})))))
    (db-automation-run db id)))

(defn db-automation-prune-runs!
  [db automation-id limit]
  (update-count (sqlite-write-tx! db
                                  (fn [tx]
                                    (execute! tx
                                              {:delete-from :automation_run
                                               :where [:and [:= :automation_id automation-id]
                                                       [:not-in :status ["queued" "running"]]
                                                       [:not-in :id
                                                        {:select [:r.id]
                                                         :from [[:automation_run :r]]
                                                         :where [:= :r.automation_id automation-id]
                                                         :order-by (newest-runs-first :r)
                                                         :limit limit}]]})))))

(defn db-automation-enqueue-delivery!
  [db row]
  (pos? (update-count (sqlite-write-tx! db
                                        (fn [tx]
                                          (execute! tx
                                                    {:insert-into :automation_delivery
                                                     :values [row]
                                                     :on-conflict [:run_id :event]
                                                     :do-nothing true}))))))

(defn db-automation-due-deliveries
  [db now limit]
  (query! db
          {:select [:d.* [[:json_extract :a.definition "$.delivery.callback.url"] :callback_url]
                    :a.callback_secret]
           :from [[:automation_delivery :d]]
           :left-join [[:automation_run :r] [:= :r.id :d.run_id] [:automation :a]
                       [:= :a.id :r.automation_id]]
           :where [:and [:= :d.status "pending"] [:<= :d.next_attempt_at now]]
           :order-by [:d.next_attempt_at :d.id]
           :limit limit}))

(defn db-automation-update-delivery!
  [db id attrs]
  (pos? (update-count
          (sqlite-write-tx!
            db
            (fn [tx]
              (execute! tx {:update :automation_delivery :set attrs :where [:= :id id]}))))))

;; Attachment compaction

(defn db-claim-next-attachment-compaction!
  "Take the next attachment that waits for the attachment compactor: clear its wait
   and answer `{:id :bytes}` with its `raw` bytes, or nil when none waits. `:bytes`
   is nil when the row holds no `raw` payload any more. The read and the clear are one
   transaction, and the wait clears BEFORE the optimiser reads the bytes, so a payload
   that stops the process is never read again.

   Only a stored `raw` payload gets a wait ([[attachment-payload-cols]],
   [[queue-attachment-compaction!]]), so the search reads the partial index
   `idx_attachment_compaction_pending` alone and no row."
  [db]
  ;; A read first: an empty queue must not wait for the write lock.
  (when (and (ds db)
             (seq (query! db
                          {:select [:id]
                           :from :session_attachment
                           :where [:= :compaction_pending 1]
                           :limit 1})))
    (sqlite-write-tx!
      db
      (fn [tx]
        (when-let [id (:id (query-one! tx
                                       {:select [:id]
                                        :from :session_attachment
                                        :where [:= :compaction_pending 1]
                                        :limit 1}))]
          (execute! tx
                    {:update :session_attachment :set {:compaction_pending 0} :where [:= :id id]})
          (let [{:keys [media_type storage_codec bytes]}
                (query-one! tx
                            {:select [:media_type :storage_codec :bytes]
                             :from :session_attachment
                             :where [:= :id id]})]
            {:id id
             :media-type media_type
             :bytes (when (= attachment-codec/raw storage_codec) bytes)}))))))

(defn db-finish-attachment-compaction!
  "Write the compacted payload of the taken attachment `id`: `compacted` is
   `{:bytes :codec :size}`, with `:size` the length of the payload that a read
   gives back, and `:media-type` when the compactor changed the format of the
   payload. The row changes only while it still holds the `stored` bytes `raw`,
   so a write that came while the compactor worked stays."
  [db id stored {:keys [^bytes bytes codec size media-type]}]
  (sqlite-write-tx! db
                    (fn [tx]
                      (execute! tx
                                {:update :session_attachment
                                 :set (cond-> {:bytes bytes
                                               :storage_codec codec
                                               :size_bytes (long size)}
                                        media-type (assoc :media_type (str media-type)))
                                 :where [:and [:= :id id] [:= :storage_codec attachment-codec/raw]
                                         [:= :bytes stored]]})))
  nil)

(defn db-set-attachment-audio!
  "Keep the duration and loudness bars of recording `id`. Return its turn address
   if it is a user attachment. An attachment that is gone keeps nothing."
  [db id {:keys [duration peaks]}]
  (sqlite-write-tx! db
                    (fn [tx]
                      (when (query-one! tx
                                        {:select [:id] :from :session_attachment :where [:= :id id]})
                        (execute! tx
                                  {:insert-into :session_attachment_audio
                                   :values [{:attachment_id id
                                             :duration (double duration)
                                             :peaks (->json (vec peaks))}]
                                   :on-conflict [:attachment_id]
                                   :do-update-set [:duration :peaks]})
                        (turn-attachment-address tx id)))))

;; Backend

(def backend
  "The SQLite backend the persistence facade loads on its first store operation."
  {:open db-open!
   :close db-close!
   :stale? db-store-stale?
   :error-message db-error->user-message
   :implementation (persistance/store-implementation)})
