(ns com.blockether.vis.internal.persistance.sqlite.legacy-codec
  "The only reader of the retired binary format: store upgrade and version 1 snapshot import."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.internal.persistance.migration-progress :as migration-progress]
            [com.blockether.vis.internal.storage-codec :as codec]
            [taoensso.nippy :as nippy])
  (:import (java.io File)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)
           (java.sql Connection ResultSet)
           (java.time Instant)
           (java.util.concurrent Callable ExecutionException ExecutorService Executors)))

(set! *warn-on-reflection* true)

(def ^:private blob-columns
  "Durable encoded columns. Attachment bytes are raw or Zstandard, not stored values."
  {"session_agent" ["checkpoint"]
   "session_state" ["prompt_cache_state"]
   "session_turn_state" ["ctx" "error"]
   "session_turn_iteration" ["request_health" "council_input" "council_publications" "user_input"
                             "presentation_content" "presentation_repair" "tool_calls"]
   "request_roots" ["roots"]
   "extension_aggregate" ["content"]
   "council_entry" ["source_ref"]
   "host_task_intent" ["payload"]
   "activity_history" ["metadata"]
   "activity_invocation" ["payload"]
   "gateway_pending_turn" ["payload"]
   "gateway_queue_hold" ["payload"]})

(def retired-blob-columns
  "Nippy BLOB columns whose stored values can hold a name in `retired-blob-keywords`
   or `retired-blob-strings`, as `[table column]`.

   The sandbox `shell` tool is now `bash`. Old Activity rows and transcript forms
   name the old tool, and no reader knows the old names."
  [["session_turn_iteration" "tool_calls"] ["activity_invocation" "payload"]
   ["activity_history" "metadata"]])

(def ^:private retired-blob-keywords
  "Keywords in `retired-blob-columns` that are renamed, as `{old new}`."
  {:shell :bash
   :_shell-logs :_bash-logs
   :_shell-type :_bash-type
   :_shell-wait :_bash-wait
   :_shell-stop :_bash-stop
   :shell-handle :bash-handle
   :user-shell :user-bash
   :shell-run :bash-run
   :shell-bg :bash-bg})

(def ^:private retired-blob-strings
  "String values in `retired-blob-columns` that are renamed, as `{old new}`. They
   change only under a key in `retired-blob-string-keys`."
  {"shell" "bash" "_shell_logs" "_bash_logs" "_shell_type" "_bash_type" "Shell" "Bash"})

(def ^:private retired-blob-string-keys
  "The map keys whose string value names a tool, an operation or a group."
  #{:op :operation :presenter :kind :label :tool-name :vis/tool-name "op" "kind" "operation"})

(defn- rename-blob-value
  "`value` with each retired name in `retired-blob-keywords` and `retired-blob-strings`
   replaced."
  [value]
  (walk/postwalk (fn [x]
                   (cond (keyword? x) (get retired-blob-keywords x x)
                         (map-entry? x)
                         (let [[k v] x]
                           (if (and (string? v) (contains? retired-blob-string-keys k))
                             (clojure.lang.MapEntry. k (get retired-blob-strings v v))
                             x))
                         :else x))
                 value))

(defn- quarantine-type
  [x]
  (when (map? x)
    (when-let [q (some (fn [[key v]]
                         (when (= :nippy/unthawable key) v))
                       x)]
      (or (:class-name q) "quarantined value"))))

(defn read-legacy
  "Read a pre-JSON value without Java deserialization. Refuse quarantined values."
  [data]
  (when data
    (let [value (binding [nippy/*thaw-serializable-allowlist* #{}]
                  (nippy/thaw data))]
      (when-let [value-type (some quarantine-type
                                  (tree-seq #(or (coll? %) (meta %))
                                            #(cond-> (when (coll? %) (seq %)) (meta %) (conj (meta
                                                                                               %)))
                                            value))]
        (throw (ex-info "Legacy value cannot be read safely" {:value-type value-type})))
      value)))

(defn- convert
  [table column rowid data rename?]
  (try (let [value
             (if (codec/framed? data) (codec/decode data) (read-legacy data))

             value
             (if (and rename? (some #{[table column]} retired-blob-columns))
               (rename-blob-value value)
               value)

             document
             (codec/json-document value)

             frame
             (codec/encode-document (.getBytes document StandardCharsets/UTF_8))]

         (when-not (= document (codec/json-document (codec/decode frame)))
           (throw (ex-info "Store value did not round-trip" {:value-type (str (class value))})))
         frame)
       (catch Exception e
         (let [value-type (or (:value-type (ex-data e)) (.getName (class e)))]
           (throw (ex-info (str "Cannot migrate " table "." column ", row " rowid ": " value-type)
                           {:table table :column column :rowid rowid :value-type value-type}
                           e))))))

(defn backup!
  "Copy the original disk store next to the file before any store migration."
  [^Connection conn]
  (let [path (with-open [st (.createStatement conn)
                         rs (.executeQuery
                              st
                              "SELECT file FROM pragma_database_list WHERE name = 'main'")]

               (when (.next rs) (.getString rs 1)))]
    (when (seq path)
      (let [stamp (.toEpochMilli (Instant/now))
            target (str path ".pre-json-" stamp)]

        ;; Set permissions before SQLite writes any of the store into the copy.
        (Files/createFile (.toPath (File. target))
                          (into-array FileAttribute
                                      [(PosixFilePermissions/asFileAttribute
                                         (PosixFilePermissions/fromString "rw-------"))]))
        (with-open [st (.prepareStatement conn "VACUUM INTO ?")]
          (.setString st 1 target)
          (.execute st))
        ;; SQLite does not sync the output of VACUUM INTO before it returns.
        (with-open [file (java.io.RandomAccessFile. (File. target) "rw")]
          (.sync (.getFD file)))
        target))))

(defn- count-rows
  ^long [^Connection conn ^String sql]
  (with-open [st
              (.createStatement conn)

              rs
              (.executeQuery st sql)]

    (.next rs)
    (.getLong rs 1)))

(def ^:dynamic *batch-size* "Max rows converted in one transaction." 128)

(def ^:dynamic *workers*
  "Codec workers. Only the migration thread can use the database connection."
  (min 8 (.availableProcessors (Runtime/getRuntime))))

(defn- tables
  []
  ;; The order is part of the checkpoint format. Checkpoints must be completed
  ;; with this plan even if a future store migration adds more columns.
  (sort-by key blob-columns))

(defn- eligible
  [table columns]
  (if (= "extension_aggregate" table)
    "typeof(content) = 'blob'"
    (str/join " OR " (map #(str % " IS NOT NULL") columns))))

(defn- execute!
  [^Connection conn ^String sql]
  (with-open [st (.createStatement conn)]
    (.executeUpdate st sql)))

(defn checkpoint
  "Read the pending rewrite, or nil if all values use JSON."
  [^Connection conn]
  (when (pos? (count-rows conn
                          "SELECT count(*) FROM sqlite_schema WHERE name = 'vis_json_rewrite'"))
    (with-open [st
                (.createStatement conn)

                rs
                (.executeQuery st
                               (str "SELECT backup, rename, rows_done, rows_total, "
                                    "table_index, after_rowid FROM vis_json_rewrite"))]

      (when (.next rs)
        {:backup (.getString rs 1)
         :rename? (.getBoolean rs 2)
         :rows-done (.getLong rs 3)
         :rows-total (.getLong rs 4)
         :table-index (.getLong rs 5)
         :after (some-> (.getObject rs 6)
                        long)}))))

(defn begin-rewrite!
  "Create the checkpoint in the same transaction that forbids older binaries."
  [^Connection conn backup rename?]
  (let [total (reduce +
                      (for [[table columns] (tables)]
                        (count-rows conn
                                    (str "SELECT count(*) FROM " table
                                         " WHERE " (eligible table columns)))))]
    (execute! conn
              (str "CREATE TABLE IF NOT EXISTS vis_json_rewrite ("
                   "id INTEGER PRIMARY KEY CHECK(id = 1), backup TEXT, rename INTEGER NOT NULL, "
                   "rows_done INTEGER NOT NULL, rows_total INTEGER NOT NULL, "
                   "table_index INTEGER NOT NULL, after_rowid INTEGER)"))
    (with-open [st (.prepareStatement
                     conn
                     "INSERT INTO vis_json_rewrite VALUES (1, ?, ?, 0, ?, 0, NULL)")]
      (.setString st 1 backup)
      (.setBoolean st 2 (boolean rename?))
      (.setLong st 3 (long total))
      (.executeUpdate st))))

(defn- load-batch
  [^Connection conn table columns after]
  (with-open [st (.prepareStatement conn
                                    (str "SELECT rowid, "
                                         (str/join ", " columns)
                                         " FROM "
                                         table
                                         " WHERE ("
                                         (eligible table columns)
                                         ")"
                                         (when (some? after) " AND rowid > ?")
                                         " ORDER BY rowid LIMIT ?"))]
    (when (some? after) (.setLong st 1 (long after)))
    (.setLong st (if (some? after) 2 1) (long *batch-size*))
    (with-open [^ResultSet rs (.executeQuery st)]
      (loop [rows []]
        (if (.next rs)
          (recur (conj rows
                       [(.getLong rs 1)
                        (mapv #(.getBytes rs (int %)) (range 2 (+ 2 (count columns))))]))
          rows)))))

(defn- convert-batch
  [^ExecutorService workers table columns rename? rows]
  (let [encode (fn [[rowid values]]
                 [rowid
                  (mapv (fn [col val]
                          (when val (convert table col rowid val rename?)))
                        columns
                        values)])]
    (if workers
      (let [jobs (mapv (fn [row]
                         (reify
                           Callable
                             (call [_] (encode row))))
                       rows)]
        (mapv (fn [^java.util.concurrent.Future f]
                (try (.get f) (catch ExecutionException e (throw (.getCause e)))))
              (.invokeAll workers jobs)))
      (mapv encode rows))))

(defn- write-batch!
  [^Connection conn table columns rows]
  (with-open [st (.prepareStatement conn
                                    (str "UPDATE "
                                         table
                                         " SET "
                                         (str/join ", " (map #(str % " = ?") columns))
                                         " WHERE rowid = ?"))]
    (doseq [[rowid values] rows]
      (doseq [[i value] (map-indexed vector values)]
        (.setBytes st (int (inc i)) value))
      (.setLong st (int (inc (count columns))) (long rowid))
      (when-not (= 1 (.executeUpdate st))
        (throw (ex-info "Cannot update the stored value" {:table table :rowid rowid}))))))

(defn- save-checkpoint!
  [^Connection conn {:keys [rows-done table-index after]}]
  (with-open
    [st
     (.prepareStatement
       conn
       "UPDATE vis_json_rewrite SET rows_done = ?, table_index = ?, after_rowid = ? WHERE id = 1")]
    (.setLong st 1 (long rows-done))
    (.setLong st 2 (long table-index))
    (if (some? after) (.setLong st 3 (long after)) (.setNull st 3 java.sql.Types/BIGINT))
    (.executeUpdate st)))

(defn- commit-batch!
  [^Connection conn table columns rows cursor]
  (execute! conn "BEGIN IMMEDIATE")
  (try (when (seq rows) (write-batch! conn table columns rows))
       (save-checkpoint! conn cursor)
       (execute! conn "COMMIT")
       (catch Throwable e
         (try (execute! conn "ROLLBACK") (catch Throwable rollback (.addSuppressed e rollback)))
         (throw e))))

(defn rewrite!
  "Resume the rewrite. The caller holds the store migration lock, not a transaction."
  [^Connection conn initial]
  (let [plan
        (vec (tables))

        workers
        (when (> (long *workers*) 1) (Executors/newFixedThreadPool (int *workers*)))]

    (try (loop [{:keys [table-index after rename? rows-done rows-total] :as cursor} initial]
           (migration-progress/*report!* {:rows_done rows-done :rows_total rows-total})
           (if-let [[table columns] (get plan table-index)]
             (let [rows (load-batch conn table columns after)
                   next (if (seq rows)
                          (assoc cursor
                            :after (first (peek rows))
                            :rows-done (+ (long rows-done) (count rows)))
                          (assoc cursor
                            :after nil
                            :table-index (inc (long table-index))))]

               (commit-batch! conn
                              table
                              columns
                              (convert-batch workers table columns rename? rows)
                              next)
               (recur next))
             (do (when-not (= rows-done rows-total)
                   (throw (ex-info "Stored row count changed during migration"
                                   {:rows-done rows-done :rows-total rows-total})))
                 (execute! conn "DELETE FROM vis_json_rewrite WHERE id = 1"))))
         (finally (when workers (.shutdownNow workers))))))

(defn- snapshot-row
  [table row]
  (reduce (fn [r col]
            (let [k (keyword col)]
              (if (some? (get r k)) (update r k #(convert table col (:id row) % true)) r)))
          row
          (get blob-columns table)))

(defn read-snapshot
  "Read a version 1 payload. Convert its row BLOBs before a caller can insert them."
  [payload]
  (let [tree (read-legacy payload)]
    ;; Do not accept records or any other values outside the portable type set.
    (codec/json-document tree)
    (-> tree
        (update-in [:council :entries] #(mapv (partial snapshot-row "council_entry") %))
        (update
          :sessions
          (fn [sessions]
            (mapv (fn [s]
                    (->
                      s
                      (update :state (partial snapshot-row "session_state"))
                      (update :agent (partial snapshot-row "session_agent"))
                      (update
                        :turns
                        (fn [turns]
                          (mapv (fn [turn]
                                  (-> turn
                                      (update :state (partial snapshot-row "session_turn_state"))
                                      (update :iterations
                                              #(mapv (partial snapshot-row "session_turn_iteration")
                                                     %))))
                                turns)))
                      (update :histories
                              (fn [histories]
                                (update-vals
                                  histories
                                  (fn [h]
                                    (-> h
                                        (update :history (partial snapshot-row "activity_history"))
                                        (update :invocations
                                                #(mapv (partial snapshot-row "activity_invocation")
                                                       %)))))))))
                  sessions))))))
