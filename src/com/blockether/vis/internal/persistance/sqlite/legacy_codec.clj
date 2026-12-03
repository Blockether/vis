(ns com.blockether.vis.internal.persistance.sqlite.legacy-codec
  "The only reader of the retired binary format: store upgrade and version 1 snapshot import."
  (:require [clojure.walk :as walk]
            [com.blockether.vis.internal.storage-codec :as codec]
            [taoensso.nippy :as nippy])
  (:import (java.io File)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)
           (java.sql Connection ResultSet)
           (java.time Instant)))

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

(defn- read-batch
  [^ResultSet rs]
  (loop [rows []]
    (if (.next rs) (recur (conj rows [(.getLong rs 1) (.getBytes rs 2)])) rows)))

(defn- rewrite-column!
  [^Connection conn table column rename?]
  (let [where
        (if (= "extension_aggregate" table)
          (str " WHERE typeof(" column ") = 'blob'")
          (str " WHERE " column " IS NOT NULL"))

        count-sql
        (str "SELECT count(*) FROM " table where)

        before
        (count-rows conn count-sql)

        select-sql
        (str "SELECT rowid, " column " FROM " table where)

        converted
        (with-open [first-rows
                    (.prepareStatement conn (str select-sql " ORDER BY rowid LIMIT 32"))

                    next-rows
                    (.prepareStatement conn
                                       (str select-sql " AND rowid > ? ORDER BY rowid LIMIT 32"))

                    update-row
                    (.prepareStatement conn
                                       (str "UPDATE " table " SET " column " = ? WHERE rowid = ?"))]

          (loop [rows
                 (with-open [rs (.executeQuery first-rows)]
                   (read-batch rs))

                 converted
                 0]

            (if (seq rows)
              (do (doseq [[rowid data] rows]
                    (.setBytes update-row 1 (convert table column rowid data rename?))
                    (.setLong update-row 2 (long rowid))
                    (when-not (= 1 (.executeUpdate update-row))
                      (throw (ex-info "Cannot update the stored value"
                                      {:table table :column column :rowid rowid}))))
                  (.setLong next-rows 1 (long (first (peek rows))))
                  (recur (with-open [rs (.executeQuery next-rows)]
                           (read-batch rs))
                         (+ converted (count rows))))
              converted)))]

    (when-not (= before converted (count-rows conn count-sql))
      (throw (ex-info "Stored value count changed during migration" {:table table :column column})))
    converted))

(defn rewrite!
  "Replace legacy BLOBs and check all affected row counts. The caller owns the transaction."
  [^Connection conn rename?]
  (into (sorted-map)
        (for [[table columns]
              blob-columns

              :let [sql
                    (str "SELECT count(*) FROM " table)

                    before
                    (count-rows conn sql)

                    converted
                    (reduce + (map #(rewrite-column! conn table % rename?) columns))]]

          (do (when-not (= before (count-rows conn sql))
                (throw (ex-info "Table row count changed during migration" {:table table})))
              [table {:rows before :values converted}]))))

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
