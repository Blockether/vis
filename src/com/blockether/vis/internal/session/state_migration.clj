(ns com.blockether.vis.internal.session.state-migration
  "Convert pinned revisions without reading their runtime data."
  (:require [charred.api :as json]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint])
  (:import (java.io ByteArrayOutputStream File)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption OpenOption)
           (java.util.zip ZipEntry ZipOutputStream)))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private no-links (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- manifest!
  [^File dir]
  (let [path (.resolve (.toPath dir) "manifest.json")
        limit (* 16 1024 1024)]
    (when-not (and (Files/isDirectory (.toPath dir) no-links)
                   (Files/isRegularFile path no-links))
      (throw (checkpoint/snapshot-fault :unknown-state-artifact)))
    (with-open [in (Files/newInputStream path no-follow)]
      (let [raw (.readNBytes in (inc limit))]
        (when (> (alength raw) limit) (throw (checkpoint/snapshot-fault :artifact-size)))
        (json/read-json (String. raw StandardCharsets/UTF_8))))))

(defn- seal
  "Copy the flat revision as a ZIP with no metadata from the host filesystem."
  ^bytes [^File dir]
  (when-not (Files/isDirectory (.toPath dir) no-links)
    (throw (checkpoint/snapshot-fault :unknown-state-artifact)))
  (let [files
        (sort-by #(.getName ^File %) (.listFiles dir))

        output
        (ByteArrayOutputStream.)]

    (when-not (<= 1 (count files) 20000) (throw (checkpoint/snapshot-fault :artifact-count)))
    (with-open [zip (ZipOutputStream. output)]
      (.setLevel zip 0)
      (reduce (fn [room ^File file]
                (let [name (.getName file)
                      path (.toPath file)]

                  (when-not (and (re-matches #"[A-Za-z0-9._-]{1,128}" name)
                                 (Files/isRegularFile path no-links))
                    (throw (checkpoint/snapshot-fault :unknown-state-artifact)))
                  (with-open [in (Files/newInputStream path no-follow)]
                    (let [raw (.readNBytes in (int (inc (long room))))]
                      (when (> (alength raw) (long room))
                        (throw (checkpoint/snapshot-fault :artifact-size)))
                      (doto zip
                        (.putNextEntry (doto (ZipEntry. name) (.setTime 0)))
                        (.write raw)
                        (.closeEntry))
                      (- (long room) (alength raw))))))
              (- checkpoint/migration-limit (* 8 1024 1024))
              files))
    (.toByteArray output)))

(defn- revisions
  [catalog]
  (distinct (keep identity
                  (concat [(get catalog "live")]
                          (vals (get catalog "turns"))
                          (map #(get % "revision") (get catalog "receipts"))))))

(defn- replace-refs
  [catalog replacements]
  (let [replace #(get replacements % %)]
    (-> catalog
        (dissoc "owner")
        (update "epoch" inc)
        (update "live" replace)
        (update "turns" #(update-vals (or % {}) replace))
        (update "receipts"
                #(mapv (fn [row]
                         (update row "revision" replace))
                       %))
        (update "migration_backups" #(vec (distinct (concat % (keys replacements))))))))

(defn restore!
  "Restore the selected state. For a format change, convert all retained references,
   verify the new live revision by restoring it, and publish once under the commit lock.
   `convert!` receives the original format and sealed files; `replay!` receives the
   selected state. `read!` prepares the chosen revision under the snapshot pin."
  [sid format source-file convert! replay! read!]
  (let [state
        (checkpoint/with-snapshot-lock
          sid
          (let [catalog (checkpoint/read-catalog sid)
                live (get catalog "live")]

            (when (get catalog "deleted") (throw (checkpoint/snapshot-fault :deleted)))
            (let [old (into (sorted-map)
                            (keep (fn [rev]
                                    (let [manifest (manifest! (checkpoint/revision-dir sid rev))
                                          from (select-keys manifest (keys format))]

                                      (when (not= rev (get manifest "revision"))
                                        (throw (checkpoint/snapshot-fault :invalid-revision)))
                                      (when (not= format from) [rev [from manifest]]))))
                            (revisions catalog))]
              (if (empty? old)
                (read! live)
                (let [staged (volatile! {})]
                  (try
                    (doseq [[rev [from manifest]] old]
                      (let [raw (convert! from (seal (checkpoint/revision-dir sid rev)))
                            next (checkpoint/stage!
                                   sid
                                   nil
                                   format
                                   source-file
                                   0
                                   (byte-array 0)
                                   (fn [dir _ _]
                                     (assoc (select-keys manifest ["inventory" "omissions"])
                                       "transfer" (checkpoint/stage-blob! dir
                                                                          nil
                                                                          checkpoint/migration-limit
                                                                          raw))))]

                        (vswap! staged assoc rev (get next "revision"))))
                    (let [catalog (replace-refs catalog @staged)]
                      (when-let [saved
                                 (read! (get catalog "live"))]
                        (replay! saved))
                      (checkpoint/write-catalog! sid catalog)
                      nil)
                    (catch Exception e
                      (doseq [rev (vals @staged)]
                        (checkpoint/delete-tree! (checkpoint/revision-dir sid rev)))
                      (throw (ex-info "Vis could not migrate the saved session state. The saved data was retained."
                                       {:type :runtime-state-migration :status 409
                                        :runtime-id (get format "runtime_id")}
                                       e)))))))))]
    (when state (replay! state))))
