(ns vis
  "Transport and local operations for the Vis guest."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio ByteBuffer]
           [java.nio.channels Channels FileChannel]
           [java.nio.file CopyOption Files LinkOption NoSuchFileException OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributes FileAttribute]
           [java.security MessageDigest]
           [java.util Base64]))

(def ^:dynamic ^:no-doc *invoke* nil)

(def ^:dynamic ^:no-doc *definitions* nil)

(def ^:dynamic ^:no-doc *limits* {})

(def ^:dynamic session nil)

(def ^:dynamic roots {})

(def ^:private registry (atom {}))

(declare ^:private bind-tool! unbind-tool! commit-file! file-info still-named? expand-file)

(defrecord Page [text next-offset is-capped]
  Object
    (toString [_] text))

(defmethod print-method Page [page out] (.write ^java.io.Writer out ^String (:text page)))

(defn- page
  [text offset resume window]
  (with-meta (->Page text offset (some? resume)) {::resume resume ::window window}))

(defn- encode
  [value]
  (cond (bytes? value) {"__vis_bytes__" (.encodeToString (Base64/getEncoder) ^bytes value)}
        (map? value) (into {}
                           (map (fn [[k v]]
                                  [(if (keyword? k) (name k) k) (encode v)]))
                           value)
        (coll? value) (mapv encode value)
        (or (symbol? value) (keyword? value)) (str (if (keyword? value) (name value) value))
        :else value))

(defn- page-request
  [request]
  {"tool" "__vis_page_call__" "args" [request] "kwargs" nil})

(defn- decode-bytes ^bytes [^String data]
  (.decode (Base64/getDecoder) data))

(defn- decode
  [value replay snapshots]
  (let [decode #(decode % replay snapshots)]
    (cond (vector? value) (mapv decode value)
          (not (map? value)) value
          (contains? value "__vis_bytes__") (decode-bytes (get value "__vis_bytes__"))
          (contains? value "__vis_file_error__")
          (let [{:strs [kind message]} (get value "__vis_file_error__")]
            (throw (ex-info message {:file/error-type kind})))
          (contains? value "__vis_write__")
          (let [write (get value "__vis_write__")]
            (commit-file! write (get snapshots (get write "path")))
            (decode (get value "value")))
          (contains? value "__vis_page__")
          (let [{:strs [text next_offset next all data]}
                (get value "__vis_page__")

                resume
                (when next (fn [] (replay (page-request next))))

                window
                (when all (fn [count-arg] (replay (page-request (merge all count-arg)))))]

            (into (page text next_offset resume window) (update-vals (or data {}) decode)))
          (contains? value "__vis_print__") (do (when-some [text (get value "__vis_print__")]
                                                  (println text))
                                                (decode (get value "value")))
          (contains? value "__vis_bind__") (let [{:strs [tools remove]} (get value "__vis_bind__")]
                                             (doseq [id remove]
                                               (unbind-tool! id))
                                             (doseq [row tools]
                                               (bind-tool! row))
                                             (decode (get value "value")))
          (contains? value "__vis_host_task__") (with-meta (get value "__vis_host_task__")
                                                  {:vis/task true})
          (contains? value "__vis_subagent_tasks__") (mapv #(with-meta % {:vis/task true})
                                                           (get value "__vis_subagent_tasks__"))
          (contains? value "__vis_shell_task__") (with-meta value {:vis/task true})
          :else (update-vals value decode))))

(defn- check-writes!
  [reply paths]
  ;; Check the whole reply before decode can write a file.
  (reduce (fn [seen path]
            (when-not (contains? paths path)
              (throw (ex-info (str path ": write path was not sent by this call.") {})))
            (when (contains? seen path)
              (throw (ex-info (str path ": this call returned more than one write for the path.") {})))
            (conj seen path))
          #{}
          (for [value (tree-seq #(or (map? %) (vector? %)) #(if (map? %) (vals %) %) reply)
                :when (and (map? value) (contains? value "__vis_write__"))]
            (get-in value ["__vis_write__" "path"]))))

(defn- send-request
  [{:strs [tool args kwargs]} snapshots]
  (let [reply (*invoke* tool args kwargs)]
    (check-writes! reply snapshots)
    (decode reply #(send-request % {}) snapshots)))

(defn- rpc [tool args kwargs]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (let [{:keys [files file-limit file-mode]} (get @registry tool)
        args (vec args)
        kwargs (when kwargs (encode kwargs))
        request (fn [args] {"tool" tool "args" (mapv encode args) "kwargs" kwargs})
        opened (volatile! [])]
    (try
      (if file-mode
        (let [i (first files)
              pending {"__vis_file_pending__" true}
              _ (send-request (request (assoc args i pending)) {})
              source (get args i)
              {:strs [mode limit] :as read}
              (when (some? source)
                (get (send-request (request (assoc args i (assoc pending "path" (expand-file source)))) {})
                     "__vis_read__"))
              [info snapshot] (file-info read (or limit 0) (or mode file-mode) opened)]
          (send-request (request (assoc args i {"__vis_file__" info}))
                        (if snapshot {(get info "path") snapshot} {})))
        (let [limit (get-in *limits* ["file_limits" tool] file-limit)
              args (reduce (fn [args i]
                             (let [source (get args i)]
                               (if (or (nil? source) (bytes? source) (map? source))
                                 args
                                 (assoc args i {"__vis_file__" (first (file-info source limit nil opened))}))))
                           args files)]
          (send-request (request args) {})))
      (finally (doseq [f @opened] (.close ^FileChannel f))))))

(defn ^:no-doc call [tool & args] (rpc tool args nil))

(defn ^:no-doc unbind-tool!
  [id]
  (locking registry
    (when-let [{:keys [qualified interned?]} (get @registry id)]
      (when interned? (ns-unmap (symbol (namespace qualified)) (symbol (name qualified))))
      (swap! registry dissoc id))))

(defn ^:no-doc bind-tool!
  [{:strs [id name doc contract local prefix keywords keyword_result keyword_items symbol_items files file_limit file_mode]}]
  (locking registry
    (unbind-tool! id)
    (when name
      (let [qualified
            (symbol name)

            space
            (symbol (namespace qualified))

            member
            (symbol (clojure.core/name qualified))

            ns
            (or (find-ns space) (create-ns space))

            existing
            (get (ns-interns ns) member)

            interned?
            (and (not local) (not existing))

            v
            (if interned?
              (intern ns
                      member
                      (fn [& args]
                        (let [args
                              (vec args)

                              tail
                              (peek args)

                              kwargs?
                              (and keywords (map? tail) (seq tail) (every? keyword? (keys tail)))

                              result
                              (rpc (or (first prefix) id)
                                   (into (vec (rest prefix)) (if kwargs? (pop args) args))
                                   (when kwargs? tail))]

                          (cond keyword_result (update-keys result keyword)
                                keyword_items (mapv #(update-keys % keyword) result)
                                symbol_items (mapv symbol result)
                                :else result))))
              existing)]

        (when (or local interned?)
          (when-not v (throw (ex-info (str "Missing local guest binding: " name) {})))
          (alter-meta! v assoc :doc doc :contract contract)
          (swap! registry assoc id {:qualified qualified :interned? interned?
                                    :files files :file-limit file_limit :file-mode file_mode}))))))

(defn defs
  ([] (defs nil))
  ([target] (when *definitions* (*definitions* target))))

(defn next-page
  [page]
  (when-let [resume (::resume (meta page))]
    (resume)))

(defn pages
  ([first-page] (take-while some? (iterate next-page first-page)))
  ([first-page max-pages]
   (when-not (pos-int? max-pages) (throw (ex-info "The page count must be positive." {})))
   (take max-pages (pages first-page))))

(defn- page-window [page count-arg]
  (if-let [window (::window (meta page))]
    (window count-arg)
    (throw (ex-info "The host did not supply a window for this page." {}))))

(defn all
  ([page] (page-window page nil))
  ([page max-pages] (page-window page {"max_pages" (encode max-pages)})))

(defn- expand-file ^java.io.File [path]
  (str/replace-first (str path) #"^(?:\./+)*~(?=/|$)" (fn [_] (System/getProperty "user.home"))))

(defn- absolute-file ^java.io.File [^java.io.File file]
  (.getAbsoluteFile (if-let [root (and (not (.isAbsolute file)) (:project_root_path roots))]
                      (io/file root (.getPath file)) file)))

(defn- file-key [path]
  (.fileKey (Files/readAttributes path BasicFileAttributes (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))))

(defn- file-error [info kind message]
  [(assoc info "state" "error" "error" {"kind" kind "message" message}) nil])

(defn- permission-error? [e]
  (or (= "java.nio.file.AccessDeniedException" (.getName (class e)))
      (str/ends-with? (str (ex-message e)) ": Operation not permitted")))

(defn- file-info [source ^long limit mode opened]
  (if (nil? source)
    (file-error {"path" nil "name" "" "size" nil} "TypeError"
                "argument should be a str or an os.PathLike object where __fspath__ returns a str, not 'NoneType'")
    (let [input (if (map? source) (get source "input") (expand-file source))
          file (if (map? source) (io/file (get source "path")) (absolute-file (io/file input)))
          path (.toPath file)
          info {"path" (if (map? source) (get source "path") (.getPath file))
                "input" input "name" (.getName file) "size" nil}
          writable? (= "write" mode)]
      (try (if (Files/isDirectory path (make-array LinkOption 0))
             [(assoc info "state" "directory") nil]
             (let [target (when writable? (.toRealPath path (make-array LinkOption 0)))
                   key (when target (file-key target))
                   opts (cond-> [StandardOpenOption/READ]
                          writable? (conj StandardOpenOption/WRITE LinkOption/NOFOLLOW_LINKS))
                   f (FileChannel/open (or target path) (into-array OpenOption opts))]
                 (when writable? (vswap! opened conj f))
                 (try (let [size (.size f)
                            data (when (<= size limit)
                                   (.readNBytes (Channels/newInputStream f) (int (inc limit))))]
                        (cond (and writable? (not (still-named? path target key)))
                              (file-error info "RuntimeError" (str path ": file changed during the call; no edit was written."))
                              (and data (<= (alength ^bytes data) limit))
                              [(assoc info "state" "ok" "size" (alength ^bytes data) "data" data)
                               (when writable? {:target target :key key :original data :channel f})]
                              :else [(assoc info "state" "large" "size" (max size (inc limit))) nil]))
                      (finally (when-not writable? (.close f))))))
           (catch NoSuchFileException _ [(assoc info "state" "missing") nil])
           (catch java.io.IOException e
             (if mode
               (cond (permission-error? e)
                     (file-error info "PermissionError" (ex-message e))
                     (or (= "java.nio.file.NotDirectoryException" (.getName (class e)))
                         (str/ends-with? (str (ex-message e)) ": Not a directory"))
                     (file-error info "NotADirectoryError" (ex-message e))
                     :else (file-error info "OSError" (ex-message e)))
               (throw e)))))))

(defn ^:no-doc source-bytes [source ^long limit]
  (let [{:strs [state data path]} (if (bytes? source) {"state" "ok" "data" source}
                                     (first (file-info source limit nil nil)))]
    (case state
      "missing" (throw (NoSuchFileException. path))
      "directory" (throw (ex-info (str path ": Is a directory") {}))
      (if (and data (<= (alength ^bytes data) limit)) data
          (throw (ex-info (str "The file is larger than " limit " bytes.") {}))))))

(defn- digest [^bytes data]
  (format "%064x" (java.math.BigInteger. 1 (.digest (MessageDigest/getInstance "SHA-256") data))))

(defn- still-named? [path target key]
  (try (and key (= target (.toRealPath path (make-array LinkOption 0))) (= key (file-key target)))
       (catch java.io.IOException _ false)))

(defn- create-sibling-temp [target]
  (Files/createTempFile (.getParent target) ".vis-edit-" ".tmp" (make-array FileAttribute 0)))

(defn- replacement-refused? [e]
  (or (permission-error? e)
      ;; Babashka does not expose FileSystemException or its getReason method.
      (and (= "java.nio.file.FileSystemException" (.getName (class e)))
           (str/ends-with? (str (ex-message e)) ": Read-only file system"))))

(defn- commit-file! [{:strs [path data expect]} {:keys [target key original channel]}]
  (let [name (.toPath (io/file path))
        changed (fn [] (ex-info (str path ": file changed during the call; no edit was written.")
                                 {:file/error-type "RuntimeError"}))]
    (when-not (and (= expect (digest original)) (still-named? name target key))
      (throw (changed)))
    (let [data (decode-bytes (get data "__vis_bytes__"))
          ^FileChannel f channel
          verify! (fn []
                    (.position f 0)
                    (when-not (and (= expect (digest (.readNBytes (Channels/newInputStream f) (inc (alength ^bytes original)))))
                                   (still-named? name target key))
                      (throw (changed))))]
      (try (let [tmp (create-sibling-temp target)]
             (try (with-open [out (io/output-stream (.toFile tmp))] (.write out data))
                  (try (let [mode (Files/getAttribute target "unix:mode" (make-array LinkOption 0))]
                         (Files/setAttribute tmp "unix:mode" (int (bit-and mode 8r7777)) (make-array LinkOption 0)))
                       (catch UnsupportedOperationException _ nil))
                  (verify!)
                  (Files/move tmp target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                StandardCopyOption/REPLACE_EXISTING]))
                  (finally (Files/deleteIfExists tmp))))
           (catch java.io.IOException e
             (when-not (replacement-refused? e) (throw e))
             ;; An exact-file grant can forbid the temporary file. The check and the write are not atomic.
             (verify!)
             (.position f 0)
             (let [buffer (ByteBuffer/wrap data)]
               (while (.hasRemaining buffer) (.write f buffer)))
             (.truncate f (alength data)))))))

(defn gather
  [& thunks]
  (let [tasks
        (mapv #(future (try {:value (%)} (catch Throwable t {:error t}))) thunks)

        results
        (mapv deref tasks)]

    (when-let [[slot failure] (first (keep-indexed (fn [i r]
                                                     (when-let [e (:error r)]
                                                       [i e]))
                                                   results))]
      (throw (ex-info (str "Gather call " (inc slot) " failed: " (ex-message failure))
                      {:slot slot}
                      failure)))
    (mapv :value results)))
