(ns vis
  "Transport and local operations for the Vis guest."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio ByteBuffer]
           [java.nio.channels Channels FileChannel]
           [java.nio.file CopyOption Files LinkOption NoSuchFileException OpenOption StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64]))

(def ^:dynamic ^:no-doc *invoke* nil)

(def ^:dynamic ^:no-doc *definitions* nil)

(def ^:dynamic ^:no-doc *limits* {})

(def ^:dynamic session nil)

(def ^:dynamic roots {})

(def ^:private registry (atom {}))

(declare ^:private rpc bind-tool! unbind-tool! commit-file! file-info)

(defrecord Page [text next-offset is-capped]
  Object
    (toString [_] text))

(defmethod print-method Page [page out] (.write ^java.io.Writer out ^String (:text page)))

(defn- page
  [text offset resume]
  (with-meta (->Page text offset (some? resume)) (when resume {::resume resume})))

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

(defn- decode
  [value]
  (cond (vector? value) (mapv decode value)
        (not (map? value)) value
        (contains? value "__vis_bytes__") (.decode (Base64/getDecoder)
                                                   ^String (get value "__vis_bytes__"))
        (contains? value "__vis_write__") (do (commit-file! (get value "__vis_write__"))
                                              (decode (get value "value")))
        (contains? value "__vis_page__")
        (let [{:strs [text next_offset next data]}
              (get value "__vis_page__")

              resume
              (when next
                (fn []
                  (rpc (get next "tool") (get next "args") (get next "kwargs"))))]

          (into (page text next_offset resume) (update-vals (or data {}) decode)))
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
        :else (update-vals value decode)))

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

(defn- rpc
  [tool args kwargs]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (let [{:keys [files file-limit]} (get @registry tool)
        limit (get-in *limits* ["file_limits" tool] file-limit)
        sources (into {} (keep (fn [i]
                                 (let [source (get (vec args) i)]
                                   (when-not (or (nil? source) (map? source) (bytes? source))
                                     [i (file-info source limit)])))) files)
        paths (into #{} (comp (filter #(= "ok" (get % "state"))) (map #(get % "path"))) (vals sources))
        args (reduce-kv (fn [args i info] (assoc args i {"__vis_file__" info})) (vec args) sources)
        reply (*invoke* tool (mapv encode args) (when kwargs (encode kwargs)))]
    (check-writes! reply paths)
    (decode reply)))

(defn ^:no-doc call [tool & args] (rpc tool args nil))

(defn ^:no-doc unbind-tool!
  [id]
  (locking registry
    (when-let [{:keys [qualified interned?]} (get @registry id)]
      (when interned? (ns-unmap (symbol (namespace qualified)) (symbol (name qualified))))
      (swap! registry dissoc id))))

(defn ^:no-doc bind-tool!
  [{:strs [id name doc contract local prefix keywords keyword_result keyword_items symbol_items files file_limit]}]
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
                                    :files files :file-limit file_limit}))))))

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

(defn all
  ([page] (str/join "\n" (map str (pages page))))
  ([page max-pages]
   (let [shown (vec (pages page max-pages))]
     (str/join "\n" (cond-> shown (get (peek shown) "footer") (conj (get (peek shown) "footer")))))))

(defn- project-file ^java.io.File [path]
  (let [f (io/file (str/replace-first (str path) #"^~(?=/|$)" (System/getProperty "user.home")))]
    (.getAbsoluteFile (if-let [root (and (not (.isAbsolute f)) (:project_root_path roots))]
                        (io/file root (.getPath f)) f))))

(defn- file-info [source ^long limit]
  (let [file (project-file source)
        path (.toPath file)
        info {"path" (.getPath file) "name" (.getName file) "size" nil}]
    (try (if (Files/isDirectory path (make-array LinkOption 0))
           (assoc info "state" "directory")
           (with-open [f (FileChannel/open path (into-array OpenOption [StandardOpenOption/READ]))]
             (let [size (.size f)
                   data (when (<= size limit) (.readNBytes (Channels/newInputStream f) (int limit)))
                   size (.size f)]
               (if (and data (<= size limit))
                 (assoc info "state" "ok" "size" (alength ^bytes data) "data" data)
                 (assoc info "state" "large" "size" size)))))
         (catch NoSuchFileException _ (assoc info "state" "missing")))))

(defn ^:no-doc source-bytes [source ^long limit]
  (let [{:strs [state data path]} (if (bytes? source) {"state" "ok" "data" source}
                                     (file-info source limit))]
    (case state
      "missing" (throw (NoSuchFileException. path))
      "directory" (throw (ex-info (str path ": Is a directory") {}))
      (if (and data (<= (alength ^bytes data) limit)) data
          (throw (ex-info (str "The file is larger than " limit " bytes.") {}))))))

(defn- digest [^FileChannel f]
  (let [md (MessageDigest/getInstance "SHA-256") buffer (ByteBuffer/allocate 65536)]
    (loop []
      (when (pos? (.read f buffer))
        (.update md (.flip buffer))
        (.clear buffer)
        (recur)))
    (format "%064x" (java.math.BigInteger. 1 (.digest md)))))

(defn- commit-file! [{:strs [path data expect]}]
  (let [target (.toRealPath (.toPath (project-file path)) (make-array LinkOption 0))
        tmp (Files/createTempFile (.getParent target) ".vis-edit-" ".tmp" (make-array FileAttribute 0))]
    (try (with-open [out (io/output-stream (.toFile tmp))] (.write out ^bytes (decode data)))
         (try (Files/setPosixFilePermissions tmp (Files/getPosixFilePermissions target (make-array LinkOption 0)))
              (catch UnsupportedOperationException _ nil))
         ;; Opening the target for write checks its policy before replacing it.
         (with-open [f (FileChannel/open target (into-array OpenOption [StandardOpenOption/READ
                                                                      StandardOpenOption/WRITE
                                                                      LinkOption/NOFOLLOW_LINKS]))]
           (when-not (= expect (digest f))
             (throw (ex-info (str path ": file changed during the call; no edit was written.") {}))))
         (Files/move tmp target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                       StandardCopyOption/REPLACE_EXISTING]))
         (finally (Files/deleteIfExists tmp)))))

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
