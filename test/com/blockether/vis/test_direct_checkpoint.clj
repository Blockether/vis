(ns com.blockether.vis.test-direct-checkpoint
  "The old checkpoint codec for direct guest compatibility tests."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.runtime :as guest]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel]))

(set! *warn-on-reflection* true)

(def ^:private session-defs-max-bytes
  "Cap on ONE session's persisted snapshot: helper source plus saved variables.
   The guest budgets its UTF-8 snapshot and names what does not fit. Keep this
   check for old workers and invalid replies."
  8388608)

(def ^:private last-session-defs
  "session-id -> `{:text :id}`: the snapshot text last read, so an unchanged toolbox
   re-writes nothing, and the guest's id for it, so the next snapshot can send only
   what changed."
  (atom {}))

(def ^:private spill-value-max-bytes (* 32 1024 1024))

(def ^:private spill-max-bytes "Cap on the spill files of ONE session together." (* 128 1024 1024))

(defn- apply-snapshot-delta
  "Rebuild snapshot text from `base` and delta `ops`. A `[start end]` op copies that
   part of `base`, and a string op is new text. Answers nil when an op does not fit
   or the result is not `length` long."
  [^String base ops length]
  (when
    (and base (sequential? ops) (int? length) (<= 0 (long length) (long session-defs-max-bytes)))
    (let [sb
          (StringBuilder. (int length))

          fits?
          (fn [op]
            (cond (string? op) (do (.append sb ^String op) true)
                  (and (sequential? op) (= 2 (count op)) (every? int? op))
                  (let [start
                        (long (first op))

                        end
                        (long (second op))]

                    (when (<= 0 start end (.length base))
                      (.append sb base (int start) (int end))
                      true))
                  :else false))]

      (when (and (every? fits? ops) (= (.length sb) (long length))) (.toString sb)))))

(defn- snapshot-text
  "Decode snapshot text within a bounded UTF-8 buffer. A delta rebuilds the text from
   `base`, the text that the host read last."
  [snapshot base]
  (cond (:text-zlib snapshot) (let [limit (long session-defs-max-bytes)]
                                (with-open [stream (java.util.zip.InflaterInputStream.
                                                     (java.io.ByteArrayInputStream.
                                                       (.decode (java.util.Base64/getDecoder)
                                                                ^String (:text-zlib snapshot))))]
                                  (let [raw (.readNBytes stream (int (inc limit)))]
                                    (when (> (alength raw) limit)
                                      (throw (checkpoint/snapshot-fault :snapshot-size-limit)))
                                    (String. raw java.nio.charset.StandardCharsets/UTF_8))))
        (contains? snapshot :text-delta)
        (apply-snapshot-delta base (:text-delta snapshot) (:length snapshot))
        :else (:text snapshot)))

(def ^:private guest-budget-ms 5000)

(defn- within-budget
  "`thunk`'s value, or nil when it did not come back inside [[guest-budget-ms]].

   The abandoned thread finishes on its own time and its answer is dropped: a
   guest call cannot be cancelled, so the only thing to give up is the WAIT."
  [thunk]
  (let [pending
        (future (try (thunk) (catch Throwable _ nil)))

        answer
        (deref pending (long guest-budget-ms) ::over-budget)]

    (when-not (= answer ::over-budget) answer)))

(defn- guest-error-type
  "Get the exception type from a guest error."
  [^Throwable t]
  (some->> (ex-message t)
           (re-find #"^vis-python: ([A-Za-z_][\w.]*)(?::|$)")
           second))

(defn- snapshot-guest-value
  [session expr]
  (let [pending
        (future (try (or (#'env/read-json (#'env/py-run session expr)) :invalid-snapshot-reply)
                     (catch Throwable t
                       ;; Guest exception text can include session data. Log only the classes.
                       (tel/log! {:level :warn
                                  :id ::snapshot-guest-failed
                                  :data {:error-class (.getName (class t))
                                         :error-type (:type (ex-data t))
                                         :guest-type (guest-error-type t)}})
                       :snapshot-guest-error)))

        value
        (deref pending (long guest-budget-ms) :snapshot-guest-timeout)]

    (if (keyword? value) (throw (checkpoint/snapshot-fault value)) value)))

(defn capture-snapshot
  [session sid]
  (let [held
        (get @last-session-defs sid)

        fetch
        (fn [base]
          (snapshot-guest-value session
                                (str "__import__('vis_snapshot').snapshot(globals(), "
                                     spill-value-max-bytes
                                     ", "
                                     spill-max-bytes
                                     ", "
                                     (if (string? base) (env/py-json-literal base) "None")
                                     ")")))

        snap
        (fetch (:id held))

        src
        (snapshot-text snap (:text held))]

    (if (and (nil? src) (contains? snap :text-delta))
      (let [snap (fetch nil)]
        [snap (snapshot-text snap nil)])
      [snap src])))

(defn- split-native-source
  [session ^String src]
  (if (str/blank? src)
    [src {} {} {} {}]
    (let [[values lost source bindings :as result]
          (snapshot-guest-value
            session
            (str "(lambda parts: [*parts, "
                 "[(s.lineno, s.end_lineno, type(s).__name__, "
                 "__vis_assigned_names__([s]), "
                 "isinstance(s, __vis_ast__.Assign) and not isinstance(s.value, __vis_ast__.Name)) "
                 "for s in __vis_ast__.parse(parts[2]).body]])"
                 "(__vis_split_snapshot__("
                 (guest/source-string src)
                 "))"))]
      (when-not (and (= 4 (count result))
                     (map? values)
                     (map? lost)
                     (string? source)
                     (vector? bindings)
                     (<= (count bindings) 10000))
        (throw (checkpoint/snapshot-fault :invalid-capture)))
      (let [lines (str/split source #"\n" -1)
            [lines literals inventory]
            (reduce (fn [[lines literals inventory] [start end kind names literal?]]
                      (let [line (dec (long start))
                            kind (case kind
                                   "Import"
                                   "import"

                                   "ImportFrom"
                                   "import"

                                   "ClassDef"
                                   "class"

                                   "FunctionDef"
                                   "function"

                                   "AsyncFunctionDef"
                                   "function"

                                   "Assign"
                                   (if literal? "variable" "alias")

                                   nil)
                            form (when kind (str/join "\n" (subvec lines line end)))
                            info (cond-> {"kind" kind "line" start "end_line" end}
                                   (= kind "import")
                                   (assoc "statement" form))]

                        (cond literal? (let [nm (first names)]
                                         [(reduce #(assoc %1 %2 "") lines (range line end))
                                          (assoc literals nm {:form form :line start :end end})
                                          (assoc inventory nm info)])
                              kind [lines literals (reduce #(assoc %1 %2 info) inventory names)]
                              :else [lines literals inventory])))
                    [lines {} {}]
                    bindings)]

        [(str/join "\n" lines) (update-keys values name) (update-keys lost name) literals
         inventory]))))

(defn- saved-inventory
  [inventory pickles literals spills losses]
  (let [row (fn [item codec]
              (assoc item
                "kind" "variable"
                "codec" codec))]
    (into (sorted-map)
          (concat inventory
                  (map (fn [[nm item]]
                         [nm (row item "pickle")])
                       pickles)
                  (map (fn [[nm item]]
                         [nm (row item "python-literal")])
                       literals)
                  (map (fn [[nm item]]
                         [nm (row (dissoc item "transport_digest") (get item "kind"))])
                       spills)
                  (map (fn [[nm why]]
                         [nm {"kind" "omitted" "reason" why}])
                       losses)))))

(defn- spill-data
  [session value-name]
  (when-let [data (within-budget #(#'env/guest-value
                                    session
                                    (str "__import__('vis_snapshot').spill_data(globals(), "
                                         (env/py-json-literal value-name)
                                         ")")))]
    (try (.decode (java.util.Base64/getDecoder) ^String data)
         (catch IllegalArgumentException _ nil))))

(defn- stage-pickles!
  [dir prior pickles omissions]
  (reduce-kv (fn [[saved lost] nm b64]
               (try (let [raw (.decode (java.util.Base64/getDecoder) ^String b64)]
                      (if (> (alength raw) (* 1024 1024))
                        [saved (assoc lost nm "pickle is over the 1 MiB limit")]
                        [(assoc saved nm (checkpoint/stage-blob! dir prior (* 1024 1024) raw))
                         lost]))
                    (catch IllegalArgumentException _
                      [saved (assoc lost nm "pickle transport was not valid base64")])))
             [{} omissions]
             pickles))

(declare checkpoint-session-turn!)

(defn- stage-checkpoint!
  [session sid old-rev snap src]
  (let [[^String source pickles omissions literals inventory] (split-native-source session src)]
    (checkpoint/stage!
      sid
      old-rev
      env/snapshot-format
      "helpers.py"
      session-defs-max-bytes
      (util/utf8 source)
      (fn [dir old-dir old]
        (let [[pickles omissions] (stage-pickles! dir old-dir pickles omissions)
              literals (into {}
                             (map (fn [[nm {:keys [form line end]}]]
                                    [nm
                                     (assoc (checkpoint/stage-blob! dir
                                                                    old-dir
                                                                    session-defs-max-bytes
                                                                    (util/utf8 form))
                                       "line" line
                                       "end_line" end)]))
                             literals)
              [spills misses _]
              (reduce
                (fn [[spills misses room] {:keys [name kind size digest]}]
                  (let [previous (get-in old ["spills" name])
                        valid? (and (string? name)
                                    (contains? #{"str" "bytes"} kind)
                                    (integer? size)
                                    (<= 0 size spill-value-max-bytes room)
                                    (string? digest)
                                    (re-matches #"[0-9a-f]{32}|[0-9a-f]{64}" digest))
                        item
                        (when valid?
                          (if (and previous
                                   (= [digest size kind]
                                      (mapv previous ["transport_digest" "size" "kind"])))
                            (let [hash (get previous "digest")]
                              (checkpoint/read-artifact (checkpoint/blob-file old-dir hash)
                                                        size
                                                        spill-value-max-bytes
                                                        hash)
                              (checkpoint/link-file! (checkpoint/blob-file old-dir hash)
                                                     (checkpoint/blob-file dir hash))
                              previous)
                            (when-let [data (spill-data session name)]
                              (when (and (= size (alength ^bytes data))
                                         (= digest (checkpoint/digest-bytes digest data)))
                                (assoc
                                  (checkpoint/stage-blob! dir old-dir spill-value-max-bytes data)
                                  "kind" kind
                                  "transport_digest" digest)))))]

                    (if item
                      [(assoc spills name item) misses (- room size)]
                      [spills (assoc misses name "spill was not captured or verified") room])))
                [{} omissions spill-max-bytes]
                (:spill snap))
              unresolved (apply dissoc misses (keys spills))]

          {"inventory" (saved-inventory inventory pickles literals spills unresolved)
           "literals" literals
           "pickles" pickles
           "spills" spills
           "omissions" unresolved})))))

(defonce ^:private snapshot-process-id (str (random-uuid)))

(defn- snapshot-worker-generation [session] (str snapshot-process-id "/" session))

(defn begin-snapshot!
  [session sid turn-run]
  (when (and session (not (env/python-context-disposed? session)))
    (checkpoint/begin-snapshot! sid turn-run (snapshot-worker-generation session))))

(defn snapshot-receipt [sid owner] (checkpoint/snapshot-receipt sid owner))

(defn persist-session-defs!
  "Save a live snapshot without a turn slot. Returns the new source file, if it changed."
  [session sid]
  (let [{:keys [status revision]} (checkpoint-session-turn! session sid nil)]
    (when (contains? #{:committed :partial} status)
      (let [file (io/file (checkpoint/revision-dir sid revision) "helpers.py")]
        (when (.isFile file) file)))))

(defn forget-session-defs!
  "Drop `session-id`'s entry from the in-memory dedup memo. The on-disk snapshot
   deliberately SURVIVES — it is what a later process restores from."
  [session-id]
  (when session-id (swap! last-session-defs dissoc session-id) nil))

(defn checkpoint-session-turn!
  "Capture guest state. The host publishes the revision."
  ([session sid turn-id]
   (checkpoint-session-turn! session
                             sid
                             turn-id
                             (begin-snapshot! session sid turn-id)
                             (fn [f]
                               (f))
                             true))
  ([session sid turn-id owner while-current! publish-mode]
   (let [captured (volatile! nil)]
     (checkpoint/publish! sid
                          turn-id
                          (snapshot-worker-generation session)
                          owner
                          ;; Only the final check and catalog write share the disposal lock.
                          (fn [commit!]
                            (while-current! #(env/with-context-disposal-lock! commit!)))
                          publish-mode
                          #(not (env/python-context-disposed? session))
                          (fn [previous]
                            (let [[snap src] (capture-snapshot session sid)]
                              (when-not (string? src)
                                (throw (checkpoint/snapshot-fault :missing-snapshot-text)))
                              (when (> (alength (util/utf8 src)) (long session-defs-max-bytes))
                                (throw (checkpoint/snapshot-fault :snapshot-size-limit)))
                              (let [manifest (stage-checkpoint! session sid previous snap src)]
                                (vreset! captured {:text src :id (:id snap)})
                                manifest)))
                          #(swap! last-session-defs assoc sid @captured)))))

(defn- read-values
  [dir items limit total]
  (first (reduce-kv
           (fn [[values room] nm item]
             (let [{size "size" digest "digest" kind "kind"} item]
               (try (let [raw (checkpoint/read-artifact (checkpoint/blob-file dir digest)
                                                        size
                                                        (min (long limit) (long room))
                                                        digest)]
                      [(assoc values nm {:raw raw :kind kind}) (- (long room) (long size))])
                    (catch Exception _
                      [(assoc values nm {:error "snapshot value failed verification"}) room]))))
           [{} total]
           (or items {}))))

(defn- read-revision
  [sid revision]
  (let [dir
        (checkpoint/revision-dir sid revision)

        manifest
        (#'env/read-manifest sid revision)

        {size "size" digest "digest" path "path" encoding "encoding"}
        (get manifest "source")]

    {:source (try (when-not (= ["helpers.py" "utf-8"] [path encoding])
                    (throw (checkpoint/snapshot-fault :incompatible-source)))
                  (String.
                    (checkpoint/read-artifact (io/file dir path) size session-defs-max-bytes digest)
                    java.nio.charset.StandardCharsets/UTF_8)
                  (catch Exception e
                    (throw (ex-info "Snapshot source could not be read"
                                    (assoc (ex-data e)
                                      :lost (zipmap (keys (get manifest "inventory"))
                                                    (repeat "snapshot source could not be read")))
                                    e))))
     :literals
     (into
       {}
       (map (fn [[nm item]]
              [nm
               (merge item (select-keys (get-in manifest ["literals" nm]) ["line" "end_line"]))]))
       (read-values dir (get manifest "literals") session-defs-max-bytes session-defs-max-bytes))
     :pickles (read-values dir (get manifest "pickles") (* 1024 1024) (* 4 1024 1024))
     :spills (read-values dir (get manifest "spills") spill-value-max-bytes spill-max-bytes)
     :omissions (get manifest "omissions")}))

(defn- restore-source
  [{:keys [source literals pickles omissions spills]}]
  (let [source
        (if (seq literals)
          (str/join
            "\n"
            (reduce (fn [lines {:keys [raw] start "line" end "end_line"}]
                      (if raw
                        (let [fragment (str/split (String. ^bytes raw
                                                           java.nio.charset.StandardCharsets/UTF_8)
                                                  #"\n"
                                                  -1)]
                          (when-not (and (<= 1 start end (count lines))
                                         (= (count fragment) (inc (- (long end) (long start)))))
                            (throw (checkpoint/snapshot-fault :literal-range)))
                          (reduce-kv (fn [xs i line]
                                       (assoc xs (+ (dec (long start)) (long i)) line))
                                     lines
                                     fragment))
                        lines))
                    (str/split source #"\n" -1)
                    (vals literals)))
          source)

        values
        (into {}
              (keep (fn [[nm {:keys [raw]}]]
                      (when raw [nm (.encodeToString (java.util.Base64/getEncoder) raw)])))
              pickles)

        lost
        (merge omissions (zipmap (keys spills) (repeat "spill was not restored")))]

    (str source
         "\n__vis_values__ = "
         (env/ctx->python-str values)
         "\n__vis_unsaved__ = "
         (env/ctx->python-str lost)
         "\n")))

(defn- restore-spills!
  [session spills names]
  (reduce
    (fn [report nm]
      (let [{:keys [raw kind error]} (get spills nm)]
        (cond
          error (assoc-in report [:lost nm] error)
          (and raw (contains? #{"bytes" "str"} kind))
          (try
            (if (true?
                  (#'env/guest-value
                   session
                   (str
                     "(globals().setdefault('__vis_boot_names__', set(globals())) is not None and "
                     (env/py-json-literal nm)
                     " not in (__vis_protected_names__ or ()) and "
                     "__import__('vis_snapshot').unspill(globals(), **"
                     (env/py-json-literal {"name" nm
                                           "kind" kind
                                           "data" (.encodeToString (java.util.Base64/getEncoder)
                                                                   raw)})
                     "))")))
              (update report :restored conj nm)
              report)
            (catch Exception _ (assoc-in report [:lost nm] "snapshot value could not be restored")))
          :else report)))
    {:restored #{} :lost {}}
    names))

(defn- store-restore-report!
  [session report restored failures]
  (let [lost (merge (apply dissoc (update-keys (:lost report) name) restored) failures)]
    (swap! @#'env/restore-reports assoc
      session
      {:lost lost
       :held (into restored
                   (map name)
                   (concat (mapcat report [:functions :classes :variables :imports])
                           (keys lost)))})))

(defn restore-session-defs!
  "Restore exactly one revision. Pin its bytes before entering the guest."
  [session sid]
  (when (and session sid)
    (try
      (let [[epoch captured] (checkpoint/read-live sid #(when % (read-revision sid %)))]
        (when captured
          (let [{:keys [spills pickles literals]} captured
                {:keys [restored lost]} (restore-spills! session spills (keys spills))
                n
                (#'env/guest-value
                 session
                 (str "__vis_restore_defs__(" (guest/source-string (restore-source captured)) ")"))
                report (#'env/guest-value session "__vis_restore_report__")
                failures (into lost
                               (keep (fn [[nm item]]
                                       (when-let [error (:error item)]
                                         [nm error])))
                               (concat pickles literals))]

            (checkpoint/with-snapshot-lock sid
                                           (let [catalog (checkpoint/read-catalog sid)]
                                             (when-not (= epoch (get catalog "epoch"))
                                               (throw (checkpoint/snapshot-fault :deleted))))
                                           (store-restore-report! session report restored failures)
                                           (when (number? n) (long n))))))
      (catch Exception e
        (let [reason (or (:snapshot-error (ex-data e)) :read-failed)]
          (swap! @#'env/restore-reports assoc
            session
            {:error reason :lost (or (:lost (ex-data e)) {}) :held #{}})
          (tel/log! {:level :warn
                     :id ::restore-session-defs-failed
                     :data {:session-id (str sid) :reason reason}})
          nil)))))
