(ns vis
  "The Vis tools for a Babashka session. Host results are JSON data."
  (:require [cheshire.core :as json]
            [clojure.data.csv :as csv]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [java.nio ByteBuffer]
           [java.nio.channels Channels FileChannel]
           [java.nio.file Files OpenOption StandardOpenOption]
           [java.nio.charset StandardCharsets]
           [java.util Base64]))

(def ^:dynamic ^:no-doc *invoke* nil)
(def ^:dynamic ^:no-doc *definitions* nil)
(def ^:dynamic session nil)
(def ^:dynamic roots {})
(def ^:private registry (atom {}))

(defn ^:no-doc call
  [tool & args]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (*invoke* tool args nil))

(defn- options
  [m]
  (into {} (map (fn [[k v]] [(if (keyword? k) (name k) k) v])) m))

(defn- contract-call
  [tool args]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (let [opts (peek args)]
    (if (and (map? opts) (seq opts) (every? keyword? (keys opts)))
      (*invoke* tool (pop args) (options opts))
      (*invoke* tool args nil))))

(defn- task-reply
  [reply]
  (cond (get reply "__vis_subagent_tasks__")
        (mapv #(with-meta % {:vis/task true}) (get reply "__vis_subagent_tasks__"))
        (get reply "__vis_host_task__")
        (with-meta (get reply "__vis_host_task__") {:vis/task true})
        :else reply))

(defn ^:no-doc unbind-tool!
  [id]
  (when-let [{:keys [var interned?]} (get @registry id)]
    (when interned? (ns-unmap (symbol (namespace var)) (symbol (name var))))
    (swap! registry dissoc id)))

(defn ^:no-doc bind-tool!
  [{:strs [id name doc contract body]}]
  (unbind-tool! id)
  (let [var (symbol name)
        space (symbol (namespace var))
        member (symbol (clojure.core/name var))
        ns (or (find-ns space) (create-ns space))
        interned? (not (contains? (ns-interns ns) member))]
    (when interned?
      (let [v (intern ns member (fn [& args] (task-reply (contract-call id (vec args)))))]
        (alter-meta! v assoc :doc doc :contract contract)))
    (swap! registry assoc id {:var var :interned? interned? :doc doc :contract contract :body body})))

(defn- sdk-var
  [target]
  (let [sym (symbol (str target))
        space (symbol (or (namespace sym) "vis"))]
    (when (#{'vis 'vis.ui 'vis.ui.table} space)
      (let [v (get (ns-publics space) (symbol (name sym)))
            {:keys [no-doc arglists]} (meta v)]
        (when (and arglists (not no-doc)) v)))))

(defn- local-contract
  [v]
  (let [{:keys [ns name arglists doc]} (meta v)
        qualified (str (ns-name ns) "/" name)
        any {"kind" "any" "name" "Any"}
        varargs (set (keep (fn [args] (second (drop-while #(not= '& %) args))) arglists))]
    {"version" 1 "name" qualified "description" (or doc (str "Use " qualified "."))
     "tag" (cond (#{"vis/mcp-call" "vis/mcp-prompt"} qualified) "external"
                 (#{"vis/edit" "vis/attach" "vis/bash" "vis/cancel" "vis/send" "vis/mcp!"
                    "vis.ui/patch" "vis.ui/close" "vis/gather"} qualified) "mutation"
                 :else "observation")
     "signature" (pr-str (vec arglists))
     "parameters" (mapv (fn [arg]
                            (let [variadic? (contains? varargs arg)
                                  required? (and (not variadic?) (every? #(some #{arg} %) arglists))]
                              {"name" (str arg) "type" any "required" required?
                               "has_default" false "default_is_none" false "default_source" nil
                               "kind" (if variadic? "var_positional" "positional_only")}))
                          (distinct (filter #(and (symbol? %) (not= '& %)) (mapcat identity arglists))))
     "returns" any}))

(defn- entries
  []
  (let [registered (->> @registry
                        (remove (fn [[id _]] (str/starts-with? id "_")))
                        (sort-by key)
                        (mapv (fn [[id row]] (assoc row :id id :kind "tool"))))
        names (set (map :var registered))]
    (into registered
          (for [space (cons 'vis (sort (filter #(or (= 'vis.ui %) (str/starts-with? (str %) "vis.ui.")) (map ns-name (all-ns)))))
                [sym v] (sort-by key (ns-publics space))
                :let [qualified (symbol (name space) (name sym))
                      {:keys [doc no-doc]} (meta v)]
                :when (and (not no-doc) (not (names qualified)))]
            {:var qualified :id (name sym) :kind "function"
             :doc doc :body (or (first (str/split-lines (str doc))) "")}))))

(defn apropos
  "List the tools whose names or opening descriptions match a regular expression."
  ([] (apropos ""))
  ([pattern]
   (let [re (re-pattern (str "(?i)" pattern))
         matches? #(re-find re (str %))
         {named true rest false} (group-by #(boolean (or (matches? (:id %)) (matches? (:var %)))) (entries))]
     (mapv (fn [{:keys [var kind body]}] {:name (str var) :kind kind :body body})
           (into (vec named) (filter #(matches? (:body %))) rest)))))

(defn tools
  "List the public tool names."
  []
  (mapv :var (entries)))

(defn doc
  "Read tool help, a Vis manual page or a skill by name."
  ([] (str "Use (vis/doc 'namespace/tool) to read a contract.\n"
           (str/join "\n" (map str (tools)))))
  ([target]
   (let [target (str (if (map? target) (:name target) target))
         match (some #(when (or (= target (str (:var %))) (= target (:id %))) %) (entries))
         mcp-target (if-let [tool (:mcp-tool match)]
                      (str (namespace (:var match)) "." tool)
                      (str/replace-first target "/" "."))
         mcp-space (first (str/split mcp-target #"\." 2))
         servers (get-in session ["env" "mcp" "servers"])]
     (or (when (or (:mcp-server match)
                   (and (nil? match) (some #(= mcp-space (get % "python_name")) (vals servers))))
           (call "__bb_mcp_doc" mcp-target))
         (:doc match)
         (when *invoke* (call "__bb_doc" target))))))

(defn contract
  "Return the tool's structured callable contract."
  [target]
  (or (some (fn [[id {:keys [var contract]}]]
              (when (or (= (str target) id) (= (str target) (str var))) contract))
            @registry)
      (some-> (sdk-var target) local-contract)))

(defn defs
  "List the helpers and values of this session without their values. Give a name for helper source or a value's row."
  ([] (defs nil))
  ([target] (when *definitions* (*definitions* target))))

(defrecord Page [text next-offset is-capped]
  Object
  (toString [_] text))

(defmethod print-method Page [page out] (.write out (:text page)))

(defn- page [text offset resume]
  (with-meta (->Page text offset (some? offset)) (when offset {::resume resume})))

(defn next-page
  "Read the next page, or return nil at the end."
  [page]
  (when-let [resume (::resume (meta page))]
    (resume (:next-offset page))))

(defn pages
  "Return a lazy sequence of pages starting at this page. Optionally limit the count."
  ([first-page] (take-while some? (iterate next-page first-page)))
  ([first-page max-pages]
   (when-not (pos-int? max-pages)
     (throw (ex-info "The page count must be positive." {})))
   (take max-pages (pages first-page))))

(defn all
  "Join the text from these pages. Optionally limit the page count."
  ([page] (str/join "\n" (map str (pages page))))
  ([page max-pages] (str/join "\n" (map str (pages page max-pages)))))

(defn grep
  "Search with one options map. Use `vis/next-page` to continue."
  [spec]
  (let [spec (options spec)
        text (call "grep" spec)
        cursor (some->> (first (str/split-lines text))
                        (re-find #"next \"offset\": (\d+)") second parse-long)]
    (page text cursor #(grep (assoc spec "offset" %)))))

(defn- file [path] (str/replace-first (str path) #"^~(?=/|$)" (System/getProperty "user.home")))

(defn- project-file [path]
  (let [f (io/file path)]
    (if-let [root (and (not (.isAbsolute f)) (:project_root_path roots))]
      (io/file root path)
      f)))

(defn- artifact-json [tool & args]
  (json/parse-string (apply call tool args)))

(defn- attachment-row [row]
  (update-keys row #(str/replace % "-" "_")))

(defn- attachment-args [target version]
  [(if (map? target) (get target "id") (str target)) version])

(defn attachments
  "List this session's attachments, including new ones in this block. Give a filename to list its versions."
  ([] (mapv attachment-row (artifact-json "__vis_list_attachments__")))
  ([filename] (->> (attachments)
                   (filter #(= (str filename) (get % "filename")))
                   (sort-by #(get % "version")) vec)))

(defn attachment
  "Get an attachment descriptor by id, filename or descriptor. A filename means the latest version."
  ([target] (attachment target nil))
  ([target version]
   (attachment-row (apply artifact-json "__vis_get_attachment__" (attachment-args target version)))))

(defn read-attachment
  "Read the bytes of an attachment by id, filename or descriptor."
  ([target] (read-attachment target nil))
  ([target version]
   (if-let [encoded (apply call "__vis_read_attachment__" (attachment-args target version))]
     (.decode (Base64/getDecoder) ^String encoded)
     (byte-array 0))))

(defn show-attachment
  "Show an attached image to the model on the next request."
  ([target] (show-attachment target nil))
  ([target version]
   (zipmap ["id" "filename" "media_type" "size"]
           (apply call "__vis_reinspect_attachment__" (attachment-args target version)))))

(defn ^:no-doc app-request
  [tool envelope]
  (artifact-json tool
                 (walk/postwalk (fn [x]
                                  (if (map? x)
                                    (update-keys x #(if (keyword? %) (str/replace (name %) "-" "_") %))
                                    x))
                                envelope)))

(defn- render-attachment!
  [{:strs [display filename media_type size is_document]} label]
  (when-let [[path width height] display]
    (let [line #(str/replace (str %) #"[\r\n]+" " ")
          name (line filename)
          size (str size " B")
          dimensions (str width "x" height)
          summary (if is_document (str "[Document: " name ", " size "]")
                      (str "[Image: " name " " dimensions ", " size "]"))]
      (println (str/join "\n" [(if is_document "````vis-doc" "````vis-image")
                                (str summary (when label (str " " (line label))))
                                path (line media_type) (if is_document name dimensions) size "````"])))))

(declare ^:private decode)

(defn- line [text] (str/replace (str text) #"[\r\n]+" " "))

(defn- render-table!
  [{:strs [filename media_type size]} data label]
  (let [lower (str/lower-case filename)
        tsv? (or (str/ends-with? lower ".tsv") (= "text/tab-separated-values" media_type))]
    (when (or tsv? (str/ends-with? lower ".csv") (= "text/csv" media_type))
      (when-let [[rows n cols]
                 (try (reduce (fn [[rows n cols] row]
                                (if (some #(not (str/blank? %)) row)
                                  [(cond-> rows (< n 501) (conj row)) (inc n) (max cols (count row))]
                                  [rows n cols]))
                              [[] 0 0]
                              (csv/read-csv (decode data) :separator (if tsv? \tab \,)))
                      (catch Exception _ nil))]
        (when (pos? n)
          (let [total (dec n)
                shown (dec (count rows))
                size (str size " B")
                summary (str "[Table: " (line filename) " " total (if (= total 1) " row" " rows")
                             " × " cols (if (= cols 1) " col" " cols") ", " size "]"
                             (when (< shown total) (str " first " shown " rows"))
                             (when label (str " " (line label))))
                writer (java.io.StringWriter.)]
            (csv/write-csv writer (map #(into % (repeat (- cols (count %)) "")) rows)
                           :quote? #(boolean (re-find #"[,\"\r\n]|````" %)))
            (println (str/join "\n" ["````vis-table" summary (line filename) (line media_type)
                                       (str cols "x" total) size
                                       (str/replace (str writer) #"(?m)^([ \t]*````[ \t]*)$" "$1\u200b")
                                       "````"]))
            true))))))

(defn attach
  "Store a confined file or bytes, or open a vis.ui/app. Large files stay on disk. Bytes need a :filename."
  ([source] (attach source {}))
  ([source opts]
   (if (map? source)
     (do
       (when (seq opts) (throw (ex-info "An app uses options in its declaration." {})))
       (app-request "__vis_live_app__"
                    (if-let [id (get source "view_id")]
                      {"op" "state" "view_id" id}
                      {"op" "open" "view" source})))
     (let [limit (long (call "__vis_attachment_limit__"))
           raw? (bytes? source)
           path (when-not raw? (project-file (file source)))
           opts (update-keys (options opts) #(str/replace % "-" "_"))
           filename (or (get opts "filename") (some-> path .getName))
           data (if raw?
                  source
                  (with-open [f (FileChannel/open (.toPath path) (into-array OpenOption [StandardOpenOption/READ]))]
                    (when (<= (.size f) limit)
                      (.readNBytes (Channels/newInputStream f) (inc limit)))))]
       (when (str/blank? filename) (throw (ex-info "Give the bytes a :filename." {})))
       (if (or (nil? data) (> (alength ^bytes data) limit))
         (if raw?
           (throw (ex-info (str "The attachment is larger than " limit " bytes. Write it to a file first.") {}))
           (let [row (attachment-row
                       (artifact-json "__vis_record_attachment_reference__"
                                      (assoc opts "filename" filename "path" (.getAbsolutePath path))))]
             (println (str "[Attached: " (line filename) "] " (get row "size")
                           " B kept on disk as a reference: " (line (get row "path"))))
             row))
         (let [row (attachment-row
                     (artifact-json "__vis_record_attachment__"
                                    (assoc opts "filename" filename
                                           "base64" (.encodeToString (Base64/getEncoder) ^bytes data))))
               label (get opts "label")]
           (when-not (= "model" (get row "audience"))
             (cond (get row "display") (render-attachment! row label)
                   (render-table! row data label) nil
                   label (println (str "[Attached: " (line filename) "] " (line label)))))
           (dissoc row "display" "is_document")))))))

(defn- decode [data]
  (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data))))

(def ^:private newline #"\r\n|\r|\n")

(defn- lines [text]
  (let [rows (str/split text newline -1)]
    (if (empty? (peek rows)) (pop rows) rows)))

(defn- show-page [path rows start end limit]
  (let [total (count rows)
        stop (min total (or end (+ start limit -1)))
        region (if (<= start stop) (str start "-" stop) "0 lines")
        body (for [n (range start (inc stop))] (str n "│ " (rows (dec n))))]
    (page (str/join "\n" (cons (str path "  " region " of " total) body))
          (when (and (not end) (< stop total)) (inc stop))
          #(show-page path rows % nil limit))))

(defn show
  "Read UTF-8 lines. Both line numbers count from 1 and are inclusive.\n\n   Example: `(vis/show \"src/core.clj\" 40 80)`. To read in pages, use\n   `(vis/show \"src/core.clj\" {:start 40 :limit 20})` and `(vis/next-page page)`."
  ([path] (show path 1 nil {}))
  ([path start-or-opts]
   (if (map? start-or-opts)
     (let [{:keys [start end] :or {start 1}} start-or-opts] (show path start end start-or-opts))
     (show path start-or-opts nil {})))
  ([path start end] (show path start end {}))
  ([path start end {:keys [limit] :or {limit 250}}]
   (when-not (and (pos-int? start) (pos-int? limit)
                  (or (nil? end) (and (pos-int? end) (<= start end))))
     (throw (ex-info "Invalid line range or page limit." {})))
   (let [path (file path)]
     (show-page path (lines (decode (Files/readAllBytes (.toPath (project-file path))))) start end limit))))

(defn- spans [^String text changes]
  (sort-by first
           (for [[old new :as pair] changes]
             (do (when-not (and (= 2 (count pair)) (string? old) (seq old) (string? new))
                   (throw (ex-info "Each change needs old and new text. Old text must not be empty." {})))
                 (let [at (.indexOf text ^String old)]
                   (when (or (neg? at) (not (neg? (.indexOf text ^String old (inc at)))))
                     (throw (ex-info "Each old string must occur exactly once." {})))
                   [at (+ at (count old)) new (not= old new)])))))

(defn- edited [before spans]
  (let [[end out changed]
        (reduce (fn [[last-end out changed] [start end replacement changed?]]
                  (when (< start last-end) (throw (ex-info "Changes must not overlap." {})))
                  (let [prefix (str out (subs before last-end start))
                        at (count prefix)]
                    [end (str prefix replacement)
                     (cond-> changed changed? (conj [at (+ at (count replacement))]))]))
                [0 "" []] spans)]
    [(str out (subs before end)) changed]))

(defn- preview [text ranges]
  (let [rows (lines text)
        matcher (re-matcher newline text)
        starts (loop [offsets [0]]
                 (if (.find matcher) (recur (conj offsets (.end matcher))) offsets))
        numbers (for [i (range (count rows))
                      :let [start (starts i)
                            stop (get starts (inc i) (inc (count text)))]
                      :when (some (fn [[a b]] (and (< a stop) (>= (max a (dec b)) start))) ranges)]
                  i)
        shown (take 51 numbers)]
    (if (seq shown)
      (str/join "\n" (cond-> (mapv (fn [i]
                                    (let [row (rows i)]
                                      (str (inc i) "│ " (subs row 0 (min 400 (count row)))
                                           (when (> (count row) 400) "…"))))
                                  (take 50 shown))
                       (= 51 (count shown)) (conj "… more changed lines.")))
      "No changed lines to show.")))

(defn edit
  "Change a UTF-8 file and return a short preview. Each old string must occur once.\n\n   Example: `(vis/edit \"src/core.clj\" old new)`. To make several changes at once,\n   use `(vis/edit \"src/core.clj\" [[old-one new-one] [old-two new-two]])`."
  ([path old new] (edit path [[old new]]))
  ([path changes]
   (when-not (seq changes) (throw (ex-info "Give at least one change." {})))
   (with-open [f (FileChannel/open (.toPath (project-file (file path)))
                                   (into-array OpenOption [StandardOpenOption/READ StandardOpenOption/WRITE]))]
     (let [in (ByteBuffer/allocate (Math/toIntExact (.size f)))
           _ (loop []
               (when (and (.hasRemaining in) (not= -1 (.read f in))) (recur)))
           before (str (.decode (.newDecoder StandardCharsets/UTF_8) (.flip in)))
           [after ranges] (edited before (spans before changes))
           shown (preview after ranges)]
       (when-not (= before after)
         (let [out (ByteBuffer/wrap (.getBytes after StandardCharsets/UTF_8))]
           (.position f 0)
           (while (.hasRemaining out) (.write f out))
           (.truncate f (.position f))))
       shown))))

(defn- listing-rows [request]
  (let [rows (call "__bb_ls" request)]
    (if-let [error (get-in rows ["error" "message"])] (throw (ex-info error {})) rows)))

(defn- tree-entries [base entries]
  (mapcat (fn [{:strs [name type children]}]
            (let [path (str (io/file base name))
                  dir? (= "dir" type)]
              (cons (str path (when dir? "/")) (tree-entries path children)))) entries))

(defn- indexed [parent entries]
  (map-indexed #(vector (conj parent %1) %2) entries))

(defn- breadth [entries]
  (mapcat identity
          (take-while seq
                      (iterate #(mapcat (fn [[id e]] (indexed id (get e "children"))) %)
                               (indexed [] entries)))))

(defn- entry-name [{:strs [name]}]
  (if (or (str/blank? name) (re-find #"^[\"'+]|\s" name)) (pr-str name) name))

(defn- size-label [size]
  (when (>= size (* 64 1024))
    (loop [n (/ size 1024.0) [unit & rest] ["k" "M" "G" "T"]]
      (if (and (>= n 1000) (seq rest))
        (recur (/ n 1024) rest)
        (str " " (if (< n 10) (format "%.1f" n) (Math/round n)) unit)))))

(defn- entry-label [{:strs [type size children] :as entry}]
  (str (entry-name entry)
       (if (= "dir" type)
         (str "/" (when (some? children) (str " " (count children))))
         (size-label (or size 0)))))

(defn- later-label [entries]
  (let [kinds (frequencies (map (fn [{:strs [name type]}]
                                 (if (= "dir" type) "dirs" (or (re-find #"(?<=.)\.[^.]*$" name) "other")))
                               entries))
        ranked (sort-by (fn [[kind n]] [(- n) kind]) kinds)]
    (str "+" (count entries) " more ("
         (str/join ", " (map (fn [[kind n]] (str n " " (if (and (= kind "dirs") (= n 1)) "dir" kind)))
                             (take 4 ranked)))
         (when (> (count ranked) 4) ", …") ")")))

(defn- tree-lines [parent entries open shown later level]
  (let [children (indexed parent entries)
        pad (apply str (repeat level "  "))
        shared (for [[id entry] children :when (and (shown id) (not (open id)))] (entry-label entry))
        hidden (filter #(later (first %)) children)
        shared (cond-> (vec shared) (seq hidden) (conj (later-label (map second hidden))))]
    (concat (when (seq shared) [(str pad (str/join "  " shared))])
            (mapcat (fn [[id entry]]
                      (cons (str pad (entry-name entry) "/")
                            (tree-lines id (get entry "children") open shown later (inc level))))
                    (filter #(open (first %)) children)))))

(defn- ls-page [request offsets limit one?]
  (let [rows (listing-rows request)
        sections
        (mapv (fn [{:strs [path entries]} offset]
                (let [path (str/replace-first path
                                               (re-pattern (str "^" (java.util.regex.Pattern/quote (file "~")) "(?=/|$)"))
                                               "~")
                      flat (vec (breadth entries))
                        total (count flat)
                        hi (min total (if limit (+ offset limit) total))
                        next (when (< hi total) hi)
                        dirs (count (filter #(= "dir" (get % "type")) entries))
                        counts (str "  " dirs "d " (- (count entries) dirs) "f")
                        head (cond (zero? total) (str path "  empty")
                                   (>= offset total) (str path counts "  · offset " offset " is past the last entry (" total ")")
                                   (or next (pos? offset)) (str path counts "  " (inc offset) "-" hi " of " total)
                                   :else path)
                        shown (if (< offset hi) (set (map first (subvec flat offset hi))) #{})
                        open (into #{} (mapcat (fn [id] (map #(subvec id 0 %) (range 1 (count id))))) shown)
                        later (set (map first (subvec flat hi)))]
                    {:text (str/join "\n" (cons head (when (< offset hi)
                                                           (tree-lines [] entries open shown later 0))))
                     :next next}))
              rows offsets)
        following (mapv :next sections)]
    (page (str/join "\n\n" (keep :text sections))
          (when (some some? following) (if one? (first following) following))
          (fn [_]
            (let [specs (mapv first (filter (comp some? second) (map vector (get request "paths") following)))]
              (ls-page (assoc request "paths" specs) (keep identity following) limit one?))))))

(defn ls
  "List paths through the Vis index.\n\n   Example: `(vis/ls [\"src\" \"test\"] {:depth 2 :limit 30})`.\n   Use `(vis/next-page page)` for the next page or nil at the end."
  ([] (ls "." {}))
  ([paths] (ls paths {}))
  ([paths opts]
   (let [opts (options opts)
         {:strs [limit offset hidden as_paths] :or {limit 250 offset 0}} opts
         one? (not (sequential? paths))
         specs (if one? [paths] paths)
         normalized (mapv (fn [spec]
                            (if (map? spec) (update (options spec) "path" file) (file spec))) specs)
         request (cond-> (assoc (dissoc opts "limit" "offset" "as_paths" "hidden") "paths" normalized)
                   (some? hidden) (assoc "is_hidden" hidden))]
     (when-not (and (or (nil? limit) (pos-int? limit)) (nat-int? offset))
       (throw (ex-info "Invalid list offset or page limit." {})))
     (when (and as_paths (or (contains? opts "limit") (contains? opts "offset")))
       (throw (ex-info "A flat path list does not use a page limit or offset." {})))
     (if as_paths
       (into [] cat (map (fn [spec row]
                           (tree-entries (if (map? spec) (get spec "path") spec) (get row "entries")))
                         normalized (listing-rows request)))
       (ls-page request (repeat offset) limit one?)))))

(defn bash
  "Start a bash command in the session jail and return its handle."
  ([command] (bash command {}))
  ([command opts] (call "bash" command (options opts))))

(defn snapshot [handle] (call "shell_op" handle "snapshot" {}))
(defn cancel [handle] (call "shell_op" handle "cancel" {}))
(defn logs
  "Read one bash log page. Use `vis/next-page` to follow its cursor."
  ([handle] (logs handle {}))
  ([handle opts]
   (let [opts (options opts)
         {:strs [is_eof next_offset offset] :as result} (call "shell_op" handle "logs" opts)
         backwards? (neg? (or (get opts "lines") 0))
         cursor (if backwards? offset next_offset)
         more? (if backwards? (pos? offset) (false? is_eof))]
     (into (page (get result "out" "") (when more? cursor)
                 #(logs handle (assoc opts "offset" %)))
           result))))
(defn send [handle opts] (call "shell_op" handle "send" (options opts)))

(defn- deadline [millis]
  (when millis (+ (System/nanoTime) (* 1000000 (long millis)))))

(defn- left [end]
  (if end (max 0 (long (Math/ceil (/ (- end (System/nanoTime)) 1000000.0)))) 250))

(defn- await-step [handle opts] (call "shell_op" handle "await" opts))

(defn wait
  "Wait for a Task outcome, or return its running state when the time is up."
  ([handle] (wait handle nil))
  ([handle millis]
   (let [end (deadline millis)
         ;; The host scopes the token to this block. It does not need random bytes.
         opts {:token (str (gensym "wait-"))}]
     (try (loop []
            (let [remaining (left end)
                  reply (await-step handle (assoc opts :timeout_ms (min 250 remaining)))]
              (if (and (= "running" (get reply "state")) (pos? remaining)) (recur) reply)))
          (finally (await-step handle (assoc opts :leave true)))))))

(defn result
  "Wait for a Task and return its value. Read its snapshot if a child has an open request."
  ([handle] (result handle nil))
  ([handle millis]
   (let [{:strs [state value error]} (wait handle millis)]
     (case state
       "done" value
       "detached" (snapshot handle)
       (throw (ex-info (or error (str "Task state: " state)) {:state state}))))))

(defn wait-first
  "Wait for any Task to finish. Return vectors of :done and :pending handles. Do not cancel Tasks."
  ([handles] (wait-first handles nil))
  ([handles millis]
   (let [handles (vec handles)
         {:strs [done pending]} (call "__bb_wait_first" handles millis)]
     {:done (mapv handles done) :pending (mapv handles pending)})))

(defn gather
  "Run independent zero-argument functions at the same time. Return their results in input order."
  [& thunks]
  (let [tasks (mapv #(future (try {:value (%)} (catch Throwable t {:error t}))) thunks)
        results (mapv deref tasks)]
    (when-let [[slot failure] (first (keep-indexed (fn [i r] (when-let [e (:error r)] [i e])) results))]
      (throw (ex-info (str "Gather call " (inc slot) " failed: " (ex-message failure)) {:slot slot} failure)))
    (mapv :value results)))

(defn- mcp-space [row]
  (when-let [space (get row "python_name")]
    (when (re-matches #"[A-Za-z_][A-Za-z0-9_]*" space)
      (let [sym (symbol space)]
        (or (find-ns sym) (create-ns sym))))))

(defn- mcp-member [tool] (str/replace tool #"[^A-Za-z0-9_]" "_"))

(defn- mcp-members [names]
  (into {}
        (keep (fn [[member exact]]
                (when (re-matches #"[A-Za-z_][A-Za-z0-9_]*" member)
                  (when-let [tool (or (some #{member} exact) (when (= 1 (count exact)) (first exact)))]
                    [member tool]))))
        (group-by mcp-member (distinct names))))

(defn- mcp-server [server]
  (let [server (name server)
        servers (get-in session ["env" "mcp" "servers"])]
    (or (find servers server)
        (some (fn [[k v]] (when (= server (get v "python_name")) [k v])) servers)
        (throw (ex-info "The MCP server is not available." {:server server})))))

(defn- mcp-request [server & args]
  (task-reply (apply call "__vis_mcp_call__" server args)))

(defn mcp-call
  "Start an MCP Task by tool name. Use the exact name if namespace names collide."
  ([server tool] (mcp-call server tool {}))
  ([server tool args] (mcp-request (first (mcp-server server)) (name tool) (options args))))

(defn mcp-prompts
  "Start a Task that lists a server's prompts. Pass the next cursor to read another page."
  ([server] (mcp-prompts server {}))
  ([server opts] (mcp-request (first (mcp-server server)) "prompts/list" (options opts))))

(defn mcp-prompt
  "Start a Task that gets a server prompt by name. Give its arguments in a map."
  ([server prompt] (mcp-prompt server prompt {}))
  ([server prompt args]
   (mcp-request (first (mcp-server server)) "prompts/get"
                (cond-> {"name" (name prompt)} (seq args) (assoc "arguments" (options args))))))

(defn- bind-mcp!
  [server space tools update-doc?]
  (let [members (mcp-members (map #(get % "name") tools))
        space-name (str (ns-name space))]
    (doseq [{:strs [name description input_schema]} tools
            :let [member (mcp-member name)
                  id (str space-name "." member)
                  sym (symbol member)]
            :when (and (= name (get members member))
                       (or (not (contains? (ns-interns space) sym))
                           (and update-doc? (= server (get-in @registry [id :mcp-server])))))]
      (let [doc (when description (str description "\n\nInput schema: " (pr-str input_schema)))
            v (intern space sym (fn ([] (mcp-request server name {}))
                                     ([args] (mcp-request server name (options args)))))]
        (alter-meta! v assoc :doc doc :contract input_schema)
        (swap! registry assoc id {:var (symbol space-name member) :interned? true
                                  :doc doc :contract input_schema :body description
                                  :mcp-server server :mcp-tool name})))))

(defn mcp!
  "Discover the tools of a configured MCP server and make them available under its namespace."
  [server]
  (let [[actual row] (mcp-server server)]
    (if-let [space (mcp-space row)]
      (let [rows (get (result (mcp-request actual)) "tools")]
        (bind-mcp! actual space rows true)
        (mapv #(get % "name") rows))
      (throw (ex-info "The MCP server has no guest namespace." {:server actual})))))

(defn ^:no-doc refresh-mcp!
  [session cached]
  (let [servers (get-in session ["env" "mcp" "servers"])
        members (update-vals cached mcp-members)]
    (doseq [[id {:keys [mcp-server mcp-tool var]}] @registry
            :let [ns (get-in servers [mcp-server "python_name"])]
            :when (and mcp-server
                       (or (not= ns (namespace var))
                           (and (contains? members mcp-server)
                                (not= mcp-tool (get-in members [mcp-server (name var)])))))]
      (unbind-tool! id))
    (doseq [[server row] servers
            :let [space (mcp-space row)]
            :when space]
      (bind-mcp! server space (mapv #(hash-map "name" %) (get cached server)) false))))


;; The worker loads both SDK namespaces from the same package file.
(ns vis.ui
  "Build and control live apps. The engine validates all node and patch data.")

(defn node
  "Build any node from its contract type, id and options."
  ([type id] (node type id {}))
  ([type id opts] (assoc opts :type (name type) :id (str id))))

(defn app
  "Build an app declaration for vis/attach. Give an optional options map before the nodes."
  [title & nodes]
  (let [[opts nodes] (if (and (map? (first nodes)) (not (or (:type (first nodes)) (get (first nodes) "type"))))
                       [(first nodes) (rest nodes)] [{} nodes])]
    (assoc opts :placement "attachment" :title (str title) :nodes (vec nodes))))

(defn heading
  "Build a heading node."
  ([id text] (heading id text {}))
  ([id text opts] (node :heading id (assoc opts :text (str text)))))

(defn paragraph
  "Build a Markdown paragraph node."
  ([id text] (paragraph id text {}))
  ([id text opts] (node :paragraph id (assoc opts :text (str text)))))

(defn button
  "Build a button that emits an activation or submit event."
  ([id label] (button id label {}))
  ([id label opts] (node :button id (assoc opts :label (str label)))))

(defn status
  "Build a status line."
  ([id text] (status id text {}))
  ([id text opts] (node :status id (assoc opts :text (str text)))))

(defn table
  "Build a table with columns and optional rows."
  ([id columns] (table id columns {}))
  ([id columns opts] (node :table id (assoc opts :columns (vec columns)))))

(defn flex
  "Lay out children in a row or column."
  ([id children] (flex id children {}))
  ([id children opts] (node :flex id (assoc opts :children (vec children)))))

(defn plaintext
  "Build a one-line text input."
  ([id] (plaintext id {}))
  ([id opts] (node :plaintext id (assoc opts :name (str id)))))

(defn select
  "Build an input with a list of options."
  ([id choices] (select id choices {}))
  ([id choices opts] (node :select id (assoc opts :name (str id) :options (vec choices)))))

(defn section
  "Build a group of nodes with a title."
  [id title & children]
  (node :section id {:label (str title) :children (vec children)}))

(defn password
  "Build a masked input."
  ([id] (password id {}))
  ([id opts] (node :password id (assoc opts :name (str id)))))

(defn multiline
  "Build a multi-line input."
  ([id] (multiline id {}))
  ([id opts] (node :multiline id (assoc opts :name (str id)))))

(defn checkbox
  "Build a checkbox."
  ([id] (checkbox id {}))
  ([id opts] (node :checkbox id (assoc opts :name (str id)))))

(defn slider
  "Build a range input."
  ([id] (slider id {}))
  ([id opts] (node :range id (assoc opts :name (str id)))))

(defn datetime
  "Build a date or time input."
  ([id] (datetime id {}))
  ([id opts] (node :datetime id (assoc opts :name (str id)))))

(defn otp
  "Build a one-time code input."
  ([id] (otp id {}))
  ([id opts] (node :otp id (assoc opts :name (str id)))))

(defn divider
  "Build a separator."
  ([id] (divider id {}))
  ([id opts] (node :divider id opts)))

(defn spinner
  "Build a busy indicator."
  ([id] (spinner id {}))
  ([id opts] (node :spinner id opts)))

(defn progress
  "Build a progress indicator."
  ([id] (progress id {}))
  ([id opts] (node :progress id opts)))

(defn output
  "Build an output log."
  ([id] (output id {}))
  ([id opts] (node :log id opts)))

(defn toggle
  "Build a segmented choice."
  ([id choices] (toggle id choices {}))
  ([id choices opts] (node :toggle id (assoc opts :options (vec choices) :name (str id)))))

(defn grid
  "Lay out children in a grid."
  ([id children] (grid id children {}))
  ([id children opts] (node :grid id (assoc opts :children (vec children)))))

(defn link
  "Build a group of links."
  ([id links] (link id links {}))
  ([id links opts] (node :link id (assoc opts :links (vec links)))))

(defn stat
  "Build a group of statistics."
  ([id stats] (stat id stats {}))
  ([id stats opts] (node :stat id (assoc opts :stats (vec stats)))))

(defn tally
  "Build a tally of segments."
  ([id segments] (tally id segments {}))
  ([id segments opts] (node :tally id (assoc opts :segments (vec segments)))))

(defn compare
  "Build a comparison of rows."
  ([id rows] (compare id rows {}))
  ([id rows opts] (node :compare id (assoc opts :rows (vec rows)))))

(defn steps
  "Build a list of steps."
  ([id steps] (steps id steps {}))
  ([id steps opts] (node :steps id (assoc opts :steps (vec steps)))))

(defn timeline
  "Build a timeline with lanes."
  ([id lanes] (timeline id lanes {}))
  ([id lanes opts] (node :timeline id (assoc opts :lanes (vec lanes)))))

(defn badge
  "Build a group of badges."
  ([id badges] (badge id badges {}))
  ([id badges opts] (node :badge id (assoc opts :badges (vec badges)))))

(defn listing
  "Build a list of items."
  ([id items] (listing id items {}))
  ([id items opts] (node :list id (assoc opts :items (vec items)))))

(defn chart
  "Build a chart from series."
  ([id series] (chart id series {}))
  ([id series opts] (node :chart id (assoc opts :series (vec series)))))

(defn thread
  "Build a thread of messages."
  ([id messages] (thread id messages {}))
  ([id messages opts] (node :thread id (assoc opts :messages (vec messages)))))

(defn canvas
  "Build a canvas with items."
  ([id cards] (canvas id cards {}))
  ([id cards opts] (node :canvas id (assoc opts :cards (vec cards)))))

(defn board
  "Build a board with columns."
  ([id columns] (board id columns {}))
  ([id columns opts] (node :board id (assoc opts :columns (vec columns)))))

(defn card
  "Build a titled card."
  ([id title] (card id title {}))
  ([id title opts] (node :card id (assoc opts :title (str title)))))

(defn code
  "Build a code listing."
  ([id text] (code id text {}))
  ([id text opts] (node :code id (assoc opts :text (str text)))))

(defn diff
  "Build a diff from a patch."
  ([id patch] (diff id patch {}))
  ([id patch opts] (node :diff id (assoc opts :patch (str patch)))))

(defn collapsible
  "Build a group that can expand or collapse."
  ([id label children] (collapsible id label children {}))
  ([id label children opts] (node :collapsible id (assoc opts :label (str label) :children (vec children)))))

(defn dialog
  "Build a dialog."
  ([id title children] (dialog id title children {}))
  ([id title children opts] (node :dialog id (assoc opts :label (str title) :children (vec children)))))

(defn menu
  "Build a menu."
  ([id label children] (menu id label children {}))
  ([id label children opts] (node :menu id (assoc opts :label (str label) :children (vec children)))))

(defn scene
  "Build a three-dimensional scene. Set :objects and :meshes in opts."
  ([id width height] (scene id width height {}))
  ([id width height opts]
   (node :scene id (merge {:objects [] :meshes []} opts {:width width :height height}))))

(declare picture ^:private data-source)

(defn image
  "Build an image from bytes or a file, with alt text and optional :before."
  ([id source alt] (image id source alt {}))
  ([id source alt {:keys [before media-type] :as opts}]
   (node :image id (cond-> (merge (dissoc opts :before :media-type) (picture source {:media-type media-type}) {:alt alt})
                    before (assoc :before (if (map? before) before (picture before)))))))

(defn media
  "Build a sound or video from bytes, a file or a URL. URLs need :kind."
  ([id source alt] (media id source alt {}))
  ([id source alt {:keys [before kind media-type] :as opts}]
   (let [[kind data] (data-source "media" source kind media-type)]
     (node :media id (cond-> (merge (dissoc opts :before) data {:kind kind :alt alt})
                     before (assoc :before (second (data-source "media" before kind nil))))))))

(defn- app-op [tool op app opts]
  (let [id (if (map? app) (get app "view_id") app)]
    (when-not (and (string? id) (seq id)) (throw (ex-info "Give an app handle or view id." {})))
    (vis/app-request tool (assoc opts :op op :view_id id))))

(defn state
  "Get the current state of an app."
  [app]
  (app-op "__vis_live_app__" "state" app {}))

(defn events
  "Read app events. Pass :after with the last reply's cursor to read only new events."
  ([app] (events app {}))
  ([app opts] (app-op "__vis_live_app__" "events" app
                      (merge {:after (get app "events_cursor" 0) :public_only true} opts))))

(defn changed
  "Return a Task that is ready when the app changes or closes. Pass :after and :after_seq to skip known changes."
  ([app] (changed app {}))
  ([app opts] (app-op "__vis_live_app_changed__" "watch" app
                      (merge {:after (get app "events_cursor" 0)
                              :after_seq (get-in app ["view" "seq"] 0)} opts))))

(defn patch
  "Apply operations from the live view contract to an app."
  [app patch]
  (app-op "__vis_live_app__" "patch" app {:patch patch}))

(defn close
  "Close an app and return its final result."
  ([app] (close app {}))
  ([app ending] (app-op "__vis_live_app__" "close" app {:ending ending})))

(ns vis.ui.table
  "Build the parts of a live table.")

(defn column
  "Build one table column."
  ([id label] (column id label {}))
  ([id label opts] (assoc opts :id (str id) :label (str label))))

(defn row
  "Build one table row. Cells follow the column order."
  ([id cells] (row id cells {}))
  ([id cells opts] (assoc opts :id (str id) :cells (mapv str cells))))

(defn group
  "Build a group. Set :parent on a row to place it in the group."
  ([id label] (group id label {}))
  ([id label opts] (assoc opts :id (str id) :label (str label))))

(ns vis.ui.app
  "Build app shortcuts.")

(defn shortcut
  "Send an action for a key, or pass {:node-id id} to press a node."
  ([key target] (shortcut key target {}))
  ([key target opts] (merge opts (if (map? target) target {:action (str target)}) {:key (str key)})))

(ns vis.ui.select "Build select options.")

(defn option
  "Build a choice, with an optional label."
  ([value] {:value (str value)})
  ([value label] (assoc (option value) :label (str label))))

(ns vis.ui.toggle "Build toggle options.")

(defn option
  "Build a choice, with an optional label and icon."
  ([value] (vis.ui.select/option value))
  ([value label] (vis.ui.select/option value label))
  ([value label opts] (merge opts (vis.ui.select/option value label))))

(ns vis.ui.diff "Build diff previews.")

(defn preview
  "Show an image or media node for the changed file at path."
  [path node] {:path (str path) :node node})

(ns vis.ui.scene "Build scene objects and meshes.")

(defn object
  "Place an object that uses the named mesh."
  ([id mesh] (object id mesh {}))
  ([id mesh opts] (assoc opts :id (str id) :mesh (str mesh))))

(defn mesh
  "Build a mesh from vertices and faces."
  [id vertices faces] {:id (str id) :vertices (mapv vec vertices) :faces (mapv vec faces)})

(ns vis.ui.board "Build board columns, people, epics and issues.")

(defn column
  "Build a column with a title."
  ([id title] (column id title {}))
  ([id title opts] (assoc opts :id (str id) :title (str title))))

(defn person
  "Build a person with a name."
  ([id label] (person id label {}))
  ([id label opts] (assoc opts :id (str id) :name (str label))))

(defn epic
  "Build an epic with a title."
  ([id title] (epic id title {}))
  ([id title opts] (assoc opts :id (str id) :title (str title))))

(defn issue
  "Build an issue in the named column."
  ([id title column] (issue id title column {}))
  ([id title column opts] (assoc opts :id (str id) :title (str title) :column (str column))))

(ns vis.ui.canvas "Build canvas items and edges.")

(defn edge
  "Build an edge from a named item."
  ([source] (edge source {}))
  ([source opts] (assoc opts :from (str source))))

(defn card
  "Build a card. Give source ids or edges in :after."
  ([id title] (card id title {}))
  ([id title {:keys [after] :as opts}]
   (when (and after (:edges opts)) (throw (ex-info "Use :after or :edges, not both." {})))
   (cond-> (assoc (dissoc opts :after) :id (str id) :title (str title))
     after (assoc :edges (mapv #(if (map? %) % (edge %)) (if (sequential? after) after [after]))))))

(defn shape
  "Build a shape."
  ([id title] (shape id title {}))
  ([id title opts] (card id title (assoc opts :kind "shape"))))

(defn note
  "Build a note."
  ([id title] (note id title {}))
  ([id title opts] (card id title (assoc opts :kind "note"))))

(defn frame
  "Build a frame."
  ([id title] (frame id title {}))
  ([id title opts] (card id title (assoc opts :kind "frame"))))

(defn text
  "Build a text item."
  ([id title] (text id title {}))
  ([id title opts] (card id title (assoc opts :kind "text"))))

(defn picture
  "Build an item picture with alt text."
  ([source alt] (picture source alt {}))
  ([source alt opts] (assoc (merge opts (vis.ui/picture source opts)) :alt alt)))

(ns vis.ui.limit "Read app limits from the view contract.")

(defn bound
  "Read the bound on item count or text length for a field."
  [node-type field]
  (let [type (name node-type)
        field (clojure.string/replace (name field) "-" "_")
        rule (some #(when (= type (get-in % ["properties" "type" "const"]))
                      (get-in % ["properties" field]))
                   (get (vis/call "__bb_view_rules" "component") "oneOf"))]
    (or (get rule "maxItems") (get rule "maxLength")
        (throw (ex-info (str "No bound for " type "." field ".") {})))))

(defn fit
  "Return [kept left] for the named field."
  [items node-type field]
  (let [items (vec items)
        kept (min (count items) (bound node-type field))]
    [(subvec items 0 kept) (- (count items) kept)]))

(in-ns 'vis)

(defn- matches-types [rule ^bytes data]
  (for [[type alternatives] (get rule "x-vis-magic")
        :when (some (fn [tests]
                      (every? (fn [{:strs [offset hex]}]
                                (let [n (quot (count hex) 2)]
                                  (and (<= (+ offset n) (alength data))
                                       (every? (fn [i]
                                                 (= (bit-and 255 (aget data (+ offset i)))
                                                    (Integer/parseInt (subs hex (* 2 i) (+ 2 (* 2 i))) 16)))
                                               (range n)))))
                              tests))
                    alternatives)]
    type))

(defn- media-source [rule-name source kind type]
  (if (and (= "media" rule-name) (string? source) (re-find #"^https?://" source))
    (let [kind (or (some-> kind name) (some-> type (str/split #"/") first))]
      (when-not kind (throw (ex-info "A media URL needs :kind." {})))
      [kind (cond-> {:url source} type (assoc :media-type type))])
    (let [rule (call "__bb_view_rules" rule-name)
          limit (* 3 (quot (get-in rule ["properties" "data" "maxLength"]) 4))
          data (if (bytes? source) source
                   (with-open [in (io/input-stream (project-file (file source)))]
                     (.readNBytes in (inc limit))))]
      (when (> (alength ^bytes data) limit) (throw (ex-info "The media exceeds the byte limit." {})))
      (let [types (cond->> (matches-types rule data)
                    kind (filter #(str/starts-with? % (str (name kind) "/")))
                    type (filter #(= type %)))
            selected (first types)]
        (when-not selected (throw (ex-info "The bytes do not match the media type." {})))
        (when (> (count (set (map #(first (str/split % #"/")) types))) 1)
          (throw (ex-info "The bytes match more than one media kind. Give :kind." {})))
        [(first (str/split selected #"/"))
         {:media-type selected :data (.encodeToString (Base64/getEncoder) ^bytes data)}]))))

(in-ns 'vis.ui)

(defn- data-source [rule source kind type] (#'vis/media-source rule source kind type))

(defn picture
  "Build picture data and size from bytes or a file."
  ([source] (picture source {}))
  ([source {:keys [media-type]}]
   (let [[_ data] (data-source "picture" source nil media-type)
         {:strs [width height]} (vis/call "__bb_picture_size" (update-keys data #(clojure.string/replace (name %) "-" "_")))]
     (assoc data :width width :height height))))

(ns vis.ui.picture "Read the type of picture bytes.")

(defn type
  "Read the media type from the picture header, or return nil."
  [data]
  (first (#'vis/matches-types (vis/call "__bb_view_rules" "picture") (if (bytes? data) data (byte-array data)))))

(in-ns 'vis)
