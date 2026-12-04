(ns com.blockether.vis.internal.runtime.guest-render
  "Render host results for a guest. Page requests can go back through the same guest door."
  (:require [charred.api :as charred]
            [clojure.string :as str]
            [com.blockether.vis.internal.runtime.guest-descriptor :as guest-descriptor])
  (:import (java.io StringWriter)
           (java.math BigDecimal BigInteger RoundingMode)
           (java.nio ByteBuffer)
           (java.nio.charset StandardCharsets)
           (java.util Arrays)))

(defn page
  "Return page text, cursor, and requests for the next page and the full window."
  [text next-offset next data all]
  (when-not all (throw (ex-info "The host did not supply a window for this page." {})))
  {"__vis_page__" {"text" text
                   "next_offset" next-offset
                   "next" (when next {"door" "page_next" "replay" next})
                   "data" data
                   "all" {"door" "page_all" "replay" all}}})

(defn request [tool args kwargs] {"tool" tool "args" args "kwargs" kwargs})

(defn window-request
  "Return a request with all continuation state. The caller supplies only max_pages."
  [tool args kwargs]
  (request tool args (dissoc kwargs "max_pages")))

(defn page-count
  "Return nil for no limit, or a positive page count."
  [value]
  (when-not (or (nil? value) (and (integer? value) (pos? (.signum ^BigInteger (biginteger value)))))
    (throw (ex-info "The page count must be positive." {:file/error-type "ValueError"})))
  value)

(defn- one-decimal
  [n]
  (.toPlainString (.setScale (BigDecimal. (double n)) 1 RoundingMode/HALF_EVEN)))

(defn- size-label
  [size]
  (loop [n
         (/ (double size) 1024.0)

         [unit & units]
         ["k" "M" "G" "T"]]

    (cond (and (>= n 1000) (seq units)) (recur (/ n 1024.0) units)
          (< n 10) (str (one-decimal n) unit)
          :else (str (long (Math/rint n)) unit))))

(defn- whitespace?
  [c]
  (let [n (int c)]
    (or (Character/isWhitespace n) (Character/isSpaceChar n) (= n 0x85))))

(defn- entry-name
  [{:strs [name] :or {name ""}}]
  (if (or (empty? name) (#{\" \+} (first name)) (some whitespace? name))
    (charred/write-json-str name
                            :escape-unicode false
                            :escape-slash false
                            :escape-js-separators false)
    name))

(defn- directory? [entry] (= "dir" (get entry "type")))

(defn- entry-label
  [{:strs [children size] :as entry}]
  (str (entry-name entry)
       (if (directory? entry)
         (str "/" (when (some? children) (str " " (count children))))
         (when (>= (long (or size 0)) (* 64 1024)) (str " " (size-label size))))))

(defn- entry-kind
  [{:strs [name] :or {name ""} :as entry}]
  (if (directory? entry)
    "dirs"
    (let [dot (.lastIndexOf ^String name (int \.))]
      (if (pos? dot) (subs name dot) "other"))))

(defn- compare-kinds
  "Compare counts first, then compare Unicode code points."
  [[^String a n] [^String b m]]
  (let [by-count (compare m n)]
    (if (zero? by-count)
      (Arrays/compare ^ints (.toArray (.codePoints a)) ^ints (.toArray (.codePoints b)))
      by-count)))

(defn- later-label
  [entries]
  (let [ranked (sort compare-kinds (frequencies (map entry-kind entries)))]
    (str "+"
         (count entries)
         " more ("
         (str/join ", "
                   (for [[k n] (take 4 ranked)]
                     (str n " " (if (and (= k "dirs") (= n 1)) "dir" k))))
         (when (> (count ranked) 4) ", …")
         ")")))

(defn- indexed [parent entries] (map-indexed #(vector (conj parent %1) %2) entries))

(defn- breadth
  [entries]
  (->> (indexed [] entries)
       (iterate #(mapcat (fn [[id entry]]
                           (indexed id (get entry "children")))
                         %))
       (take-while seq)
       (into [] cat)))

(defn- tree-lines
  [parent entries opened shown later prefix]
  (let [children
        (indexed parent entries)

        shared
        (for [[id entry]
              children

              :when (and (shown id) (not (opened id)))]

          (entry-label entry))

        hidden
        (keep (fn [[id entry]]
                (when (later id) entry))
              children)

        labels
        (cond-> (vec shared)
          (seq hidden)
          (conj (later-label hidden)))]

    (concat (when (seq labels) [(str prefix (str/join "  " labels))])
            (for [[id entry]
                  children

                  :when (opened id)
                  line
                  (cons
                    (str prefix (entry-name entry) "/")
                    (tree-lines id (get entry "children") opened shown later (str prefix "  ")))]

              line))))

(defn- listing-section
  [{:strs [path entries]} offset limit home]
  (let [path
        (if (and (seq home) (str/starts-with? path home)) (str "~" (subs path (count home))) path)]
    (if-not (seq entries)
      [(str path "  empty") nil]
      (let [flat (breadth entries)
            total (count flat)
            dirs (count (filter directory? entries))
            counts (str "  " dirs "d " (- (count entries) dirs) "f")]

        (if (not (neg? (compare offset total)))
          [(str path counts "  · offset " offset " is past the last entry (" total ")") nil]
          (let [offset (long offset)
                remaining (- total offset)
                hi (long (if (or (nil? limit) (not (neg? (compare limit remaining))))
                           total
                           (+ offset (long limit))))
                next-offset (when (< hi total) hi)
                head (str path
                          (when (or next-offset (pos? offset))
                            (str counts "  " (inc offset) "-" hi " of " total)))
                shown (into #{} (map first) (subvec flat offset hi))
                later (into #{} (map first) (subvec flat hi))
                opened (into #{}
                             (mapcat #(map (fn [n]
                                             (subvec % 0 n))
                                           (range 1 (count %))))
                             shown)]

            [(str/join "\n" (cons head (tree-lines [] entries opened shown later "")))
             next-offset]))))))

(defn- join-path
  [root leaf]
  (cond (or (empty? root) (str/starts-with? leaf "/")) leaf
        (str/ends-with? root "/") (str root leaf)
        :else (str root "/" leaf)))

(defn- flat-paths
  [root entries]
  (mapcat (fn [entry]
            (let [path (join-path root (get entry "name" ""))]
              (if (directory? entry)
                (cons (str path "/") (flat-paths path (get entry "children")))
                [path])))
          entries))

(def ^:dynamic *spelling*
  "The guest descriptor's spelling for values and options in messages."
  nil)

(def ^:private default-spelling
  (delay (get (guest-descriptor/descriptor :python) "spelling")))

(defn- value-text
  [{:strs [quotes sequence_separator map_separator pair_separator] :as spelling} value]
  (cond (nil? value) (get spelling "nil")
        (true? value) (get spelling "true")
        (false? value) (get spelling "false")
        (string? value)
        (let [[primary alternate] (map first quotes)
              quote (if (and alternate (str/includes? value (str primary))
                             (not (str/includes? value (str alternate))))
                      alternate primary)]
          (str quote
               (str/escape
                 value
                 {quote (str "\\" quote) \\ "\\\\" \newline "\\n" \return "\\r" \tab "\\t"})
               quote))
        (vector? value) (str "[" (str/join sequence_separator (map #(value-text spelling %) value)) "]")
        (map? value) (str "{"
                          (str/join map_separator
                                    (map (fn [[k v]]
                                           (str (value-text spelling k) pair_separator (value-text spelling v)))
                                         value))
                          "}")
        :else (str value)))

(defn- listing-count
  [spelling label n minimum nullable?]
  (when-not (or (and nullable? (nil? n)) (and (integer? n) (not (neg? (compare n minimum)))))
    (throw (ex-info (str "ls: "
                         label
                         " must be an int >= "
                         minimum
                         (when nullable? (str " or " (get spelling "nil")))
                         ", got "
                         (value-text spelling n))
                    {:file/error-type "ValueError"})))
  n)

(defn ls-reply
  "Return a tree page or a flat path vector from the supplied directory rows.
   Set max_pages to render one larger window, or nil to remove the limit.
   Set path_roots to give the output roots separately from the paths to walk."
  ([list-rows paths opts]
   (ls-reply list-rows
             paths
             opts
             (if (contains? opts "home") (get opts "home") (System/getProperty "user.home"))))
  ([list-rows paths opts home]
   (let [{:strs [limit offset as_paths hidden path_roots] :or {limit 250 offset 0}}
         opts

         max-pages
         (page-count (get opts "max_pages"))

         {:strs [option_name option_assignment ls_continue] :as spelling}
         (or *spelling* @default-spelling)

         option
         #(format option_assignment %1 (value-text spelling %2))

         batch?
         (vector? paths)

         specs
         (if batch? paths [paths])]

     (when (and as_paths (or (contains? opts "limit") (contains? opts "offset")))
       (throw (ex-info (str "ls: limit and offset require a text page, not " (option "as_paths" true))
                        {:file/error-type "ValueError"})))
     (listing-count spelling "limit" limit 1 true)
     (let [offsets
           (if (and batch? (vector? offset) (= (count specs) (count offset)))
             (mapv #(listing-count spelling "offset" % 0 false) offset)
             (repeat (count specs) (listing-count spelling "offset" offset 0 false)))

           query
           (cond-> (assoc (select-keys opts ["depth" "is_hidden" "is_ignored" "pattern"])
                     "paths" specs)
             (some? hidden)
             (assoc "is_hidden" hidden))

           rows
           (list-rows query)

           pages
           (when limit max-pages)

           window
           (if (contains? opts "max_pages") (when pages (*' limit pages)) limit)]

       (if as_paths
         (into []
               cat
               (map (fn [root row]
                      (flat-paths root (get row "entries")))
                    (or path_roots (map #(if (map? %) (get % "path") %) specs))
                    rows))
         (let [sections
               (mapv #(listing-section %1 %2 window home) rows offsets)

               following
               (mapv second sections)

               active
               (filterv (comp some? second) (map vector specs following))

               next-offset
               (if batch? following (first following))

               note
               (when (and pages (seq active))
                 (str "\n… stopped after "
                      pages
                      " pages — more entries remain: "
                      (when-not batch? (str (format ls_continue (option "offset" next-offset)) ", "))
                      "a higher " (format option_name "max_pages") ", or " (option "limit" nil) "."))

               next-request
               (when (seq active)
                 (let [paths
                       (if batch? (mapv first active) paths)

                       offset
                       (if batch? (mapv second active) (first following))]

                   (request "ls" [paths] (assoc (dissoc opts "max_pages") "offset" offset))))]

           (page (str (str/join "\n\n" (map first sections)) note)
                 next-offset next-request {}
                 (window-request "ls" [paths] opts))))))))

(defn grep-reply
  "Read the cursor from the search heading. Return the text and the next request."
  [text spec]
  (let [heading
        (first (str/split text #"\n" 2))

        cursor
        (some->> heading
                 (re-seq #"next \"offset\": (\d+)")
                 last
                 second
                 parse-long)]

    (page text cursor (when cursor (request "grep" [(assoc spec "offset" cursor)] {}))
          {} (window-request "grep" [spec] {}))))

(defn- window-pages
  "Read pages in the host, so the guest sends one request for the window."
  [read-page args opts pages]
  (loop [page (read-page args opts)
         n 1
         texts []]
    (let [{:strs [text next next_offset]} (get page "__vis_page__")
          texts (conj texts text)]
      (if (and next (or (nil? pages) (neg? (compare n pages))))
        (let [{:strs [args kwargs]} (get next "replay")]
          (recur (read-page args kwargs) (inc n) texts))
        {:texts texts :cursor (when next next_offset)}))))

(defn grep-window
  "Match the Python grep page walk and its cap notice in one host reply."
  [search spec opts]
  (let [pages (page-count (get opts "max_pages"))
        {:strs [grep_continue option_name]}
        (or *spelling* @default-spelling)
        {:keys [texts cursor]}
        (window-pages (fn [[spec] _] (grep-reply (search spec) spec)) [spec] {} pages)]
    (str (str/join "\n" texts)
         (when cursor
           (str "\n… stopped after " pages " pages — more hits remain: "
                (format grep_continue cursor)
                ", a higher " (format option_name "max_pages") ", or a narrower search.")))))

(defn logs-reply
  "Return the log text, result fields, and a request if the cursor advances."
  [{:strs [out offset next_offset is_eof] :as result} handle opts]
  (let [backward?
        (neg? (long (or (get opts "lines") 0)))

        start
        (get opts "offset")

        cursor
        (if backward?
          (when (and (some? offset) (pos? (long offset)) (not= offset start)) offset)
          (when (and (not is_eof)
                     (some? next_offset)
                     (not= next_offset offset)
                     (not= next_offset start))
            next_offset))]

    (page (or out "")
          cursor
          (when cursor (request "logs" [handle] (assoc opts "offset" cursor)))
          (dissoc result "out")
          (window-request "logs" [handle] opts))))

(defn logs-window-result
  "Return the last log page fields with the text of the whole window."
  [read-logs handle {:strs [max_pages] :as opts}]
  (let [pages (page-count max_pages)
        opts (dissoc opts "max_pages")
        last-page (volatile! nil)
        {:keys [texts]}
        (window-pages (fn [[handle] opts]
                        (let [result (read-logs handle opts)]
                          (vreset! last-page result)
                          (logs-reply result handle opts)))
                      [handle] opts pages)]
    (assoc @last-page "out" (apply str texts))))

(defn logs-window
  "Return the available log pages as text with no separator between chunks."
  [read-logs handle opts]
  (get (logs-window-result read-logs handle opts) "out"))

(defn- human-bytes
  [^long size]
  (cond (< size 1024) (str (long size) " B")
        (< size (* 1024 1024)) (str (one-decimal (/ size 1024.0)) " KB")
        :else (str (one-decimal (/ size (* 1024.0 1024.0))) " MB")))

(defn- caption
  [label]
  (when-let [words (seq (remove empty? (str/split (str label) #"(?U)[\s\u001c-\u001f]+")))]
    (str " " (str/join " " words))))

(defn- fence [kind & lines] (str/join "\n" (concat [(str "````vis-" kind)] lines ["````"])))

(defn- image-fence
  [[path width height] filename media-type size label]
  (when (and (some? width) (some? height))
    (fence "image"
           (str "[Image: " filename " " width "×" height ", " size "]" label)
           path
           media-type
           (str width "x" height)
           size)))

(defn- document-fence
  [[path] filename media-type size label]
  (when (seq path)
    (let [kind (if (str/includes? (str/lower-case media-type) "pdf") "PDF" "HTML")]
      (fence "doc"
             (str "[Document: " filename " " kind ", " size "]" label)
             path
             media-type
             filename
             size))))

(defn- csv-cell
  [^StringBuilder field]
  (when (and (> (.length field) 131072) (> (.codePointCount field 0 (.length field)) 131072))
    (throw (ex-info "CSV field exceeds 131072 characters." {})))
  (let [value (.toString field)]
    (.setLength field 0)
    value))

(defn- count-row
  [[preview total cols :as counts] row]
  (if (some #(not (every? whitespace? %)) row)
    [(cond-> preview
       (< total 501)
       (conj row)) (inc total) (max cols (count row))]
    counts))

(defn- table-rows
  [data separator]
  (let [separator (char separator)]
    (try
      (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap data)))
            end (.length text)
            field (StringBuilder.)]

        ;; Read LF-delimited CSV without strict quote validation.
        (loop [i 0
               mode :start
               row []
               counts [[] 0 0]]

          (if (= i end)
            (count-row counts (conj row (csv-cell field)))
            (let [c (.charAt text i)
                  j (unchecked-inc i)]

              (cond (= mode :quoted) (if (= c \")
                                       (recur j :quote row counts)
                                       (do (.append field c) (recur j :quoted row counts)))
                    (and (= mode :quote) (= c \")) (do (.append field c)
                                                       (recur j :quoted row counts))
                    (= mode :end) (case c
                                    \return
                                    (recur j :end row counts)

                                    \newline
                                    (recur j :start [] counts)

                                    (throw (ex-info "Unexpected character after a CSV row." {})))
                    (= c separator) (recur j :start (conj row (csv-cell field)) counts)
                    (= c \newline)
                    (recur j :start [] (count-row counts (conj row (csv-cell field))))
                    (= c \return) (recur j :end [] (count-row counts (conj row (csv-cell field))))
                    (and (= mode :start) (= c \")) (recur j :quoted row counts)
                    :else (do (.append field c) (recur j :plain row counts)))))))
      (catch Exception _ nil))))

(defn- table-fence
  [filename media-type size data label]
  (let [lower
        (str/lower-case filename)

        tsv?
        (or (str/ends-with? lower ".tsv") (= "text/tab-separated-values" media-type))]

    (when (and data (or tsv? (str/ends-with? lower ".csv") (= "text/csv" media-type)))
      (when-let [[rows n cols] (table-rows data (if tsv? \tab \,))]
        (when (pos? (long n))
          (let [cols (long cols)
                total (dec (long n))
                shown (dec (count rows))
                summary (str "[Table: "
                             filename
                             " "
                             total
                             (if (= total 1) " row" " rows")
                             " × "
                             cols
                             (if (= cols 1) " col" " cols")
                             ", "
                             size
                             "]"
                             (when (< shown total) (str " first " shown " rows"))
                             label)
                writer (StringWriter.)]

            (charred/write-csv writer
                               (map #(into % (repeat (- cols (count %)) "")) rows)
                               :close-writer? true
                               :quote? #(boolean (re-find #"[,\"\r\n]" %)))
            (fence "table"
                   summary
                   filename
                   media-type
                   (str cols "x" total)
                   size
                   (str/replace (str writer) #"\n+\z" ""))))))))

(defn- print-reply [row text] {"__vis_print__" text "value" (dissoc row "display" "is_document")})

(defn attachment-reply
  "Return the attachment descriptor and its transcript presentation."
  [{:strs [filename media_type size audience display is_document] :as row} data opts]
  (print-reply row
               (when-not (= "model" audience)
                 (let [filename
                       (get opts "filename" filename)

                       size
                       (human-bytes size)

                       label
                       (caption (get opts "label"))

                       attached
                       (str "[Attached: " filename "]" label)]

                   (cond is_document (or (document-fence display filename media_type size label)
                                         attached)
                         (seq display) (image-fence display filename media_type size label)
                         :else (or (table-fence filename media_type size data label)
                                   (when label attached)))))))

(defn attachment-reference-reply
  "Return an attachment reference descriptor and its transcript line."
  ([row] (attachment-reference-reply row row))
  ([{:strs [filename size path] :as row} opts]
   (print-reply row
                (str "[Attached: "
                     (get opts "filename" filename)
                     "] "
                     (human-bytes size)
                     " kept on disk as a reference: "
                     (or (not-empty path) (get opts "path"))
                     (caption (get opts "label"))))))
