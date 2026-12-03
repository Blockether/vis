(ns com.blockether.vis.internal.runtime.guest-file
  "Pure UTF-8 file operations for guest RPC. This namespace does not open files."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.runtime.guest-render :as render]
            [com.blockether.vis.internal.util :as util])
  (:import [java.math BigInteger]
           [java.nio ByteBuffer]
           [java.nio.charset CharacterCodingException StandardCharsets]
           [java.util Collections]))

(set! *warn-on-reflection* true)

(def max-text-bytes
  "The maximum file size for show and edit (16 MiB)."
  (* 16 1024 1024))

(defn- fail!
  ([text] (fail! "ValueError" text))
  ([error-type text] (throw (ex-info text {:file/error-type error-type}))))

(defn- decode-text
  [path data]
  (let [buffer (ByteBuffer/wrap data)]
    (try (str (.decode (.newDecoder StandardCharsets/UTF_8) buffer))
         (catch CharacterCodingException _
           (fail! (str path ": not UTF-8 at byte " (.position buffer)))))))

(def ^:private line-break #"\r\n|\r|\n")

(defn- lines
  [text]
  (let [rows (str/split text line-break -1)]
    (if (empty? (peek rows)) (pop rows) rows)))

(defn path-spelling
  "Normalize a POSIX path without resolving dot-dot or links."
  [input]
  (when (string? input)
    (let [prefix (cond (re-find #"^//(?!/)" input) "//"
                       (str/starts-with? input "/") "/"
                       :else "")
          parts (remove #{"" "."} (str/split input #"/+"))]
      (or (not-empty (str prefix (str/join "/" parts))) "."))))

(defn- text-bytes
  [display {:strs [path state data] :as file}]
  (if (or (= "large" state) (and (bytes? data) (> (alength ^bytes data) max-text-bytes)))
    (fail! (str display ": file is larger than " max-text-bytes " bytes."))
    (case state
      "error" (let [{:strs [kind message]} (get file "error")] (fail! kind message))
      "ok" data
      "missing" (fail! "FileNotFoundError" (str "[Errno 2] No such file or directory: '" path "'"))
      "directory" (fail! "IsADirectoryError" (str "[Errno 21] Is a directory: '" path "'"))
      (fail! "Give a file path."))))

(defn argument-error!
  "Ask the guest to raise the error it saved for this argument."
  [value]
  (when (and (map? value) (= 1 (count value)))
    (when-let [index (get value "__vis_edit_error__")]
      (throw (ex-info "The guest could not read an argument." {:file/argument-error index})))))

(defn- positive-integer ^BigInteger [param value]
  (argument-error! value)
  (let [n (when (integer? value) (biginteger value))]
    (when-not (and n (pos? (.signum n)))
      (fail! (str "show: " param " must be a positive integer")))
    n))

(defn show-arguments
  "Validate the line range and optional page count before reporting file errors."
  [start end limit opts]
  (let [^BigInteger start (positive-integer "start" start)
        limit (positive-integer "limit" limit)
        ^BigInteger end (when (some? end) (positive-integer "end" end))
        pages (some-> (render/page-count (get opts "max_pages")) biginteger)]
    (when (and end (neg? (.compareTo end start)))
      (fail! "show: end must not be less than start"))
    [start end limit pages]))

(defn- at-most ^long [^BigInteger value ^long cap]
  (.longValue (.min value (BigInteger/valueOf cap))))

(defn- show-lines
  "Count all lines. Copy only the lines in the requested window."
  [^String text ^long start ^long stop ^StringBuilder out]
  (let [m (re-matcher line-break text)
        size (.length text)]
    (loop [n 1
           from 0]
      (let [more? (.find m)
            to (if more? (.start m) size)]
        (if (or more? (< from size))
          (do (when (<= start n stop)
                (doto out (.append "\n") (.append (long n)) (.append "│ ") (.append text (int from) (int to))))
              (if more? (recur (inc n) (.end m)) n))
          (dec n))))))

(defn show-page
  "Return a page body and, when there are more lines, the next offset and footer."
  ([display file start end limit]
   (show-page display file start end limit {}))
  ([display file start end limit opts]
   (let [[start end ^BigInteger limit pages] (show-arguments start end limit opts)
         ^String text (decode-text display (text-bytes display file))
         bound (inc (.length text))
         start (at-most start bound)
         stop (cond end (at-most end bound)
                    pages (min bound (+ start (at-most (.multiply limit pages) bound) -1))
                    (contains? opts "max_pages") bound
                    :else (min bound (+ start (at-most limit bound) -1)))
         out (StringBuilder.)
         total (show-lines text start stop out)
         stop (min total stop)
         region (if (<= start stop) (str start "-" stop) "0 lines")
         next-offset (when (and (not end) (< stop total)) (inc stop))]
     {:text (str display "  " region " of " total out)
      :next-offset next-offset
      :footer (when next-offset (str "… more lines remain; next starts at " next-offset "."))})))

(def ^:private deferred-changes {"__vis_edit_arguments__" true})

(defn edit-arguments
  "Validate only the outer call before reporting file errors."
  [old new]
  (let [changes (if (nil? new) old [[old new]])]
    (when-not (or (= deferred-changes changes)
                  (and (map? changes) (vector? (get changes "__vis_edit_pairs__")))
                  (and (sequential? changes) (seq changes)))
      (fail! "TypeError" "edit: supply old and new text or a list of (old, new) pairs"))
    changes))

(defn- edit-pair [i pair]
  (argument-error! pair)
  (when-not (and (sequential? pair) (= 2 (count pair))
                 (every? (fn [value] (argument-error! value) (string? value)) pair))
    (fail! "TypeError" (str "edit: change #" i " must be an (old, new) pair of strings")))
  (when (empty? (first pair))
    (fail! (str "edit: old #" i " is empty (no match checked)")))
  pair)

(defn- spans
  [^String text changes]
  (let [ordered
        (->>
          changes
          (map-indexed
            (fn [i pair]
              (let [i (inc (long i))
                    [old new] (edit-pair i pair)
                    start (.indexOf text ^String old)
                    matches
                    (loop [at start
                           n 0]

                      (if (neg? at) n (recur (.indexOf text ^String old (inc at)) (inc n))))]

                (when-not (= 1 matches)
                  (fail! (str "edit: old #" i ": expected one match, found " matches)))
                [start (+ start (count old)) new (not= old new) i])))
          (sort-by (juxt first second)))]
    (doseq [[[_ previous-end _ _ previous] [start _ _ _ i]] (partition 2 1 ordered)]
      (when (< (long start) (long previous-end))
        (fail! (str "edit: old #" i " overlaps old #" previous "; one match each"))))
    ordered))

(defn- edited
  [^String before spans]
  (let [out (StringBuilder.)
        [cursor ranges]
        (reduce (fn [[cursor ranges] [start end ^String replacement changed?]]
                  (.append out before (int cursor) (int start))
                  (let [at (.length out)]
                    (.append out replacement)
                    [end (cond-> ranges changed? (conj [at (.length out)]))]))
                [0 []]
                spans)]
    (.append out before (int cursor) (.length before))
    [(str out) ranges]))

(defn- line-number
  [offsets at]
  (let [i (Collections/binarySearch offsets (int at))]
    (if (neg? i) (- (inc i)) (inc i))))

(defn- preview
  [text ranges]
  (let [rows (lines text)
        matcher (re-matcher line-break text)
        starts (loop [offsets [(int 0)]]
                 (if (.find matcher) (recur (conj offsets (.end matcher))) offsets))
        numbers (take 51
                      (distinct (mapcat (fn [[start end]]
                                          (range (line-number starts start)
                                                 (inc (min (count rows)
                                                           (line-number starts (max start (dec end)))))))
                                        ranges)))]
    (if (seq numbers)
      (str/join "\n"
                (cond-> (mapv (fn [n]
                                (let [^String row (rows (dec (long n)))
                                      length (.codePointCount row 0 (.length row))]
                                  (str n "│ " (.substring row 0 (.offsetByCodePoints row 0 (min 400 length)))
                                       (when (> length 400) "…"))))
                              (take 50 numbers))
                  (= 51 (count numbers)) (conj "… more changed lines.")))
      "No changed lines to show.")))

(defn edit-result
  "Return the preview, and new bytes with the original digest if the file changed."
  [display file old new]
  (let [changes (edit-arguments old new)
        data (text-bytes display file)
        before (decode-text display data)]
    (if (= deferred-changes changes)
      {:read-changes? true}
      (let [changes (get changes "__vis_edit_pairs__" changes)
            [after ranges] (edited before (spans before changes))]
        (cond-> {:preview (preview after ranges)}
          (not= before after) (assoc :data (.getBytes ^String after StandardCharsets/UTF_8)
                                     :expect (util/sha256-hex data)))))))
