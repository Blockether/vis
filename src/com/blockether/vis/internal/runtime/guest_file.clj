(ns com.blockether.vis.internal.runtime.guest-file
  "Pure UTF-8 file operations for guest RPC. This namespace does not open files."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.util :as util])
  (:import [java.math BigInteger]
           [java.nio ByteBuffer]
           [java.nio.charset CharacterCodingException StandardCharsets]
           [java.util Collections]))

(set! *warn-on-reflection* true)

(def max-text-bytes
  "The maximum file size for show and edit (16 MiB)."
  (* 16 1024 1024))

(defn- fail! [text] (throw (ex-info text {})))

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

(defn- text-bytes
  [display {:strs [path state data]}]
  (case state
    "ok" data
    "missing" (fail! (str "[Errno 2] No such file or directory: '" path "'"))
    "directory" (fail! (str "[Errno 21] Is a directory: '" path "'"))
    "large" (fail! (str display ": file is larger than " max-text-bytes " bytes."))
    (fail! "Give a file path.")))

(defn- positive-integer ^BigInteger [param value]
  (let [n (when (integer? value) (biginteger value))]
    (when-not (and n (pos? (.signum n)))
      (fail! (str "show: " param " must be a positive integer")))
    n))

(defn- at-most ^long [^BigInteger value ^long cap]
  (.longValue (.min value (BigInteger/valueOf cap))))

(defn show-page
  "Return a page body and, when there are more lines, the next offset and footer."
  [display file start end limit]
  (let [start (positive-integer "start" start)
        limit (positive-integer "limit" limit)
        ^BigInteger end (when (some? end) (positive-integer "end" end))]
    (when (and end (neg? (.compareTo end start)))
      (fail! "show: end must not be less than start"))
    (let [rows (lines (decode-text display (text-bytes display file)))
          total (count rows)
          start (at-most start (inc total))
          stop (if end (at-most end total) (min total (+ start (at-most limit total) -1)))
          region (if (<= start stop) (str start "-" stop) "0 lines")
          next-offset (when (and (not end) (< stop total)) (inc stop))]
      {:text (str/join "\n" (cons (str display "  " region " of " total)
                                  (for [n (range start (inc stop))]
                                    (str n "│ " (rows (dec (long n)))))))
       :next-offset next-offset
       :footer (when next-offset (str "… more lines remain; next starts at " next-offset "."))})))

(defn- spans
  [^String text changes]
  (let [ordered
        (->>
          changes
          (map-indexed
            (fn [i pair]
              (let [i (inc (long i))]
                (when-not (and (sequential? pair) (= 2 (count pair)) (every? string? pair))
                  (throw (ex-info (str "edit: change #" i " must be an (old, new) pair of strings")
                                  {})))
                (let [[old new] pair]
                  (when (empty? old)
                    (throw (ex-info (str "edit: old #" i " is empty (no match checked)") {})))
                  (let [start (.indexOf text ^String old)
                        matches
                        (loop [at start
                               n 0]

                          (if (neg? at) n (recur (.indexOf text ^String old (inc at)) (inc n))))]

                    (when-not (= 1 matches)
                      (throw (ex-info (str "edit: old #" i ": expected one match, found " matches)
                                      {})))
                    [start (+ start (count old)) new (not= old new) i])))))
          (sort-by (juxt first second)))]
    (doseq [[[_ previous-end _ _ previous] [start _ _ _ i]] (partition 2 1 ordered)]
      (when (< (long start) (long previous-end))
        (throw (ex-info (str "edit: old #" i " overlaps old #" previous "; one match each") {}))))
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
  (let [changes (if (nil? new) old [[old new]])]
    (when-not (and (sequential? changes) (seq changes))
      (fail! "edit: supply old and new text or a list of (old, new) pairs"))
    (let [data (text-bytes display file)
          before (decode-text display data)
          [after ranges] (edited before (spans before changes))]
      (cond-> {:preview (preview after ranges)}
        (not= before after) (assoc :data (.getBytes ^String after StandardCharsets/UTF_8)
                                   :expect (util/sha256-hex data))))))
