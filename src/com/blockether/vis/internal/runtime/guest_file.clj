(ns com.blockether.vis.internal.runtime.guest-file
  "UTF-8 file operations and checked file transactions for guest RPC."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.runtime.guest-access :as access]
            [com.blockether.vis.internal.runtime.guest-render :as render]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io InputStream]
           [java.math BigInteger]
           [java.nio ByteBuffer]
           [java.nio.channels Channels SeekableByteChannel]
           [java.nio.charset CharacterCodingException StandardCharsets]
           [java.nio.file Files LinkOption Path SecureDirectoryStream StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributeView BasicFileAttributes FileAttribute
            PosixFileAttributeView PosixFilePermissions]
           [java.util Collections UUID]))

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
  (if (or (= "large" state) (and (bytes? data) (> (alength ^bytes data) (long max-text-bytes))))
    (fail! (str display ": file is larger than " max-text-bytes " bytes."))
    (case state
      "error" (let [{:strs [kind message]} (get file "error")] (fail! kind message))
      "ok" data
      "missing" (fail! "FileNotFoundError" (str "[Errno 2] No such file or directory: '" path "'"))
      "directory" (fail! "IsADirectoryError" (str "[Errno 21] Is a directory: '" path "'"))
      (fail! "Give a file path."))))

(def ^:private ^:dynamic *legacy-argument-errors?* true)

(defn argument-error!
  "Ask the guest to raise the error it saved for this argument."
  [value]
  (when (and *legacy-argument-errors?* (map? value) (= 1 (count value)))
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
  ^long [^String text ^long start ^long stop ^StringBuilder out]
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
         stop (min total (long stop))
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
(defn- read-bounded
  ^bytes [^SeekableByteChannel channel ^long cap]
  (when (<= (.size channel) cap)
    (.position channel 0)
    (let [^InputStream in
          (Channels/newInputStream channel)

          data
          (.readNBytes in (int (inc cap)))]

      (when (<= (alength data) cap) data))))

(defn- snapshot
  [requested {:keys [^Path target channel]}]
  (if-let [data (read-bounded channel max-text-bytes)]
    {"state" "ok" "data" data "input" requested "path" (str target)}
    {"state" "large" "input" requested "path" (str target)}))

(defn show!
  "Open a live path, render a window and reauthorize on each page replay."
  [env requested start end opts]
  (let [limit
        (get opts "limit" 250)

        _
        (show-arguments start end limit opts)

        display
        (or (get opts "display") (path-spelling (access/expand-home env requested)))

        file
        (access/with-regular-file env
                                  (path-spelling requested)
                                  "file-read"
                                  (fn [{:keys [verify!] :as opened}]
                                    (let [data (snapshot requested opened)]
                                      (verify!)
                                      data)))

        {:keys [text next-offset footer]}
        (binding [*legacy-argument-errors?* false]
          (show-page display file start end limit opts))

        replay
        (dissoc opts "start" "end" "max_pages")]

    (if (contains? opts "max_pages")
      (cond-> text
        footer
        (str "\n" footer))
      (render/page text
                   next-offset
                   (when next-offset (render/request "show" [requested next-offset nil] replay))
                   (if footer {"footer" footer} {})
                   (render/window-request "show" [requested start end] replay)))))

(def ^:dynamic *before-edit-commit*
  "Host transaction barrier for tests. Called after matching, before any write."
  (constantly nil))

(def ^:private ^"[Ljava.nio.file.LinkOption;" nofollow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- overwrite!
  [^SeekableByteChannel channel data]
  (let [buffer (ByteBuffer/wrap data)]
    (.position channel 0)
    (while (.hasRemaining buffer) (.write channel buffer))
    (.truncate channel (.position channel))))

(defn- verified-digest!
  [{:keys [channel verify!]} display expect]
  (verify!)
  (when-not (= expect
               (some-> (read-bounded channel max-text-bytes)
                       util/sha256-hex))
    (access/changed! display))
  (verify!))

(defn- atomic-write!
  [{:keys [^Path target ^SecureDirectoryStream directory ^Path name] :as opened} ^Path temp data
   display expect permit!]
  (let [mode
        (bit-and 8r7777 (long (Files/getAttribute target "unix:mode" nofollow)))

        temp-name
        (.getFileName temp)

        attrs
        (into-array FileAttribute
                    [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                             "rw-------"))])]

    (with-open [out (.newByteChannel directory
                                     temp-name
                                     #{StandardOpenOption/CREATE_NEW StandardOpenOption/WRITE
                                       LinkOption/NOFOLLOW_LINKS}
                                     attrs)]
      (let [^BasicFileAttributeView temp-view
            (.getFileAttributeView directory temp-name BasicFileAttributeView nofollow)
            key (.fileKey (.readAttributes temp-view))
            same-temp? #(and key (= key (.fileKey (.readAttributes temp-view))))
            check-temp! (fn []
                          (when-not (and (same-temp?)
                                         (= key
                                            (.fileKey (Files/readAttributes temp
                                                                            BasicFileAttributes
                                                                            nofollow))))
                            (access/changed! display)))]

        (try (overwrite! out data)
             (verified-digest! opened display expect)
             (check-temp!)
             (permit!)
             ;; The POSIX attribute view preserves ordinary permissions. The Unix
             ;; view is needed for the set-ID and sticky mode bits.
             (if (zero? (bit-and mode 8r7000))
               (let [^PosixFileAttributeView original
                     (.getFileAttributeView directory name PosixFileAttributeView nofollow)
                     ^PosixFileAttributeView replacement
                     (.getFileAttributeView directory temp-name PosixFileAttributeView nofollow)]

                 (.setPermissions replacement (.permissions (.readAttributes original))))
               (Files/setAttribute temp "unix:mode" (int mode) nofollow))
             (verified-digest! opened display expect)
             (check-temp!)
             (.move directory temp-name directory name)
             (finally (try (when (same-temp?) (.deleteFile directory temp-name))
                           (catch java.nio.file.NoSuchFileException _ nil))))))))

(def ^:private commit-locks
  ;; Serialize gateway commits to the same inode without keeping a lock per path.
  (vec (repeatedly 64 #(Object.))))

(defn edit!
  "Match edits on one bounded snapshot. Write only after verifying the open file and policy."
  [env requested old new]
  (when (and (nil? new) (map? old))
    (fail! "TypeError" "edit: supply old and new text or a list of (old, new) pairs"))
  (edit-arguments old new)
  (let [display (path-spelling (access/expand-home env requested))]
    (access/with-regular-file
      env
      (path-spelling requested)
      "file-write"
      (fn [{:keys [^Path target channel file-key] :as opened}]
        (let [{:keys [preview data expect]}
              (binding [*legacy-argument-errors?* false]
                (edit-result display (snapshot requested opened) old new))]
          (when data
            (*before-edit-commit*)
            (let [monitor (commit-locks (bit-and 63 (hash file-key)))]
              (locking monitor
                (verified-digest! opened display expect)
                (let [parent (.getParent target)
                      temp (.resolve parent (str ".vis-edit-" (UUID/randomUUID) ".tmp"))
                      blocked #(or (access/refusal env "file-write" parent)
                                   (access/refusal env "file-write" temp))]

                  (if (blocked)
                    ;; An exact grant permits changing its file, not adding or replacing names.
                    (do (verified-digest! opened display expect) (overwrite! channel data))
                    (atomic-write! opened
                                   temp
                                   data
                                   display
                                   expect
                                   #(when-let [reason (blocked)] (access/fail! "PermissionError"
                                                                               reason))))))))
          {"__vis_print__" nil "value" preview})))))
