(ns com.blockether.vis.internal.foundation.shell-log
  "Shell output stored on disk and read in bounded windows.

   Each run writes to `~/.vis/logs/YYYY-MM-DD/shell/<session>/<id>.log`, using
   the UTC start date. At the size limit, keep the first and last bytes and
   replace the middle with one line that gives the number of dropped bytes.

   Use `next-offset` to continue a read. Offsets refer to the original output,
   so an offset in the retained tail stays valid when the file is compacted.
   A forward read from a dropped offset resumes at the truncation marker.
   A negative `offset` counts lines from the end (`-50` is the last 50).

   `is-eof` means \"you have read everything WRITTEN so far\", never \"the command
   finished\": the process's own status belongs to its handle, not to a read of
   its log. `is-truncated` is a cap on THIS read alone and never on the file.

   A log belongs to its session. It survives the command and a daemon restart.
   The disk sweep removes old logs. The database sweep removes their catalog
   rows after the files are gone. When a session is deleted,
   [[delete-session-logs!]] removes its files and the database deletes its rows.

   Bytes on disk, index in the DB. The log never becomes a row: it is an
   file read by offset, and sqlite would turn every pump flush into
   a blob rewrite and every cursor read into a substring over that blob. What
   the DB carries is the ROW that makes a log FINDABLE without holding a
   handle — the command, the path, the start/end and the exit — on the
   `extension_aggregate` sidecar rail under [[index-extension-id]]."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as persistance])
  (:import (java.io File InputStream OutputStream RandomAccessFile)
           (java.lang ProcessHandle)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption)))

(defn log-chunk?
  [x]
  (and (map? x)
       (string? (:id x))
       (seq (:id x))
       (nat-int? (:offset x))
       (nat-int? (:next-offset x))
       (>= (long (:next-offset x)) (long (:offset x)))
       (string? (:text x))
       (boolean? (:is-eof x))
       (or (not (contains? x :is-truncated)) (boolean? (:is-truncated x)))))

(def default-chunk-bytes
  "Bytes ONE read returns when the caller named no limit. A window, not the
   file: the rest is one more read away at `next-offset`."
  16384)

(def max-chunk-bytes
  "Ceiling on ONE read, so a caller cannot bill a 40 MiB build log to a single
   context window by asking for it."
  262144)

;; Where the bytes live

(defn- id-digest
  "Eight hex chars of SHA-1 over the RAW id — enough to separate two ids that
   sanitize or truncate to the same segment."
  [s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-1")
                   (.getBytes (str s) java.nio.charset.StandardCharsets/UTF_8))]
    (apply str (map #(format "%02x" %) (take 4 d)))))

(defn- safe-name
  "One path segment from an arbitrary session or shell id: everything outside
   `[A-Za-z0-9._-]` becomes `_`, so a handle named `../../etc` names a file
   inside the log directory and nowhere else.

   The mapping is INJECTIVE. Sanitizing alone is not: `a/b` and `a_b` both became
   `a_b`, so two live shells shared one log file and the second `open!` truncated
   the first one's output — each handle then reported the other's bytes. Whenever
   the segment is not the id verbatim, a digest of the RAW id is appended, so a
   distinct id always names a distinct file."
  [s]
  (let [raw
        (str s)

        cleaned
        (str/replace raw #"[^A-Za-z0-9._-]" "_")

        cleaned
        (if (str/blank? cleaned) "_" cleaned)

        cleaned
        (subs cleaned 0 (min 100 (count cleaned)))]

    (if (= raw cleaned) cleaned (str cleaned "-" (id-digest raw)))))

(defn session-dir
  "Directory for new shell logs of one session on the current UTC date."
  ^File [session]
  (io/file (paths/log-date-dir) "shell" (safe-name session)))

(defn log-file
  "Newest dated log for `session`/`id`, or today's path when none exists.
   Date discovery preserves lookup across midnight and gateway restarts."
  ^File [session id]
  (let [filename (str (safe-name id) ".log")]
    (or (some (fn [^File date-dir]
                (let [^File file (io/file date-dir "shell" (safe-name session) filename)]
                  (when (.isFile file) file)))
              (paths/log-date-dirs))
        (io/file (session-dir session) filename))))

(defn drain!
  "Copy raw bytes from `in` to `sink` with a fixed-size transfer buffer.

   Each chunk is flushed before the next read so partial lines are visible while
   the shell runs. No text, lines or output history are retained. Read, write and
   flush failures propagate to the caller, which owns closing both streams."
  [^InputStream in sink]
  (let [^OutputStream out
        (:out sink)

        buffer
        (byte-array 8192)]

    (loop []

      (let [n (.read in buffer 0 (alength buffer))]
        (when-not (neg? n) (when (pos? n) (.write out buffer 0 n) (.flush out)) (recur))))))

(defonce ^:private active-sinks (atom {}))

(defn- release-sink!
  [key token]
  (swap! active-sinks (fn [sinks]
                        (let [left (disj (get sinks key) token)]
                          (if (seq left) (assoc sinks key left) (dissoc sinks key))))))

(defn close!
  "Flush and close a sink. Idempotent and never throws — a log that cannot be
   closed must not take the shell's teardown down with it."
  [sink]
  (when-let [^OutputStream out (:out sink)]
    (try (.flush out) (catch Throwable _ nil))
    (try (.close out) (catch Throwable _ nil)))
  (when-let [[key token] (:claim sink)]
    (release-sink! key token))
  nil)

(defn delete-session-logs!
  "Delete a session's shell logs across all date directories."
  [session]
  (doseq [^File date-dir (paths/log-date-dirs)]
    (let [dir (io/file date-dir "shell" (safe-name session))]
      (when (.isDirectory dir)
        (doseq [^File f (.listFiles dir)]
          (try (.delete f) (catch Throwable _ nil)))
        (try (.delete dir) (catch Throwable _ nil)))))
  nil)

;; Reading a chunk

(defn- continuation?
  "True when byte `b` continues a multi-byte UTF-8 sequence (`10xxxxxx`)."
  [^long b]
  (= 0x80 (bit-and b 0xC0)))

(defn- sequence-length
  "Bytes the UTF-8 sequence starting with `b` occupies."
  ^long [^long b]
  (cond (< b 0x80) 1
        (= 0xC0 (bit-and b 0xE0)) 2
        (= 0xE0 (bit-and b 0xF0)) 3
        (= 0xF0 (bit-and b 0xF8)) 4
        :else 1))

(defn- partial-head
  "Bytes to skip at the START of `buf` because the offset landed inside a
   character. Only a defaulted (tail) read can do that; a caller feeding back
   `next-offset` always lands on a boundary."
  ^long [^bytes buf ^long n]
  (loop [i 0]
    (if (and (< i n) (< i 3) (continuation? (bit-and (aget buf i) 0xFF))) (recur (inc i)) i)))

(defn- partial-tail
  "Bytes to drop from the END of `buf` because the cap cut a character in half.
   They are not lost: `next-offset` stops before them and the next read begins
   with the whole character."
  ^long [^bytes buf ^long n]
  (loop [i (dec n)]
    (cond (neg? i) 0
          (< (- n i) 1) 0
          :else (let [b (bit-and (aget buf i) 0xFF)]
                  (cond (continuation? b) (if (< (- n i) 4) (recur (dec i)) 0)
                        (< (- n i) (sequence-length b)) (- n i)
                        :else 0)))))

(defn- read-bytes
  ^bytes [^RandomAccessFile raf ^long off ^long n]
  (let [buf (byte-array n)]
    (.seek raf off)
    (.readFully raf buf)
    buf))

(def ^:private head-bytes (* 8 1024 1024))

(def ^:private tail-bytes (* 32 1024 1024))

(def ^:private log-cap (+ (long head-bytes) (long tail-bytes) (* 8 1024 1024)))

(def ^:private log-locks (vec (repeatedly 64 #(Object.))))

(defn- log-lock
  "Serialize a compaction with readers of the same path. Do not retain a lock per log."
  [^File file]
  (nth log-locks (bit-and 63 (long (hash (.getAbsolutePath file))))))

(defn- marker-bytes
  ^bytes [dropped]
  (.getBytes (str "\n[Vis: " dropped " bytes dropped from the middle of this log]\n")
             StandardCharsets/US_ASCII))

(defn- compact!
  "Keep the head and copy the newest tail left in bounded blocks. Leave space
   for more appends so the tail does not need to move on each write."
  [^RandomAccessFile raf [saved-head old-dropped old-marker-length]]
  (let [len
        (.length raf)

        head
        (long (or saved-head
                  (- (long head-bytes)
                     (partial-tail (read-bytes raf (- (long head-bytes) 4) 4) 4))))

        start
        (- len (long tail-bytes))

        probe
        (read-bytes raf start 4)

        tail
        (+ start (partial-head probe 4))

        dropped
        (+ (long old-dropped) (- tail head (long old-marker-length)))

        marker
        (marker-bytes dropped)

        marker-length
        (alength marker)

        dest
        (+ head marker-length)

        buffer
        (byte-array 65536)]

    (.seek raf head)
    (.write raf marker)
    (loop [src
           tail

           dst
           dest]

      (when (< src len)
        (let [n (int (min (alength buffer) (- len src)))]
          (.seek raf src)
          (.readFully raf buffer 0 n)
          (.seek raf dst)
          (.write raf buffer 0 n)
          (recur (+ src n) (+ dst n)))))
    (.setLength raf (+ dest (- len tail)))
    [head dropped marker-length]))

(defn- bounded-output
  ^OutputStream [^File file]
  (let [lock
        (log-lock file)

        ^RandomAccessFile raf
        (locking lock
          (let [raf (RandomAccessFile. file "rw")]
            (try (.setLength raf 0) raf (catch Throwable t (.close raf) (throw t)))))

        layout
        (volatile! [nil 0 0])

        append!
        (fn [^bytes buf off n]
          (locking lock
            (loop [off
                   (long off)

                   left
                   (long n)]

              (when (pos? left)
                (let [pos
                      (.getFilePointer raf)

                      pos
                      (if (= pos (long log-cap))
                        (do (vswap! layout #(compact! raf %)) (.getFilePointer raf))
                        pos)

                      n
                      (int (min left (- (long log-cap) pos)))]

                  (.write raf buf (int off) n)
                  (recur (+ off n) (- left n)))))))]

    (proxy [OutputStream] []
      (write
        ([b]
         (if (bytes? b)
           (append! b 0 (alength ^bytes b))
           (append! (byte-array [(unchecked-byte b)]) 0 1)))
        ([buf off n]
         (java.util.Objects/checkFromIndexSize (int off) (int n) (alength ^bytes buf))
         (append! buf off n)))
      (close [] (locking lock (.close raf))))))

(defn open!
  "Start a run with an empty log. The pump writes to `:out`; readers use `:path`."
  ([session id] (open! session id nil))
  ([session id generation]
   (let [^File f
         (if generation
           (io/file (session-dir session) "generations" (str (safe-name generation) ".log"))
           (io/file (session-dir session) (str (safe-name id) ".log")))

         key
         [(str session) (str id)]

         token
         (Object.)]

     (swap! active-sinks update key (fnil conj #{}) token)
     (try (io/make-parents f)
          {:path (.getPath f) :out (bounded-output f) :claim [key token]}
          (catch Throwable t (release-sink! key token) (throw t))))))

(defn- log-layout
  "Read the truncation marker at the head boundary, if present. Its count
   restores the original byte offsets after the sink closes or Vis restarts."
  [^RandomAccessFile raf ^long len]
  (when (<= (+ (long head-bytes) (long tail-bytes)) len (long log-cap))
    (let [base
          (- (long head-bytes) 3)

          ^bytes buf
          (read-bytes raf base 96)

          m
          (re-matcher #"\n\[Vis: ([0-9]{1,19}) bytes dropped from the middle of this log\]\n"
                      (String. buf StandardCharsets/ISO_8859_1))]

      (when (and (.find m) (<= (.start m) 3))
        (let [dropped
              (parse-long (.group m 1))

              marker-length
              (- (.end m) (.start m))]

          (when (and dropped
                     (<= (- (long log-cap) (long head-bytes) (long tail-bytes))
                         (long dropped)
                         (- Long/MAX_VALUE len)))
            {:head (+ base (.start m))
             :gap (- (long dropped) marker-length)
             :marker-length marker-length
             :dropped-bytes dropped}))))))

(defn log-end
  "Original byte offset of the end of the current file."
  ^long [^File file]
  #_{:clj-kondo/ignore [:locking-suspicious-lock]}
  (locking (log-lock file)
    (if-not (.isFile file)
      0
      (with-open [raf (RandomAccessFile. file "r")]
        (let [len (.length raf)]
          (+ len (long (or (:gap (log-layout raf len)) 0))))))))

(defn- tail-line-offset
  "Byte offset of the FIRST of the last `n` lines of `file`, searched inside the
   last `lim` bytes.

   A watcher counts lines, not bytes: \"the last 50 lines\" is the question, and a
   byte offset is an answer only after someone has already read the file to work
   it out. A NEGATIVE `:offset` asks it directly, exactly as a negative endpoint
   does in `cat`.

   More tail than the file holds — or than `lim` covers — clamps to the start of
   the window instead of refusing: asking for 500 lines of a 3-line log is a
   request for the whole log, never an error. A trailing newline ENDS the last
   line rather than beginning an empty one, so `-1` on `a\nb\n` is `b`.

   `len` is where the search ENDS, not necessarily the file's length: a tail read
   passes the length, and a backward `:lines` window passes the offset it ends at,
   which is how the same walk answers \"the ten lines ABOVE here\"."
  ^long [^RandomAccessFile raf ^long len ^long lim ^long n]
  (let [win
        (long (min len lim))

        base
        (- len win)

        ^bytes buf
        (if (pos? win) (read-bytes raf base win) (byte-array 0))

        got
        (long (alength buf))

        end
        (long (if (and (pos? got) (= 10 (bit-and (aget buf (dec got)) 0xFF))) (dec got) got))]

    (loop [i
           (dec end)

           seen
           0]

      (cond (neg? i) base
            (= 10 (bit-and (aget buf i) 0xFF))
            (if (>= (inc (long seen)) n) (+ base i 1) (recur (dec i) (inc (long seen))))
            :else (recur (dec i) seen)))))

(defn- line-window-length
  "How many of `buf`'s bytes, from `head`, hold the FIRST `n` lines of the
   `keep-n` bytes that follow it — the whole window when it holds fewer.

   `lines` is a WINDOW, not a hint: a caller who asks to walk a log ten lines at
   a time gets ten, and the byte offset for the eleventh comes back as
   `next-offset` rather than being something they must count out themselves. A
   line ENDS at its newline, so the tenth line arrives complete."
  ^long [^bytes buf ^long head ^long keep-n ^long n]
  (loop [i
         head

         seen
         0]

    (cond (>= i (+ head keep-n)) keep-n
          (= 10 (bit-and (aget buf (int i)) 0xFF))
          (if (>= (inc (long seen)) n) (- (inc i) head) (recur (inc i) (inc (long seen))))
          :else (recur (inc i) seen))))

(defn- physical-offset
  "Translate a log cursor to the stored file. The removed range maps to the marker."
  ^long [^long offset {:keys [head gap]}]
  (if (and head (> offset (long head))) (max (long head) (- offset (long gap))) offset))

(defn- read-window
  [id ^RandomAccessFile raf length {:keys [offset limit lines]} layout]
  (let [len
        (long length)

        want-lines
        (let [n (long (or lines 0))]
          (when-not (zero? n) (if (neg? n) (- n) n)))

        ;; A negative count is a DIRECTION, not a smaller number: the same N
        ;; lines, taken above `:offset` instead of below it.
        back-lines?
        (boolean (and lines (neg? (long lines))))

        lim
        (-> (long (or limit default-chunk-bytes))
            (max 1)
            (min (long max-chunk-bytes)))

        ;; Where a BACKWARD window ends: the offset the caller is looking at, or the
        ;; end of the log when there is none. Nothing above it is what `:lines -n` asks
        ;; for, so it also caps the read below.
        back-anchor
        (long (if (and offset (not (neg? (long offset)))) (min (long offset) len) len))

        off
        (long
          (cond
            ;; NEGATIVE `:lines`: the N lines that END at `back-anchor` — the window
            ;; slides UP, and the forward line window below closes the chunk exactly
            ;; where the caller was already reading.
            back-lines? (tail-line-offset raf back-anchor lim want-lines)
            ;; No offset: the tail bytes, what a watcher of a live command wants.
            ;; `:lines` with no offset anchors at the last N lines, not at the
            ;; last N bytes: the caller counted lines, so the read starts on one.
            (and (nil? offset) want-lines) (tail-line-offset raf len lim want-lines)
            (nil? offset) (max 0 (- len lim))
            ;; NEGATIVE: the last `n` LINES, the same reading `tail -n 50` has.
            ;; A line count is the unit a caller actually holds; a byte offset for
            ;; it is only knowable after reading the file, which is the read they
            ;; were trying to make.
            (neg? (long offset)) (tail-line-offset raf len lim (- (long offset)))
            :else (-> (long offset)
                      (max 0)
                      (min len))))

        want
        (long (min (- len off) lim))

        ^bytes buf
        (if (pos? want) (read-bytes raf off want) (byte-array 0))

        got
        (long (alength buf))

        head
        (long (partial-head buf got))

        tail
        (long (if (< (+ off got) len) (partial-tail buf got) 0))

        whole-n
        (long (max 0 (- got head tail)))

        ;; The LINE window closes the chunk early; `next-offset` then names the
        ;; first byte of the line after it, so the next call continues there. A
        ;; BACKWARD window also stops at its anchor: asking for more lines than sit
        ;; above the offset is the head up to it, never a read that runs past it.
        keep-n
        (long (cond-> (if want-lines (line-window-length buf head whole-n want-lines) whole-n)
                back-lines?
                (min (max 0 (- back-anchor off head)))))

        start
        (+ off head)

        stop
        (+ start keep-n)

        {:keys [gap marker-length] head-end :head}
        layout

        tail-start
        (when head-end (+ (long head-end) (long marker-length)))

        logical
        (fn [n]
          (if (and head-end (> (long n) (long head-end))) (+ (long n) (long gap)) n))

        ;; The first byte of a marker page is after the missing range. A
        ;; head page ending at the same seam still points to the gap.
        from
        (if (and head-end (= start head-end) (pos? keep-n)) (+ start (long gap)) (logical start))

        chunk
        {:id (str id)
         :offset from
         :next-offset (logical stop)
         :text (String. buf (int head) (int keep-n) StandardCharsets/UTF_8)
         :is-eof (>= stop len)
         :is-truncated (or (< keep-n whole-n) (< (+ off got) len))}]

    (if-not layout
      chunk
      (with-meta chunk
        {:terminal-base (cond (>= start (long tail-start)) (logical tail-start)
                              (>= start (long head-end)) (+ (long head-end) (long gap))
                              :else 0)
         :terminal-seams (into []
                               (keep (fn [n]
                                       (when (< start n (inc stop))
                                         (.length (String. buf
                                                           (int head)
                                                           (int (- (long n) start))
                                                           StandardCharsets/UTF_8)))))
                               [head-end tail-start])
         :dropped-bytes (:dropped-bytes layout)}))))

(defn read-chunk
  "Read shell `id`'s log `file` from `:offset` and answer a [[::log-chunk]].

   With no `:offset` the read is the TAIL — the last [[default-chunk-bytes]] —
   because that is what someone watching a live command wants, and the head is
   one `{:offset 0}` away rather than gone. With a POSITIVE offset it reads
   FORWARD from that original byte offset, or from the truncation marker if
   that byte was removed. Use `next-offset` to continue. A NEGATIVE offset counts
   lines from the end (`{:offset -50}` reads the last 50 lines). If the log holds
   fewer lines, the read starts at the beginning of the window.

   `:lines` N is the LINE window: the answer holds at most N lines, and with no
   `:offset` it is anchored at the last N — so `{:lines 10}` is the last ten
   lines and `{:offset next-offset :lines 10}` walks the next ten, the two
   switches a reader of a long log actually reaches for. A NEGATIVE `:lines`
   walks the OTHER way: `{:offset o :lines -10}` is the ten lines ENDING at `o`,
   so the window slides back up a log as easily as it slides down, and the
   `:offset` it answers is what feeds the read above it. Bytes stay the outer
   cap: `:limit` still bounds one read.

   A missing file is an empty chunk at offset 0, not an error: a shell that has
   printed nothing yet and a shell whose log was deleted read alike, and neither
   is worth an exception."
  ([id file] (read-chunk id file nil))
  ([id ^File file {:keys [offset end] :as opts}]
   #_{:clj-kondo/ignore [:locking-suspicious-lock]}
   (locking (log-lock file)
     (if-not (.isFile file)
       (read-window id nil 0 opts nil)
       (with-open [raf (RandomAccessFile. file "r")]
         (let [len (.length raf)
               layout (log-layout raf len)
               len (if end (min len (physical-offset (long end) layout)) len)
               opts (cond-> opts
                      (and offset (not (neg? (long offset))))
                      (assoc :offset (physical-offset (long offset) layout)))]

           (read-window id raf len opts layout)))))))

;; The index row: which logs does this session have?

(def index-extension-id "Owner of the shell-log sidecar rows." "foundation-core")

(def index-kind "`kind` of a shell-log sidecar row." "shell-log")

(defn- owner-alive?
  "True while the Vis process that indexed an unfinished run is still alive."
  [pid]
  (when (and (integer? pid) (pos? (long pid)))
    (try (some-> ^ProcessHandle (.orElse (ProcessHandle/of (long pid)) nil)
                 (.isAlive))
         (catch SecurityException _ true))))

(def ^:private ^"[Ljava.nio.file.LinkOption;" follow-links (make-array LinkOption 0))

(defn- missing-file?
  "True only when the file is known not to exist. An inaccessible file stays."
  [^File file]
  (Files/notExists (.toPath file) follow-links))

(defn active?
  "True while this process holds a sink for the catalog entry."
  [{:keys [session_soul_id aggregate_key]}]
  (contains? @active-sinks [session_soul_id aggregate_key]))

(defn- legacy-run-live?
  "For old unfinished rows without an owner PID, keep the row while a process
   holds the session scratch claim."
  [session]
  (when-let [dir (paths/scratch-directory session)]
    (paths/with-claim-lock #(= :held (paths/claim-state dir)))))

(defn orphaned?
  "True when the catalog entry has no active sink, owner, or readable log path.
   The disk sweep owns expiry. Wait until it removes the file."
  [date-dirs {:keys [session_soul_id aggregate_key log_path owner_pid ended_at] :as row}]
  (and (not (active? row))
       (not (owner-alive? owner_pid))
       (or (str/blank? log_path) (missing-file? (io/file log_path)))
       (let [session
             (safe-name session_soul_id)

             filename
             (str (safe-name aggregate_key) ".log")]

         (and (missing-file? (io/file (paths/logs-dir) "shell" session filename))
              (every? #(missing-file? (io/file % "shell" session filename)) date-dirs)))
       (not (and (nil? ended_at) (nil? owner_pid) (legacy-run-live? session_soul_id)))))

(defn index!
  "Upsert the row that makes ONE log findable by session: the command, the
   log path, the start, and — once the pump has seen the child die — the end and
   the exit code. Best effort by construction: the bytes are on disk either way,
   and an index that throws must never take a running shell with it.

   `data` is engine-shaped (kebab keywords) and reaches the database through
   [[wire/->wire]], because a row that outlives the process is JSON on disk and
   wears the wire's snake_case string keys — which is exactly what
   [[session-logs]] reads back."
  [db-info session id data]
  (when (and db-info (seq (str session)) (seq (str id)))
    (try (persistance/db-put-extension-aggregate!
           db-info
           {:extension-id index-extension-id
            :aggregate-key (str id)
            :kind index-kind
            :session-soul-id (str session)
            :index-data (wire/->wire (cond-> (assoc data
                                               :id (str id)
                                               :session-id (str session))
                                       (nil? (:ended-at data))
                                       (assoc :owner-pid (paths/process-id))))})
         (catch Throwable _ nil))))

(defn session-logs
  "Every indexed shell log of `session`, newest start first. The answer to
   \"what did that build print\" a turn later, with no handle in hand.

   Rows are wire-shaped: snake_case string keys, exactly as [[index!]] wrote
   them."
  [db-info session]
  (if (and db-info (seq (str session)))
    (->> (try (persistance/db-list-extension-aggregates
                db-info
                {:extension-id index-extension-id :kind index-kind :session-soul-id (str session)})
              (catch Throwable _ nil))
         (keep :index-data)
         (sort-by #(or (get % "started_at") 0) >)
         vec)
    []))
