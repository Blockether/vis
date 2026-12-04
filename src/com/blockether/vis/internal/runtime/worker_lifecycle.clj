(ns com.blockether.vis.internal.runtime.worker-lifecycle
  "Host policy for worker admission, progress, and planned replacement."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel]))

(set! *warn-on-reflection* true)

(defn admit-block!
  "Refresh a stale grant before entry. Admit the block at the last grant read.
   A grant published after that read applies to the next block."
  [{:keys [session-id grant-owner]} retired-type refresh! prepare!]
  (if-not grant-owner
    (prepare!)
    (let [current! #(or (jail/worker-grant session-id grant-owner)
                        (throw (ex-info "The environment no longer owns the session grant."
                                        {:type retired-type})))]
      (loop []

        (let [grant (current!)]
          (if (:stale? grant)
            (do (refresh!) (jail/worker-grant-current! session-id grant) (recur))
            (let [entry (prepare!)]
              (if (identical? grant (current!)) entry (recur)))))))))

(defn live-grant?
  "Refuse reverse calls for a closed connection or a grant it does not hold."
  [connection-live? grants claimed]
  (and connection-live? (some? claimed) (contains? grants claimed)))

(defonce ^:private process-ids (atom #{}))

(defn track-process!
  "Track a live worker for the gateway RSS budget."
  [^Process process]
  (let [pid (.pid process)]
    (swap! process-ids conj pid)
    (.thenRun (.onExit process) ^Runnable #(swap! process-ids disj pid)))
  nil)

(defn process-pids [] @process-ids)

(def ^:private rss-limit
  "Maximum worker RSS in MiB; zero disables rollover."
  (delay (* 1024
            1024
            (long (or (some-> (System/getenv "VIS_WORKER_RSS_LIMIT_MB")
                              str/trim
                              parse-long)
                      1024)))))

(def ^:dynamic *rss-limit-bytes*
  "Worker RSS limit in bytes. Nil uses the host setting. Zero disables rollover."
  nil)

(defn- limit-bytes [] (long (or *rss-limit-bytes* @rss-limit)))

(defn- proc-rss-bytes
  [pid]
  (let [status-path (java.nio.file.Path/of (str "/proc/" pid "/status") (make-array String 0))]
    (if (java.nio.file.Files/isRegularFile status-path (make-array java.nio.file.LinkOption 0))
      (let [status (java.nio.file.Files/readString status-path)
            kb (some-> (re-find #"(?m)^VmRSS:\s+(\d+)\s+kB" status)
                       second
                       parse-long)]

        (* (long (or kb 0)) 1024))
      0)))

(defn resident-bytes
  "Sample RSS for the given process IDs. Return zero if no sample is available."
  [pids]
  (if (seq pids)
    (try (let [procfs? (java.nio.file.Files/isRegularFile
                         (java.nio.file.Path/of "/proc/self/status" (make-array String 0))
                         (make-array java.nio.file.LinkOption 0))]
           (if procfs?
             (reduce (fn [total pid]
                       (+ (long total) (long (proc-rss-bytes pid))))
                     0
                     pids)
             (let [process (.exec (Runtime/getRuntime)
                                  ^"[Ljava.lang.String;"
                                  (into-array String ["ps" "-o" "rss=" "-p" (str/join "," pids)]))]
               (try (if (and (.waitFor process 2 java.util.concurrent.TimeUnit/SECONDS)
                             (zero? (.exitValue process)))
                      (->> (slurp (.getInputStream process))
                           str/split-lines
                           (keep (fn [line]
                                   (some-> line
                                           str/trim
                                           parse-long)))
                           (reduce + 0)
                           long
                           (* 1024))
                      0)
                    (finally (.destroy process))))))
         ;; Same shape as the shell's usage sampler: `ps` is best-effort, the
         ;; cancel that interrupted it is not.
         (catch Exception t (cancellation/preserve-interrupt! t) 0))
    0))

(defn- over-rss-limit?
  [pid limit]
  (and pid (pos? (long limit)) (> (long (resident-bytes [pid])) (long limit))))

(defn rollover!
  "Replace a worker only after its state is committed without omissions."
  [pid breached? snapshot replace!]
  (when (and (contains? #{:committed :unchanged :partial} (:status snapshot))
             (empty? (:omissions snapshot))
             (or (some-> breached?
                         deref)
                 (over-rss-limit? pid (limit-bytes))))
    (replace!)))

(def ^:private BUSY_NOTICE_MS
  "Time that a block computes with its wall running before channels show it. A
   tool call parks the wall, and this time starts again when the call returns."
  30000)

(def ^:private BUSY_POLL_MS
  "Interval of the busy monitor. While a block is busy, each poll sends a new
   notice with a new CPU sample. The event is not stored, so a channel that
   connects late gets the next notice."
  5000)

(defn- ps-cpu-ms
  "Total CPU time of process `pid` from `ps -o time=`, in milliseconds, or nil.
   The output is `[[dd-]hh:]mm:ss[.cc]`."
  [pid]
  (try (let [^java.util.List command
             ["ps" "-o" "time=" "-p" (str pid)]

             ^Process p
             (.start (ProcessBuilder. command))

             out
             (str/trim (slurp (.getInputStream p)))]

         (when-not (.waitFor p 2 java.util.concurrent.TimeUnit/SECONDS) (.destroyForcibly p))
         (when (re-matches #"(?:\d+-)?(?:\d+:)*\d+(?:\.\d+)?" out)
           (let [[days clock]
                 (if (str/includes? out "-") (str/split out #"-" 2) ["0" out])

                 parts
                 (str/split clock #":")

                 secs
                 (reduce (fn [acc part]
                           (+ (* 60.0 (double acc)) (Double/parseDouble part)))
                         0.0
                         parts)]

             (Math/round (* 1000.0 (+ (double secs) (* 86400.0 (Double/parseDouble days))))))))
       (catch Throwable t
         (tel/log! {:level :warn :id ::ps-cpu-sample-failed :data {:pid pid} :error t}
                   "Could not read process CPU time with ps.")
         nil)))

(defn- handle-cpu-ms
  [^java.lang.ProcessHandle handle]
  (let [^java.util.Optional cpu (.totalCpuDuration (.info handle))]
    (when (.isPresent cpu) (.toMillis ^java.time.Duration (.get cpu)))))

(defn- process-cpu-ms
  "Total CPU time of a process and its descendants, in milliseconds.
   For this process, count only its own CPU time.
   If Java cannot measure a process, read that process with `ps`.
   Return nil when any process has no measurement."
  [pid]
  (when pid
    (try (when-let [^java.lang.ProcessHandle handle (.orElse (java.lang.ProcessHandle/of (long pid))
                                                             nil)]
           (let [tree (if (= (long pid) (.pid (java.lang.ProcessHandle/current)))
                        [handle]
                        (with-open [children (.descendants handle)]
                          (into [handle] (.toList children))))
                 cpus (mapv (fn [^java.lang.ProcessHandle process]
                              (or (handle-cpu-ms process) (ps-cpu-ms (.pid process))))
                            tree)]

             (when (every? some? cpus) (reduce + cpus))))
         (catch Throwable t
           (tel/log! {:level :warn :id ::cpu-sample-failed :data {:pid pid} :error t}
                     "Could not read CPU time for the worker process tree.")
           nil))))

(defn- busy-notice
  "Busy notice for one block, or nil while the block is not busy.

   `deadline` is the epoch-ms deadline of the block wall, nil while a call parks
   it. The wall restarts its full `timeout-ms` after each park, so the busy time
   is the used part of that budget. The block is busy when its wall has run for
   [[BUSY_NOTICE_MS]]. `cpu-percent` is the CPU use of the worker since the last
   poll, or nil."
  [timeout-ms deadline now cpu-percent]
  (when deadline
    (let [left
          (max 0 (- (long deadline) (long now)))

          busy
          (- (long timeout-ms) left)]

      (when (>= busy (long BUSY_NOTICE_MS))
        (cond-> {:busy-ms busy :deadline-in-ms left}
          cpu-percent
          (assoc :cpu-percent cpu-percent))))))

(defn- cpu-percent
  "CPU use of the worker between two `[epoch-ms cpu-ms]` samples, in whole
   percent, or nil."
  [before after]
  (when (and before after)
    (let [[at used]
          before

          [now spent]
          after

          span
          (- (long now) (long at))]

      ;; A child can exit between samples and reduce the total. This is not idle CPU.
      (when (and (pos? span) (>= (long spent) (long used)))
        (Math/round (/ (* 100.0 (- (long spent) (long used))) (double span)))))))

(defn watch-block!
  "Watch the block wall and worker RSS. Return a function that stops the watch.
   A high RSS sample sets `breached?`. Only the block owner can replace the worker."
  [on-busy busy-pid rss-pid deadline timeout-ms breached?]
  (let [limit
        (long (limit-bytes))

        rss?
        (and rss-pid (pos? limit) breached?)

        send!
        (fn [notice]
          (when (fn? on-busy)
            (try (on-busy notice)
                 (catch Throwable t
                   (tel/log! {:level :debug :id ::busy-notice-failed :error t})))))]

    (when (or rss? (fn? on-busy))
      (let [stopped
            (promise)

            monitor
            (cancellation/worker-future "vis-worker-monitor"
              (fn []
                (loop [shown?
                       false

                       sample
                       nil]

                  (if (deref stopped BUSY_POLL_MS false)
                    (when shown? (send! {}))
                    (let [now
                          (util/now-ms)

                          at
                          @deadline

                          sampling?
                          (and busy-pid
                               at
                               (fn? on-busy)
                               (<= (- (long BUSY_NOTICE_MS) (long BUSY_POLL_MS))
                                   (- (long timeout-ms) (- (long at) now))))

                          sample'
                          (when sampling?
                            (some->> (process-cpu-ms busy-pid)
                                     (vector now)))

                          notice
                          (when (fn? on-busy)
                            (busy-notice timeout-ms at now (cpu-percent sample sample')))]

                      (when (and rss? (not @breached?) (over-rss-limit? rss-pid limit))
                        (reset! breached? true))
                      (when notice (send! notice))
                      (recur (boolean (or notice shown?)) sample')))))
              {:platform? true})]

        (fn []
          (deliver stopped true)
          (try (deref monitor 1000 nil)
               (catch java.util.concurrent.ExecutionException e
                 (tel/log! {:level :warn :id ::worker-monitor-failed :error (.getCause e)})))
          nil)))))
