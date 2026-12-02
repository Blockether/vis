(ns com.blockether.vis.internal.gateway.journal
  "Cross-process gateway event journal.

   The gateway's live event log + SSE fan-out (`gateway.state`) is a
   PROCESS-LOCAL in-memory registry: `append-event!` only reaches
   subscribers inside the SAME JVM. That is why a turn streaming in the
   TUI process is invisible to another process watching the SAME
   conversation — each process has its own registry, and the only thing
   they share is the persisted DB (which lands whole turns, not the live
   token stream). So two watchers never stream together.

   This journal closes that gap with the simplest transport that needs no
   schema change and no always-on daemon: a shared append-only journal
   under `~/.vis/gateway/events/<sid>.ndjson`. Every LOCALLY-produced
   gateway event is `publish!`ed there (one JSON line, tagged with this
   process's `producer` id). A background tailer in each process follows
   those files and re-delivers FOREIGN events (producer != self) into the
   local registry via a delivery fn wired by `gateway.state` — so every
   process's subscribers see the same stream, live.

   One producer owns each turn. The producer replaces the journal at each
   `turn.started` and at the size cap. A watcher detects the replacement
   without delivering the retained turn start again. Each process assigns its
   own replay cursors from ranges reserved on disk before publication."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel])
  (:import [java.io ByteArrayOutputStream File RandomAccessFile]
           [java.nio.channels FileChannel]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption NoSuchFileException OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributes FileAttribute]
           [java.util.concurrent ArrayBlockingQueue TimeUnit]))

(def ^:private POLL_MS
  "Sleep between tail polls while a sibling process is actively streaming."
  100)

(def ^:private IDLE_POLL_MS
  "Sleep once the tail has gone quiet — the steady state, since the cross-process
   tailer only has work when a SIBLING vis process shares a session. Every poll
   still stats every journal, so backing off to 2×/s here (vs 17×/s before) is
   what keeps an otherwise-idle daemon off the CPU."
  500)

(def ^:private ^:const IDLE_AFTER
  "Consecutive quiet polls before backing off from `POLL_MS` to `IDLE_POLL_MS`."
  20)

(def ^:private ^:const MAX_FILE_BYTES (* 16 1024 1024))

(def ^:private ^:const RETAIN_MS
  "Age past which an untouched journal is presumed orphaned and swept: a live
   session rewrites (truncates + appends) its journal every turn, so a file whose
   mtime is a day stale cannot belong to a running turn."
  (* 24 60 60 1000))

(def ^:private ^:const SWEEP_MS
  "Run the orphan-journal sweep about this often (wall-clock ms)."
  (* 60 1000))

(defn- process-start-ms
  "The start time of process `h` in epoch milliseconds, or nil when the system does
   not tell."
  [^java.lang.ProcessHandle h]
  (try (when-let [^java.time.Instant at (.orElse (.startInstant (.info h)) nil)]
         (.toEpochMilli at))
       (catch Throwable t
         (tel/log! :debug ["gateway-journal: process start time unavailable" (ex-message t)])
         nil)))

(defonce ^:private process-identity
  ;; A DELAY, never a value: a native image evaluates every top-level form at
  ;; BUILD time, so an id or a pid computed here was frozen INTO the binary and
  ;; every vis process on the machine then published under the same producer id
  ;; and the same (long dead) pid. Siblings read each other's journal lines as
  ;; their own, and a liveness marker written by one process looked orphaned to
  ;; the next one that scanned the directory — live sessions vanished from
  ;; `live-turns` while their rows still said LIVE. Forced on first use, which
  ;; only ever happens at runtime (`discovery/current-pid` reads the pid the
  ;; same way).
  (delay (let [h (java.lang.ProcessHandle/current)]
           {:id (str (java.util.UUID/randomUUID))
            :pid (try (.pid h) (catch Throwable _ -1))
            :started-at (process-start-ms h)})))

(defn producer-id
  "Stable per-process id: foreign events carry a different one."
  ^String []
  (:id @process-identity))

(defn producer-pid
  "This process's OS pid, tagged onto every published event as `:_pid`. Lets a
   consumer tell a turn genuinely streaming in a live SIBLING process apart from
   one orphaned by a crashed/restarted daemon — the difference between hydrating
   a live turn and reaping a dead one."
  []
  (:pid @process-identity))

(defn process-stamp
  "This process as the owner of durable gateway rows: `{:owner_pid :owner_started_at}`."
  []
  {:owner_pid (:pid @process-identity) :owner_started_at (:started-at @process-identity)})

(defn stamp-alive?
  "True when the process of `stamp` still runs and is not this process. A
   different start time shows that the system reused the process ID, which a
   container replacement often does."
  [{:keys [owner_pid owner_started_at]}]
  (boolean (when (and owner_pid (not= (long owner_pid) (long (producer-pid))))
             (when-let [^java.lang.ProcessHandle h
                        (.orElse (java.lang.ProcessHandle/of (long owner_pid)) nil)]
               (let [started (process-start-ms h)]
                 (and (.isAlive h)
                      (or (nil? owner_started_at)
                          (nil? started)
                          (== (long started) (long owner_started_at)))))))))

(defn- producer-alive?
  "True when the OS process that produced a journal event is still running. A
   missing pid (a pre-`:_pid` journal) or our own pid is treated as alive, so we
   never reap a turn we cannot PROVE is orphaned."
  [pid]
  (or (nil? pid)
      (= (long pid) (long (producer-pid)))
      (try (.isPresent (java.lang.ProcessHandle/of (long pid))) (catch Throwable _ true))))

(defn- events-dir ^Path [] (Path/of (paths/vis-home) (into-array String ["gateway" "events"])))

(defn- session-file ^File [sid] (.toFile (.resolve (events-dir) (str sid ".ndjson"))))

(defn- floor-file
  "The seq floor of `sid`: the lowest seq a restarted daemon may give, for the
   events that never reach the journal."
  ^File [sid]
  (.toFile (.resolve (events-dir) (str sid ".seq"))))

(defn- ensure-dir!
  []
  (let [dir (events-dir)]
    (when-not (Files/exists dir (make-array LinkOption 0))
      (Files/createDirectories dir (make-array FileAttribute 0)))
    dir))

;; Fleet liveness index

(def ^:private ^:const LIVE_CACHE_MS
  "How long ONE scan of the liveness directory is reused. A fleet listing asks for
   every session's liveness inside a single build, so the scan must not run per
   row. A local `mark-live!`/`clear-live!` invalidates immediately, so only a
   SIBLING process's transition can be this stale — invisible next to the seconds
   between a client's polls."
  200)

(defn- live-dir
  "Directory holding one tiny marker per turn in flight ANYWHERE on this machine.
   A journal answers \"what happened in session X\" and costs a file read per
   session; this answers \"which sessions are running\" in one listing whose size
   is the number of LIVE turns, which is what a fleet listing can afford."
  ^Path []
  (Path/of (paths/vis-home) (into-array String ["gateway" "live"])))

(defn- live-file ^File [sid] (.toFile (.resolve (live-dir) (str sid ".json"))))

(declare with-interrupt-restored)

(defonce ^:private live-lock (Object.))

(defn- update-live-file!
  "Serialize liveness marker changes across processes. Use a stable lock file."
  [f]
  (with-interrupt-restored
    (fn []
      (locking live-lock
        (let [dir (live-dir)]
          (Files/createDirectories dir (make-array FileAttribute 0))
          (with-open [file (RandomAccessFile. (.toFile (.resolve dir "markers.lock")) "rw")
                      _lock (.lock (.getChannel file))]
            (f)))))
    (constantly nil)))

(defn- live-marker [^File f]
  (try (when (.isFile f) (wire/parse-json (slurp f))) (catch Exception _ nil)))

(defonce ^:private live-cache (atom {}))

(defn- invalidate-live-cache! [] (reset! live-cache {}) nil)

(defn- scan-live-turns
  "Read every marker into `{sid turn-id}`, keeping only those whose producer
   process is still running. A marker whose pid is gone (kill -9, a crash, a
   daemon restart mid-turn) is DELETED here: the producer that owed it a retract
   no longer exists, and without this one dead process leaves a session lit
   forever on every client of this machine."
  []
  (try (let [dir (.toFile (live-dir))]
         (if-not (.isDirectory dir)
           {}
           (reduce (fn [acc ^File f]
                     (let [marker (when (str/ends-with? (.getName f) ".json")
                                    (live-marker f))
                           sid (get marker "session_id")
                           tid (get marker "turn_id")
                           pid (get marker "pid")]

                       (cond (nil? marker) acc
                             (and sid tid pid (producer-alive? pid)) (assoc acc (str sid) (str tid))
                             :else (do (update-live-file! #(when (= marker (live-marker f)) (.delete f))) acc))))
                   {}
                   (or (.listFiles dir) (make-array File 0)))))
       (catch Throwable t (tel/log! :debug ["gateway-journal: live scan failed" (ex-message t)]) {})))

(defn live-turns
  "`{session-id-string turn-id-string}` for every turn in flight on this machine —
   this process's and every sibling's alike.

   THE cross-process answer to \"is this session live\". A process-local registry
   only knows the turns IT runs, and a sibling's turn is mirrored into it only
   once somebody SUBSCRIBES to that session, so a gateway answering from the
   registry lit up exactly the sessions the asking client happened to watch: two
   apps talking to the SAME gateway reported two different fleets."
  []
  (util/ttl-cached live-cache LIVE_CACHE_MS :turns scan-live-turns))

(defn live-turn-id
  "The turn `sid` is running in ANY vis process on this machine, or nil."
  [sid]
  (get (live-turns) (str sid)))

(defn- mark-live!
  "Announce that `event` started a turn for `sid` in this process."
  [sid event]
  (try (update-live-file!
         #(spit (live-file sid)
                (wire/json-str {"schema" 1
                                "session_id" (str sid)
                                "turn_id" (str (get event "turn_id"))
                                "seq" (get event "seq")
                                "pid" (producer-pid)
                                "started_at" (util/now-ms)})))
       (invalidate-live-cache!)
       (catch Throwable t (tel/log! :debug ["gateway-journal: live mark failed" (ex-message t)])))
  nil)

(defn- clear-live!
  "Retract `sid`'s liveness marker. Return true if no newer owner blocks the retract."
  ([sid] (clear-live! sid (constantly true)))
  ([sid remove?]
   (try (let [cleared? (update-live-file!
                         #(let [file (live-file sid)
                                marker (live-marker file)]
                            (when (or (nil? marker) (remove? marker))
                              (.delete file)
                              true)))]
          (when cleared? (invalidate-live-cache!))
          cleared?)
        (catch Throwable t
          (tel/log! :debug ["gateway-journal: live clear failed" (ex-message t)])
          false))))

;; Fleet human-input index

(def ^:private ^:const WAITING_CACHE_MS
  "How long ONE scan of the waiting directory is reused. Same reason as
   `LIVE_CACHE_MS`: a fleet listing asks every session whether it is parked
   inside a single build, so the scan must not run per row."
  200)

(defn- waiting-dir
  "Directory holding one marker per session PARKED on an unanswered human-input
   request ANYWHERE on this machine. The journal says a request was RAISED and,
   later, that it was closed; this says which sessions are waiting on a human
   RIGHT NOW, in one listing whose size is the number of open requests — which
   is what a fleet listing can afford (same shape as [[live-dir]])."
  ^Path []
  (Path/of (paths/vis-home) (into-array String ["gateway" "waiting"])))

(defn- waiting-file ^File [sid] (.toFile (.resolve (waiting-dir) (str sid ".json"))))

(defonce ^:private waiting-cache (atom {}))

(defn- invalidate-waiting-cache! [] (reset! waiting-cache {}) nil)

(defn- waiting-marker
  "This machine's waiting marker for `sid`, or nil."
  [sid]
  (try (let [f (waiting-file sid)]
         (when (.isFile f) (wire/parse-json (slurp f))))
       (catch Throwable _ nil)))

(defn- scan-waiting
  "Read every marker into `{sid [request …]}`, keeping only those whose producer
   process is still running. A marker whose pid is gone (a crash or a restart
   while a dialog stood open) is DELETED here: the thread that was blocked on
   that answer no longer exists, and without this one dead process leaves a
   session demanding input forever on every client of this machine."
  []
  (try
    (let [dir (.toFile (waiting-dir))]
      (if-not (.isDirectory dir)
        {}
        (reduce (fn [acc ^File f]
                  (let [marker (when (str/ends-with? (.getName f) ".json")
                                 (try (wire/parse-json (slurp f)) (catch Throwable _ nil)))
                        sid (get marker "session_id")
                        pid (get marker "pid")
                        requests (get marker "requests")]

                    (cond (nil? marker) acc
                          (and sid (seq requests) (producer-alive? pid)) (assoc acc
                                                                           (str sid) (vec requests))
                          :else (do (.delete f) acc))))
                {}
                (or (.listFiles dir) (make-array File 0)))))
    (catch Throwable t (tel/log! :debug ["gateway-journal: waiting scan failed" (ex-message t)]) {})))

(defn waiting-requests
  "`{session-id-string [{\"id\" … \"since\" … \"session_id\" …} …]}` for every
   human-input request still unanswered on this machine — this process's and every
   sibling's alike. The key is the session that SHOWS the request, and the
   `session_id` of a request is the session that raised it: the same one, or a
   subagent of it.

   THE cross-process answer to \"is this session waiting on a HUMAN\". The
   engine's pending registry is process-local (only the process that raised a
   request can settle it), so a gateway answering from it lit up exactly the
   requests it happened to own: the phone listing a fleet was never told that a
   run is blocked on the operator. Answering the request still goes through its
   own process; this index only says WHO is waiting, so every surface — session
   list, TUI picker, push — paints the same demand."
  []
  (util/ttl-cached waiting-cache WAITING_CACHE_MS :sessions scan-waiting))

(defn session-waiting?
  "True when `sid` is parked on an unanswered human-input request in ANY vis
   process on this machine."
  [sid]
  (boolean (seq (get (waiting-requests) (str sid)))))

(defn session-waiting-count
  "HOW MANY unanswered human-input requests `sid` is parked on, across every vis
   process on this machine — 0 when none.

   A surface that knows only the boolean paints the same badge for one request
   and for five, so answering one of two looks like it changed nothing. This is
   what lets a row say `INPUT NEEDED ×2` and then drop it to `×1`."
  [sid]
  (count (get (waiting-requests) (str sid))))

(defn raised-waiting-count
  "HOW MANY unanswered human-input requests session `sid` RAISED, across every vis
   process on this machine: those that it shows itself, and those that the session
   of its leader shows for it. 0 when none."
  [sid]
  (let [sid (str sid)]
    (count (for [[shown-in requests] (waiting-requests)
                 request requests
                 :when (= sid (get request "session_id" shown-in))]

             request))))

(defonce ^:private waiting-lock
  ;; One marker takes writes from the journal writer and from the producer of a
  ;; turn terminal, also of another session. Each rewrite reads the file first.
  (Object.))

(defn- mark-waiting!
  "Announce that `sid` is blocked on `request` until somebody answers it. A
   marker left by a DEAD process is replaced rather than extended, so an
   abandoned request cannot ride along with a live one. Never throws."
  [sid request]
  (try (locking waiting-lock
         (let [dir
               (waiting-dir)

               marker
               (waiting-marker sid)

               rid
               (str (get request "id"))

               kept
               (if (= (long (producer-pid)) (long (or (get marker "pid") -1)))
                 (vec (remove #(= rid (str (get % "id"))) (get marker "requests")))
                 [])]

           (when-not (Files/exists dir (make-array LinkOption 0))
             (Files/createDirectories dir (make-array FileAttribute 0)))
           (spit (waiting-file sid)
                 (wire/json-str {"schema" 1
                                 "session_id" (str sid)
                                 "pid" (producer-pid)
                                 "requests" (conj kept
                                                  {"id" rid
                                                   "since" (util/now-ms)
                                                   ;; The session that raised it: `sid`, or a
                                                   ;; subagent whose form `sid` shows.
                                                   "session_id" (str (or (get request "session_id")
                                                                         sid))})}))
           (invalidate-waiting-cache!)))
       (catch Throwable t (tel/log! :debug ["gateway-journal: waiting mark failed" (ex-message t)])))
  nil)

(defn- keep-waiting!
  "Keep in `sid`'s marker only the requests that `keep?` accepts. The marker is
   deleted with its last request. Never throws."
  [sid keep?]
  (try (locking waiting-lock
         (when-let [marker (waiting-marker sid)]
           (let [requests (get marker "requests")
                 kept (filterv keep? requests)]

             (when (< (count kept) (count requests))
               (if (seq kept)
                 (spit (waiting-file sid) (wire/json-str (assoc marker "requests" kept)))
                 (.delete (waiting-file sid)))
               (invalidate-waiting-cache!)))))
       (catch Throwable t (tel/log! :debug ["gateway-journal: waiting clear failed" (ex-message t)])))
  nil)

(defn- clear-waiting!
  "Retract ONE request from `sid`'s marker: it was answered, cancelled or timed
   out. The marker survives while other requests are still open — a run can park
   on more than one — and is deleted with the last of them. Never throws."
  [sid request-id]
  (let [rid (str request-id)]
    (keep-waiting! sid #(not= rid (str (get % "id"))))))

(defn- clear-raised-waiting!
  "Retract every request that session `sid` raised: its turn reached a terminal,
   so no thread of it can still be blocked on an answer. The requests leave the
   marker of `sid` and the marker of the session that shows them, such as the
   leader of a subagent. A request of another session that `sid` shows stays
   until its own close. Never throws."
  [sid]
  (let [sid (str sid)]
    (doseq [shown-in (distinct (cons sid (keys (waiting-requests))))]
      (keep-waiting! shown-in #(not= sid (get % "session_id" shown-in))))))

(defn- clear-all-waiting!
  "Drop `sid`'s marker outright: the session is closed. Never throws."
  [sid]
  (try (locking waiting-lock (.delete (waiting-file sid)))
       (invalidate-waiting-cache!)
       (catch Throwable t (tel/log! :debug ["gateway-journal: waiting clear failed" (ex-message t)])))
  nil)

;; Fleet watch index

(def ^:private ^:const WATCH_CACHE_MS
  "How long ONE scan of the watch directory is reused. A team push asks once for each push, and
   a sibling's first subscriber reaches its own clients with an attach push, so a second of delay
   only defers the next step row."
  1000)

(defn- watch-dir
  "Directory with one marker for each session that a process on this machine streams to a client.
   A process that runs a child pushes its team rows only when the leader has a watcher here or in
   a sibling process. A sibling of the journal directory, so a redirected journal moves it too."
  ^Path []
  (.resolveSibling (events-dir) "watch"))

(defn- watch-file ^File [sid] (.toFile (.resolve (watch-dir) (str sid "." (producer-pid) ".json"))))

;; The sessions that have a watch marker of this process.
(defonce ^:private watching (atom #{}))

(defonce ^:private watch-cache (atom {}))

;; The sessions of the last watch scan. Only [[scan-watchers]] writes it.
(defonce ^:private watch-seen (atom #{}))

;; `{:interested? f :added! g}`: the gateway scans each second only while `(f)` is true, and
;; `(g sids)` gets the sessions that a scan found newly watched.
(defonce ^:private watch-hooks (atom nil))

(defn set-watch-hooks!
  "Register `interested?`, a 0-arg fn, and `added!`, a fn of the newly watched session ids. The
   tailer scans the watch markers each second while `(interested?)`, so a process that skipped a
   team push learns about a new watcher in another process without a later change."
  [interested? added!]
  (reset! watch-hooks {:interested? interested? :added! added!}))

(declare clear-watching!)

(defonce ^:private watch-hook
  ;; A DELAY, so the hook is added at run time, never in a native image build.
  (delay (.addShutdownHook (Runtime/getRuntime)
                           (Thread. ^Runnable
                                    (fn []
                                      (clear-watching!))
                                    "vis-watch-markers"))))

(defn sync-watching!
  "Make the watch marker of `sid` for this process match `(watched?)`. The check and the write run
   under one lock, so the last of two racing calls leaves the marker of the newest state. A
   repeated call writes nothing. Never throws."
  [sid watched?]
  (let [sid (str sid)]
    (locking watching
      (try (let [on? (boolean (watched?))]
             (when-not (= on? (contains? @watching sid))
               (if on?
                 (let [dir (watch-dir)]
                   (force watch-hook)
                   (when-not (Files/exists dir (make-array LinkOption 0))
                     (Files/createDirectories dir (make-array FileAttribute 0)))
                   (spit (watch-file sid)
                         (wire/json-str (merge {"schema" 1 "session_id" sid}
                                               (update-keys (process-stamp) name))))
                   (swap! watching conj sid))
                 (do (.delete (watch-file sid)) (swap! watching disj sid)))))
           (catch Throwable t
             (tel/log! :debug ["gateway-journal: watch mark failed" (ex-message t)])))))
  nil)

(defn clear-watching!
  "Remove every watch marker of this process. Shutdown calls it. Never throws."
  []
  (doseq [sid @watching]
    (sync-watching! sid (constantly false)))
  nil)

(defn- read-watchers
  "The set of sessions with a watch marker of another LIVE process. The marker of a dead process
   is deleted here, because that process cannot remove it any more."
  []
  (try (let [dir (.toFile (watch-dir))]
         (if-not (.isDirectory dir)
           #{}
           (reduce
             (fn [acc ^File f]
               (let [marker (when (str/ends-with? (.getName f) ".json")
                              (try (wire/parse-json (slurp f)) (catch Throwable _ nil)))
                     pid (get marker "owner_pid")
                     stamp {:owner_pid pid :owner_started_at (get marker "owner_started_at")}]

                 (cond (nil? marker) acc
                       (and pid (== (long pid) (long (producer-pid)))) acc
                       (and pid (get marker "session_id") (stamp-alive? stamp))
                       (conj acc (str (get marker "session_id")))
                       :else (do (.delete f) acc))))
             #{}
             (or (.listFiles dir) (make-array File 0)))))
       (catch Throwable t (tel/log! :debug ["gateway-journal: watch scan failed" (ex-message t)]) #{})))

(defn- scan-watchers
  "[[read-watchers]], and give the `:added!` hook the sessions that the previous scan did not have."
  []
  (let [sids
        (read-watchers)

        [old _]
        (reset-vals! watch-seen sids)

        added
        (remove old sids)]

    (when-let [added! (and (seq added) (:added! @watch-hooks))]
      (try (added! added)
           (catch Throwable t (tel/log! :debug ["gateway-journal: watch hook failed" (ex-message t)]))))
    sids))

(defn- watchers
  "The cached result of [[scan-watchers]]."
  []
  (util/ttl-cached watch-cache WATCH_CACHE_MS :sessions scan-watchers))

(defn watched-elsewhere?
  "True when another live process on this machine streams session `sid` to a client."
  [sid]
  (contains? (watchers) (str sid)))

(defn- watch-tick!
  "Scan the watch markers once, when the gateway is interested. The tailer calls it each second.
   Never throws."
  []
  (try (when-let [interested? (:interested? @watch-hooks)]
         (when (interested?) (watchers)))
       (catch Throwable t (tel/log! :debug ["gateway-journal: watch tick failed" (ex-message t)])))
  nil)

;; sid-str -> this process's tail of that session's journal:
;;   {:lock Object   ; hydrate! (HTTP threads) vs drain-file! (tailer thread)
;;    :off  long     ; bytes already consumed
;;    :head String   ; complete first line, retained across size rotation
;;    :generation Object} ; identity of the open file
;; ONE entry per session, so a tail is created, read and dropped as a unit —
;; parallel sid-keyed atoms drift the moment one call site forgets one of them.
(defonce ^:private tails (atom {}))

(defn- tail
  "`sid`'s tail entry, lock included, created on first use."
  [sid]
  (let [k (str sid)]
    (or (get @tails k)
        (get (swap! tails (fn [m]
                            (if (get m k) m (assoc m k {:lock (Object.) :off 0}))))
             k))))

(defn- tail-lock
  "The ONE lock owning this process's tail of `sid`'s journal. `hydrate!` runs on
   HTTP threads while `drain-file!` runs on the tailer thread; both read the same
   file and move the same cursor, so unsynchronized they hand the SAME lines to
   the deliver-fn twice. Everything else about a tail is plain state under this
   lock — deliberately NO second forward-only/CAS discipline layered on top."
  ^Object [sid]
  (:lock (tail sid)))

(defn- set-tail!
  "Record that this process consumed `off` bytes of `generation`. `head` is its first full line.
   Callers hold [[tail-lock]]."
  [sid off head generation]
  (let [k (str sid)]
    (swap! tails (fn [m]
                   (let [t (get m k)]
                     ;; An idle journal leaves its tail as it is: no new map on each poll.
                     (if (and t
                              (== (long off) (long (:off t)))
                              (identical? head (:head t))
                              (= generation (:generation t)))
                       m
                       (assoc m
                         k (assoc (or t {:lock (Object.)})
                             :off (long off)
                             :head head
                             :generation generation)))))))
  nil)

(defn- skip-own-bytes!
  "Move this process's tail of `sid` from `off` with head `head` to `off'` with head `head'`: past
   bytes that this process just wrote. Only a tail at `off` moves, so no line of another process is
   skipped. It takes no [[tail-lock]], because a delivery under that lock can wait for the writer.
   A lost race only makes the tailer read its own line again, which [[deliver-line!]] skips."
  [sid off head generation off' head']
  (swap! tails (fn [m]
                 (let [k
                       (str sid)

                       t
                       (get m k)]

                   (if (and t
                            (== (long off) (long (:off t)))
                            (= generation (:generation t))
                            (= head (:head t)))
                     (assoc m
                       k (assoc t
                           :off (long off')
                           :head head'))
                     m))))
  nil)

(def ^:private ^:const HEAD_READ_BYTES 512)

(defn- first-newline
  "Index of the first newline byte in `b`, or -1."
  ^long [^bytes b]
  (loop [i 0]
    (cond (>= i (alength b)) -1
          (== 10 (aget b i)) i
          :else (recur (inc i)))))

(defn- head-of
  "The first complete line, byte-faithful, or nil if it is still incomplete."
  ^String [^bytes b]
  (let [nl (first-newline b)]
    (when-not (neg? nl)
      (String. b 0 (int nl) StandardCharsets/ISO_8859_1))))

(defn- whole-bytes
  "How many bytes of `b` form COMPLETE lines: everything up to and including its
   LAST newline, 0 when none. A producer caught mid-write leaves a partial
   trailing line, and claiming it would make the next read resume INSIDE that
   line — losing the event outright once it lands."
  ^long [^bytes b]
  (loop [i (dec (alength b))]
    (cond (neg? i) 0
          (== (aget b i) 10) (inc i)
          :else (recur (dec i)))))

(defn- read-at!
  "Read up to `n` bytes of `raf` from `pos` into `buf`; returns how many were
   ACTUALLY read. A sibling truncating the journal between our `.length` and our
   read is ordinary, so a shorter file is a SHORT READ - not an `EOFException`
   that aborts the whole drain, precisely on the truncations we most need to see."
  ^long [^RandomAccessFile raf ^long pos ^bytes buf ^long n]
  (.seek raf pos)
  (loop [off 0]
    (if (>= off n)
      off
      (let [got (.read raf buf (int off) (int (- n off)))]
        (if (neg? got) off (recur (+ off (long got))))))))

(defn- read-head!
  "First complete line of the open file. Every caller seeks before reading on."
  ^String [^RandomAccessFile raf ^long len]
  (let [buf (byte-array (int (min len (long HEAD_READ_BYTES))))]
    (loop [pos 0 head nil]
      (when (< pos len)
        (let [n (int (read-at! raf pos buf (min (alength buf) (- len pos))))
              nl (loop [i 0]
                   (cond (== i n) -1
                         (== 10 (aget buf i)) i
                         :else (recur (inc i))))]
          (cond (not (neg? nl))
                (if head
                  (do (.write ^ByteArrayOutputStream head buf 0 nl)
                      (.toString ^ByteArrayOutputStream head StandardCharsets/ISO_8859_1))
                  (String. buf 0 (int nl) StandardCharsets/ISO_8859_1))

                (and (pos? n) (< (+ pos n) len))
                (let [^ByteArrayOutputStream head (or head (ByteArrayOutputStream.))]
                  (.write head buf 0 n)
                  (recur (+ pos n) head))))))))

(defn- complete-length!
  "Byte offset after the last LF. Healthy appends read just the last byte."
  ^long [^RandomAccessFile raf ^long len]
  (if (or (zero? len) (do (.seek raf (dec len)) (== 10 (.read raf))))
    len
    (let [buf (byte-array 8192)]
      (loop [end len]
        (if (zero? end)
          0
          (let [start (max 0 (- end (alength buf)))
                n (read-at! raf start buf (- end start))
                whole (loop [i (dec n)]
                        (cond (neg? i) 0
                              (== 10 (aget buf i)) (inc i)
                              :else (recur (dec i))))]
            (if (pos? whole) (+ start whole) (recur start))))))))

(defn- file-generation
  "Identity of the file at `f`. Creation time distinguishes reused file keys."
  [^File f]
  (let [^"[Ljava.nio.file.LinkOption;" options (make-array LinkOption 0)
        ^BasicFileAttributes attrs (Files/readAttributes (.toPath f) BasicFileAttributes options)]
    [(.fileKey attrs) (.creationTime attrs)]))

(defn- read-journal!
  "Read one file generation, or defer to the next poll if it changes as it opens."
  [^File f read!]
  (let [generation (file-generation f)]
    (with-open [raf (RandomAccessFile. f "r")]
      (when (= generation (file-generation f))
        (read! raf generation)))))

(def ^:private ^:const TAIL_SCAN_BYTES
  "How much of a journal's END [[terminal-tail?]] reads. A turn's terminal and
   whatever the producer appends after it (`session.title_updated`, an orphan
   reap's `turn.failed`) are a few hundred bytes each; measured over 626 real
   journals, 8 KiB found 75 of 83 finished turns and 64 KiB found all 83."
  65536)

(def ^:private TERMINAL_TYPES #{"turn.completed" "turn.failed" "turn.cancelled"})

(def ^:private terminal-markers
  "Each terminal type as it stands quoted in a journal line. A line without one
   of these cannot be a terminal, so only lines that hold one are parsed."
  (mapv #(str "\"" % "\"") TERMINAL_TYPES))

(defn- terminal-line?
  "True when a line of the journal text `s` holds a terminal marker AND parses as
   a terminal event. Equal to parsing every line and asking each for its type, but
   it parses only the few lines that hold a marker: a 64 KiB tail full of other
   sessions' renames cost a parse of every line on each subscribe."
  [^String s]
  (boolean (some (fn [^String marker]
                   (loop [from 0]
                     (let [i (.indexOf s marker (int from))]
                       (when-not (neg? i)
                         (let [start (inc (.lastIndexOf s "\n" i))
                               end (let [e (.indexOf s "\n" i)]
                                     (if (neg? e) (.length s) e))]

                           (if (contains? TERMINAL_TYPES
                                          (get (wire/parse-json (subs s start end)) "type"))
                             true
                             (recur end)))))))
                 terminal-markers)))

(defn- tail-text
  "The COMPLETE lines in the last `n` bytes of `f`. A line cut by the window's
   start and a trailing line without a newline are dropped."
  ^String [^File f ^long n]
  (with-open [raf (RandomAccessFile. f "r")]
    (let [len (.length raf)
          n (long (min len n))
          buf (byte-array n)
          got (read-at! raf (- len n) buf n)
          whole (whole-bytes (if (== got n) buf (java.util.Arrays/copyOf buf (int got))))
          text (String. buf 0 (int whole) StandardCharsets/UTF_8)]

      ;; The window's first line is whole only when the window is the whole file.
      (if (< n len) (subs text (inc (.indexOf text "\n"))) text))))

(defn- terminal-tail?
  "True when a COMPLETE line in the last `TAIL_SCAN_BYTES` of `f` is a terminal
   event - the cheap answer to the question [[hydrate!]] asks first.

   SOUND by construction: it says yes only for a line the full parse would also
   read, so it can never skip a turn the full path would mirror; it can only
   answer no and hand over. A line cut by the window's start is dropped, and
   [[whole-bytes]] excludes a trailing line without a newline even if its JSON
   already parses. Any IO trouble is a no.

   The full path reads and JSON-parses the ENTIRE journal to learn that a turn is
   over - 82 ms for a 7 MB session, under the sid's tail lock, once per
   subscriber per session - for a fact the last few lines already state."
  [^File f]
  (try (terminal-line? (tail-text f TAIL_SCAN_BYTES))
       (catch Throwable t
         (tel/log! :debug ["gateway-journal: terminal tail scan failed" (str f) (ex-message t)])
         false)))

(def ^:private ^:const BLOCK_SCAN_CHUNK_BYTES "Bytes that [[scan-back]] reads in one step." 262144)

(def ^:private ^:const BLOCK_SCAN_MAX_BYTES
  "Bytes from the end of a journal that [[scan-back]] reads at most. A journal
   holds one turn, but Council and view events can add megabytes while one block
   waits: a 2 MB gap was measured in a 30-minute block."
  33554432)

(defn- scan-back
  "The first non-nil `(decide line)` over the COMPLETE lines of `f`, newest
   first, or nil. Reads backward in [[BLOCK_SCAN_CHUNK_BYTES]] steps and stops
   after [[BLOCK_SCAN_MAX_BYTES]]. A trailing line without a newline is dropped."
  [^File f decide]
  (with-open [raf (RandomAccessFile. f "r")]
    (let [len (.length raf)
          floor (max 0 (- len (long BLOCK_SCAN_MAX_BYTES)))]

      (loop [end len
             ^bytes carry (byte-array 0)]

        (when (> end floor)
          (let [start (max floor (- end (long BLOCK_SCAN_CHUNK_BYTES)))
                n (- end start)
                buf (byte-array (+ n (alength carry)))
                got (read-at! raf start buf n)]

            ;; A short read means a sibling truncated the journal: the turn is over.
            (when (== got n)
              (System/arraycopy carry 0 buf (int n) (alength carry))
              (let [stop (long (if (== end len) (whole-bytes buf) (alength buf)))
                    nl (first-newline buf)]

                ;; The bytes before the first newline end a line that starts in an older step.
                (if (and (pos? start) (or (neg? nl) (>= nl stop)))
                  (recur start (java.util.Arrays/copyOf buf (int stop)))
                  (let [from (if (pos? start) (inc nl) 0)
                        lines
                        (str/split-lines
                          (String. buf (int from) (int (- stop from)) StandardCharsets/UTF_8))]

                    (if-let [hit (some decide (rseq lines))]
                      hit
                      (recur start (java.util.Arrays/copyOf buf (int from))))))))))))))

(def ^:private BLOCK_END_TYPES
  "Types that end the newest block of a turn."
  (into #{"block.output" "iteration.completed"} TERMINAL_TYPES))

(def ^:private block-markers
  "Each block type as it stands quoted in a journal line. Only lines that hold one are parsed."
  (mapv #(str "\"" % "\"") (conj BLOCK_END_TYPES "block.started")))

(defn block-started-ms
  "Epoch milliseconds when the Python block that turn `turn-id` of `sid` still
   runs started, or nil. A block runs while its `block.started` line is newer
   than each `block.output`, `iteration.completed` and terminal line of the turn.
   nil also when the journal is unreadable or the start is beyond [[BLOCK_SCAN_MAX_BYTES]]."
  [sid turn-id]
  (try (let [f
             (session-file sid)

             tid
             (str turn-id)]

         (when (.isFile f)
           (first (scan-back f
                             (fn [^String line]
                               (when (some #(str/includes? line %) block-markers)
                                 (let [event
                                       (wire/parse-json line)

                                       type
                                       (get event "type")]

                                   (when (= tid (str (get event "turn_id")))
                                     (cond (= "block.started" type)
                                           [(let [ms (get event "started_at_ms" (get event "ts"))]
                                              (when (integer? ms) (long ms)))]
                                           (contains? BLOCK_END_TYPES type) [nil])))))))))
       (catch Throwable t
         (tel/log! :debug ["gateway-journal: block tail scan failed" (str sid) (ex-message t)])
         nil)))

;; Producer

(declare start!)

(def ^:private WRITE_QUEUE_SIZE
  "Bounded async journal backlog. Transient live deltas may be dropped when disk
   is behind; durable/store? events block until there is room and are flushed
   before `publish!` returns."
  4096)

(defonce ^:private ^ArrayBlockingQueue writer-queue (ArrayBlockingQueue. WRITE_QUEUE_SIZE))

(defonce ^:private writer (atom nil))

(def ^:private ^:const FLOOR_MARGIN
  "Number of seqs in one committed reservation."
  100000)

(defonce ^:private floors
  ;; sid -> [first last] of the range reserved by this process.
  (atom {}))

(defonce ^:private floor-lock (Object.))

(defn- replace-file!
  [^Path from ^Path to]
  (Files/move from to (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                               StandardCopyOption/REPLACE_EXISTING])))

(defn- write-floor!
  "Replace `sid`'s seq floor with `floor`. The caller holds the file lock."
  [sid floor]
  (let [f (floor-file sid)
        tmp (File. (.getParentFile f) (str (.getName f) ".tmp"))]
    (spit tmp (str floor))
    (replace-file! (.toPath tmp) (.toPath f))))

(defn- read-floor
  "`sid`'s seq floor, or 0 when it has none. Do not ignore a damaged floor."
  [sid]
  (let [f (floor-file sid)]
    (try (or (parse-long (str/trim (Files/readString (.toPath f))))
             (throw (ex-info "Invalid journal sequence floor" {:session-id sid})))
         (catch NoSuchFileException _ 0))))

(def ^:private terminal-event-types
  "Turn terminals: the events that retract a session's liveness marker."
  #{"turn.completed" "turn.failed" "turn.cancelled"})

(defn retract-live!
  "Retract `sid`'s liveness marker and the human-input mark of every request that
   `sid` raised from the PRODUCER thread, independent of the journal. Idempotent;
   never throws."
  [sid]
  (clear-live! sid)
  (clear-raised-waiting! sid)
  nil)

(defn- retract-terminal!
  [sid event]
  (when (clear-live! sid
                     (fn [marker]
                       (let [pid (get marker "pid")]
                         (and (= (get event "turn_id") (get marker "turn_id"))
                              (if (= pid (producer-pid))
                                (<= (long (get marker "seq" 0)) (long (get event "seq" 0)))
                                (not (producer-alive? pid)))))))
    (clear-raised-waiting! sid)))

(defn- rotate-journal!
  "Close the replacement before publishing it. A reader sees one complete generation."
  [^File f ^String head ^bytes row]
  (let [target (.toPath f)
        tmp (Files/createTempFile (.getParent target) "journal-" ".rotate" (make-array FileAttribute 0))]
    (try (with-open [raf (RandomAccessFile. (.toFile tmp) "rw")]
           (when head
             (.write raf (.getBytes (str head "\n") StandardCharsets/ISO_8859_1)))
           (.write raf row))
         (replace-file! tmp target)
         (finally (Files/deleteIfExists tmp)))))

(defn- append-line!
  [sid ^File f ^bytes row]
  (with-open [raf (RandomAccessFile. f "rw")]
    (let [len (.length raf)
          pos (complete-length! raf len)
          seen (get @tails (str sid))
          generation (when (= pos (:off seen)) (file-generation f))
          head (when generation (read-head! raf pos))]
      ;; A dead producer can leave a partial row. Never join it to the new JSON.
      (when (< pos len) (.setLength raf pos))
      (.seek raf pos)
      (.write raf row)
      (let [end (+ pos (alength row))]
        (when (and generation (== end (.length raf)))
          (skip-own-bytes! sid pos head generation end (or head (read-head! raf end))))))))

(defn- write-event!
  "Write one canonical event to the shared journal on the single FIFO writer thread.
   Returns true after close and publication, or false on failure."
  [sid event {:keys [store? truncate?]}]
  (try (ensure-dir!)
       (let [f (session-file sid)
             row (.getBytes (str (wire/canonical-json-str
                                  (gateway-contract/stamp-journal-line event (producer-id) (producer-pid) store?))
                                 "\n")
                            StandardCharsets/UTF_8)]
         (cond truncate? (rotate-journal! f nil row)
               (> (.length f) (long MAX_FILE_BYTES))
               ;; Keep the original start for hydration and orphan recovery.
               (let [head (with-open [raf (RandomAccessFile. f "r")]
                            (read-head! raf (.length raf)))]
                 (rotate-journal! f head row))
               :else (append-line! sid f row)))
       ;; The fleet's liveness marker rides the SAME durable write as the event
       ;; that changes it: a turn whose start reached disk is announced to every
       ;; process on this machine, and a write that failed announces nothing.
       ;; A run PARKED on a human is the same kind of machine-wide fact, and the
       ;; only one no terminal event will ever announce (see `waiting-dir`).
       (case (str (get event "type"))
         "turn.started"
         (mark-live! sid event)

         "view.open"
         (when (= "input" (get event "kind")) (mark-waiting! sid (get event "view")))

         "view.close"
         (when (= "input" (get event "kind")) (clear-waiting! sid (get event "view_id")))

         nil)
       true
       (catch Throwable t
         (tel/log! (if store? :warn :debug)
                   ["gateway-journal: journal write failed" (str sid) (get event "type") (ex-message t)])
         false)
       (finally
         (when (contains? terminal-event-types (get event "type"))
           (retract-terminal! sid event)))))

(defn- spawn-writer-thread!
  "Create, mark daemon and START the journal writer thread, returning it. Seam:
   tests simulate a JVM that cannot create a thread by redefining this to throw."
  ^Thread []
  (let [t (Thread. ^Runnable
                   (fn []
                     (while (not (Thread/interrupted))
                       (try (let [{:keys [sid event opts done]} (.take ^ArrayBlockingQueue writer-queue)
                                  written? (write-event! sid event opts)]
                              (when done (deliver done (true? written?))))
                             (catch InterruptedException _ (.interrupt (Thread/currentThread)))
                            (catch Throwable t
                              (tel/log! :debug ["gateway-journal: writer failed" (ex-message t)])))))
                   "gateway-journal-writer")]
    (.setDaemon t true)
    (.start t)
    t))

(defn- start-writer!
  "Start the single async journal writer. Idempotent. The gateway hot path can now
   fan out to local subscribers without waiting for ndjson I/O; cross-process
   ordering is preserved by this one FIFO writer thread."
  []
  (let [cur @writer]
    ;; Resurrect a DEAD writer, not just a missing one: the loop exits on
    ;; interrupt, and a `writer` atom still holding that corpse made every later
    ;; durable `publish!` block the full timeout and then vanish — the process
    ;; silently stops journalling (no cross-process mirror, no orphan-reap
    ;; terminal) for the rest of its life.
    (when (and (not= ::starting cur)
               (or (nil? cur) (not (.isAlive ^Thread cur)))
               (compare-and-set! writer cur ::starting))
      ;; ::starting is the "another thread is already spawning" gate, so it must
      ;; never outlive this block: a failed spawn (thread limit / OOME) that left
      ;; it behind wedged the gate forever and killed journalling exactly as
      ;; permanently as the dead-writer corpse above.
      (try (reset! writer (spawn-writer-thread!))
           (catch Throwable t
             (compare-and-set! writer ::starting nil)
             (tel/log! :debug ["gateway-journal: writer start failed" (ex-message t)])))))
  nil)

(def ^:private durable-write-timeout-ms
  "Ceiling a producer thread will spend handing ONE durable event to the writer:
   the enqueue wait plus the acknowledgement wait. Named so a wedged-writer test
   can lower the ceiling it is proving, instead of paying it twice per case."
  5000)

(defn- with-interrupt-restored
  "Let a cancelled producer hand off its terminal, then restore the cancellation."
  [f on-interrupt]
  (let [interrupted? (volatile! (Thread/interrupted))]
    (try (f)
         (catch InterruptedException _
           (vreset! interrupted? true)
           (on-interrupt))
         (finally (when @interrupted? (.interrupt (Thread/currentThread)))))))

(defn- enqueue-write!
  [sid event {:keys [store?] :as opts}]
  (start-writer!)
  (let [done (when store? (promise))
        item {:sid sid :event event :opts opts :done done}
        offered? (if store?
                   (with-interrupt-restored
                     #(.offer ^ArrayBlockingQueue writer-queue item durable-write-timeout-ms TimeUnit/MILLISECONDS)
                     #(.offer ^ArrayBlockingQueue writer-queue item))
                   (.offer ^ArrayBlockingQueue writer-queue item))]
    (when-not offered?
      (tel/log! (if store? :warn :debug)
                ["gateway-journal: writer queue full" (str sid) (get event "type")]))
    (when (and offered? done) done)))

(defn await-write!
  "Return true only when the writer confirms append and close. This is not an fsync."
  [done]
  (if done
    (with-interrupt-restored #(deref done durable-write-timeout-ms false) (constantly false))
    false))

(defn publish!
  "Queue an event for the single FIFO writer. Stored events return a write result,
   or a receipt when `defer-receipt?` is set. Wait for that receipt outside the event lock."
  ([sid event] (publish! sid event {:store? true}))
  ([sid event {:keys [store? defer-receipt?] :as opts}]
   (let [done (try (start!)
                   (enqueue-write! sid event opts)
                   (catch Throwable t
                     (tel/log! :warn
                               ["gateway-journal: publish enqueue failed" (str sid) (get event "type")
                                (ex-message t)])
                     nil))]
     ;; Retract even when the write cannot land. A delayed terminal must not
     ;; retract the live marker of a replacement turn.
     (when (contains? terminal-event-types (get event "type"))
       (retract-terminal! sid event))
     (when store?
       (if defer-receipt? (or done false) (await-write! done))))))

(defn next-seq!
  "Choose a seq from a committed range before publishing it. Call under the session event lock.
   The disk lock reserves disjoint ranges for processes; the in-memory range serves the hot path."
  [sid previous]
  (let [sid (str sid)
        n (inc (long previous))
        [first-seq last-seq] (get @floors sid)]
    (if (and first-seq (<= (long first-seq) n (long last-seq)))
      n
      (locking floor-lock
        (let [^Path dir (ensure-dir!)
              lock-path (.resolve dir ".seq.lock")]
          (with-open [channel (FileChannel/open lock-path
                                               (into-array OpenOption [StandardOpenOption/CREATE
                                                                        StandardOpenOption/WRITE]))
                      _lock (.lock channel)]
            (let [first-seq (max n (inc (long (read-floor sid))))
                  last-seq (+ first-seq (dec (long FLOOR_MARGIN)))]
              (write-floor! sid last-seq)
              (swap! floors assoc sid [first-seq last-seq])
              first-seq)))))))

(defonce ^:private reaped-turns
  ;; sid -> turn-id this process has already orphan-reaped. The journal terminal
  ;; is the CROSS-process guard, but `publish!` lands it asynchronously, so two
  ;; hydrates racing inside that write window would both read no-terminal. This
  ;; marker is the in-process compare-and-set that closes the window.
  (atom {}))

(defn- claim-reap!
  "Compare-and-set the orphan-reap marker for `tid` in `sid`. True EXACTLY once
   per turn — only that caller may publish the synthetic terminal."
  [sid tid]
  (let [k
        (str sid)

        [old _]
        (swap-vals! reaped-turns assoc k tid)]

    (not= tid (get old k))))

(defn forget!
  "Drop a session's journal (on session close). Never throws."
  [sid]
  (try (.delete (session-file sid)) (catch Throwable _ nil))
  (try (.delete (floor-file sid)) (catch Throwable _ nil))
  (clear-live! sid)
  (clear-raised-waiting! sid)
  (clear-all-waiting! sid)
  (let [k (str sid)]
    (swap! floors dissoc k)
    (swap! reaped-turns dissoc k)
    (swap! tails dissoc k))
  nil)

;; Consumer (tailer)

(defonce ^:private deliver-fn (atom nil))

(defn set-deliver-fn!
  "Register the fn the tailer calls for every FOREIGN event:
   `(f sid event store?)`. Filled by `gateway.wiring`."
  [f]
  (reset! deliver-fn f))

(defonce ^:private relevant-sid-fn (atom nil))

(defn set-relevant-sid-fn!
  "Register a predicate `(f sid) -> truthy` naming the sessions this process has a
   LOCAL consumer for. The tailer skips draining journals for any other sid: a
   foreign event for a session with no local registry entry is dropped by the
   delivery fn anyway (gateway.state/ingest-mirrored-event! no-ops on an unknown
   sid), so opening + reading + JSON-parsing — and even stat'ing — those journals
   on every poll is pure waste, the CPU an otherwise-idle daemon burns re-scanning
   every sibling's journal forever. Absent a wired predicate (tests, early boot)
   every sid is relevant, preserving the drain-everything behavior. Wired by
   `gateway.wiring`."
  [f]
  (reset! relevant-sid-fn f))

(defonce ^:private relevant-sids-fn (atom nil))

(defn set-relevant-sids-fn!
  "Register a 0-arg fn returning the COLLECTION of sids this process has a local
   consumer for. When wired, the tailer drains ONLY those sessions' journal files
   directly — it never lists/stats the whole events dir on a poll, so an idle
   daemon (empty set) does zero per-poll directory work. Falls back to the
   `relevant-sid?` directory scan when this is not wired (tests)."
  [f]
  (reset! relevant-sids-fn f))

(defn- relevant-sid?
  "Whether the tailer should drain `sid`'s journal — true unless a wired predicate
   says this process has no local consumer for it. Never throws: a predicate error
   fails open (drain) so a wiring bug can't silently stall cross-process mirroring."
  [sid]
  (if-let [f @relevant-sid-fn]
    (boolean (try (f sid) (catch Throwable _ true)))
    true))

(defn- journal-sid
  "The sid a `.ndjson` journal file name encodes, or nil for a non-journal file."
  ^String [^String n]
  (when (str/ends-with? n ".ndjson") (subs n 0 (- (count n) (count ".ndjson")))))

(defonce ^:private tailer (atom nil))

(defonce ^:private self-marker
  ;; The exact producer metadata fragment this process writes. A raw substring
  ;; test short-circuits JSON parsing for our own journal lines. A DELAY for the
  ;; same reason as `process-identity`: built here, resolved at runtime.
  (delay (str "\"_producer\":\"" (producer-id) "\"")))

;; One growable read buffer, reused across polls. drain-file! runs ONLY on the
;; single tailer thread (poll-once! drains files sequentially), so steady-state
;; tailing needs no per-drain byte-array allocation — zero GC churn on the hot
;; loop that runs in every vis process.
(defonce ^:private drain-buf (atom (byte-array 0)))

(defn- drain-buffer
  "The reused read buffer of [[drain-file!]], with room for at least `n` bytes."
  [^long n]
  (let [^bytes b @drain-buf]
    (if (>= (alength b) n) b (reset! drain-buf (byte-array n)))))

(defn- head-unchanged?
  "True when the open file still starts with the line `head`, byte for byte. It reads into the
   reused buffer and makes no String: each poll checks the head of every tracked journal, and
   [[read-head!]] there allocated about 12 KB for each idle journal (#544)."
  [^RandomAccessFile raf ^long len ^String head]
  (let [n (.length head)]
    (and (< n len)
         (let [^bytes buf (drain-buffer (inc n))]
           (and (== (inc n) (read-at! raf 0 buf (inc n)))
                (== 10 (aget buf n))
                (loop [i 0]
                  (cond (== i n) true
                        (== (bit-and 0xff (aget buf i)) (int (.charAt head (unchecked-int i))))
                        (recur (inc i))
                        :else false)))))))

(defn- deliver-line!
  "Deliver one journal line of `sid`. True when it was a line of another process."
  [sid ^String line]
  ;; Skip our OWN lines with a cheap substring test BEFORE parsing — the
  ;; streaming producer tails its own journal, so this avoids parse-then-discard
  ;; on nearly every line it just wrote. The `"_producer"` equality below stays as
  ;; a correctness backstop for the (foreign) lines that do get parsed.
  (when-not (.contains line ^String @self-marker)
    (when-let [event (wire/parse-json line)]
      (when-not (= (gateway-contract/journal-producer event) (producer-id))
        (when-let [f @deliver-fn]
          (let [store? (gateway-contract/journal-stored? event)
                clean (gateway-contract/strip-journal-metadata event)]

            (try (f sid store? clean)
                 (catch Throwable t
                   (tel/log! :debug ["gateway-journal: deliver failed" (ex-message t)])))
            true))))))

(defn- drain-file!
  "Drain journal `f` and deliver under the session key `sid` supplied by the caller."
  [sid ^File f]
  ;; Do not recreate the tail of a deleted session.
  (when (pos? (.length f))
    #_{:clj-kondo/ignore [:locking-suspicious-lock]}
    (locking (tail-lock sid)
      (let [{:keys [head generation] prev :off} (tail sid)
            off0 (long prev)]
        (read-journal! f
          (fn [^RandomAccessFile raf generation']
            (let [len (.length raf)
                  head' (if (and head (head-unchanged? raf len head)) head (read-head! raf len))
                  same-head? (and head (= head head'))
                  rewritten? (or (not= generation generation') (not= head head') (> off0 len))
                  off (if rewritten?
                        ;; Rotation keeps the first row byte-for-byte; do not deliver it twice.
                        (if (and same-head? (pos? off0)) (inc (count head')) 0)
                        off0)
                  foreign? (volatile! false)
                  ;; Bytes of COMPLETE lines this drain consumed (0 = nothing whole).
                  consumed
                  (if (<= len off)
                    0
                    (let [want (int (- len off))
                          ;; Reuse one growable buffer across polls (single tailer thread) so
                          ;; steady-state tailing allocates NOTHING — no per-drain byte-array.
                          ^bytes buf (drain-buffer want)
                          ;; The open file stays on one generation through a replacement.
                          remaining (int (read-at! raf off buf want))]

                      ;; ONE forward pass over the tail: decode each COMPLETE line in
                      ;; isolation and deliver it inline — no whole-tail String, no regex
                      ;; `split-lines`, no backward pre-scan, no re-encode to count bytes.
                      ;; `last-nl` tracks the last newline seen, so a trailing partial
                      ;; line simply stays unconsumed for the next drain.
                      (loop [start 0
                             i 0
                             last-nl -1]

                        (if (< i remaining)
                          (if (== (aget buf i) 10)
                            (let [end (if (and (> i start) (== (aget buf (dec i)) 13))
                                        (dec i) ; strip a CR from a CRLF line ending
                                        i)]
                              (when (> end start)
                                (let [line (String. buf start (- end start) StandardCharsets/UTF_8)]
                                  (when (and (not (str/blank? line)) (deliver-line! sid line))
                                    (vreset! foreign? true))))
                              (recur (inc i) (inc i) i))
                            (recur start (inc i) last-nl))
                          (inc last-nl)))))]

              (set-tail! sid (+ off (long consumed)) head' generation')
              @foreign?)))))))

(defn- complete-line-high-water
  "Scan a fixed prefix of the journal. Ignore the last line unless it ends in LF."
  [^File file floor]
  (with-open [raf (RandomAccessFile. file "r")]
    (let [buf (byte-array 8192)
          line (ByteArrayOutputStream.)]
      (loop [left (.length raf) high (long floor)]
        (if (zero? left)
          high
          (let [n (.read raf buf 0 (int (min left (alength buf))))]
            (if (neg? n)
              high
              (let [high (loop [i 0 start 0 high high]
                           (cond
                             (= i n)
                             (do (.write line buf start (- i start)) high)

                             (== 10 (aget buf i))
                             (do (.write line buf start (- i start))
                                 (let [row (wire/parse-json (.toString line StandardCharsets/UTF_8))
                                       seq (get row "seq")]
                                   (.reset line)
                                   (recur (inc i) (inc i) (if (integer? seq) (max high (long seq)) high))))

                             :else (recur (inc i) start high)))]
                (recur (- left n) high)))))))))

(defn journal-high-water-seq
  "Highest `\"seq\"` persisted in `sid`'s journal file, or 0 when there is none.

   A daemon restart resets its in-memory `:seq` counter to 0, but a client
   (TUI) keeps its replay cursor as a monotonic MAX across reconnects — so
   events from the fresh daemon (seq 1, 2, …) fall UNDER the client's stale
   cursor and its `seq > cursor` replay filter silently drops the whole new
   turn (the orphan-reap terminal included). Seeding a fresh registry entry
   from this high-water keeps the restarted daemon numbering ABOVE what the
   client already saw. The seq floor covers the events that skip the journal.
   Never throws."
  [sid]
  (let [floor (try (long (read-floor sid)) (catch Exception _ 0))]
    (try (let [f (session-file sid)]
           (if (.isFile f) (complete-line-high-water f floor) floor))
         (catch Throwable t
           (tel/log! :debug ["gateway-journal: high-water read failed" (ex-message t)])
           floor))))

(defn task-publications
  "Read complete Task starts and ends in the current journal for startup recovery."
  [sid]
  (let [f (session-file sid)]
    (when (.isFile f)
      (let [raw (Files/readAllBytes (.toPath f))
            text (String. ^bytes raw 0 (int (whole-bytes raw)) StandardCharsets/UTF_8)]
        (into {}
              (comp (keep wire/parse-json)
                    (filter #(contains? #{"task.started" "task.ended"} (get % "type")))
                    (map (fn [event]
                           [[(get-in event ["task" "id"]) (get-in event ["task" "started_at"])
                             (get event "type")]
                            (gateway-contract/strip-journal-metadata event)])))
              (str/split-lines text))))))

(defn hydrate!
  "Replay a session's CURRENT journal into this process's registry NOW, so a
   watcher subscribing mid-turn sees the turn running in a SIBLING process from
   its `turn.started` — not just the deltas that happen to arrive after it
   connects.

   The producer truncates the journal at each `turn.started`, so a file holds
   exactly one turn. We replay it ONLY while that turn is still running (no
   terminal event yet): a finished turn is already covered by the durable DB +
   normal history, and re-streaming it would double-render a completed answer.

   A non-terminal journal has TWO causes, told apart by `\"_pid\"` liveness: the
   producer is still alive (a real in-flight sibling turn — mirror it) OR the
   producer PROCESS is gone (a daemon crash/restart mid-turn). An orphaned turn
   will never emit a terminal, so resurrecting it pins this process's
   `:current-turn` to a dead turn — wedging the session queue (new sends pile up
   `queued`, nothing drains) and spinning every watcher forever. For an orphan we
   instead land a synthetic `turn.failed` so the queue drains, clients get
   closure, and no later hydrate replays it again.

   Runs under the sid's [[tail-lock]] and moves this process's tail cursor past
   the COMPLETE lines it read, so neither the background tailer nor a concurrent
   hydrate re-delivers what we hand over here. Never throws.

   `mirrored?` is a no-argument fn that tells if this process already tracks the
   turn. The tailer can deliver the head of the journal after the caller decided
   to hydrate and before this fn has the lock. Then `mirrored?` is true under the
   lock, and this fn delivers nothing and leaves the cursor to the tailer."
  ([sid] (hydrate! sid (constantly false)))
  ([sid mirrored?]
   (try
     (when-let [f (session-file sid)]
       ;; A finished turn is the common case and its answer sits in the last few
       ;; lines: settle it from the tail before reading megabytes under the lock.
       (when (and (.exists f) (not (terminal-tail? f)))
         #_{:clj-kondo/ignore [:locking-suspicious-lock]}
         (locking (tail-lock sid)
           (let [generation (file-generation f)
                 raw (Files/readAllBytes (.toPath f))
                 ;; ONE read serves parsing, the cursor claim AND the generation
                 ;; head: re-opening the file for the head would fingerprint a
                 ;; LATER generation than the bytes we actually handed over.
                 whole (whole-bytes raw)
                 text (String. ^bytes raw 0 (int whole) StandardCharsets/UTF_8)
                 ;; A terminal from ANYONE (a sibling, or a prior orphan-reap by
                 ;; THIS process) means the turn is done — don't re-stream it. Asked
                 ;; first, so a finished turn never parses the whole journal.
                 terminal? (terminal-line? text)
                 foreign (when-not terminal?
                           (->> (str/split-lines text)
                                (remove str/blank?)
                                (keep wire/parse-json)
                                (remove #(= (gateway-contract/journal-producer %) (producer-id)))))
                 ;; A late attachment update can be the only line, or name an older turn.
                 ;; It is not evidence that its producer is running a turn.
                 turn-events (remove #(= "turn.attachment_updated" (get % "type")) foreign)]

             (when (and (not terminal?) (seq turn-events) (not (mirrored?))
                        (= generation (file-generation f)))
               ;; Claim the COMPLETE lines we just read, pinned to their
               ;; generation, so neither the tailer nor a later hydrate
               ;; re-delivers them.
               (set-tail! sid whole (head-of raw) generation)
               ;; The turn this journal is about. `turn.started` is its first line,
               ;; but read the LAST foreign event when it isn't there, so ONE anchor
               ;; answers both "whose pid?" and "which turn_id?".
               (let [anchor (or (some #(when (= "turn.started" (get % "type")) %) turn-events)
                                (last turn-events))]
                 (if (producer-alive? (gateway-contract/journal-pid anchor))
                   ;; Live sibling: mirror its in-flight turn into the registry.
                   (when-let [f' @deliver-fn]
                     (doseq [ev foreign]
                       (try (f' sid
                                (gateway-contract/journal-stored? ev)
                                (gateway-contract/strip-journal-metadata ev))
                            (catch Throwable t
                              (tel/log! :debug
                                        ["gateway-journal: hydrate deliver failed" (ex-message t)])))))
                   ;; Orphan: producer process is gone. Reap it terminally.
                   (when-let [tid (get anchor "turn_id")]
                     ;; CAS-claim the reap BEFORE publishing: `publish!` lands the
                     ;; terminal ASYNCHRONOUSLY, so two hydrates inside that write
                     ;; window would each read `terminal? = false` and each emit
                     ;; its own `turn.failed` for the same turn.
                     (when (claim-reap! sid tid)
                       (let [term {"schema" 1
                                   "type" "turn.failed"
                                   "session_id" (str sid)
                                   "turn_id" tid
                                   "status" "interrupted"
                                   "error" "gateway producer exited before the turn finished"}]
                         ;; Durable + cross-process: appended (no truncate), so any
                         ;; process hydrating later sees `terminal?` and skips.
                         (publish! sid term {:store? true})
                         (when-let [f' @deliver-fn]
                           (try (f' sid true term)
                                (catch Throwable t
                                  (tel/log! :debug
                                            ["gateway-journal: orphan-reap deliver failed"
                                             (ex-message t)]))))))))))))))
     (catch Throwable t (tel/log! :debug ["gateway-journal: hydrate failed" (ex-message t)])))
   nil))

(defn- sweep!
  "Delete journals untouched for `RETAIN_MS` — the crashed / kill-9'd / restarted
   sessions `forget!` never got to clean, which otherwise pile up forever and get
   re-scanned by every `poll-once!`. A live session rewrites its journal each
   turn, so a stale mtime proves the producer is gone. Drops the swept file's
   tail offset (and lock) too. Never throws."
  []
  (try (let [dir
             (.toFile (events-dir))

             cutoff
             (- (util/now-ms) (long RETAIN_MS))]

         (when (.isDirectory dir)
           (doseq [^File f (.listFiles dir)]
             (let [n (.getName f)]
               ;; A client can reconnect after retention. Keep its seq floor until session deletion.
               (when (and (str/ends-with? n ".ndjson") (< (.lastModified f) cutoff) (.delete f))
                 (let [swept (subs n 0 (- (count n) (count ".ndjson")))]
                   (swap! tails dissoc swept)))))))
       (catch Throwable t (tel/log! :debug ["gateway-journal: sweep failed" (ex-message t)]))))

(defn- poll-once!
  "Drain the journals with a LOCAL consumer once. Returns true when any line was
   delivered, so the tailer can poll fast under load and back off when quiet.

   Fast path (production): when `set-relevant-sids-fn!` is wired, drain ONLY the
   sessions this process tracks by resolving each sid's journal file directly —
   no `.listFiles`, no stat of every sibling's journal on every poll. An idle
   daemon (no local consumers) therefore does zero directory work per poll, which
   was the dominant CPU/allocation cost of the tailer (a File per journal, twice
   a second, forever).

   Fallback: no sids-fn wired (tests) — scan the events dir and drain every
   journal whose sid passes `relevant-sid?`, exactly as before."
  []
  (try (if-let [sids-fn @relevant-sids-fn]
         (reduce (fn [busy sid]
                   (or (try (boolean (drain-file! sid (session-file sid)))
                            (catch Throwable t
                              (tel/log! :debug
                                        ["gateway-journal: drain failed" (str sid) (ex-message t)])
                              false))
                       busy))
                 false
                 (try (seq (sids-fn)) (catch Throwable _ nil)))
         (let [dir (.toFile (events-dir))]
           (if (.isDirectory dir)
             (reduce (fn [busy ^File f]
                       (let [sid (journal-sid (.getName f))]
                         (if (and sid (relevant-sid? sid))
                           (or (try (boolean (drain-file! sid f))
                                    (catch Throwable t
                                      (tel/log! :debug
                                                ["gateway-journal: drain failed" (.getName f)
                                                 (ex-message t)])
                                      false))
                               busy)
                           busy)))
                     false
                     (.listFiles dir))
             false)))
       (catch Throwable t (tel/log! :debug ["gateway-journal: poll failed" (ex-message t)]) false)))

(defn start!
  "Start the background tailer once. Idempotent."
  []
  (when (compare-and-set! tailer nil ::starting)
    (let [t (Thread.
              ^Runnable
              (fn []
                ;; On boot, skip whatever already sits in each journal so a
                ;; late-starting process doesn't replay a finished turn's
                ;; deltas; we only want the live tail from now on.
                (try (let [dir (.toFile (events-dir))]
                       (when (.isDirectory dir)
                         (doseq [^File f (.listFiles dir)]
                           (when (str/ends-with? (.getName f) ".ndjson")
                             (let [sid
                                   (subs (.getName f) 0 (- (count (.getName f)) (count ".ndjson")))]
                               (try (read-journal! f
                                      (fn [^RandomAccessFile raf generation]
                                        (let [len (complete-length! raf (.length raf))]
                                          (set-tail! sid len (read-head! raf len) generation))))
                                    (catch NoSuchFileException _ nil)))))))
                     (catch Throwable _ nil))
                ;; Poll fast while a sibling is streaming, then back off to
                ;; IDLE_POLL_MS once quiet so an idle daemon stays off the CPU.
                ;; Sweep orphaned journals ~once a minute (wall-clock) so the
                ;; poll set — and the disk — never grow without bound.
                (loop [quiet 0
                       last-sweep 0
                       last-watch 0]

                  (when-not (Thread/interrupted)
                    (let [busy? (poll-once!)
                          now (util/now-ms)
                          last-sweep
                          (if (>= (- now last-sweep) (long SWEEP_MS)) (do (sweep!) now) last-sweep)
                          last-watch (if (>= (- now last-watch) (long WATCH_CACHE_MS))
                                       (do (watch-tick!) now)
                                       last-watch)
                          quiet (if busy? 0 (inc quiet))]

                      (try (Thread/sleep (long
                                           (if (>= quiet (long IDLE_AFTER)) IDLE_POLL_MS POLL_MS)))
                           (catch InterruptedException _ (.interrupt (Thread/currentThread))))
                      (recur quiet last-sweep last-watch)))))
              "gateway-journal-tailer")]
      (.setDaemon t true)
      (.start t)
      (reset! tailer t)))
  nil)
