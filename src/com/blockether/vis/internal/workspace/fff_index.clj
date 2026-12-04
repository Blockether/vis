(ns com.blockether.vis.internal.workspace.fff-index
  "Create and lease native FFF indexes.

   The process-wide pool owns the long-lived watched indexes. Scoped searches
   share the nearest authorized repository index, with one index per compatible
   ignore policy, overlay and content setting. An explicitly allowed non-Git
   root keeps its own watched index. Other scoped searches use a watcher-free
   snapshot at the exact scope and close it when the search ends.

   Do not close a borrowed index. Call `note-fs-write!` after a filesystem
   change so the next pooled search sees the write. A snapshot scans the
   current files on each call."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.fff :as fff]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel])
  (:import [java.io File]))

(def ^:private scan-timeout-ms
  "Ceiling on how long `open!` blocks for fff's initial PATH scan to COMPLETE
   before the instance is usable. wait-for-scan returns false on timeout; a
   half-built path list silently under-reports grep/search hits, so past this
   ceiling we fail loud instead of searching a partial index.

   The content index is NOT inside this wait. fff builds it in the background
   after the path scan, on its own thread pool. A grep before it is ready reads
   files without the bigram prefilter, so `rg-fff-grep-files` enforces a time
   budget on every native page (issue #438)."
  30000)

;; The disk cache stays off. It persists across processes and has no watcher.

(def ^:private fff-scan-pool-width
  "How many fresh fff scans can actually be RUNNING at once on this machine: the
   width of fff's `BACKGROUND_THREAD_POOL`, the ONE rayon pool every fff instance
   in this process scans on (`crates/fff-core/src/parallelism.rs`:
   `bg_threads = max(total / 2, 2)` over `available_parallelism`, which is what
   `availableProcessors` answers here).

   Queue time and scan time are NOT the same thing, and fff cannot tell them
   apart: `ScanJob::spawn` (`crates/fff-core/src/scan.rs`) stores
   `scanning = true` on the CALLING thread and only then hands the job to the
   pool, so `wait-for-scan` reports a job that has not started yet as scanning
   and `scan-timeout-ms` is burned WAITING FOR A THREAD. Measured on a 14-core
   machine (pool width 7), 10 concurrent scans of one 25k-file tree: 7 finished
   in ~200 ms and the last 3 in ~1135 ms, while a 3-file directory whose own
   scan costs 12 ms took 990 ms — all of it queue."
  (max 2 (quot (.availableProcessors (Runtime/getRuntime)) 2)))

(def ^:private scan-max-concurrency
  "Permit count for `scan-semaphore`: the max number of initial fff index
   scans and explicit read-your-writes rescans allowed to run at once.
   A scan spins fff's own worker
   threads over the whole tree — cheap for a small repo (~11ms), but up to the
   `scan-timeout-ms` (~30s) ceiling for a large one — so an UNBOUNDED
   `gather(rg, rg, …)` of N searches could fan out into N simultaneous
   full-tree scans, N CPU-heavy scan groups grinding at once (the orphan-CPU
   shape). A small bound caps that blast radius while still overlapping enough
   scans to keep `gather` worthwhile. Cheap reads (cat / index) never spin an
   index and are NEVER bounded — they don't pass through here.

   Never wider than `fff-scan-pool-width`: a permit handed out past fff's own
   pool width does not start a scan, it PARKS one in fff's queue while our 30s
   scan budget runs down, and the timeout then blames the tree for a scheduling
   wait. On a 4-core laptop this is 2 permits, not 4."
  (min 4 (long fff-scan-pool-width)))

(defonce ^:private ^java.util.concurrent.Semaphore scan-semaphore
  ;; FAIR (true) so a queued burst of scans drains in arrival order — no scan
  ;; starves behind a steady stream of later arrivals.
  (java.util.concurrent.Semaphore. scan-max-concurrency true))

(defn- with-scan-permit*
  "Run `thunk` holding ONE fff-scan permit: block (interruptibly) until a permit
   is free, then ALWAYS release it — even when `thunk` throws, or the waiting
   thread is interrupted (turn `cancel!` / eval timeout, which surfaces as an
   `InterruptedException` from `.acquire` and propagates, releasing nothing it
   never took). Guards initial builds and explicit rescans; searching an
   already-synchronized index is cheap and needs no permit. The permit is
   dropped as soon as the scan is ready, maximizing scan overlap."
  [thunk]
  (.acquire ^java.util.concurrent.Semaphore scan-semaphore)
  (try (thunk) (finally (.release ^java.util.concurrent.Semaphore scan-semaphore))))

(def max-content-file-size
  "Largest file whose CONTENT an index will read, in bytes (256 MiB).

   fff's own default is 10 MB (`MAX_FFFILE_SIZE`), and everything above it was
   skipped SILENTLY: a needle sitting in a 20 MB log, dump or generated source
   made `grep` answer \"No file NAME or CONTENT matched\". A silent false
   negative is strictly worse than the slow scan this discovery path replaced,
   so the budget is raised HERE and at the `fff/grep` call site — the index's
   own content budget wins, so moving only one of the two still reads nothing.

   Cost is page cache, not heap: fff reads these files itself, and vis streams
   them line by line (`search-file-content`) rather than slurping them."
  (* 256 1024 1024))

(defonce ^:private lifecycle-counters (atom {}))

(defn- record-event!
  "Bounded process totals plus structured lifecycle logs; never retain event history."
  [event data]
  (swap! lifecycle-counters (fn [counters]
                              (cond-> (update-in counters [:events event] (fnil inc 0))
                                (= event :evict)
                                (update-in [:evictions (:reason data)] (fnil inc 0))

                                (= event :scan)
                                (update :scan-ms (fnil + 0) (:scan-ms data))

                                (= event :scan)
                                (update :queued-ms (fnil + 0) (or (:queued-ms data) 0))

                                (= event :scan)
                                (update-in [:scans (:reason data) (:status data)] (fnil inc 0)))))
  ;; A successful rescan after a write and the per-lease events repeat on every edit.
  (tel/log! {:level (if (or (#{:create :close :evict :snapshot} event)
                            (and (= :scan event)
                                 (or (= :initial (:reason data)) (= :failed (:status data)))))
                      :info
                      :debug)
             :id ::lifecycle
             :data (assoc data :event event)}
            "FFF index lifecycle"))

(defn- cancelled-cause
  [^Throwable error]
  (some #(when (or (instance? InterruptedException %)
                   (instance? java.util.concurrent.CancellationException %))
           %)
        (take-while some? (iterate #(.getCause ^Throwable %) error))))

(defn- open!
  "Create a FRESH fff instance scoped to `root`, blocking until its initial
   scan completes. The caller owns the instance and must close it. The
   CPU-heavy build (create + scan) runs under `with-scan-permit*`, so no
   more than `scan-max-concurrency` fresh scans ever run at once — a
   `gather(rg, …)` fan-out queues past the bound instead of stampeding, and that
   bound never exceeds fff's own scan-pool width, so a permit buys a RUNNING
   scan instead of a place in fff's queue. A scan that still misses the ceiling
   reports the two costs APART (`:queued-ms` waiting for a permit, `:scan-ms`
   inside fff), because `your tree is slow` and `no thread was free` are
   different problems.

   `overlay` (optional) is the caller's ignore overlay —
   `{:custom-ignore-filenames [\".rgignore\"] :exclude-globs [\"…\"] :unignore-globs [\"…\"]}` —
   handed straight to fff, which applies it in the native walker AND in the
   watcher's filter.

   `content-indexing?` (default true) builds the content index that grep reads. A
   caller that reads only paths passes false. Its rescans then wait for the walk
   only, not for the content of each file.

   `respect-ignore-files?` (default true) is handed STRAIGHT to fff: false makes
   fff's own native walker skip `.gitignore`/`.ignore`/`.git/info/exclude`/global
   ignores. Search respects these rules by default.
   With `is_ignored`, grep disables these rules and its search overlay.

   NO `:frecency-db-path` / `:history-db-path` — deliberately. Those are the
   ONLY things that make fff open an LMDB env, and fff opens it in heed's
   default `WithTls` mode, where a reader-lock slot is pinned to every OS
   thread that ever ran a read txn and is never released for the process
   lifetime (dmtrKovalenko/fff#664: ~12-18 slots leaked per long-lived
   process, `maxreaders` 126, then `MDB_READERS_FULL` -> SIGSEGV for the NEXT
   process to open it — i.e. one long-running gateway would poison the user's
   nvim). With both paths nil, fff opens no env, writes nothing to disk and
   shares NO cross-process state: pooled indexes are purely in-memory, so many
   sessions (and other fff consumers on the same machine) cannot clash."
  (^java.io.Closeable [^File root] (open! root true nil))
  (^java.io.Closeable [^File root respect-ignore-files?] (open! root respect-ignore-files? nil))
  (^java.io.Closeable [^File root respect-ignore-files? overlay]
   (open! root respect-ignore-files? overlay nil))
  (^java.io.Closeable [^File root respect-ignore-files? overlay event-data]
   (open! root respect-ignore-files? overlay event-data true))
  (^java.io.Closeable [^File root respect-ignore-files? overlay event-data content-indexing?]
   (open! root respect-ignore-files? overlay event-data content-indexing? nil))
  (^java.io.Closeable
   [^File root respect-ignore-files? overlay event-data content-indexing? snapshot-reason]
   (when-not (.isDirectory root)
     (throw (ex-info (str "File index root must be a directory: " (.getPath root))
                     {:type :ext.foundation.editing/invalid-rg-root :path (.getPath root)})))
   (let [requested-at (System/nanoTime)]
     (with-scan-permit*
       (fn []
         (let [queued-ms (quot (- (System/nanoTime) requested-at) 1000000)
               k (.getCanonicalPath root)
               scan-started-at (System/nanoTime)
               record-scan!
               (fn [status]
                 (let [scan-ms (quot (- (System/nanoTime) scan-started-at) 1000000)]
                   (if snapshot-reason
                     (record-event!
                       :snapshot
                       {:root k :reason snapshot-reason :scan-ms scan-ms :status status})
                     (record-event! :scan
                                    (merge event-data
                                           {:root k
                                            :reason :initial
                                            :status status
                                            :queued-ms queued-ms
                                            :scan-ms scan-ms})))))
               idx (try (fff/create
                          {:base-path k
                           :watch? (nil? snapshot-reason)
                           :ai-mode? true
                           :enable-content-indexing? (boolean content-indexing?)
                           :enable-mmap-cache? false
                           ;; content budget: fff skips files past this SILENTLY,
                           ;; and its 10 MB default made grep miss needles that
                           ;; live in big logs/dumps (issue #63 follow-up).
                           :cache-budget-max-file-size max-content-file-size
                           ;; see docstring — never open fff's LMDB dbs.
                           :frecency-db-path nil
                           :history-db-path nil
                           :respect-ignore-files? (boolean respect-ignore-files?)
                           ;; ignore overlay — fff honors it in BOTH the scan
                           ;; walk and the live watcher, which is why vis no
                           ;; longer walks trees in Clojure for `.rgignore` or
                           ;; the `:grep` config overlay.
                           :custom-ignore-filenames (:custom-ignore-filenames overlay)
                           :exclude-globs (:exclude-globs overlay)
                           :unignore-globs (:unignore-globs overlay)})
                        (catch Throwable t
                          (record-scan! :failed)
                          (throw (or (cancelled-cause t)
                                     (ex-info (str "Cannot build the file index for " k)
                                              {:type :ext.foundation.editing/fff-unavailable
                                               :path k}
                                              t)))))]

           (try (let [ready? (fff/wait-for-scan idx scan-timeout-ms)]
                  (when-not ready?
                    (let [scan-ms (quot (- (System/nanoTime) scan-started-at) 1000000)
                          in-flight (- (long scan-max-concurrency)
                                       (long (.availablePermits ^java.util.concurrent.Semaphore
                                                                scan-semaphore)))]

                      (throw
                        (ex-info (str "File index scan did not complete in time for "
                                      k
                                      " — queued "
                                      queued-ms
                                      "ms for one of "
                                      scan-max-concurrency
                                      " scan permits, then "
                                      scan-ms
                                      "ms scanning with "
                                      in-flight
                                      " scan(s) in flight")
                                 {:type :ext.foundation.editing/fff-scan-timeout
                                  :path k
                                  :timeout-ms scan-timeout-ms
                                  :queued-ms queued-ms
                                  :scan-ms scan-ms
                                  :scans-in-flight in-flight})))))
                ;; FFF applies the Git status on a background worker after the scan
                ;; reports ready. Apply it here, or the first search sees every file
                ;; as `clean` and ranks a modified file as an unchanged one.
                (fff/refresh-git-status! idx)
                (record-scan! :ready)
                idx
                (catch Throwable t
                  (.close ^java.io.Closeable idx)
                  (record-scan! :failed)
                  (throw t)))))))))

(def ^:private pool-size
  "Idle retention budget for root × ignore-policy indexes. Borrowed entries stay
   addressable even above the budget: evicting them would let another worker build
   a duplicate native index. Release trims the least-recently-used idle entries.

   Sized to the working set a gateway really holds, because every capacity eviction
   is repaid as a full rescan: the next search of that root blocks until its index
   rebuilds, which for this repository is 681 ms at the median and 2855 ms at worst.
   Before repository sharing, one measured three-hour gateway touched 70 distinct keys, 9 of them
   inside a median idle-TTL window and 27 inside the busiest, and evicted 111 entries
   for capacity against 26 for idleness — at six slots the budget, not the TTL, was
   retiring live indexes. Retention is the cheap side of the trade: 23 concurrent
   indexes (14 repositories plus 9 subdirectory scopes) cost 13 MB of RSS and about
   four native watcher threads each, all returned on close."
  24)

(def ^:private idle-ttl-ms
  "Retire a pooled index untouched for this long. A watcher thread per live
   index is cheap but not free, and a workspace root searched once an hour has
   no business holding a whole tree's content index."
  (* 10 60 1000))

(defonce ^:private pool
  ;; Claiming a slot/lease and selecting eviction victims share this monitor.
  ;; Native construction, scanning and closing always happen outside it.
  (atom {}))

(def ^:private cover-cooldown-ms
  "How long a scoped search skips a repository index whose build failed."
  60000)

(def ^:private scope-memory-limit
  "Maximum number of keys that `failed-covers` and `costly-snapshots` each keep."
  64)

(defonce ^:private failed-covers (atom {}))

(def ^:private costly-snapshot-ms
  "A snapshot search that takes this long has read a large tree. A new snapshot has
   no content index, so each grep reads each file of the tree again."
  100)

(defonce ^:private costly-snapshots (atom {}))

(defonce ^:private index-sequence (java.util.concurrent.atomic.AtomicLong. 0))

(def ^:private no-writes
  "The writes that an index has not applied yet. `:paths` are canonical paths
   inside its tree; `:rescan?` asks for a full rescan instead."
  {:paths #{} :rescan? false})

(def ^:private max-pending-paths
  "Above this many unapplied paths, one full rescan replaces them. It bounds the
   memory of an entry whose leases never resync."
  1024)

(defn- add-writes
  "Merge `more` into the unapplied writes `writes`."
  [writes more]
  (let [merged {:paths (into (:paths writes) (:paths more))
                :rescan? (boolean (or (:rescan? writes) (:rescan? more)))}]
    (if (> (count (:paths merged)) (long max-pending-paths)) {:paths #{} :rescan? true} merged)))

(defn- entry-data
  [entry]
  {:index-id (:index-id entry)
   :pool-key (:key entry)
   :active-users (.get ^java.util.concurrent.atomic.AtomicInteger (:leases entry))})

(defn pool-stats
  "Process-wide lifecycle totals and current leases, without forcing a cold index.
   Counters distinguish initial scans, reuse, invalidation and eviction reasons;
   structured `::lifecycle` logs carry per-root scan duration and index identity."
  []
  {:limit pool-size
   :idle-ttl-ms idle-ttl-ms
   :counters @lifecycle-counters
   :entries (mapv (fn [entry]
                    (assoc (entry-data entry) :ready? (realized? (:idx entry))))
                  (vals @pool))})

(defn- retire!
  "Close a retired entry once, after its last lease returns. Eviction and lease
   acquisition share the pool monitor; the closed CAS also protects concurrent
   release/failure cleanup. Never force an unrealized index just to close it."
  [entry]
  (let [^java.util.concurrent.atomic.AtomicBoolean lock (:closed entry)]
    (when (locking lock
            (and (zero? (.get ^java.util.concurrent.atomic.AtomicInteger (:leases entry)))
                 (.compareAndSet lock false true)))
      (let [d (:idx entry)]
        (when (realized? d)
          (try (.close ^java.io.Closeable @d)
               (record-event! :close (entry-data entry))
               (catch Throwable _ nil)))))))

(defn- literal-glob
  "Anchored gitignore pattern matching exactly `rel`, a `/`-separated path under
   the index base."
  [^String rel]
  (str "/" (str/replace rel #"[\\*?\[\]]|\s$" #(str "\\" %))))

(defn- held-globs
  "Exclude globs for every file under `canonical-root` this process holds OS locks
   on (`paths/held-file?`). Scanning, grepping or watching such a file opens it,
   and closing that descriptor releases the locks."
  [^String canonical-root held-files]
  (let [root
        (paths/unixify canonical-root)

        prefix
        (if (str/ends-with? root "/") root (str root "/"))]

    (into []
          (comp (map paths/unixify)
                (filter #(str/starts-with? % prefix))
                (map #(literal-glob (subs % (count prefix)))))
          held-files)))

(defn- unguarded?
  "True when the index under pool key `k` may still open a file this process has
   since started to hold locks on: its exclude globs predate that hold."
  [[root _ overlay-key] held-files]
  (let [globs (held-globs root held-files)]
    (boolean (and (seq globs) (not (every? (set (second overlay-key)) globs))))))

(defn- sweep!
  "Retire idle and over-budget entries, and ones whose excludes miss a file this
   process has since started to hold locks on — never borrowed entries or `keep-key`.
   Selection is atomic with taking a lease, so a live index stays shared even
   when workers simultaneously acquire roots under capacity pressure."
  [keep-key]
  (let [now
        (util/now-ms)

        victims
        (locking pool
          (let [available
                (->> @pool
                     (remove (fn [[k e]]
                               (or (= k keep-key)
                                   (pos? (.get ^java.util.concurrent.atomic.AtomicInteger
                                               (:leases e))))))
                     (sort-by (fn [[_ e]]
                                (.get ^java.util.concurrent.atomic.AtomicLong (:last-used e)))))

                held-files
                (when (seq available) (paths/held-files))

                unguarded
                (filterv (fn [[k _]]
                           (unguarded? k held-files))
                  available)

                unguarded-keys
                (set (map key unguarded))

                expired
                (filterv (fn [[k e]]
                           (and (not (contains? unguarded-keys k))
                                (> (- now
                                      (.get ^java.util.concurrent.atomic.AtomicLong (:last-used e)))
                                   (long idle-ttl-ms))))
                  available)

                retired-keys
                (into unguarded-keys (map key) expired)

                over
                (- (count @pool) (count retired-keys) (long pool-size))

                capacity
                (take (max 0 over) (remove #(contains? retired-keys (key %)) available))

                victims
                (-> (mapv (fn [[k e]]
                            [k e :held-files])
                          unguarded)
                    (into (map (fn [[k e]]
                                 [k e :idle]))
                          expired)
                    (into (map (fn [[k e]]
                                 [k e :capacity]))
                          capacity))]

            (swap! pool #(apply dissoc % (map first victims)))
            victims))]

    (doseq [[_ entry reason] victims]
      (.set ^java.util.concurrent.atomic.AtomicBoolean (:dead entry) true)
      (record-event! :evict (assoc (entry-data entry) :reason reason))
      (retire! entry))))

(def ^:private idle-reap-interval-ms
  "Maximum scheduling delay after an idle index's TTL expires."
  1000)

(defonce ^:private idle-reaper (atom nil))

(defn- start-idle-reaper!
  "Start one runtime-only daemon for the process-owned pool. It releases idle
   indexes without another search and exits when the pool becomes empty."
  []
  (locking idle-reaper
    (when-not (some-> ^Thread @idle-reaper
                      .isAlive)
      (let [runner (Thread. ^Runnable
                            (fn []
                              (try
                                (loop []

                                  (Thread/sleep (long idle-reap-interval-ms))
                                  (sweep! nil)
                                  (when (locking idle-reaper
                                          (if (seq @pool) true (do (reset! idle-reaper nil) false)))
                                    (recur)))
                                (catch InterruptedException _ nil)
                                (finally (locking idle-reaper
                                           (when (identical? @idle-reaper (Thread/currentThread))
                                             (reset! idle-reaper nil))))))
                            "vis-fff-idle-reaper")]
        (.setDaemon runner true)
        (reset! idle-reaper runner)
        (.start runner))))
  nil)

(defn- ignore-file?
  "True when `file` holds ignore rules for the index of pool key `k`."
  [k ^File file]
  (contains? (into #{".gitignore" ".ignore"} (first (nth k 2))) (.getName file)))

(defn note-fs-write!
  "Record a write for each pooled tree that it changes. The next search refreshes
   only the written path, so it reads its own write without a rescan.

   - A tree that contains the path refreshes that path. fff rescans the tree itself
     when the path is an ignore file.
   - An ignore file in a directory above a tree changes the rules of that tree, so
     the tree rescans.
   - Other trees keep their read-your-writes epoch."
  [^File path]
  (let [canonical
        (.getCanonicalFile path)

        written
        (.toPath canonical)

        parent
        (.toPath (or (.getParentFile canonical) canonical))]

    (locking pool
      (doseq [[[root-path :as k] entry]
              @pool

              :let [indexed
                    (.toPath (File. ^String root-path))

                    writes
                    (cond (.startsWith written indexed) {:paths #{(.getPath canonical)}}
                          (and (.startsWith indexed parent) (ignore-file? k canonical)) {:rescan?
                                                                                         true})]
              :when writes]

        ;; The path goes in before the epoch moves, so a resync that sees the epoch
        ;; also takes the path.
        (swap! (:writes entry) add-writes writes)
        (.incrementAndGet ^java.util.concurrent.atomic.AtomicLong (:write-epoch entry))
        (record-event! :invalidate (entry-data entry)))))
  nil)

(defn- cover-build-failed?
  [error]
  (contains? #{:ext.foundation.editing/fff-unavailable :ext.foundation.editing/fff-scan-timeout}
             (:type (ex-data error))))

(defn- remember!
  "Keep `k` in `memory` for `ttl-ms`. Drop each key whose time ended, and the
   oldest key above `scope-memory-limit`."
  [memory k ttl-ms]
  (let [now (quot (System/nanoTime) 1000000)]
    (swap! memory (fn [entries]
                    (let [recent (into {k (+ now (long ttl-ms))}
                                       (filter (fn [[key until]]
                                                 (and (not= key k) (> (long until) now))))
                                       entries)]
                      (if (> (count recent) (long scope-memory-limit))
                        (dissoc recent (key (apply min-key val recent)))
                        recent))))))

(defn- remembered?
  [memory k]
  (> (long (get @memory k Long/MIN_VALUE)) (quot (System/nanoTime) 1000000)))

(defn- retire-failed!
  "Remove a failed entry. The last borrower closes it."
  ([entry reason] (retire-failed! entry reason false))
  ([entry reason remember?]
   (let [k
         (:key entry)

         removed?
         (locking pool
           (when (identical? (get @pool k) entry)
             ;; Under the pool lock, before the failed entry leaves the pool.
             (when remember? (remember! failed-covers k cover-cooldown-ms))
             (swap! pool dissoc k)
             true))]

     (.set ^java.util.concurrent.atomic.AtomicBoolean (:dead entry) true)
     (when removed? (record-event! :evict (assoc (entry-data entry) :reason reason))))))

(defn- resync!
  "Apply this process's writes to a shared index, so that the body reads its own
   writes. A write inside the tree refreshes only its path; it does not walk the
   tree or wait for the content index. Only an ignore file above the tree rescans.

   - One resync runs at a time for each index. A caller that waited for it uses its
     result and does not start another resync.
   - The wait is bounded and interruptible, so a turn cancel reaches a waiting thread.
   - A failed or late rescan never fails the caller. The caller uses the watcher-live
     index, and the pool retires the entry, so the next lease builds a fresh index.
   - A failed scan never advances the synchronized epoch. A write during a rescan
     stays pending."
  [entry idx]
  (let [^java.util.concurrent.atomic.AtomicLong synced
        (:synced-epoch entry)

        ^java.util.concurrent.atomic.AtomicLong written
        (:write-epoch entry)

        ^java.util.concurrent.locks.ReentrantLock lock
        (:resync-lock entry)

        target
        (.get written)

        stale!
        (fn [reason]
          (record-event! :stale (assoc (entry-data entry) :reason reason))
          nil)]

    (when (< (.get synced) target)
      (if-not (.tryLock lock (long scan-timeout-ms) java.util.concurrent.TimeUnit/MILLISECONDS)
        (stale! :rescan-busy)
        (try
          (cond (.get ^java.util.concurrent.atomic.AtomicBoolean (:dead entry)) (stale!
                                                                                  :rescan-failed)
                (>= (.get synced) target) nil
                :else (let [now
                            (.get written)

                            ;; Read after the epoch: a write that moved the epoch to
                            ;; `now` added its path first.
                            [writes]
                            (swap-vals! (:writes entry) (constantly no-writes))

                            rescan?
                            (:rescan? writes)

                            requested-at
                            (System/nanoTime)

                            sync!
                            (fn []
                              (let [started-at
                                    (System/nanoTime)

                                    data
                                    (assoc (entry-data entry)
                                      :reason :write
                                      :sync (if rescan? :rescan :paths)
                                      :paths (count (:paths writes))
                                      :queued-ms (quot (- started-at requested-at) 1000000))

                                    scan-ms
                                    #(quot (- (System/nanoTime) started-at) 1000000)

                                    failed!
                                    (fn [error]
                                      (record-event! :scan
                                                     (assoc data
                                                       :status :failed
                                                       :scan-ms (scan-ms)
                                                       :error error))
                                      (retire-failed! entry :rescan-failed)
                                      (stale! :rescan-failed))]

                                (try (if (if rescan?
                                           (fff/rescan! idx scan-timeout-ms)
                                           (fff/refresh-paths! idx (:paths writes) scan-timeout-ms))
                                       (do (.set synced now)
                                           (record-event! :scan
                                                          (assoc data
                                                            :status :ready
                                                            :scan-ms (scan-ms))))
                                       (failed! (if rescan?
                                                  "File index rescan after a write timed out"
                                                  "File index refresh after a write timed out")))
                                     (catch InterruptedException e (throw e))
                                     (catch Throwable t (failed! (ex-message t))))))]

                        ;; Only a full rescan walks the tree, so only it takes a scan permit.
                        ;; An interrupted resync gives its writes back to the next one.
                        (try (if rescan? (with-scan-permit* sync!) (sync!))
                             (catch InterruptedException e
                               (swap! (:writes entry) add-writes writes)
                               (throw e)))))
          (finally (.unlock lock)))))))

(defn- pool-key
  "The pool identity of a lease: canonical root path, ignore policy, ignore overlay
   and content indexing. Two overlays index DIFFERENT file universes, and a
   path-only index cannot serve grep, so these never share one instance."
  [{:keys [^File root respect-ignore-files? overlay content-indexing?]}]
  [(.getCanonicalPath root) (boolean respect-ignore-files?)
   (when overlay
     (mapv (fn [k]
             (vec (get overlay k)))
           [:custom-ignore-filenames :exclude-globs :unignore-globs]))
   (not (false? content-indexing?))])

(defn- new-entry
  [lease k]
  (let [users
        (java.util.concurrent.atomic.AtomicInteger. 0)

        id
        (.incrementAndGet ^java.util.concurrent.atomic.AtomicLong index-sequence)]

    {:key k
     :index-id id
     :idx (delay (let [data {:pool-key k :index-id id :active-users (.get users)}]
                   (record-event! :create data)
                   (open! (:root lease)
                          (:respect-ignore-files? lease)
                          (:overlay lease)
                          data
                          (not (false? (:content-indexing? lease))))))
     :leases users
     :last-used (java.util.concurrent.atomic.AtomicLong. (util/now-ms))
     :closed (java.util.concurrent.atomic.AtomicBoolean. false)
     :dead (java.util.concurrent.atomic.AtomicBoolean. false)
     :write-epoch (java.util.concurrent.atomic.AtomicLong. 0)
     :writes (atom no-writes)
     :synced-epoch (java.util.concurrent.atomic.AtomicLong. 0)
     :resync-lock (java.util.concurrent.locks.ReentrantLock.)}))

(defn with-index*
  "Call `f` with the process-wide index shared by every worker for this root and
   ignore policy. Borrowed indexes remain in the pool under capacity pressure."
  [lease f]
  (let [k
        (pool-key lease)

        fallback
        (::build-failure-result lease)

        [entry reused?]
        (locking pool
          (let [existing (get @pool k)]
            (when (or existing (not (and fallback (remembered? failed-covers k))))
              (let [entry (or existing (new-entry lease k))]
                (when-not existing (swap! pool assoc k entry))
                (.set ^java.util.concurrent.atomic.AtomicLong (:last-used entry) (util/now-ms))
                (.incrementAndGet ^java.util.concurrent.atomic.AtomicInteger (:leases entry))
                [entry (some? existing)]))))]

    (if-not entry
      fallback
      (try (record-event! :acquire (entry-data entry))
           (when reused? (record-event! :reuse (entry-data entry)))
           (start-idle-reaper!)
           (let [idx (try @(:idx entry)
                          (catch Throwable t
                            (let [cancelled (or (cancelled-cause t)
                                                (when (.isInterrupted (Thread/currentThread))
                                                  (InterruptedException.
                                                    "File index build interrupted")))
                                  failed? (and (not cancelled) (cover-build-failed? t))]

                              (retire-failed! entry :build-failed failed?)
                              (if (and fallback
                                       (not cancelled)
                                       (or failed?
                                           (= :ext.foundation.editing/invalid-rg-root
                                              (:type (ex-data t)))))
                                fallback
                                (throw (or cancelled t))))))]
             (if (identical? idx fallback)
               fallback
               (do (sweep! k) (when-not (false? (:resync? lease)) (resync! entry idx)) (f idx))))
           (finally (.set ^java.util.concurrent.atomic.AtomicLong (:last-used entry) (util/now-ms))
                    (.decrementAndGet ^java.util.concurrent.atomic.AtomicInteger (:leases entry))
                    (record-event! :release (entry-data entry))
                    (when (.get ^java.util.concurrent.atomic.AtomicBoolean (:dead entry))
                      (retire! entry))
                    (sweep! nil))))))

(defn lease
  "One pool key: which root, under which ignore policy, with which ignore
   overlay. Bundled into a single value so `with-index` keeps a plain
   `[binding init]` shape. Files under `root` that this process holds OS locks
   on (`paths/held-file?`) join the overlay's exclude globs, so no index opens
   them.

   `opts` takes two flags, both true by default:
   - `:content-indexing?` false builds a path-only index (see `open!`).
   - `:resync?` false skips the read-your-writes rescan. Use it for a caller on a
     critical path that can read the watcher-live index."
  ([^File root respect-ignore-files?] (lease root respect-ignore-files? nil))
  ([^File root respect-ignore-files? overlay] (lease root respect-ignore-files? overlay nil))
  ([^File root respect-ignore-files? overlay {:keys [content-indexing? resync?]}]
   (let [held
         (held-globs (.getCanonicalPath root) (sort (paths/held-files)))

         overlay
         (cond-> overlay
           (seq held)
           (update :exclude-globs #(vec (distinct (concat % held)))))]

     {:root root
      :respect-ignore-files? (boolean respect-ignore-files?)
      :overlay (when (some seq (vals overlay)) overlay)
      :content-indexing? (not (false? content-indexing?))
      :resync? (not (false? resync?))})))

(defn- repository-root [^File scope] (paths/nearest-ancestor #(.exists (io/file % ".git")) scope))

(defn- base-relative-overlay?
  [overlay]
  (or (seq (:exclude-globs overlay)) (seq (:unignore-globs overlay))))

(defn- repository-lease
  [^File root ^File scope respect-ignore-files? overlay]
  (when (some (fn [allowed]
                (.startsWith (.toPath root) (.toPath (io/file allowed))))
              (workspace/allowed-roots))
    {:lease (lease root respect-ignore-files? overlay)
     :directory (when-not (= root scope) (str (.relativize (.toPath root) (.toPath scope))))}))

(defn covering-lease
  "Return the authorized repository lease and literal directory, if the
   overlay does not depend on the scope base."
  [^File scope respect-ignore-files? overlay]
  (when-not (base-relative-overlay? overlay)
    (when-let [root (repository-root scope)]
      (repository-lease root scope respect-ignore-files? overlay))))

(defn warm?
  "True when this lease's index is ALREADY built — i.e. `with-index` on it will
   only pay for a search, never for a tree scan. Lets a latency-sensitive caller
   (the TUI `@` popup on the render thread) skip the first, blocking build."
  [lease]
  (boolean (when-let [e (get @pool (pool-key lease))]
             (and (realized? (:idx e))
                  (not (.get ^java.util.concurrent.atomic.AtomicBoolean (:closed e)))))))

(defn- with-snapshot*
  "Call `f` with an index that has no watcher and close it. A slow call is
   remembered for `idle-ttl-ms`, the time that a pooled index stays without use."
  [{:keys [root respect-ignore-files? overlay content-indexing?] :as lease} reason f]
  (let [started
        (System/nanoTime)

        result
        (with-open [idx (open! root respect-ignore-files? overlay nil content-indexing? reason)]
          (f idx root nil))]

    (when (>= (quot (- (System/nanoTime) started) 1000000) (long costly-snapshot-ms))
      (remember! costly-snapshots (pool-key lease) idle-ttl-ms))
    result))

(defn with-scoped-index*
  "Call `f` with an index, its base and an optional literal scope. A repository
   root and an allowed root keep their watched index. Any other scope that no
   watched index covers is scanned once without a watcher. When that scan was
   slow, the next search of the scope gets a watched index, because only a
   retained index has a content index."
  [^File scope respect-ignore-files? overlay f]
  (let [scope
        (.getCanonicalFile scope)

        root
        (repository-root scope)

        direct
        (delay (lease scope respect-ignore-files? overlay))

        watched
        #(with-index* @direct
                      (fn [idx]
                        (f idx scope nil)))

        uncovered
        (fn [reason]
          (if (or (some #{(.getPath scope)} (workspace/allowed-roots))
                  (warm? @direct)
                  (remembered? costly-snapshots (pool-key @direct)))
            (watched)
            (with-snapshot* @direct reason f)))]

    (cond
      ;; A root is the base of its own index, so overlay globs keep their meaning.
      (= root scope) (watched)
      (base-relative-overlay? overlay) (uncovered :overlay-globs)
      (nil? root) (uncovered :no-repository)
      :else (if-let [{:keys [lease directory]}
                     (repository-lease root scope respect-ignore-files? overlay)]
              (let [not-covered (Object.)
                    cover-failed (Object.)
                    result (with-index* (assoc lease ::build-failure-result cover-failed)
                                        (fn [idx]
                                          (if (fff/contains-directory? idx directory)
                                            (f idx (:root lease) directory)
                                            not-covered)))]

                (cond (identical? result not-covered) (uncovered :not-covered)
                      (identical? result cover-failed) (uncovered :cover-failed)
                      :else result))
              (uncovered :not-covered)))))

(defn scope-relative-item
  "Rebase an item returned by a scoped native query to that scope."
  [directory item]
  (if directory (update item :relative-path subs (inc (count directory))) item))

(defmacro with-index
  "`(with-index [idx (lease root respect?)] body…)` — body runs with a
   POOLED, watcher-live fff index, resynced before use. Do NOT close `idx`: the
   pool owns it and retires it on idle/LRU eviction."
  [[sym lease] & body]
  `(with-index* ~lease
                (fn [~sym]
                  ~@body)))

(defn prewarm!
  "Build this lease's index OFF the calling thread, at most one build in flight
   per key (the pool's `delay` guarantees that). Returns nil immediately; poll
   `warm?` to find out when searching became cheap."
  [lease]
  (future (try (with-index* lease
                            (fn [_]
                              nil))
               (catch Throwable _ nil)))
  nil)
