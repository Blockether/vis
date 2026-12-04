(ns com.blockether.vis.internal.workspace.fff-index-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.fff :as fff]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.workspace.fff-index :as index]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc]
            [taoensso.telemere :as tel]))

(def ^:private test-pool-size
  "Retention budget the eviction-policy tests pin. They assert what happens AT and
   ABOVE the budget, so they must not move with the production one, which is sized
   for a real gateway's working set, not for the native fixture scans a test pays."
  6)

(defn- with-pool
  [f]
  (let [pool
        (atom {})

        reaper
        (atom nil)]

    (with-redefs-fn {#'index/pool pool
                     #'index/pool-size test-pool-size
                     #'index/idle-reaper reaper
                     #'index/idle-reap-interval-ms 10
                     #'index/lifecycle-counters (atom {})
                     #'index/failed-covers (atom {})
                     #'index/costly-snapshots (atom {})
                     #'index/costly-snapshot-ms Long/MAX_VALUE}
      (fn []
        (try (f pool reaper)
             (finally (when-let [^Thread runner @reaper]
                        (.interrupt runner)
                        (.join runner 2500))
                      (doseq [entry (vals @pool)]
                        (.set ^java.util.concurrent.atomic.AtomicBoolean (:dead entry) true)
                        (#'index/retire! entry))))))))

(defn- lease [] (index/lease (java.io.File. ".") true))

(defdescribe
  scoped-snapshot-lifecycle-test
  (it
    "closes a snapshot when the search throws or is interrupted"
    (with-pool
      (fn [pool _]
        (let [root
              (fs/file (fs/create-temp-dir {:prefix "vis-fff-close-"}))

              scope
              (.getCanonicalFile (io/file root "src"))

              closed
              (atom 0)

              watches
              (atom [])]

          (try (fs/create-dirs scope)
               (binding [workspace/*workspace-root* (str root)]
                 (with-redefs [fff/create (fn [opts]
                                            (swap! watches conj (:watch? opts))
                                            (reify
                                              java.io.Closeable
                                                (close [_] (swap! closed inc))))
                               fff/refresh-git-status! (constantly 0)
                               fff/wait-for-scan (constantly true)]

                   (doseq [failure [(ex-info "query failed" {})
                                    (InterruptedException. "cancelled")]]
                     (expect (identical? failure
                                         (try (index/with-scoped-index* scope
                                                                        true
                                                                        nil
                                                                        (fn [& _]
                                                                          (throw failure)))
                                              (catch Exception e e)))))
                   (expect (= [false false] @watches))
                   (expect (= 2 @closed))
                   (expect (empty? @pool))))
               (finally (fs/delete-tree root)))))))
  (it "keeps the watched index of a repository root whose overlay has globs"
      (with-pool
        (fn [pool _]
          (let [root
                (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-root-"})))

                watches
                (atom [])]

            (try (fs/create-dirs (io/file root ".git"))
                 (binding [workspace/*workspace-root* (str root)]
                   (with-redefs [fff/create (fn [opts]
                                              (swap! watches conj (:watch? opts))
                                              (reify
                                                java.io.Closeable
                                                  (close [_])))
                                 fff/refresh-git-status! (constantly 0)
                                 fff/wait-for-scan (constantly true)]

                     (dotimes [_ 2]
                       (expect (= root
                                  (index/with-scoped-index* root
                                                            true
                                                            {:exclude-globs ["/skip"]}
                                                            (fn [_ base _]
                                                              base)))))
                     (expect (= [true] @watches))
                     (expect (= 1 (count @pool)))))
                 (finally (fs/delete-tree root)))))))
  (it
    "does not retry a timed-out covering build on each scoped search"
    (with-pool
      (fn [pool _]
        (let [root
              (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-timeout-"})))

              scope
              (io/file root "src")

              opened
              (atom [])]

          (try (fs/create-dirs (io/file root ".git"))
               (fs/create-dirs scope)
               (binding [workspace/*workspace-root* (str root)]
                 (with-redefs [fff/create (fn [{:keys [base-path] :as opts}]
                                            (swap! opened conj opts)
                                            (reify
                                              java.io.Closeable
                                                (close [_])
                                              clojure.lang.IDeref
                                                (deref [_] base-path)))
                               fff/refresh-git-status! (constantly 0)
                               fff/wait-for-scan (fn [idx _]
                                                   (not= (str root) @idx))]

                   (dotimes [_ 3]
                     (expect (= (str scope)
                                (index/with-scoped-index* scope
                                                          true
                                                          nil
                                                          (fn [idx _ _]
                                                            @idx)))))
                   (expect (= [[(str root) true] [(str scope) false] [(str scope) false]
                               [(str scope) false]]
                              (mapv (juxt :base-path :watch?) @opened)))
                   (expect (= 1 (get-in (index/pool-stats) [:counters :events :create])))
                   (expect (empty? @pool))))
               (finally (fs/delete-tree root)))))))
  (it
    "retries a covering build after cancellation instead of opening a snapshot"
    (with-pool
      (fn [_ _]
        (let [root
              (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-interrupt-"})))

              scope
              (io/file root "src")

              opened
              (atom [])

              cancelled
              (InterruptedException. "cancelled")]

          (try (fs/create-dirs (io/file root ".git"))
               (fs/create-dirs scope)
               (binding [workspace/*workspace-root* (str root)]
                 (with-redefs [fff/create (fn [opts]
                                            (when (= 1
                                                     (count (swap! opened conj (:base-path opts))))
                                              (throw cancelled))
                                            (reify
                                              java.io.Closeable
                                                (close [_])))
                               fff/refresh-git-status! (constantly 0)
                               fff/wait-for-scan (constantly true)
                               fff/contains-directory? (constantly true)]

                   (let [search #(index/with-scoped-index* scope
                                                           true
                                                           nil
                                                           (fn [_ base _]
                                                             base))]
                     (expect (identical? cancelled (try (search) (catch Exception e e))))
                     (expect (= root (search))))
                   (expect (= [(str root) (str root)] @opened))))
               (finally (fs/delete-tree root)))))))
  (it "shares the watched index of an explicitly allowed non-Git root"
      (with-pool
        (fn [pool _]
          (let [root
                (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-root-"})))

                opened
                (atom [])]

            (try (binding [workspace/*filesystem-roots* [{:root (str root)}]]
                   (with-redefs [fff/create (fn [opts]
                                              (swap! opened conj (:watch? opts))
                                              (reify
                                                java.io.Closeable
                                                  (close [_])))
                                 fff/refresh-git-status! (constantly 0)
                                 fff/wait-for-scan (constantly true)]

                     (let [lease-root #(index/with-scoped-index* root
                                                                 true
                                                                 nil
                                                                 (fn [idx _ _]
                                                                   idx))]
                       (expect (identical? (lease-root) (lease-root))))
                     (expect (= [true] @opened))
                     (expect (= [[(str root) true nil true]] (vec (keys @pool))))))
                 (finally (fs/delete-tree root)))))))
  ;; Regression: a new snapshot has no content index. Each grep of a large ignored
  ;; tree read each file again: 430 ms for one `node_modules`, against 7 ms with a
  ;; retained index.
  (it
    "keeps a watched index for a slow scope that is searched again"
    (with-pool
      (fn [pool _]
        (let [root
              (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-slow-"})))

              scope
              (io/file root "src")

              opened
              (atom [])

              search
              #(index/with-scoped-index* scope
                                         true
                                         nil
                                         (fn [idx _ _]
                                           idx))]

          (try (fs/create-dirs scope)
               (binding [workspace/*workspace-root* (str root)]
                 (with-redefs [fff/create (fn [opts]
                                            (swap! opened conj (:watch? opts))
                                            (reify
                                              java.io.Closeable
                                                (close [_])))
                               fff/refresh-git-status! (constantly 0)
                               fff/wait-for-scan (constantly true)]

                   ;; A fast scope stays a snapshot.
                   (search)
                   (search)
                   (expect (= [false false] @opened))
                   (expect (empty? @pool))
                   (with-redefs-fn {#'index/costly-snapshot-ms 0}
                     (fn []
                       (search)
                       (expect (empty? @pool))
                       (expect (identical? (search) (search)))
                       (expect (= [false false false true] @opened))
                       (expect (= [[(str scope) true nil true]] (vec (keys @pool))))))))
               (finally (fs/delete-tree root))))))))

(defdescribe idle-index-is-released-without-another-search-test
             (it "idle index is released without another search"
                 (with-pool
                   (fn [pool reaper]
                     (let [closes
                           (atom 0)

                           closed
                           (promise)

                           handle
                           (reify
                             java.io.Closeable
                               (close [_] (swap! closes inc) (deliver closed true)))]

                       (with-redefs-fn {#'index/idle-ttl-ms 5
                                        #'index/open! (fn [& _]
                                                        handle)}
                         (fn []
                           (index/with-index* (lease) identity)
                           (let [^Thread runner @reaper]
                             (expect (= true (deref closed 2500 false)))
                             (when runner (.join runner 2500))
                             (expect (or (nil? runner) (not (.isAlive runner))))
                             (expect (nil? @reaper))
                             (expect (empty? @pool))
                             (expect (= 1 @closes))))))))))

(defdescribe idle-sweep-never-closes-a-borrowed-index-test
             (it "idle sweep never closes a borrowed index"
                 (with-pool
                   (fn [pool _]
                     (let [closes
                           (atom 0)

                           handle
                           (reify
                             java.io.Closeable
                               (close [_] (swap! closes inc)))]

                       (with-redefs-fn {#'index/open! (fn [& _]
                                                        handle)}
                         (fn []
                           (index/with-index*
                             (lease)
                             (fn [_]
                               (let [entry (first (vals @pool))]
                                 (.set ^java.util.concurrent.atomic.AtomicLong (:last-used entry) 0)
                                 (#'index/sweep! nil)
                                 (expect (= 1 (count @pool)))
                                 (expect (zero? @closes)))))
                           (let [entry (first (vals @pool))]
                             ;; Idle age starts after release, not at the beginning of a long search.
                             (expect (pos? (.get ^java.util.concurrent.atomic.AtomicLong
                                                 (:last-used entry))))
                             (.set ^java.util.concurrent.atomic.AtomicLong (:last-used entry) 0)
                             (#'index/sweep! nil)
                             (#'index/sweep! nil)
                             (expect (empty? @pool))
                             (expect (= 1 @closes))))))))))

(defdescribe idle-reaper-restarts-after-the-pool-drains-test
             (it "idle reaper restarts after the pool drains"
                 (with-pool (fn [_ reaper]
                              (with-redefs-fn {#'index/idle-ttl-ms 0
                                               #'index/open! (fn [& _]
                                                               (reify
                                                                 java.io.Closeable
                                                                   (close [_])))}
                                (fn []
                                  (dotimes [_ 2]
                                    (index/with-index* (lease) identity)
                                    (let [^Thread runner @reaper]
                                      (when runner (.join runner 2500))
                                      (expect (or (nil? runner) (not (.isAlive runner))))
                                      (expect (nil? @reaper))))))))))

(defdescribe failed-build-does-not-leave-an-idle-worker-test
             (it "failed build does not leave an idle worker"
                 (with-pool
                   (fn [pool reaper]
                     (with-redefs-fn {#'index/open! (fn [& _]
                                                      (throw (ex-info "Index build failed" {})))}
                       (fn []
                         (expect (= "Index build failed"
                                    (try (index/with-index* (lease) identity)
                                         nil
                                         (catch clojure.lang.ExceptionInfo e (ex-message e)))))
                         (let [^Thread runner @reaper]
                           (when runner (.join runner 2500))
                           (expect (empty? @pool))
                           (expect (or (nil? runner) (not (.isAlive runner))))
                           (expect (nil? @reaper)))))))))

(defdescribe active-index-remains-shared-under-capacity-pressure-test
             (it "active index remains shared under capacity pressure"
                 ;; An active worker must not lose its pool entry to another worker's root scan.
                 (with-pool
                   (fn [pool _]
                     (let [builds
                           (atom 0)

                           a
                           (index/lease (java.io.File. "target/root-a") true)]

                       (with-redefs-fn {#'index/open! (fn [& _]
                                                        (swap! builds inc)
                                                        (reify
                                                          java.io.Closeable
                                                            (close [_])))}
                         (fn []
                           (index/with-index*
                             a
                             (fn [first-handle]
                               (doseq [n (range 7)]
                                 (index/with-index*
                                   (index/lease (java.io.File. (str "target/root-" n)) true)
                                   identity))
                               (expect (index/with-index* a #(identical? first-handle %)))
                               (expect (= 8 @builds))))
                           (expect (<= (count @pool) test-pool-size)))))))))

(defn- fake-index
  [& _]
  (reify
    java.io.Closeable
      (close [_])))

(defdescribe
  writes-only-resync-the-trees-they-change-test
  (it
    "a write refreshes the trees that contain it, and an ignore file rescans the trees below it"
    (with-pool
      (fn [_ _]
        (let [a
              (index/lease (java.io.File. "target/root-a") true)

              nested
              (index/lease (java.io.File. "target/root-a/src") true)

              b
              (index/lease (java.io.File. "target/root-ab") true)

              syncs
              (atom [])]

          (with-redefs-fn {#'index/open! fake-index
                           #'fff/rescan! (fn [idx _]
                                           (swap! syncs conj [:rescan idx])
                                           true)
                           #'fff/refresh-paths! (fn [idx paths _]
                                                  (swap! syncs conj [:refresh idx (count paths)])
                                                  true)}
            (fn []
              (let [a-index
                    (index/with-index* a identity)

                    nested-index
                    (index/with-index* nested identity)]

                (index/with-index* b identity)
                ;; A file above a tree does not change it; an ignore file there does.
                ;; A sibling with a shared prefix never changes.
                (index/note-fs-write! (java.io.File. "target/root-a/notes.md"))
                (index/note-fs-write! (java.io.File. "target/root-a/.gitignore"))
                (doseq [lease [a nested b a nested b]]
                  (index/with-index* lease identity))
                (expect (= [[:refresh a-index 2] [:rescan nested-index]] @syncs))
                (expect (= 2 (get-in (index/pool-stats) [:counters :events :scan])))))))))))

;; Regression for Blockether/vis#384 and Blockether/vis#385: a write rescan that timed
;; out failed every caller, and the next caller rescanned the same index again. One
;; slow tree then failed settings requests and stalled every turn every 30 s.
(defdescribe
  failed-rescan-serves-the-live-index-and-retires-it-test
  (it "failed rescan runs the search and the next lease builds a fresh index"
      (with-pool
        (fn [pool _]
          (let [attempts
                (atom 0)

                searches
                (atom 0)]

            (with-redefs-fn {#'index/open! fake-index
                             #'fff/refresh-paths! (fn [& _]
                                                    (swap! attempts inc)
                                                    false)}
              (fn []
                (let [first-handle (index/with-index* (lease) identity)]
                  (index/note-fs-write! (java.io.File. "marker.txt"))
                  (expect (identical? first-handle
                                      (index/with-index* (lease)
                                                         (fn [idx]
                                                           (swap! searches inc)
                                                           idx))))
                  (expect (empty? @pool))
                  (expect (= 1 (get-in (index/pool-stats) [:counters :evictions :rescan-failed])))
                  (expect (not (identical? first-handle (index/with-index* (lease) identity))))
                  (expect (= 1 @attempts))
                  (expect (= 1 @searches))))))))))

(defn- blocking-rescan
  "A `fff/refresh-paths!` stub that blocks until `release` opens, and counts its calls."
  [started release calls]
  (fn [& _]
    (swap! calls inc)
    (.countDown ^java.util.concurrent.CountDownLatch started)
    (.await ^java.util.concurrent.CountDownLatch release)
    true))

(defdescribe
  waiting-callers-share-one-rescan-test
  (it "callers that wait for a rescan use its result"
      (with-pool
        (fn [_ _]
          (let [started
                (java.util.concurrent.CountDownLatch. 1)

                release
                (java.util.concurrent.CountDownLatch. 1)

                calls
                (atom 0)]

            (with-redefs-fn {#'index/open! fake-index
                             #'fff/refresh-paths! (blocking-rescan started release calls)}
              (fn []
                (index/with-index* (lease) identity)
                (index/note-fs-write! (java.io.File. "marker.txt"))
                (let [holder
                      (future (index/with-index* (lease) (constantly :holder)))

                      _
                      (.await started)

                      waiters
                      (mapv (fn [_]
                              (future (index/with-index* (lease) (constantly :waiter))))
                            (range 4))]

                  (Thread/sleep 50)
                  (.countDown release)
                  (expect (= :holder (deref holder 5000 :timeout)))
                  (expect (= (repeat 4 :waiter) (map #(deref % 5000 :timeout) waiters)))
                  (expect (= 1 @calls))))))))))

(defdescribe
  rescan-wait-is-bounded-and-interruptible-test
  (it "a caller stops waiting for a rescan at the budget and searches the live index"
      (with-pool
        (fn [pool _]
          (let [started
                (java.util.concurrent.CountDownLatch. 1)

                release
                (java.util.concurrent.CountDownLatch. 1)]

            (with-redefs-fn {#'index/open! fake-index
                             #'index/scan-timeout-ms 100
                             #'fff/refresh-paths! (blocking-rescan started release (atom 0))}
              (fn []
                (index/with-index* (lease) identity)
                (index/note-fs-write! (java.io.File. "marker.txt"))
                (let [holder (future (index/with-index* (lease) identity))]
                  (.await started)
                  (expect (= :searched (index/with-index* (lease) (constantly :searched))))
                  (expect (= 1 (get-in (index/pool-stats) [:counters :events :stale])))
                  (.countDown release)
                  (deref holder 5000 :timeout)
                  (expect (= 1 (count @pool))))))))))
  (it
    "a cancelled caller leaves the rescan wait and releases its lease"
    (with-pool
      (fn [pool _]
        (let [started
              (java.util.concurrent.CountDownLatch. 1)

              release
              (java.util.concurrent.CountDownLatch. 1)]

          (with-redefs-fn {#'index/open! fake-index
                           #'fff/refresh-paths! (blocking-rescan started release (atom 0))}
            (fn []
              (index/with-index* (lease) identity)
              (index/note-fs-write! (java.io.File. "marker.txt"))
              (let [holder
                    (future (index/with-index* (lease) identity))

                    _
                    (.await started)

                    outcome
                    (promise)

                    waiter
                    (Thread. ^Runnable
                             (fn []
                               (deliver outcome
                                        (try (index/with-index* (lease) (constantly :searched))
                                             (catch InterruptedException _ :interrupted)))))]

                (.start waiter)
                (Thread/sleep 100)
                (.interrupt waiter)
                (expect (= :interrupted (deref outcome 5000 :timeout)))
                (expect (= 1 (:active-users (first (:entries (index/pool-stats))))))
                (.countDown release)
                (deref holder 5000 :timeout)
                (expect (zero? (:active-users (first (:entries (index/pool-stats))))))
                (expect (= 1 (count @pool)))))))))))

(defdescribe lease-options-select-a-path-only-index-without-rescans-test
             (it "a path-only lease has its own index and skips the write rescan"
                 (with-pool
                   (fn [pool _]
                     (let [opened
                           (atom [])

                           rescans
                           (atom 0)]

                       (with-redefs-fn {#'index/open! (fn [& args]
                                                        (swap! opened conj (nth args 4))
                                                        (fake-index))
                                        #'fff/refresh-paths! (fn [& _]
                                                               (swap! rescans inc)
                                                               true)}
                         (fn []
                           (let [paths (index/lease (java.io.File. ".")
                                                    true
                                                    nil
                                                    {:content-indexing? false :resync? false})]
                             (index/with-index* (lease) identity)
                             (index/with-index* paths identity)
                             (index/note-fs-write! (java.io.File. "marker.txt"))
                             (index/with-index* paths identity)
                             (expect (= [true false] @opened))
                             (expect (= 2 (count @pool)))
                             (expect (zero? @rescans))
                             (index/with-index* (lease) identity)
                             (expect (= 1 @rescans))))))))))

(defdescribe write-during-rescan-remains-pending-test
             (it "write during rescan remains pending"
                 (with-pool (fn [_ _]
                              (let [scans (atom 0)]
                                (with-redefs-fn {#'index/open! fake-index
                                                 #'fff/refresh-paths!
                                                 (fn [& _]
                                                   (when (= 1 (swap! scans inc))
                                                     (index/note-fs-write! (java.io.File.
                                                                             "marker.txt")))
                                                   true)}
                                  (fn []
                                    (index/with-index* (lease) identity)
                                    (index/note-fs-write! (java.io.File. "marker.txt"))
                                    (dotimes [_ 3]
                                      (index/with-index* (lease) identity))
                                    (expect (= 2 @scans)))))))))

;; Regression for Blockether/vis#442: the read-your-writes rescan of a large tree waited
;; for its whole content index and always timed out at 30 s. The pool then evicted the
;; index, and the next search built it again.
(defdescribe
  write-refreshes-its-path-without-a-rescan-test
  (it "the next grep sees a write, and a tree whose rescan always times out keeps its index"
      (with-pool
        (fn [pool _]
          (let [root
                (fs/file (fs/create-temp-dir {:prefix "vis-fff-refresh"}))

                file
                (io/file root "note.txt")

                hits
                (fn [idx query]
                  (mapv :relative-path (:matches (fff/grep idx {:query query}))))]

            (spit file "old text\n")
            (try (with-redefs-fn {#'fff/rescan! (fn [& _]
                                                  false)}
                   (fn []
                     (expect (= ["note.txt"]
                                (index/with-index* (index/lease root true) #(hits % "old text"))))
                     (spit file "new text\n")
                     (index/note-fs-write! file)
                     (expect (= ["note.txt"]
                                (index/with-index* (index/lease root true) #(hits % "new text"))))
                     (expect (= 1 (count @pool)))
                     (expect (nil? (get-in (index/pool-stats) [:counters :evictions])))))
                 (finally (fs/delete-tree root))))))))

(defdescribe interrupted-resync-keeps-its-writes-test
             (it "a resync interrupted before its rescan leaves the write for the next search"
                 (with-pool
                   (fn [_ _]
                     (let [rescans
                           (atom 0)

                           permits
                           (atom 0)

                           nested
                           (index/lease (java.io.File. "target/root-a/src") true)]

                       (with-redefs-fn {#'index/open! fake-index
                                        #'fff/rescan! (fn [& _]
                                                        (swap! rescans inc)
                                                        true)
                                        #'fff/refresh-paths! (fn [& _]
                                                               true)
                                        #'index/with-scan-permit* (fn [thunk]
                                                                    (if (= 1 (swap! permits inc))
                                                                      (throw
                                                                        (InterruptedException.))
                                                                      (thunk)))}
                         (fn []
                           (index/with-index* nested identity)
                           (index/note-fs-write! (java.io.File. "target/root-a/.gitignore"))
                           (expect (= :interrupted
                                      (try (index/with-index* nested identity)
                                           (catch InterruptedException _ :interrupted))))
                           (index/with-index* nested identity)
                           (expect (= 1 @rescans)))))))))

(defdescribe
  lifecycle-events-and-active-users-test
  (it "lifecycle events and active users"
      (with-pool
        (fn [pool _]
          (with-redefs-fn {#'index/open! fake-index}
            (fn []
              (let [{:keys [signals]}
                    (tel/with-signals
                      (index/with-index*
                        (lease)
                        (fn [first-handle]
                          (expect (= 1 (:active-users (first (:entries (index/pool-stats))))))
                          (index/with-index*
                            (lease)
                            (fn [second-handle]
                              (expect (identical? first-handle second-handle))
                              (expect (= 2
                                         (:active-users (first (:entries (index/pool-stats))))))))))
                      (let [entry (first (vals @pool))]
                        (.set ^java.util.concurrent.atomic.AtomicLong (:last-used entry) 0)
                        (#'index/sweep! nil)))

                    events
                    (mapv :data (filter #(= ::index/lifecycle (:id %)) signals))]

                (expect (= 1 (get-in (index/pool-stats) [:counters :events :create])))
                (expect (= 1 (get-in (index/pool-stats) [:counters :events :reuse])))
                (expect (= 2 (get-in (index/pool-stats) [:counters :events :release])))
                (expect (= 1 (get-in (index/pool-stats) [:counters :evictions :idle])))
                (expect
                  (some #(and (= :evict (:event %)) (= :idle (:reason %)) (zero? (:active-users %)))
                        events))
                (expect (= 1 (count (filter #(= :close (:event %)) events)))))))))))

(defn- root-switching-experiment
  "Real native scans of distinct fixture roots, not clones or user worktrees."
  [root-count rounds]
  (let [base (fs/create-temp-dir {:prefix "vis-fff-switching-"})]
    (try (let [leases (mapv (fn [n]
                              (let [dir (fs/file base (str "root-" n))]
                                (fs/create-dirs dir)
                                (dotimes [file-number 32]
                                  (spit (fs/file dir (str "marker-" n "-" file-number ".txt"))
                                        (str "root " n " contents\n")))
                                (index/lease dir true)))
                            (range root-count))]
           (with-pool (fn [_ _]
                        (let [started-at (System/nanoTime)]
                          (dotimes [_ rounds]
                            (doseq [[n lease] (map-indexed vector leases)]
                              ;; Avoid tied millisecond LRU stamps on tiny native fixtures.
                              (Thread/sleep 2)
                              (index/with-index* lease
                                                 (fn [idx]
                                                   (expect (= 32
                                                              (:total-matched
                                                                (fff/search idx
                                                                            {:query
                                                                             (str "marker-" n "-")
                                                                             :page-size 100}))))))))
                          (assoc (index/pool-stats)
                            :elapsed-ms (quot (- (System/nanoTime) started-at) 1000000))))))
         (finally (fs/delete-tree base)))))

(defdescribe native-root-switching-distinguishes-capacity-from-rescans-test
             (it "native root switching distinguishes capacity from rescans"
                 ;; Roots exactly at the pinned budget reuse every round; one root above it evicts
                 ;; and rebuilds each index instead.
                 (doseq [[roots creates reuses evictions] [[6 6 12 0] [7 21 0 15]]]
                   (let [stats (root-switching-experiment roots 3)]
                     (expect (= creates (get-in stats [:counters :events :create])))
                     (expect (= reuses (get-in stats [:counters :events :reuse] 0)))
                     (expect (= evictions (get-in stats [:counters :evictions :capacity] 0)))
                     (expect (= creates (get-in stats [:counters :events :scan])))
                     (expect (= creates (get-in stats [:counters :scans :initial :ready])))
                     (expect (nil? (get-in stats [:counters :scans :write])))
                     (expect (every? (comp zero? :active-users) (:entries stats)))))))

(defdescribe
  initial-scan-events-identify-failed-and-successful-builds-test
  (it "initial scan events identify failed and successful builds"
      (let [dir (fs/create-temp-dir {:prefix "vis-fff-events-"})]
        (try (doseq [outcome [:create-failed :scan-failed :ready]]
               (with-pool
                 (fn [_ _]
                   (with-redefs [fff/create (fn [_]
                                              (if (= outcome :create-failed)
                                                (throw (java.io.IOException.
                                                         "fixture creation failed"))
                                                (fake-index)))
                                 fff/refresh-git-status! (constantly 0)
                                 fff/wait-for-scan (fn [& _]
                                                     (= outcome :ready))]

                     (let [{:keys [signals]}
                           (tel/with-signals
                             (try (index/with-index* (index/lease (fs/file dir) true) identity)
                                  (catch clojure.lang.ExceptionInfo _ nil)))
                           events (mapv :data (filter #(= ::index/lifecycle (:id %)) signals))
                           creation (first (filter #(= :create (:event %)) events))
                           scans (filter #(= :scan (:event %)) events)
                           scan (first scans)]

                       (expect (= 1 (count scans)))
                       (expect (= (:index-id creation) (:index-id scan)))
                       (expect (= (:pool-key creation) (:pool-key scan)))
                       (expect (= :initial (:reason scan)))
                       (expect (= (if (= outcome :ready) :ready :failed) (:status scan)))
                       (expect (and (number? (:scan-ms scan)) (not (neg? (:scan-ms scan)))))
                       (expect (and (number? (:queued-ms scan))
                                    (not (neg? (:queued-ms scan))))))))))
             (finally (fs/delete-tree dir))))))

(defn- require-executable
  "Resolve a required test executable, failing explicitly when it is absent."
  [exe]
  (or (some (fn [d]
              (let [f (io/file d exe)]
                (when (.canExecute f) (.getPath f))))
            (str/split (or (System/getenv "PATH") "") #":"))
      (throw (ex-info (str "FFF index tests require " exe " on PATH") {:executable exe}))))

(defn- wal-index-lock
  "Whether sqlite's wal-index lock (the DMS byte of `shm`) is still taken, tested
   from ANOTHER process, since a process never conflicts with its own locks:
   `held` while a connection keeps the wal-index open, `free` once it is gone."
  [python shm]
  (let [probe
        (str "import fcntl, os, sys\n"
             "fd = os.open(sys.argv[1], os.O_RDWR)\n" "try:\n"
             "    fcntl.lockf(fd, fcntl.LOCK_EX | fcntl.LOCK_NB, 1, 128, os.SEEK_SET)\n"
             "    print('free')\n"
             "except OSError:\n" "    print('held')\n")

        process
        (.start (doto (ProcessBuilder. ^java.util.List [python "-c" probe shm])
                  (.redirectErrorStream true)))]

    (.waitFor process 30 java.util.concurrent.TimeUnit/SECONDS)
    (str/trim (slurp (.getInputStream process)))))

(defdescribe
  lease-excludes-files-this-process-holds-locks-on-test
  (it "lease excludes files this process holds locks on"
      (let [dir (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-held-lease-"})))]
        (try (paths/hold-files! ::lease
                                [(io/file dir "vis.db-shm") (io/file dir "a[1]" "x*.db")
                                 (io/file (.getParentFile dir) "outside.db")])
             ;; Anchored and escaped: each glob names exactly one held file under the root.
             (expect (= ["/a\\[1\\]/x\\*.db" "/vis.db-shm"]
                        (get-in (index/lease dir true) [:overlay :exclude-globs])))
             (expect (= ["/node_modules/" "/a\\[1\\]/x\\*.db" "/vis.db-shm"]
                        (get-in (index/lease dir true {:exclude-globs ["/node_modules/"]})
                                [:overlay :exclude-globs])))
             (finally (paths/release-held-files! ::lease) (fs/delete-tree dir))))))

(defdescribe held-files-sweep-work-test
             (it "reads the held-file set once per sweep of several indexes"
                 (with-pool
                   (fn [_ _]
                     (let [reads
                           (atom 0)

                           root
                           (fs/file (fs/create-temp-dir {:prefix "vis-held-work-"}))]

                       (try (with-redefs-fn {#'index/start-idle-reaper! (constantly nil)
                                             #'index/open! (fn [& _]
                                                             (reify
                                                               java.io.Closeable
                                                                 (close [_])))}
                              (fn []
                                (doseq [glob ["first" "second" "third"]]
                                  (index/with-index* (index/lease root true {:exclude-globs [glob]})
                                                     identity))
                                (with-redefs [paths/held-files (fn []
                                                                 (swap! reads inc)
                                                                 #{})]
                                  (#'index/sweep! nil))
                                (expect (= 1 @reads))))
                            (finally (fs/delete-tree root))))))))

(defdescribe
  index-built-before-a-hold-is-retired-test
  (it "index built before a hold is retired"
      (with-pool
        (fn [pool _]
          (let [dir
                (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-held-sweep-"})))

                closed
                (promise)]

            (with-redefs-fn {#'index/open! (fn [& _]
                                             (reify
                                               java.io.Closeable
                                                 (close [_] (deliver closed true))))}
              (fn []
                (try (index/with-index* (index/lease dir true) identity)
                     (expect (= 1 (count @pool)))
                     (paths/hold-files! ::sweep [(io/file dir "vis.db-shm")])
                     (#'index/sweep! nil)
                     ;; Its watcher could still open the file, so it goes now, not at idle expiry.
                     (expect (empty? @pool))
                     (expect (= true (deref closed 2500 false)))
                     ;; The replacement excludes the file and stays.
                     (index/with-index* (index/lease dir true) identity)
                     (#'index/sweep! nil)
                     (expect (= 1 (count @pool)))
                     (finally (paths/release-held-files! ::sweep) (fs/delete-tree dir))))))))))

;; hs_err_pid61432: an index over `~/.vis` opened the live WAL index. POSIX locks belong
;; to the process, so closing that descriptor dropped sqlite's wal-index locks; the
;; next process to open the database truncated the `-shm` the gateway still had
;; mapped, and the gateway's next write died with SIGBUS.
(defdescribe
  index-over-a-live-store-keeps-its-wal-index-lock-test
  (it "index over a live store keeps its wal index lock"
      (with-pool
        (fn [_ _]
          (let [python
                (require-executable "python3")

                dir
                (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-live-store-"})))

                store
                (persistance/db-create-connection! (.getPath dir))

                db-file
                (io/file (:db-file store))

                shm
                (str db-file "-shm")]

            (spit (io/file dir "notes.txt") "notes")
            (try ;; The first write through the pool creates the WAL index.
              (jdbc/execute! (:datasource store)
                             ["CREATE TABLE lock_probe (id INTEGER PRIMARY KEY)"])
              (expect (= "held" (wal-index-lock python shm)))
              (index/with-index
                [idx (index/lease dir true)]
                (expect (some #(= "notes.txt" (:relative-path %))
                                 (:items (fff/search idx {:query "notes"}))))
                (expect (not-any? #(= (str (.getName db-file) "-shm") (:relative-path %))
                                  (:items (fff/search idx {:query (.getName db-file)})))))
              (expect (= "held" (wal-index-lock python shm)))
              (finally (persistance/db-dispose-connection! store) (fs/delete-tree dir))))))))

;; Regression: the fff watcher dropped every event when the index base sat inside a
;; gitignored directory (`target/` here). The first scan indexed the files, then a
;; file written outside Vis never reached grep until the index closed.
(defdescribe
  index-below-an-ignored-directory-sees-outside-writes-test
  (it "a file written below target/ outside Vis is found without a rescan"
      (let [dir (fs/file "target" "fff-index-watch" (str (System/nanoTime)))]
        (fs/create-dirs dir)
        (spit (fs/file dir "old.txt") "ZZOLDZZ\n")
        (try (with-pool
               (fn [_ _]
                 (let [lease (index/lease dir true)
                       hits (fn [query]
                              (index/with-index* lease
                                                 (fn [idx]
                                                   (count (:matches (fff/grep idx
                                                                              {:query query}))))))
                       eventually (fn [query write!]
                                    (loop [tries 0]
                                      (let [_ (write!)
                                            n (hits query)]

                                        (if (or (pos? n) (= tries 100))
                                          n
                                          (do (Thread/sleep 50) (recur (inc tries)))))))]

                   (expect (= 1 (hits "ZZOLDZZ")))
                   ;; The watcher can start after the path scan. Repeat the same
                   ;; external write until the watcher processes it.
                   (expect
                     (= 1 (eventually "ZZFRESHZZ" #(spit (fs/file dir "new.txt") "ZZFRESHZZ\n"))))
                   (fs/create-dirs (fs/file dir "sub"))
                   (spit (fs/file dir "sub" "deep.txt") "ZZDEEPZZ\n")
                   (expect (= 1 (eventually "ZZDEEPZZ" (constantly nil)))))))
             (finally (fs/delete-tree dir))))))

;; Regression: FFF applies the Git status on a background worker after the scan
;; reports ready. The first search of a fresh index saw every file as `clean`, and
;; an uncovered scope has a fresh index on every search.
(defdescribe
  fresh-index-knows-the-git-status-test
  (it
    "the first search of a fresh index reports the Git status"
    (let [root
          (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-fff-status-"})))

          git
          (doto (ProcessBuilder. ^java.util.List [(require-executable "git") "init" "--quiet"])
            (.directory root))

          status
          (fn [scope overlay]
            (index/with-scoped-index*
              scope
              true
              overlay
              (fn [idx _ _]
                (->> (:items (fff/search idx {:query "statusprobe-0000" :page-size 5}))
                     (filter #(= "statusprobe-0000.txt" (:file-name %)))
                     (map :git-status)))))]

      (try
        (doseq [i
                (range 2000)

                :let [file
                      (fs/file root "src" (str "d" (mod i 20)) (format "statusprobe-%04d.txt" i))]]

          (fs/create-dirs (fs/parent file))
          (spit file "x\n"))
        (expect (zero? (.waitFor (.start git))))
        (with-pool (fn [_ _]
                     (binding [workspace/*workspace-root* (str root)]
                       (expect (= ["untracked"]
                                  (status (fs/file root "src") {:exclude-globs ["/nothing.txt"]})))
                       (expect (= ["untracked"] (status root nil))))))
        (finally (fs/delete-tree root))))))
