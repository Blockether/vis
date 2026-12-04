(ns com.blockether.vis.internal.persistance.sqlite.maintenance
  "Reclaim free SQLite pages in short transactions. Pass work to the janitor so
   the gateway can start without waiting for the reclaim."
  (:require [com.blockether.vis.internal.janitor :as janitor]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel])
  (:import (java.io File)
           (java.sql Statement)
           (javax.sql DataSource)))

(def ^:private ^:const vacuum-min-free-bytes
  "Freelist floor, in bytes (64 MiB). Below it SQLite uses the pages again soon."
  (* 64 1024 1024))

(def ^:private ^:const vacuum-chunk-pages
  "Pages that one `incremental_vacuum` transaction frees (4 MiB at 4 KiB pages).
   A writer waits for one chunk at most."
  1024)

(def ^:private ^:const vacuum-chunk-pause-ms
  "Pause after each chunk. The SQLite busy handler of a waiting writer sleeps at
   most 100 ms between tries, so it gets the lock in this pause."
  100)

(def ^:private ^:const vacuum-slice-ms
  "The longest time that one pass frees pages before it gives the janitor back."
  2000)

(def ^:private ^:const vacuum-start-delay-ms
  "Settling time after the open, so that the reclaim does not compete with the
   start of the process."
  5000)

(defn free-space
  "`{:auto-vacuum :page-size :page-count :freelist-count :file-bytes :free-bytes}`
   as SQLite itself reports it — `:auto-vacuum` is 0 (NONE) or 2 (INCREMENTAL),
   `:file-bytes` is the live file, `:free-bytes` what a vacuum would give back."
  [^DataSource ds]
  (with-open [conn
              (.getConnection ds)

              st
              (.createStatement conn)]

    (let [pragma
          (fn [^String name]
            (with-open [rs (.executeQuery st (str "PRAGMA " name))]
              (if (.next rs) (.getLong rs 1) 0)))

          page-size
          (long (pragma "page_size"))

          page-count
          (long (pragma "page_count"))

          freelist
          (long (pragma "freelist_count"))]

      {:auto-vacuum (long (pragma "auto_vacuum"))
       :page-size page-size
       :page-count page-count
       :freelist-count freelist
       :file-bytes (* page-size page-count)
       :free-bytes (* page-size freelist)})))

(def ^:private checkpoint-retry-delays-ms [30000 60000 120000])

(defn- checkpoint!
  "Give the WAL space back. Return false if SQLite cannot truncate it."
  [^DataSource ds db-file]
  (try (with-open [conn
                   (.getConnection ds)

                   st
                   (.createStatement conn)

                   rs
                   (.executeQuery st "PRAGMA wal_checkpoint(TRUNCATE)")]

         (if (and (.next rs) (zero? (.getLong rs 1)))
           true
           (do (tel/log! {:level :warn :id ::checkpoint-busy :data {:db-file db-file}}) false)))
       (catch Exception e
         (tel/log! {:level :warn :id ::checkpoint-failed :data {:db-file db-file} :error e})
         false)))

(defn- checkpoint-or-retry!
  "Retry a checkpoint without repeating the reclaim."
  [ds db-file open? [delay-ms & later]]
  (when (and (not (checkpoint! ds db-file)) delay-ms)
    (janitor/submit! {:id [:sqlite-checkpoint db-file]
                      :delay-ms delay-ms
                      :run (fn []
                             (when (or (nil? open?) (open?))
                               (checkpoint-or-retry! ds db-file open? later)))}))
  nil)

(defn- with-autocommit!
  "Call `f` with a statement of one connection in autocommit mode, and restore the
   mode after."
  [^DataSource ds f]
  (with-open [conn (.getConnection ds)]
    (let [auto (.getAutoCommit conn)]
      (try (.setAutoCommit conn true)
           (with-open [st (.createStatement conn)]
             (f st))
           (finally (try (.setAutoCommit conn auto) (catch Throwable _ nil)))))))

(defn- incremental-vacuum!
  "Free the freelist of an `auto_vacuum=INCREMENTAL` store in chunks of
   `vacuum-chunk-pages`, each in its own write transaction, with a pause after
   each chunk. Stop when the freelist is empty, a chunk frees nothing, or the
   store closes. Answer `{:freelist-count :is-more}`: `:is-more` is true when the
   slice ended at `deadline` and pages are left."
  [^DataSource ds open? ^long deadline]
  (loop [free (long (:freelist-count (free-space ds)))]
    (if-not (and (pos? free) (or (nil? open?) (open?)))
      {:freelist-count free :is-more false}
      (do (with-autocommit!
            ds
            (fn [^Statement st]
              ;; `execute` steps this pragma once and frees one page.
              (.executeUpdate st (str "PRAGMA incremental_vacuum(" vacuum-chunk-pages ")"))))
          (let [left (long (:freelist-count (free-space ds)))]
            (cond (not (< 0 left free)) {:freelist-count left :is-more false}
                  (<= deadline (long (util/now-ms))) {:freelist-count left :is-more true}
                  :else (do (Thread/sleep (long vacuum-chunk-pause-ms)) (recur left))))))))

(defn- measured!
  "Run the reclaim `work` and truncate the WAL after it, even when it fails. Add
   the file size before and after and the duration to the report of `work`."
  [^DataSource ds ^String db-file space open? work]
  (let [before
        (.length (File. db-file))

        started
        (util/now-ms)

        result
        (try (work) (finally (checkpoint-or-retry! ds db-file open? checkpoint-retry-delays-ms)))]

    (merge space
           {:is-vacuumed true
            :reason :vacuumed
            :before-bytes before
            :after-bytes (.length (File. db-file))
            :duration-ms (- (util/now-ms) started)}
           result)))

(defn maybe-vacuum!
  "Give back unused pages in short slices. Retry a busy WAL checkpoint on the janitor."
  ([ds db-file] (maybe-vacuum! ds db-file nil))
  ([ds db-file {:keys [min-free-bytes slice-ms open?]}]
   (try (let [space (free-space ds)]
          (if (< (long (:free-bytes space)) (long (or min-free-bytes vacuum-min-free-bytes)))
            (merge space {:is-vacuumed false :reason :compact})
            (measured! ds db-file space open?
                       #(incremental-vacuum! ds open?
                                             (+ (long (util/now-ms))
                                                (long (or slice-ms vacuum-slice-ms)))))))
        (catch Throwable t {:is-vacuumed false :reason :failed :error (ex-message t)}))))

(defn- vacuum-pass!
  "One janitor pass of `maybe-vacuum!`. While pages are left, queue the next
   pass at once under the same id, so other chores run between two slices."
  [ds db-file {:keys [open?] :as opts}]
  (when (or (nil? open?) (open?))
    (let [{:keys [reason is-more] :as report} (maybe-vacuum! ds db-file opts)]
      (when is-more
        (janitor/submit! {:id [:sqlite-vacuum db-file] :run #(vacuum-pass! ds db-file opts)}))
      (case reason
        :compact
        nil

        :failed
        (throw (ex-info "The SQLite vacuum failed" report))

        report))))

(defn vacuum-async!
  "Schedule the reclaim after the store opens. Stop when `open?` is false."
  ([ds db-file] (vacuum-async! ds db-file nil))
  ([ds db-file {:keys [delay-ms] :as opts}]
   (janitor/submit! {:id [:sqlite-vacuum db-file]
                     :delay-ms (long (or delay-ms vacuum-start-delay-ms))
                     :run #(vacuum-pass! ds db-file opts)})))
