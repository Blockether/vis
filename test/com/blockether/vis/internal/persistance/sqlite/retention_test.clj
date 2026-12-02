(ns com.blockether.vis.internal.persistance.sqlite.retention-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.foundation.shell-log :as shell-log]
            [com.blockether.vis.internal.janitor :as janitor]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.test-temp :as test-temp]
            [honey.sql :as sql]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import (java.io File)))

(h/use-mem-store!)

(defn- statement!
  [store statement]
  (jdbc/execute! (:datasource store) statement {:builder-fn rs/as-unqualified-lower-maps}))

(defn- state-id [store] (persistance/db-latest-session-state-id store (h/store-session! store {})))

(defdescribe
  prompt-cache-retention-test
  (it
    "clears only expired checkpoints, backfills old rows, and observes the batch limit"
    (let [store
          (h/store)

          provider
          :anthropic

          ttl
          (:ttl-ms (svar/provider-prompt-cache provider))

          now
          (* 2 ttl)

          expired
          {:route [provider "model"] :entry {:at-ms (dec ttl)}}

          fresh
          {:route [provider "model"] :entry {:at-ms ttl}}

          old-expired
          (state-id store)

          old-fresh
          (state-id store)

          new-expired
          (state-id store)

          new-fresh
          (state-id store)

          read-cache
          #(persistance/db-get-session-prompt-cache-state store %)

          pass!
          #(#'sqlite/prune-prompt-cache-batch! store %1 %2)]

      (doseq [[sid value] [[old-expired expired] [old-fresh fresh] [new-expired expired]
                           [new-fresh fresh]]]
        (persistance/db-set-session-prompt-cache-state! store sid value))
      (statement! store
                  ["UPDATE session_state SET prompt_cache_expires_at = NULL WHERE id IN (?, ?)"
                   (str old-expired) (str old-fresh)])
      (expect (= 1 (pass! now 1)))
      (expect (nil? (read-cache old-expired)))
      (expect (= expired (read-cache new-expired)))
      (expect (= 2 (pass! now 16)))
      (expect (nil? (read-cache new-expired)))
      (expect (= fresh (read-cache old-fresh) (read-cache new-fresh)))
      (expect (nil? (pass! now 16)))
      (expect (= 2 (pass! (inc now) 16)))
      (expect (nil? (read-cache old-fresh)))
      (expect (nil? (read-cache new-fresh))))))

(defdescribe
  shell-catalog-retention-test
  (it
    "pages past rows with files or active sinks and deletes only orphaned shell rows"
    (let [store
          (h/store)

          session
          (str (h/store-session! store {}))

          root
          (str (test-temp/temp-dir "vis-log-catalog"))]

      (with-redefs [paths/logs-dir (constantly root)]
        (let [sink (shell-log/open! session "active" "live")
              active-file (io/file (:path sink))
              saved-file (io/file root "saved.log")
              ^File fallback (shell-log/log-file session "fallback")
              undated (io/file root "shell" session "undated.log")
              missing (io/file root "missing.log")
              put! #(shell-log/index! store session %1 %2)
              catalog-ids #(into #{}
                                 (map (fn [row]
                                        (get row "id")))
                                 (shell-log/session-logs store session))]

          (try
            ;; A writer can keep the descriptor after the file is unlinked.
            (expect (.delete active-file))
            (doseq [f [saved-file fallback undated]]
              (io/make-parents f)
              (spit f "keep me"))
            (doseq [[id file] [["active" active-file] ["saved" saved-file] ["fallback" missing]
                               ["undated" missing] ["gone" missing] ["absent" nil]]]
              (put! id
                    {:log-path (some-> ^File file
                                       .getPath)
                     :started-at 1
                     :ended-at 2}))
            (put! "owned" {:log-path (.getPath missing) :started-at 1})
            (persistance/db-put-extension-aggregate! store
                                                     {:extension-id "other"
                                                      :kind :shell-log
                                                      :aggregate-key "gone"
                                                      :session-soul-id session})
            ;; Equal timestamps exercise the rowid part of the cursor.
            (statement! store ["UPDATE extension_aggregate SET created_at = 1, updated_at = 1"])
            (let [passes (loop [cursor [0 0]
                                counts []]

                           (let [{:keys [deleted next]}
                                 (#'sqlite/prune-shell-catalog-batch! store cursor 1 2)
                                 counts (conj counts deleted)]

                             (if next (recur next counts) counts)))]
              (expect (= [0 0 2 0] passes)))
            (expect (= #{"active" "saved" "fallback" "undated" "owned"} (catalog-ids)))
            (expect (= 1 (h/raw-count store :extension_aggregate [:= :extension_id "other"])))
            (shell-log/close! sink)
            (expect (= 1 (:deleted (#'sqlite/prune-shell-catalog-batch! store [0 0] 1 20))))
            (expect (= #{"saved" "fallback" "undated" "owned"} (catalog-ids)))
            (finally (shell-log/close! sink))))))))

(defdescribe
  shell-catalog-race-test
  (it
    "does not delete a legacy running row or a row updated during the file check"
    (let [store
          (h/store)

          session
          (str (h/store-session! store {}))

          root
          (test-temp/temp-dir "vis-legacy-catalog")

          pass!
          #(#'sqlite/prune-shell-catalog-batch! store [0 0] 1 32)

          put!
          #(persistance/db-put-extension-aggregate! store
                                                    {:extension-id shell-log/index-extension-id
                                                     :kind shell-log/index-kind
                                                     :aggregate-key %1
                                                     :session-soul-id session
                                                     :index-data %2})]

      (with-redefs [paths/scratch-root
                    (constantly root)

                    paths/logs-dir
                    (constantly (str root))]

        (let [{release! :release!} (paths/claim-session-scratch! session nil)]
          (try (put! "legacy" {"id" "legacy"})
               (put! "refresh" {"id" "refresh" "ended_at" 2})
               (statement! store ["UPDATE extension_aggregate SET created_at = 1, updated_at = 1"])
               (let [orphaned? shell-log/orphaned?]
                 (with-redefs [shell-log/orphaned? (fn [dirs row]
                                                     (when (= "refresh" (:aggregate_key row))
                                                       (put! "refresh"
                                                             {"id" "refresh" "ended_at" 3}))
                                                     (orphaned? dirs row))]
                   (expect (= 0 (:deleted (pass!))))))
               (finally (release!))))
        (expect (= 1 (:deleted (pass!))))
        (expect (= ["refresh"] (mapv #(get % "id") (shell-log/session-logs store session))))))))

(defdescribe
  running-activity-index-test
  (it
    "replaces the full index on reopen and uses the partial index in both running queries"
    (let [root
          (test-temp/temp-dir "vis-running-index")

          path
          (str (fs/path root "store"))

          queued
          (atom [])]

      (with-redefs [janitor/submit! #(swap! queued conj %)]
        (let [old (persistance/db-create-connection! path)]
          (try
            (statement! old ["DROP INDEX idx_activity_invocation_running"])
            (statement!
              old
              ["CREATE INDEX idx_activity_invocation_running
                                   ON activity_invocation(history_id, state, sequence)"])
            (finally (persistance/db-dispose-connection! old))))
        (let [store (persistance/db-create-connection! path)]
          (try
            (expect (some #(= [:sqlite-prune] (take 1 (:id %))) @queued))
            (expect
              (=
                1
                (:partial
                  (first
                    (statement!
                      store
                      ["SELECT partial FROM pragma_index_list('activity_invocation')
                                                                  WHERE name = 'idx_activity_invocation_running'"])))))
            (let [sid (h/store-session! store {})
                  aid (str (random-uuid))
                  ctx (event/context)
                  inv (event/invocation ctx nil)
                  details
                  {:operation :read-record :presenter :generic :activity {:headline "Read record"}}
                  start (assoc (event/start-event ctx inv details)
                          :history-owner {:owner_pid (paths/process-id) :owner_started_at 1})
                  plans (atom [])
                  query! sqlite/query!]

              (persistance/db-activity-apply! store sid aid start)
              (with-redefs [sqlite/query! (fn [db query]
                                            (let [[s & params] (sql/format query)]
                                              (when (str/includes? s "FROM activity_invocation")
                                                (swap! plans conj
                                                  (mapv :detail
                                                        (statement!
                                                          db
                                                          (into [(str "EXPLAIN QUERY PLAN " s)]
                                                                params)))))
                                              (query! db query)))]
                (expect (= [aid] (mapv :id (persistance/db-activity-running-owners store))))
                (persistance/db-activity-settle! store aid :cancelled "Owner stopped" nil))
              (expect (<= 2 (count @plans)))
              (expect (every? #(some (fn [s]
                                       (str/includes? s "INDEX idx_activity_invocation_running"))
                                     %)
                              @plans)))
            (finally (persistance/db-dispose-connection! store))))))))
