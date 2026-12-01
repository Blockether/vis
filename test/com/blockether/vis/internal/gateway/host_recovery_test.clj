(ns com.blockether.vis.internal.gateway.host-recovery-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.activity.block :as block]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.python-exec :as python-exec]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import [java.util.concurrent Future TimeUnit]
           [org.flywaydb.core Flyway]
           [org.sqlite SQLiteDataSource]))

(set-ns-context!
  [(around-each [f]
     (wiring/install!)
     (let [db (ps/db-create-connection! :memory)
           root (.toPath (test-temp/temp-dir "host-recovery"))]
       (try (with-redefs-fn {#'lp/db-info (constantly db)
                              #'journal/events-dir (constantly root)
                              #'journal/live-turns (constantly {})}
              f)
            (finally (ps/db-dispose-connection! db)))))])

(def ^:private dead-owner {:owner_pid 10001 :owner_started_at 10})
(def ^:private live-owner {:owner_pid 10002 :owner_started_at 20})
(def ^:private new-owner {:owner_pid 10003 :owner_started_at 30})

(defn- restart!
  [sid]
  (swap! @#'task/sessions dissoc sid)
  (#'state/drop-session! sid)
  (with-redefs [journal/process-stamp (constantly new-owner)
                journal/stamp-alive? #(= live-owner (select-keys % (keys live-owner)))]
    (state/reconcile-orphaned-turns!)))

(defdescribe recover-task-end-test
  (it "publishes a lost terminal intent once and interrupts a published start without one"
      (let [sid (str (h/store-session! (lp/db-info) {:channel :api}))
            start! #(task/start-manual! sid {:kind :tool :name "Check record"} (fn [_]))]
        (try
          (let [[done swept pending] (with-redefs [journal/process-stamp (constantly dead-owner)]
                                       (let [done (start!)
                                             swept (start!)]
                                         (task/at-publication-cursor sid (constantly 0))
                                         (with-redefs-fn {#'task/enqueue! (fn [_])}
                                           (fn []
                                             ((:complete! done) (constantly {:state :done}))
                                             (task/sweep! sid :worker-death)))
                                         (let [pending (start!)]
                                           (task/at-publication-cursor sid (constantly 0))
                                           (with-redefs-fn {#'task/enqueue! (fn [_])} start!)
                                           [done swept pending])))
                before (journal/journal-high-water-seq sid)
                ends (fn [cursor]
                       (into {}
                             (map (fn [e] [(get-in e ["task" "id"]) (get-in e ["task" "state"])]))
                             (:events (state/task-events-since sid cursor))))]
            (expect (pos? before))
            (restart! sid)
            (let [expected {(get-in done [:row :id]) "done"
                            (get-in swept [:row :id]) "cancelled"
                            (get-in pending [:row :id]) "cancelled"}]
              (expect (= expected (ends before)))
              (expect (= expected (ends (dec before))))
              (expect (nil? (state/task-events-since sid -1)))
              (doseq [e (:events (state/task-events-since sid before))]
                (expect (document/valid? "task" (get e "task")))))
            (let [after (journal/journal-high-water-seq sid)]
              (with-redefs [journal/process-stamp (constantly new-owner)]
                (state/reconcile-orphaned-turns!))
              (expect (= after (journal/journal-high-water-seq sid)))))
          (finally (swap! @#'state/registry dissoc sid)
                   (swap! @#'task/sessions dissoc sid))))))

(defdescribe recover-task-activity-test
  (it "cancels running Activity of a dead process but not Activity of a live sibling"
      (let [db (lp/db-info)
            sid (str (h/store-session! db {:channel :api}))
            add! (fn [owner]
                   (with-redefs [journal/process-stamp (constantly owner)]
                     (let [store (#'python-exec/activity-store {:db-info db :session-id sid})
                           activity (block/start! {:store store})
                           ctx (:context activity)
                           inv (event/invocation ctx nil)
                           task-id [sid "t1"]
                           release! (block/hold! activity task-id)]
                       (block/settle! activity {})
                       (block/record! activity task-id
                                      (event/start-event ctx inv {:operation :read-record
                                                                 :presenter :generic
                                                                 :activity {:headline "Read record"}}))
                       (.get ^Future ((:dispatch! activity) (fn [])) 3 TimeUnit/SECONDS)
                       (assoc store :release! (fn []
                                                (.get ^Future (release! {:state :cancelled})
                                                      3 TimeUnit/SECONDS))))))
            dead (add! dead-owner)
            live (add! live-owner)
            states #(mapv :state (:rows ((:page %))))]
        (try (expect (= ["running"] (states dead)))
             (expect (= #{10001 10002} (set (map :owner_pid (ps/db-activity-running-owners db)))))
             (restart! sid)
             (expect (= ["cancelled"] (states dead)))
             (expect (= ["running"] (states live)))
             (finally ((:release! dead))
                      ((:release! live)))))))

(defdescribe acknowledged-task-recovery-test
  (it "does not append an end again if the process died after the journal write"
      (let [db (lp/db-info)
            sid (str (h/store-session! db {:channel :api}))
            ack! ps/db-task-published!
            cursor #(get (task/at-publication-cursor sid (fn [] (state/current-seq sid))) :tasks-seq)]
        (try
          (let [{:keys [row complete!]} (with-redefs [journal/process-stamp (constantly dead-owner)]
                                         (task/start-manual! sid {:name "Check record"} (fn [_])))
                before (cursor)]
            ;; Lose only the acknowledgment, not the journaled event.
            (with-redefs [ps/db-task-published! (fn [db sid id ended?]
                                                 (when-not ended? (ack! db sid id ended?)))]
              (complete! (constantly {:state :done}))
              (cursor))
            (let [after (journal/journal-high-water-seq sid)
                  event (first (:events (state/task-events-since sid before)))]
              (expect (= (:id row) (get-in event ["task" "id"])))
              (restart! sid)
              (expect (= after (journal/journal-high-water-seq sid)))
              (expect (= [event] (:events (state/task-events-since sid before))))
              (expect (empty? (ps/db-task-intents db)))))
          (finally (swap! @#'state/registry dissoc sid)
                   (swap! @#'task/sessions dissoc sid))))))

(defdescribe host-recovery-schema-upgrade-test
  (it "opens an older V1 store and adds Task intents and Activity owners"
      (let [dir (test-temp/temp-dir "host-recovery-old-schema")
            file (io/file dir "vis.db")
            prior (-> (slurp (io/resource "db/sqlite/migration/V1__schema.sql"))
                      (str/replace "  host_task_number INTEGER NOT NULL DEFAULT 0,\n" "")
                      (str/replace #"(?s)-- Keep the last Task row.*?PRIMARY KEY \(session_id, task_id\)\n\);\n\n" "")
                      (str/replace ",\n  owner_pid INTEGER,\n  owner_started_at INTEGER\n);\nCREATE INDEX idx_activity_history_session"
                                   "\n);\nCREATE INDEX idx_activity_history_session"))
            ds (doto (SQLiteDataSource.) (.setUrl (str "jdbc:sqlite:" file)))]
        (spit (io/file dir "V1__schema.sql") prior)
        (-> (Flyway/configure)
            (.dataSource ds)
            (.locations (into-array String [(str "filesystem:" dir)]))
            (.mixed true)
            (.load)
            (.migrate))
        (let [db (ps/db-create-connection! (str dir))]
          (try (let [sid (str (h/store-session! db {:channel :api}))]
                 (expect (= 1 (ps/db-task-reserve! db sid dead-owner 1 (fn [n] {:id (str "t" n)}))))
                 (expect (= [{:id "t1"}] (mapv :payload (ps/db-task-intents db))))
                 (expect (empty? (ps/db-activity-running-owners db))))
               (finally (ps/db-dispose-connection! db)))))))
