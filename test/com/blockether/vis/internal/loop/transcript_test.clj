(ns com.blockether.vis.internal.loop.transcript-test
  (:require [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.migration :as migration]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [defdescribe expect it]]
            [next.jdbc :as jdbc]
            [com.blockether.vis.internal.storage-codec :as storage-codec]))

(h/use-mem-store!)

(defn- start-turn! [store sid]
  (db/db-store-session-turn! store {:parent-session-id sid :user-request "question"}))

(defn- add-step! [store turn text]
  (h/store-iteration! store {:session-turn-id turn :code "print(1)" :stdout text}))

(defdescribe settled-turn-history
  (it "reads just new and retried steps without changing the trailer"
      (let [store (h/store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            first-turn (start-turn! store sid)
            first-step (add-step! store first-turn "original")
            _ (db/db-update-session-turn! store first-turn {:status :done})
            cold (transcript/prior-turn-trailer env nil nil [])
            read-iterations db/db-list-iterations
            reads (atom [])]
        (with-redefs [db/db-list-iterations (fn [store ids opts]
                                            (when (seq ids) (swap! reads conj (vec ids)))
                                            (read-iterations store ids opts))]
          (expect (= (pr-str cold) (pr-str (transcript/prior-turn-trailer env nil nil []))))
          (expect (empty? @reads))
          (let [second-turn (start-turn! store sid)
                second-step (add-step! store second-turn "new turn")]
            (db/db-update-session-turn! store second-turn {:status :done})
            (transcript/prior-turn-trailer env nil nil [])
            (expect (= [[second-step]] @reads))
            (reset! reads [])
            (db/db-retry-session-turn! store first-turn {:status :running})
            (let [retry-step (add-step! store first-turn "retried")]
              (db/db-update-session-turn! store first-turn {:status :done})
              (let [trailer (into {} (transcript/prior-turn-trailer env nil nil []))]
                (expect (= [[retry-step]] @reads))
                (expect (not (contains? trailer (str first-step))))
                (expect (= "retried" (get-in trailer [(str retry-step) :forms-vec 0 :stdout]))))))))))

(defdescribe settled-turn-folds
  (it "omits folded steps and reads late artifacts even on a cache hit"
      (let [store (h/store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            first-step (add-step! store turn "hidden step")
            second-step (add-step! store turn "visible step")
            fold {"through" "t1/i1" "at_turn" 2 "gist" "one step folded"}
            read-iterations db/db-list-iterations
            reads (atom [])]
        (db/db-update-session-turn! store turn {:status :done})
        (transcript/prior-turn-trailer env nil nil [])
        (with-redefs [db/db-list-iterations (fn [store ids opts]
                                            (swap! reads into ids)
                                            (read-iterations store ids opts))]
          (let [trailer (into {} (transcript/prior-turn-trailer env nil nil [fold]))]
            (expect (= [second-step] @reads))
            (expect (get-in trailer [(str first-step) :collapsed?]))
            (expect (= "one step folded" (get-in trailer [(str first-step) :forms-vec 0 :summary-gist]))))
          (reset! reads [])
          (db/db-append-iteration-attachment! store second-step
                                            {:media-type "text/plain" :filename "late.txt" :base64 "eA=="})
          (let [changed (assoc fold "gist" "new gist")
                trailer (into {} (transcript/prior-turn-trailer env nil nil [changed]))]
            (expect (empty? @reads))
            (expect (= "new gist" (get-in trailer [(str first-step) :forms-vec 0 :summary-gist])))
            (expect (= ["late.txt"] (mapv :filename (get-in trailer [(str second-step) :attachments])))))))))

(defdescribe settled-turn-cache-limits
  (it "evicts old replay steps by weight and does not keep an oversized turn"
      (let [cache (#'transcript/settled-turn-cache 10 1100 900)
            small [(apply str (repeat 50 "a"))]
            large [(apply str (repeat 200 "b"))]]
        (expect (nil? (cache [nil :missing] nil)))
        (expect (= small (cache [nil :a] (constantly small))))
        (expect (= large (cache [nil :large] (constantly large))))
        (expect (nil? (cache [nil :large] nil)))
        (expect (= small (cache [nil :a] nil)))
        (expect (= small (cache [nil :b] (constantly small))))
        (expect (nil? (cache [nil :a] nil)))
        (expect (= small (cache [nil :b] nil))))))

(defdescribe settled-turn-row-revisions
  (it "does not replay the Activity rows the store janitor removed"
      (let [store (h/store)
            ds (:datasource store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            step (add-step! store turn "output")
            aid (str (random-uuid))
            page {:rows [{:name "old row"}]}
            forms [{:stdout "output" :activity (assoc page :history {:id aid})}]
            rows #(get-in (into {} (transcript/prior-turn-trailer env nil nil []))
                          [(str step) :forms-vec 0 :activity :rows])]
        (db/db-update-session-turn! store turn {:status :done})
        (jdbc/execute! ds ["UPDATE session_turn_iteration SET tool_calls = ? WHERE id = ?"
                           (storage-codec/encode forms) (str step)])
        (expect (= (:rows page) (rows)))
        (with-redefs-fn {#'sqlite/activity-first-pages (fn [_ _] {aid page})}
          #(#'sqlite/drop-stored-activity-rows! ds))
        (expect (nil? (get-in (db/db-list-iterations store [step] {:activity? false})
                             [(str step) :forms 0 :activity :rows])))
        (expect (nil? (rows)))))
  (it "reads an in-place edit to an already cached iteration"
      (let [store (h/store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            step (add-step! store turn "output")
            source #(get-in (into {} (transcript/prior-turn-trailer env nil nil []))
                            [(str step) :forms-vec 0 :src])]
        (db/db-update-session-turn! store turn {:status :done})
        (expect (= "print(1)" (source)))
        (jdbc/execute! (:datasource store) ["UPDATE session_turn_iteration SET code = ? WHERE id = ?"
                                            "print(2)" (str step)])
        (expect (= "print(2)" (source)))))
  (it "does not reuse a deleted iteration even when its ID and rowid are reused"
      (let [store (h/store)
            ds (:datasource store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            step (add-step! store turn "original")
            row (first (h/raw-query store {:select [:rowid :*] :from [:session_turn_iteration]}))
            output #(get-in (into {} (transcript/prior-turn-trailer env nil nil []))
                            [(str step) :forms-vec 0 :stdout])]
        (db/db-update-session-turn! store turn {:status :done})
        (expect (= "original" (output)))
        (jdbc/execute! ds ["DELETE FROM session_turn_iteration WHERE id = ?" (str step)])
        (expect (nil? (output)))
        (sqlite/execute! store {:insert-into :session_turn_iteration
                                :values [(assoc row :tool_calls (storage-codec/encode [{:stdout "replacement"}]))]})
        (expect (= "replacement" (output))))))

(defdescribe settled-turn-revision-repair
  (it "rebuilds a legacy revision table and removes retired triggers"
      (let [store (h/store)
            ds (:datasource store)
            sid (h/store-session! store {:channel :api})
            turn (start-turn! store sid)]
        (doseq [operation ["insert" "update" "delete"]]
          (jdbc/execute! ds [(str "DROP TRIGGER trg_session_turn_replay_revision_" operation)]))
        (jdbc/execute! ds ["DROP TABLE session_turn_replay_revision"])
        (jdbc/execute! ds ["CREATE TABLE session_turn_replay_revision (turn_state_id TEXT PRIMARY KEY, revision TEXT NOT NULL)"])
        (jdbc/execute! ds [(str "CREATE TRIGGER trg_session_turn_replay_revision_retired "
                               "AFTER UPDATE ON session_turn_iteration BEGIN SELECT 1; END")])
        (migration/migrate! ds ["classpath:db/sqlite/migration"])
        (let [revisions #(jdbc/execute! ds ["SELECT id, revision FROM session_turn_replay_revision ORDER BY id"])
              seed (revisions)]
          (expect (= 1 (count seed)))
          (expect (= -1 (:session_turn_replay_revision/id (first seed))))
          (expect (empty? (jdbc/execute! ds ["SELECT name FROM sqlite_master WHERE name = ?"
                                           "trg_session_turn_replay_revision_retired"])))
          (migration/migrate! ds ["classpath:db/sqlite/migration"])
          (expect (= seed (revisions)))
          (add-step! store turn "fresh step")
          (expect (= 2 (count (revisions)))))))
  (it "changes the seed when migration restores a missing revision trigger"
      (let [store (h/store)
            ds (:datasource store)
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            step (add-step! store turn "output")
            source #(get-in (into {} (transcript/prior-turn-trailer env nil nil []))
                            [(str step) :forms-vec 0 :src])]
        (db/db-update-session-turn! store turn {:status :done})
        ;; Simulate an untouched iteration from before this migration.
        (jdbc/execute! ds ["DELETE FROM session_turn_replay_revision WHERE id <> -1"])
        (expect (= "print(1)" (source)))
        (jdbc/execute! ds ["DROP TRIGGER trg_session_turn_replay_revision_update"])
        (jdbc/execute! ds ["UPDATE session_turn_iteration SET code = ? WHERE id = ?"
                           "print(2)" (str step)])
        (migration/migrate! ds ["classpath:db/sqlite/migration"])
        (expect (= "print(2)" (source)))
        (jdbc/execute! ds ["UPDATE session_turn_iteration SET code = ? WHERE id = ?"
                           "print(3)" (str step)])
        (expect (= "print(3)" (source))))))

(defdescribe settled-turn-cache-map-key-limit
  (it "counts strings nested in map keys toward the per-turn limit"
      (let [cache (#'transcript/settled-turn-cache 10 (* 64 1024 1024) (* 2 1024 1024))
            steps [{[(apply str (repeat (* 3 1024 1024) "x"))] true}]]
        (expect (= steps (cache [nil :turn] (constantly steps))))
        (expect (nil? (cache [nil :turn] nil))))))

(defdescribe settled-turn-read-snapshot
  (it "never replays or caches a running retry after reading settled turn status"
      (let [store (db/db-create-connection! (.getCanonicalPath (test-temp/temp-dir "replay-retry-snapshot")))
            sid (h/store-session! store {:channel :api})
            env {:session-id sid :db-info store}
            turn (start-turn! store sid)
            original (add-step! store turn "original")
            read-status db/db-list-session-turns-meta
            retry-step (atom nil)
            load-trailer #(into {} (transcript/prior-turn-trailer env nil nil []))]
        (try (db/db-update-session-turn! store turn {:status :done})
             (with-redefs [db/db-list-session-turns-meta
                           (fn [tx session-id]
                             (let [metadata (read-status tx session-id)]
                               (db/db-retry-session-turn! store turn {:status :running})
                               (reset! retry-step (add-step! store turn "retry"))
                               metadata))]
               (let [trailer (load-trailer)]
                 (expect (contains? trailer (str original)))
                 (expect (not (contains? trailer (str @retry-step))))))
             (expect (empty? (load-trailer)))
             (finally (db/db-dispose-connection! store)))))
  (it "reads cache hits and misses from one WAL snapshot when a write intervenes"
      (let [store (db/db-create-connection! (.getCanonicalPath (test-temp/temp-dir "replay-snapshot")))
            ds (:datasource store)]
        (try (let [sid (h/store-session! store {:channel :api})
                   env {:session-id sid :db-info store}
                   load-trailer #(into {} (transcript/prior-turn-trailer env nil nil []))
                   first-turn (start-turn! store sid)
                   hit (add-step! store first-turn "cached")
                   _ (db/db-update-session-turn! store first-turn {:status :done})
                   _ (expect (contains? (load-trailer) (str hit)))
                   second-turn (start-turn! store sid)
                   miss (add-step! store second-turn "not cached")
                   _ (db/db-update-session-turn! store second-turn {:status :done})
                   read-meta db/db-list-session-turns-iterations-meta
                   read-bodies db/db-list-iterations
                   misses (atom [])
                   sources (fn [trailer] (mapv #(get-in trailer [(str %) :forms-vec 0 :src]) [hit miss]))]
               (with-redefs [db/db-list-session-turns-iterations-meta
                             (fn [tx ids]
                               (let [metadata (read-meta tx ids)]
                                 (jdbc/execute! ds ["UPDATE session_turn_iteration SET code = ? WHERE id IN (?, ?)"
                                                    "print(2)" (str hit) (str miss)])
                                 metadata))
                             db/db-list-iterations
                             (fn [tx ids opts]
                               (swap! misses into ids)
                               (read-bodies tx ids opts))]
                 (expect (= ["print(1)" "print(1)"] (sources (load-trailer))))
                 (expect (= [miss] @misses)))
               (expect (= ["print(2)" "print(2)"] (sources (load-trailer)))))
             (finally (db/db-dispose-connection! store))))))

(defdescribe settled-turn-cache-binary-limit
  (it "counts a byte array nested in error data toward the per-turn limit"
      (let [cache (#'transcript/settled-turn-cache 10 (* 64 1024 1024) (* 2 1024 1024))
            steps [{:error {:data {:samples (byte-array (* 3 1024 1024))}}}]]
        (expect (identical? steps (cache [nil :turn] (constantly steps))))
        (expect (false? (some? (cache [nil :turn] nil)))))))
