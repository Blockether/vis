(ns com.blockether.vis.internal.persistance.sqlite.turn-reader-test
  (:require [com.blockether.vis.internal.persistance.core :as persistence]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.storage-codec :as codec]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe it expect]]
            [next.jdbc :as jdbc]))

(h/use-mem-store!)

(defdescribe
  selective-turn-reader-test
  (it "reads exactly one canonical latest turn, with session ownership and missing-row checks"
      (let [db
            (h/store)

            sid
            (h/store-session! db {:channel :api})

            other
            (h/store-session! db {:channel :api})

            tid
            (persistence/db-store-session-turn! db {:parent-session-id sid :user-request "request"})

            answer
            [{"type" "prose" "markdown" "full answer"}]

            f
            (ns-resolve 'com.blockether.vis.internal.persistance.core 'db-read-session-turn)]

        (persistence/db-update-session-turn! db tid {:status :done :content answer})
        (expect (some? f))
        (when f
          (let [expected (first (persistence/db-list-session-turns db sid))]
            (with-redefs [persistence/db-list-session-turns (fn [& _]
                                                              (throw (ex-info "full scan" {})))]
              (expect (= expected (f db sid tid)))
              (expect (= answer (:content (f db sid tid))))
              (expect (nil? (f db other tid)))
              (expect (nil? (f db sid "missing")))
              (expect (nil? (f nil sid tid))))))))
  ;; The model context of each turn reads all prior turns at once. A stale state row or a
  ;; turn of another session there puts a wrong request or answer into the prompt.
  (it
    "reads many latest turns in one call, the same as one read for each turn"
    (let [db
          (h/store)

          sid
          (h/store-session! db {:channel :api})

          other
          (h/store-session! db {:channel :api})

          tids
          (mapv #(persistence/db-store-session-turn! db
                                                     {:parent-session-id sid
                                                      :user-request (str "request " %)})
                (range 3))

          foreign
          (persistence/db-store-session-turn! db
                                              {:parent-session-id other :user-request "foreign"})]

      (persistence/db-update-session-turn! db (first tids) {:status :running})
      (persistence/db-update-session-turn! db
                                           (first tids)
                                           {:status :done
                                            :content [{"type" "prose" "markdown" "done"}]})
      (let [rows (persistence/db-read-session-turns db sid (conj tids foreign "missing"))]
        (expect (= (set (map str tids)) (set (keys rows))))
        (expect (= (into {}
                         (map (fn [t]
                                [(str t) (persistence/db-read-session-turn db sid t)]))
                         tids)
                   rows))
        (expect (= :done (:status (get rows (str (first tids)))))))
      (expect (= {} (persistence/db-read-session-turns db sid [])))
      (expect (= {} (persistence/db-read-session-turns nil sid tids))))))


(defdescribe turn-tail-window-test
  (it "reads a bounded tail in one query and keeps fork order and exact totals"
      (let [db (h/store)
            sid (h/store-session! db {:channel :api})
            add! #(persistence/db-store-session-turn! db {:parent-session-id sid :user-request %})
            first-turn (add! "Before fork")
            _ (h/fork-session! db sid {})
            deleted (add! "No turn state")
            last-turn (add! "After fork")
            _ (jdbc/execute! (:datasource db)
                             ["DELETE FROM session_turn_state WHERE session_turn_soul_id = ?" (str deleted)])
            sql (atom [])
            execute jdbc/execute!
            tail (with-redefs [jdbc/execute! (fn [ds statement & opts]
                                               (swap! sql conj (first statement))
                                               (apply execute ds statement opts))]
                   (persistence/db-session-turn-window db sid 1 nil))]
        (expect (= {:total 2 :offset 1 :turns [{:id last-turn}]} tail))
        (expect (= {:total 2 :offset 0 :turns [{:id first-turn} {:id last-turn}]}
                   (persistence/db-session-turn-window db sid 24 nil)))
        (expect (= {:total 2 :offset 0 :turns [{:id first-turn}]}
                   (persistence/db-session-turn-window db sid 1 0)))
        (expect (= {:total 2 :offset 2 :turns []}
                   (persistence/db-session-turn-window db sid 1 5)))
        (expect (= {:total 0 :offset 0 :turns []}
                   (persistence/db-session-turn-window db "missing" 1 nil)))
        (expect (= 1 (count @sql)))
        (expect (not (str/includes? (first @sql) "ROW_NUMBER"))))))

(defdescribe display-iteration-read-test
  (it "decodes code and fallback prose once and leaves out request health at JDBC"
      (let [db (h/store)
            sid (h/store-session! db {})
            tid (persistence/db-store-session-turn! db {:parent-session-id sid})
            code "print('source')"
            prose "fallback prose"
            health {:budget-tokens 30}
            options {:request-health? false}
            _ (h/store-iteration! db {:session-turn-id tid :code code :stdout "source"
                                       :assistant-prose prose :tokens {"input" 1} :request-health health})
            _ (h/store-iteration! db {:session-turn-id tid :code "" :assistant-prose "   "})
            _ (h/store-iteration! db {:session-turn-id tid :code "" :assistant-prose "raw prose"
                                       :presentation-content "display prose"})
            [fallback blank raw :as full] (persistence/db-list-session-turn-iterations db tid)
            decode codec/decode
            execute! jdbc/execute!
            reads (atom [])
            decoded (atom [])
            shown (with-redefs [codec/decode (fn [value & opts] (let [data (apply decode value opts)]
                                                             (when (empty? opts) (swap! decoded conj data))
                                                             data))
                                  jdbc/execute! (fn [store statement & opts]
                                                      (let [rows (apply execute! store statement opts)]
                                                        (when (str/starts-with? (first statement) "SELECT i.")
                                                          (swap! reads into rows))
                                                        rows))]
                    (get (persistence/db-list-session-turns-iterations db [tid] options) (str tid)))]
        (expect (= (mapv #(dissoc % :request-health) full) shown))
        (expect (= code (get-in fallback [:forms 0 :src])))
        (expect (= prose (:assistant-prose fallback)))
        (expect (not (contains? blank :assistant-prose)))
        (expect (= "raw prose" (:assistant-prose raw)))
        (expect (= health (:request-health fallback)))
        (expect (= 3 (count @reads)))
        (expect (not-any? #(contains? % :request_health) @reads))
        (expect (= 1 (count (filter #{code} @decoded))))
        (expect (= 1 (count (filter #{prose} @decoded))))
        (expect (= (zipmap (map (comp str :id) shown) shown)
                   (persistence/db-list-iterations db (map :id shown) options))))))

(defdescribe trace-prefix-reader-test
  (it "reads only matching prefix payloads and returns a full repair after a retry"
      (let [db (h/store)
            sid (h/store-session! db {})
            tid (persistence/db-store-session-turn! db {:parent-session-id sid})
            add! (fn [n]
                   (h/store-iteration! db {:session-turn-id tid :code (str "prefix step " n)
                                          :llm-routing {:trace [{:event/type :llm.routing/provider-retry
                                                                 :attempt n}]}}))
            _ (doseq [n (range 100)] (add! n))
            full (persistence/db-list-session-turn-iterations db tid)
            revision (persistence/iteration-trace-revision (mapv :id full))
            statements (atom [])
            decoded (atom [])
            decode codec/decode
            execute! jdbc/execute!
            prefix (with-redefs [jdbc/execute! (fn [ds statement & opts]
                                                 (swap! statements conj statement)
                                                 (apply execute! ds statement opts))
                                  codec/decode (fn [value & opts] (let [data (apply decode value opts)]
                                                             (when (and (string? data) (str/starts-with? data "prefix step "))
                                                               (when (empty? opts) (swap! decoded conj data)))
                                                             data))]
                     (persistence/db-read-turn-trace db tid 3 revision))]
        (expect (= {:prefix-revision revision :iterations (subvec full 0 3)} prefix))
        (expect (= ["prefix step 0" "prefix step 1" "prefix step 2"] @decoded))
        (doseq [statement @statements
                :when (str/includes? (first statement) "session_turn_iteration")]
          (let [[sql & args] statement
                plan (execute! (:datasource db) (into [(str "EXPLAIN QUERY PLAN " sql)] args))]
            (expect (some #(str/includes? (:detail %) "session_turn_state_id=?") plan))))
        (expect (= {:iterations full} (persistence/db-read-turn-trace db tid nil nil)))
        (expect (= {:iterations full :trace-revision revision}
                   (persistence/db-read-turn-trace db tid 101 revision)))
        (persistence/db-retry-session-turn! db tid {:status :running})
        (add! 100)
        (let [latest (persistence/db-list-session-turn-iterations db tid)]
          (expect (= {:iterations latest :trace-revision (persistence/iteration-trace-revision (mapv :id latest))}
                     (persistence/db-read-turn-trace db tid 1 revision)))))))
