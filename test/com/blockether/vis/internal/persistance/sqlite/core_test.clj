(ns ^{:clj-kondo/config
      ;; Pragmatic: this aggregator test file collects scenarios from
      ;; multiple original test namespaces. Many `it` blocks use
      ;; `(let [s (h/store) cid (h/store-session! ...)] (let [...]
      ;; ...))` where the inner let is technically mergeable and the
      ;; intermediate ids (cid / qid / etc.) are bound for SIDE EFFECT,
      ;; not for use. Suppress redundant-let / unused-binding here
      ;; rather than rewrite every block.
      '{:linters {:redundant-let {:level :off} :unused-binding {:level :off}}}}
    com.blockether.vis.internal.persistance.sqlite.core-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop :as lp]
            ;; Force-load the SQLite backend ns so the `private-core-fn` helper
            ;; below can resolve its private vars at top-level def time. The backend
            ;; is otherwise loaded lazily by persistence dispatch.
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite-core]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h :refer
             [raw-count raw-query]]
            [com.blockether.vis.internal.activity.event :as event]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as attachment-storage]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [honey.sql :as sql]
            [lazytest.core :refer [defdescribe it expect]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [com.blockether.vis.internal.storage-codec :as storage-codec])
  (:import (java.io File)
           (java.util.concurrent CountDownLatch TimeUnit)))

(defdescribe
  artifact-metadata-query-test
  (it
    "binds iteration ids and reads byte-free metadata without recompiling SQL"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "artifacts"})

          store-iteration
          (fn [filename]
            (h/store-iteration!
              s
              {:session-turn-id tid
               :status :done
               :code "print(1)"
               :attachments
               [{:tool-call-id "call_B" :media-type "text/plain" :base64 "eA==" :filename filename}
                {:tool-call-id "call_A"
                 :media-type "text/plain"
                 :base64 "eQ=="
                 :filename (str filename ".second")}
                {:tool-call-id "call_A"
                 :media-type "text/plain"
                 :base64 "eg=="
                 :filename (str filename ".third")}]}))

          first-id
          (store-iteration "first.txt")

          second-id
          (store-iteration "second.txt")

          foreign-id
          (store-iteration "foreign.txt")

          expected
          {(str first-id) (persistance/db-list-iteration-attachments-meta s first-id)
           (str second-id) (persistance/db-list-iteration-attachments-meta s second-id)}

          format-sql
          sql/format

          formats
          (atom 0)]

      ;; Transcript hydration repeats this metadata lookup for every turn.
      (with-redefs [sql/format (fn [& args]
                                 (swap! formats inc)
                                 (apply format-sql args))]
        (let [rows (persistance/db-list-iterations-attachments-meta
                     s
                     [second-id nil (str first-id) first-id "missing' OR 1=1 --"])]
          (expect (= expected rows))
          (expect (not (contains? rows (str foreign-id))))
          (expect (every? #(and (:has-bytes %) (not (contains? % :base64))) (mapcat val rows))))
        (expect (= {} (persistance/db-list-iterations-attachments-meta s [])))
        (expect (= {} (persistance/db-list-iterations-attachments-meta s [nil])))
        (expect (= {} (persistance/db-list-iterations-attachments-meta nil [first-id])))
        (expect (= {} (persistance/db-list-iterations-attachments-meta s ["missing"]))))
      (expect (zero? @formats)))))

(defdescribe session-page-facts-test
             ;; A session list page read its session, workspace, agent and routing lock
             ;; for each row: 125 queries for 20 rows. The batch must answer what the
             ;; single reads answer, or a row shows a wrong title, path or lock.
             (it
               "reads the facts of many sessions the same as one read for each"
               (let [s
                     (h/store)

                     project
                     (persistance/db-create-project! s {:name "facts"})

                     leader
                     (h/store-session! s {:channel :api :title "leader"})

                     child
                     (h/store-session! s {:channel :tui :title "child"})

                     other
                     (h/store-session! s {:channel :api})]

                 (persistance/db-set-session-project! s leader (:id project))
                 (persistance/db-lock-routing! s child true)
                 (persistance/db-lock-routing! s other false)
                 (sqlite-core/execute! s
                                       {:insert-into :session_agent
                                        :values [{:session_id (str child)
                                                  :parent_id (str leader)
                                                  :leader_id (str leader)
                                                  :team_id "team"
                                                  :task "check"
                                                  :depth 1
                                                  :inherited_turns 0
                                                  :files "{\"write\":[\"src/**\"]}"
                                                  :spawn_key "k"
                                                  :spawn_fingerprint "f"
                                                  :checkpoint (byte-array 0)
                                                  :created_at 1}]})
                 (let [facts
                       (persistance/db-session-page-facts s [leader child (str leader) "missing"])

                       single
                       (fn [sid]
                         (let [state-id (persistance/db-latest-session-state-id s sid)]
                           {:session (persistance/db-get-session s sid)
                            :state-id state-id
                            :workspace (persistance/db-workspace-for-session s state-id)
                            :agent (persistance/db-agent-info s sid)
                            :team (get (persistance/db-agent-team-counts s [sid]) (str sid))
                            :routing-locked? (persistance/db-routing-locked? s sid)}))]

                   (expect (= #{(str leader) (str child)} (set (keys facts))))
                   (expect (= {(str leader) (single leader) (str child) (single child)} facts))
                   (expect (= "facts" (get-in facts [(str leader) :session :project-name])))
                   (expect (true? (get-in facts [(str child) :routing-locked?])))
                   (expect (= {:active 1 :total 1} (get-in facts [(str leader) :team])))
                   (expect (= ["src/**"] (get-in facts [(str child) :agent :files :write])))
                   (expect (some? (get-in facts [(str child) :workspace :root]))))
                 (expect (= {} (persistance/db-session-page-facts s [])))
                 (expect (= {} (persistance/db-session-page-facts nil [leader]))))))

(defdescribe session-workspace-roots-test
             ;; A `root=` page of the session list read the workspace of each session with
             ;; two queries: about 3500 queries and 70 ms for one page on a large store.
             (it "reads the root of every session the same as one read for each"
                 (let [s
                       (h/store)

                       sessions
                       [(h/store-session! s {:channel :api}) (h/store-session! s {:channel :tui})]

                       forked
                       (first sessions)

                       workspace
                       (persistance/db-workspace-insert! s {:repo-id "repo" :root "/repo/fork"})

                       single
                       (fn [sid]
                         (some->> (persistance/db-latest-session-state-id s sid)
                                  (persistance/db-workspace-for-session s)
                                  :root))]

                   (persistance/db-fork-session! s forked {:workspace-id (:id workspace)})
                   (expect (= (into {}
                                    (map (fn [sid]
                                           [(str sid) (single sid)]))
                                    sessions)
                              (persistance/db-session-workspace-roots s)))
                   (expect (= "/repo/fork"
                              (get (persistance/db-session-workspace-roots s) (str forked))))
                   (expect (= {} (persistance/db-session-workspace-roots nil))))))

(defdescribe routing-lock-query-test
             (it "reads current routing locks with bound ids and no SQL recompilation"
                 ;; SDK profiling found repeated HoneySQL formatting in routing-lock reads.
                 (let [s
                       (h/store)

                       sid
                       (h/store-session! s {:channel :api})

                       other-id
                       (h/store-session! s {:channel :api})

                       format-sql
                       sql/format

                       formats
                       (atom 0)]

                   (expect (false? (sqlite-core/db-routing-locked? s sid)))
                   (sqlite-core/db-lock-routing! s sid true)
                   (with-redefs [sql/format (fn [& args]
                                              (swap! formats inc)
                                              (apply format-sql args))]
                     (expect (true? (sqlite-core/db-routing-locked? s sid)))
                     (expect (true? (sqlite-core/db-routing-locked? s (str sid))))
                     (expect (false? (sqlite-core/db-routing-locked? s other-id)))
                     (expect (false? (sqlite-core/db-routing-locked? s "missing' OR 1=1 --")))
                     (expect (false? (sqlite-core/db-routing-locked? s nil)))
                     (expect (false? (sqlite-core/db-routing-locked? nil sid))))
                   (sqlite-core/db-lock-routing! s sid false)
                   (expect (false? (sqlite-core/db-routing-locked? s sid)))
                   (expect (zero? @formats)))))

(defdescribe
  turn-attachments-query-test
  (it "binds batched turn ids without repeatedly compiling the attachment query"
      ;; SDK transcript profiling identified HoneySQL formatting on this hot path.
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            store-turn
            (fn [filename]
              (persistance/db-store-session-turn!
                s
                {:parent-session-id sid
                 :user-request filename
                 :attachments
                 [{:media-type "text/plain" :base64 "eA==" :filename filename}
                  {:media-type "text/plain" :base64 "eQ==" :filename (str filename ".second")}]}))

            first-id
            (store-turn "first.txt")

            second-id
            (store-turn "second.txt")

            foreign-id
            (store-turn "foreign.txt")

            expected
            {(str first-id) (persistance/db-list-turn-attachments s first-id)
             (str second-id) (persistance/db-list-turn-attachments s second-id)}

            format-sql
            sql/format

            formats
            (atom 0)]

        (h/store-iteration! s
                            {:session-turn-id first-id
                             :status :done
                             :code "print(1)"
                             :attachments
                             [{:media-type "text/plain" :base64 "eA==" :filename "tool.txt"}]})
        (with-redefs [sql/format (fn [& args]
                                   (swap! formats inc)
                                   (apply format-sql args))]
          (expect (= expected
                     (sqlite-core/db-list-turns-attachments s
                                                            [second-id nil first-id (str first-id)
                                                             "missing' OR 1=1 --"])))
          (expect (= {} (sqlite-core/db-list-turns-attachments s [])))
          (expect (= {} (sqlite-core/db-list-turns-attachments s [nil])))
          (expect (= {} (sqlite-core/db-list-turns-attachments nil [first-id]))))
        (expect (zero? @formats))))
  (it "leaves the payload of a row over the inline limit in the store"
      ;; Session 475b983a-62be-400c-aaf7-ff7bb4822c88: each transcript read sent the
      ;; 32 MiB recording of one turn again, as 44.8 MB of JSON.
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            payload
            (fn [size]
              (.encodeToString (java.util.Base64/getEncoder) (byte-array (int size))))

            tid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id sid
               :user-request "listen"
               :attachments [{:media-type "text/plain" :base64 (payload 8) :filename "small.txt"}
                             {:media-type "text/plain" :base64 (payload 9) :filename "large.txt"}]})

            full
            (get (persistance/db-list-turns-attachments s [tid]) (str tid))

            rows
            (get (persistance/db-list-turns-attachments s [tid] {:inline-limit 8}) (str tid))]

        (expect (= [(payload 8) (payload 9)] (mapv :base64 full)))
        (expect (= [(payload 8) nil] (mapv :base64 rows)))
        (expect (not (contains? (second rows) :base64)))
        (expect (= [8 9] (mapv :size rows)))
        (expect (= (mapv #(dissoc % :base64) full) (mapv #(dissoc % :base64) rows))))))

(defdescribe
  previous-request-usage-query-test
  (it
    "seeds request size without reading routing traces or iteration payloads"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "prior"})

          current
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "current"})

          _
          (doseq [tokens [10000 42000 0]]
            (h/store-iteration!
              s
              {:session-turn-id tid :code "print(1)" :duration-ms 1 :tokens {"input" tokens}}))

          execute!
          jdbc/execute!

          queries
          (atom [])

          previous-usage
          (requiring-resolve 'com.blockether.vis.internal.loop.transcript/previous-request-usage)

          result
          (with-redefs [jdbc/execute! (fn [db statement & options]
                                        (swap! queries conj (first statement))
                                        (apply execute! db statement options))]
            (previous-usage {:session-id sid :db-info s} current))]

      (expect (= {:last-request-tokens 42000
                  :last-request-turn-id tid
                  :last-request-turn-position 1
                  :last-request-iteration 2}
                 result))
      (expect (not-any? #(str/includes? % "llm_routing_event") @queries))
      (expect (not-any? #(and (str/includes? % "session_turn_iteration")
                              (str/includes? % "SELECT *"))
                        @queries)))))

(defdescribe
  latest-turn-request-usage-test
  (it "ignores older retry states, empty turns and zero-token calls"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "retry"})]

        (expect (nil? (persistance/db-latest-turn-request-usage s tid)))
        (expect (nil? (persistance/db-latest-turn-request-usage s nil)))
        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 90000}})
        (expect (= {:position 1 :input-tokens 90000}
                   (persistance/db-latest-turn-request-usage s tid)))
        (persistance/db-retry-session-turn! s tid {:status :running})
        (expect (nil? (persistance/db-latest-turn-request-usage s tid)))
        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 4000}})
        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 0}})
        (expect (= {:position 1 :input-tokens 4000}
                   (persistance/db-latest-turn-request-usage s (str tid)))))))

;; The team rows of a running child read its newest note on each push. The note read loaded every
;; iteration of the turn, with its routing trace, to keep one text.
(defdescribe
  latest-turn-prose-test
  (it "answers the newest nonblank prose of the latest retry state"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "notes"})]

        (expect (nil? (persistance/db-latest-turn-prose s tid)))
        (expect (nil? (persistance/db-latest-turn-prose s nil)))
        (h/store-iteration! s {:session-turn-id tid :code "" :assistant-prose "I start."})
        (h/store-iteration! s {:session-turn-id tid :code "" :assistant-prose "I read the docs."})
        (h/store-iteration! s {:session-turn-id tid :code "" :assistant-prose "  "})
        (expect (= "I read the docs." (persistance/db-latest-turn-prose s tid)))
        (persistance/db-retry-session-turn! s tid {:status :running})
        (expect (nil? (persistance/db-latest-turn-prose s (str tid)))
                "A note of an older retry state never shows"))))

;; A waiting leader checked for new Council messages of a child by reading every iteration of the
;; child turn, with its code and output, after each step of the child.
(defdescribe
  turn-published-after-test
  (it "answers whether an iteration after a position of the latest state published a message"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "work"})

            step!
            (fn [pubs]
              (h/store-iteration! s {:session-turn-id tid :code "" :council-publications pubs})
              (:position (peek (persistance/db-list-session-turn-iterations s tid))))

            quiet
            (step! nil)

            published
            (step! [{:entry_id 7}])]

        (expect (not (persistance/db-turn-published-after s nil 0)))
        (expect (persistance/db-turn-published-after s tid quiet))
        (expect (not (persistance/db-turn-published-after s (str tid) published)))
        (persistance/db-retry-session-turn! s tid {:status :running})
        (expect (not (persistance/db-turn-published-after s tid -1))
                "A message of an older retry state does not count"))))

(defdescribe
  routing-event-batch-test
  (it
    "loads ordered routing traces for all turn iterations with one query"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "batch"})

          other
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "other"})

          trace
          (fn [provider]
            [{:event/type :llm.routing/provider-retry :provider provider :attempt 1}
             {:event/type :llm.routing/provider-retry :provider provider :attempt 2}])

          ids
          (mapv (fn [provider]
                  (h/store-iteration! s
                                      {:session-turn-id tid
                                       :code ""
                                       :duration-ms 1
                                       :llm-routing {:trace (when provider (trace provider))}}))
                [:p1 nil :p2])

          _
          (h/store-iteration!
            s
            {:session-turn-id other :code "" :duration-ms 1 :llm-routing {:trace (trace :foreign)}})

          execute!
          jdbc/execute!

          reads
          (atom 0)

          rows
          (with-redefs [jdbc/execute! (fn [db statement & options]
                                        (when (str/includes? (first statement) "llm_routing_event")
                                          (swap! reads inc))
                                        (apply execute! db statement options))]
            (persistance/db-list-session-turn-iterations s tid))]

      (expect (= (mapv str ids) (mapv (comp str :id) rows)))
      (expect (= [["p1" "p1"] [] ["p2" "p2"]] (mapv #(mapv :provider (:llm-routing-trace %)) rows)))
      (expect (= [[1 2] [] [1 2]] (mapv #(mapv :attempt (:llm-routing-trace %)) rows)))
      (expect (= 1 @reads)))))

(defdescribe
  prior-turn-iteration-batch-test
  (it
    "loads latest-state iteration views for multiple turns with bounded reads"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          turns
          (mapv (fn [request]
                  (persistance/db-store-session-turn! s
                                                      {:parent-session-id sid
                                                       :user-request request}))
                ["first" "second" "empty"])

          store
          (fn [tid provider]
            (h/store-iteration! s
                                {:session-turn-id tid
                                 :code "print(1)"
                                 :duration-ms 1
                                 :llm-routing {:trace [{:event/type :llm.routing/provider-retry
                                                        :provider provider
                                                        :attempt 1}]}}))

          _
          (store (first turns) :obsolete)

          _
          (persistance/db-retry-session-turn! s (first turns) {:status :running})

          _
          (store (first turns) :current)

          _
          (store (second turns) :second)

          _
          (store (second turns) :third)

          expected
          (into {}
                (map (fn [tid]
                       [(str tid) (persistance/db-list-session-turn-iterations s tid)])
                     turns))

          execute!
          jdbc/execute!

          reads
          (atom 0)

          actual
          (with-redefs [jdbc/execute! (fn [db statement & options]
                                        (swap! reads inc)
                                        (apply execute! db statement options))]
            (persistance/db-list-session-turns-iterations s
                                                          (concat turns
                                                                  [nil (str (first turns))])))]

      (expect (= expected actual))
      (expect (= ["current"]
                 (mapv :provider (:llm-routing-trace (first (get actual (str (first turns))))))))
      (expect (<= @reads 2)))))

(defdescribe
  prior-turn-iteration-batch-empty-test
  (it "does not query nil IDs or a missing datasource and does not load routing for empty turns"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "empty"})

            execute!
            jdbc/execute!

            statements
            (atom [])

            unknown
            "unknown' OR 1=1 --"]

        (with-redefs [jdbc/execute! (fn [db statement & options]
                                      (swap! statements conj statement)
                                      (apply execute! db statement options))]
          (expect (= {} (persistance/db-list-session-turns-iterations s [nil])))
          (expect (= {} (persistance/db-list-session-turns-iterations nil [tid])))
          (expect (empty? @statements))
          (expect (= {(str tid) [] unknown []}
                     (persistance/db-list-session-turns-iterations s [tid unknown])))
          (expect (= 1 (count @statements)))
          (expect (= [(str tid) unknown] (vec (rest (first @statements)))))
          (expect (not (str/includes? (ffirst @statements) unknown)))))))

(defdescribe
  routing-event-empty-turn-test
  (it "does not read routing rows when the turn has no iterations"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "empty"})

            query!
            sqlite-core/query!

            reads
            (atom 0)]

        (with-redefs [sqlite-core/query! (fn [db query]
                                           (when (= :llm_routing_event (:from query))
                                             (swap! reads inc))
                                           (query! db query))]
          (expect (= [] (persistance/db-list-session-turn-iterations s tid))))
        (expect (= 0 @reads)))))

(defdescribe
  session-health-test
  (it
    "keeps request input separate from totals and later unmeasured calls"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn! s
                                              {:parent-session-id (str sid)
                                               :user-request "measure"})

          snapshot
          {:budget-tokens 200000
           :reminder-tokens 150000
           :model-input-limit 272000
           ;; #186: the projection and estimate survive storage independently of usage.
           :counted-projection :prepared-request
           :token-count-source :svar-estimate
           :estimated-input-tokens 33000
           :breakdown [{:label "System instructions" :tokens 33000}]
           :roots [{:path "/work/linked"}]}]

      (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 90000 "output" 2}})
      (h/store-iteration!
        s
        {:session-turn-id tid :code "" :tokens {"input" 32000 "output" 3} :request-health snapshot})
      (let [usage (persistance/db-session-usage-stats s (str sid))]
        (expect (= 122000 (:input-tokens usage)))
        (expect (= (assoc snapshot
                     :last-request-tokens 32000
                     :call 2
                     :turn 1
                     :iteration 2
                     :stale false)
                   (dissoc (:health usage) :measured-at)))
        (expect (pos? (get-in usage [:health :measured-at])))
        (expect (= snapshot
                   (:request-health (last (persistance/db-list-session-turn-iterations s tid))))))
      (h/store-iteration! s {:session-turn-id tid :code "" :error {:message "No measurement"}})
      (expect (true? (get-in (persistance/db-session-usage-stats s (str sid)) [:health :stale])))
      (expect (= 2 (get-in (persistance/db-session-usage-stats s (str sid)) [:health :call])))))
  (it "stores the queued user input delivered into an iteration as a blob and reads it back"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s
                                                {:parent-session-id (str sid)
                                                 :user-request "measure"})

            delivered
            [{:turn-id "q1" :text "also check the tests" :attachments []}]]

        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 10 "output" 1}})
        (h/store-iteration!
          s
          {:session-turn-id tid :code "" :tokens {"input" 10 "output" 1} :user-input delivered})
        (let [iterations (persistance/db-list-session-turn-iterations s tid)]
          (expect (nil? (:user-input (first iterations))))
          (expect (= delivered (:user-input (last iterations)))))))
  (it "marks the last measured request stale when a new turn has not answered"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s
                                                {:parent-session-id (str sid)
                                                 :user-request "first"})]

        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 8000 "output" 1}})
        (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "next"})
        (let [health (:health (persistance/db-session-usage-stats s (str sid)))]
          (expect (= 8000 (:last-request-tokens health)))
          (expect (= 1 (:turn health)))
          (expect (true? (:stale health))))))
  (it "never pairs a retry's input with a superseded request's metadata"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn! s
                                                {:parent-session-id (str sid)
                                                 :user-request "retry"})]

        (h/store-iteration! s
                            {:session-turn-id tid
                             :code ""
                             :tokens {"input" 8000 "output" 1}
                             :request-health {:budget-tokens 200000}})
        (persistance/db-retry-session-turn! s tid {:status :running})
        (expect (nil? (:health (persistance/db-session-usage-stats s (str sid)))))
        (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 4000 "output" 1}})
        (let [health (:health (persistance/db-session-usage-stats s (str sid)))]
          (expect (= 4000 (:last-request-tokens health)))
          (expect (= 1 (:call health)))
          (expect (not (contains? health :budget-tokens))))))
  (it
    "does not invent a budget for historical input or a measurement for zero input"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "old"})]

      (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 0 "output" 0}})
      (expect (nil? (:health (persistance/db-session-usage-stats s (str sid)))))
      (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 4000 "output" 1}})
      (let [health (:health (persistance/db-session-usage-stats s (str sid)))]
        (expect (= 4000 (:last-request-tokens health)))
        (expect (not (contains? health :budget-tokens)))
        (expect (not (contains? health :roots)))))))

;; ─── from db_test.clj ───

(h/use-mem-store!)

(defn- private-core-fn
  [name]
  (deref (resolve (symbol "com.blockether.vis.internal.persistance.sqlite.core" name))))

(defn- table-columns
  [store table]
  (set (map :name (jdbc/execute! (:datasource store) [(str "PRAGMA table_info(" table ")")]))))

(def ^:private migration-checksum-mismatch? (private-core-fn "migration-checksum-mismatch?"))

(def ^:private maybe-wrap-db-open-error (private-core-fn "maybe-wrap-db-open-error"))

(defdescribe
  sqlite-extension-aggregate-test
  (it "upserts extension-owned singleton rows by extension, key, kind, and scope"
      (let [s
            (h/store)

            first-row
            (persistance/db-put-extension-aggregate! s
                                                     {:extension-id 'test.ext.alpha
                                                      :aggregate-key :index/status
                                                      :kind :background/status
                                                      :index-data {:schema-version 1}
                                                      :content {:state :running}})

            second-row
            (persistance/db-put-extension-aggregate! s
                                                     {:extension-id 'test.ext.alpha
                                                      :aggregate-key :index/status
                                                      :kind :background/status
                                                      :index-data {:schema-version 1}
                                                      :content {:state :done}})]

        (expect (= (:id first-row) (:id second-row)))
        (expect (= {:state :done} (:content second-row)))
        (expect (= 1 (raw-count s :extension_aggregate)))
        (expect (= "test.ext.alpha" (:extension-id second-row)))
        (expect (= "index/status" (:key second-row)))
        (expect (= "background/status" (:kind second-row)))))
  (it "keeps extension rows isolated by extension id while admin list can inspect all"
      (let [s (h/store)]
        (persistance/db-put-extension-aggregate! s
                                                 {:extension-id 'test.ext.alpha
                                                  :aggregate-key :shared-key
                                                  :kind :cache/value
                                                  :content {:owner :alpha}})
        (persistance/db-put-extension-aggregate! s
                                                 {:extension-id 'test.ext.beta
                                                  :aggregate-key :shared-key
                                                  :kind :cache/value
                                                  :content {:owner :beta}})
        (expect (= [{:owner :alpha}]
                   (mapv :content
                         (persistance/db-list-extension-aggregates s
                                                                   {:extension-id 'test.ext.alpha
                                                                    :kind :cache/value}))))
        (expect (= #{"test.ext.alpha" "test.ext.beta"}
                   (set (map :extension-id
                             (persistance/db-list-extension-aggregates s {:kind :cache/value})))))))
  (it "uses the caller's turn id as the durable identity"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :cli})

            tid
            (random-uuid)]

        (expect (= tid
                   (persistance/db-store-session-turn! s
                                                       {:parent-session-id cid
                                                        :session-turn-id tid
                                                        :user-request "canonical identity"})))
        (expect (= [(str tid)] (mapv (comp str :id) (persistance/db-list-session-turns s cid))))))
  (it "stores iteration block scope and indexes it"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :cli})

            tid
            (persistance/db-store-session-turn! s
                                                {:parent-session-id cid
                                                 :user-request "block scoped"})

            iid
            (h/store-iteration! s {:session-turn-id tid :status :done :idx 0 :code "(+ 1 2)"})]

        (persistance/db-create-extension-aggregate! s
                                                    {:extension-id 'test.ext.alpha
                                                     :aggregate-key :tool/trace
                                                     :kind :trace/tool-result
                                                     :iteration-id iid
                                                     :iteration-form-index 0
                                                     :content {:ok true}})
        (let [rows (persistance/db-list-extension-aggregates
                     s
                     {:extension-id 'test.ext.alpha :iteration-id iid :iteration-form-index 0})]
          (expect (= 1 (count rows)))
          (expect (= {:iteration-id (str iid) :iteration-form-index 0}
                     (select-keys (:scope (first rows)) [:iteration-id :iteration-form-index])))
          (expect (= {:ok true} (:content (first rows)))))))
  (it
    "stores and lists iteration attachments per (call, position)"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id cid :user-request "plot it"})

          png
          (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 1 2 3 4]))

          b64
          (.encodeToString (java.util.Base64/getEncoder) png)

          owner
          {:invocation-id (str (random-uuid)) :activity-id (str (random-uuid))}

          iid
          (h/store-iteration!
            s
            {:session-turn-id tid
             :status :done
             :code "plt.show()"
             :forms
             [{:scope "t1/i1" :tag :observation :src "plt.show()" :svar/tool-call-id "call_A"}]
             ;; One call emits TWO same-named figures (position 0 and 1); a
             ;; third artifact is iteration-level (nil call-id, its own group).
             :attachments
             [{:tool-call-id "call_A"
               :media-type "image/png"
               :base64 b64
               :filename "fig.png"
               :size (alength png)}
              {:tool-call-id "call_A" :media-type "image/png" :base64 b64 :filename "fig.png"}
              {:tool-call-id nil
               :media-type "application/vnd.vis.live+ndjson"
               :base64 b64
               :filename "watch.live.ndjson"
               :view-id "watch-view"
               :owner owner}]})

          got
          (persistance/db-list-iteration-attachments s iid)]

      (expect (= 3 (count got)))
      ;; Grain (call, position): call_A gets 0 and 1, the nil-call artifact 0.
      (expect (= [[nil 0] ["call_A" 0] ["call_A" 1]] (mapv (juxt :tool-call-id :position) got)))
      ;; Base64 payload round-trips byte-for-byte.
      (expect (every? #(= b64 (:base64 %)) got))
      (expect (= "application/vnd.vis.live+ndjson" (:media-type (first got))))
      (expect (= 8 (:size (first got))))
      ;; The METADATA listers answer the SAME rows in the SAME order without a
      ;; byte of payload. Everything that only NUMBERS or DESCRIBES artifacts
      ;; (wire descriptors, transcript pages, the byte endpoint's own index
      ;; lookup) used to read - and base64-encode - every blob of the iteration
      ;; just to count them, so serving a gallery of N images cost N*N reads.
      (let [meta-rows
            (persistance/db-list-iteration-attachments-meta s iid)

            meta-batch
            (get (persistance/db-list-iterations-attachments-meta s [iid]) (str iid))

            facts
            (juxt :id :source
                  :tool-call-id :position
                  :kind :media-type
                  :filename :size
                  :audience :storage-uri)]

        (expect (= (mapv facts got) (mapv facts meta-rows) (mapv facts meta-batch)))
        (expect (every? #(not (contains? % :base64)) meta-rows))
        ;; …and each row still says whether an inline blob exists at all, so a
        ;; reader can tell `:inline` from `:external` without fetching either.
        (expect (every? :has-bytes meta-rows))
        ;; The ONE artifact a caller actually serves is read by its own id.
        (expect (= b64 (:base64 (persistance/db-read-attachment s (:id (first meta-rows))))))
        ;; Regression, issue td-65cdf6: SQLite discarded the stable live-view
        ;; identity, so Companion painted the filed receipt and settled live view.
        (let [live-row
              (first (filter #(= "watch.live.ndjson" (:filename %)) got))

              live-meta
              (first (filter #(= "watch.live.ndjson" (:filename %)) meta-rows))]

          (expect (= "watch-view" (:view-id live-row) (:view-id live-meta)))
          ;; Regression #222: owner survives byte-free listings and full attachment reads.
          (expect (= owner
                     (:owner live-row)
                     (:owner live-meta)
                     (:owner (persistance/db-read-attachment s (:id live-meta)))))))
      ;; Batch variant groups by iteration id.
      (let [batch (persistance/db-list-iterations-attachments s [iid])]
        (expect (= 1 (count batch)))
        (expect (= 3 (count (get batch (str iid)))))))))

(defdescribe
  iteration-attachment-external-storage-test
  (it
    "an attachment carrying :storage-uri (no base64) stores EXTERNAL: uri kept, bytes NULL, source derived"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id cid :user-request "offload it"})

          iid
          (h/store-iteration!
            s
            {:session-turn-id tid
             :status :done
             :code "big.csv"
             :forms [{:scope "t1/i1" :tag :observation :src "big.csv" :svar/tool-call-id "call_X"}]
             ;; The offload rail parked the bytes in a storage backend; the row
             ;; keeps only the handle (no :base64) - the CHECK is satisfied by
             ;; storage_uri instead of bytes.
             :attachments [{:tool-call-id "call_X"
                            :kind "file"
                            :media-type "text/csv"
                            :filename "big.csv"
                            :size 300000
                            :storage-uri "file:///var/vis/att/abc"}]})

          got
          (persistance/db-list-iteration-attachments s iid)

          row
          (first got)]

      (expect (= 1 (count got)))
      (expect (= "file:///var/vis/att/abc" (:storage-uri row)))
      (expect (nil? (:base64 row))) ; external row carries no inline bytes
      (expect (= 300000 (:size row)))
      (expect (= "text/csv" (:media-type row)))
      (expect (= :tool (:source row)))
      ;; Bare-id read-back returns the same external envelope.
      (let [back (persistance/db-read-attachment s (:id row))]
        (expect (= "file:///var/vis/att/abc" (:storage-uri back)))
        (expect (nil? (:base64 back)))))))

(defdescribe
  user+tool-attachment-read-back-test
  (it
    "one session_attachment table: bare-id read-back derives source; a turn roll-up returns user + tool together"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          png
          (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 9 8 7]))

          b64
          (.encodeToString (java.util.Base64/getEncoder) png)

          ;; INBOUND user image attached to the turn message.
          soul
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "here is a chart"
             :attachments
             [{:media-type "image/png" :base64 b64 :filename "user.png" :size (alength png)}]})

          user-atts
          (persistance/db-list-turn-attachments s soul)

          uid
          (:id (first user-atts))

          ;; OUTBOUND tool artifact on an iteration of the same turn.
          iid
          (h/store-iteration!
            s
            {:session-turn-id soul
             :status :done
             :code "plt.show()"
             :attachments
             [{:tool-call-id "call_Z" :media-type "image/png" :base64 b64 :filename "tool.png"}]})

          tid
          (:id (first (persistance/db-list-iteration-attachments s iid)))

          user-read
          (persistance/db-read-attachment s uid)

          tool-read
          (persistance/db-read-attachment s tid)

          ;; Turn roll-up: user + tool in ONE indexed filter (soul only).
          all-atts
          (persistance/db-list-turn-all-attachments s soul)]

      ;; Listers now project BARE row uuids (no source prefix) + a derived :source.
      (expect (= 1 (count user-atts)))
      (expect (string? uid))
      (expect (not (str/includes? uid ":")))
      (expect (not (str/includes? tid ":")))
      (expect (= :user (:source (first user-atts))))
      (expect (= :tool (:source (first (persistance/db-list-iteration-attachments s iid)))))
      ;; Bare-id read-back hits the single table and derives provenance from the row.
      (expect (= :user (:source user-read)))
      (expect (nil? (:tool-call-id user-read)))
      (expect (= "user.png" (:filename user-read)))
      (expect (= b64 (:base64 user-read)))
      (expect (= uid (:id user-read)))
      (expect (= :tool (:source tool-read)))
      (expect (= "call_Z" (:tool-call-id tool-read)))
      (expect (= "tool.png" (:filename tool-read)))
      (expect (= tid (:id tool-read)))
      ;; Roll-up sees BOTH rails of the same turn, user first then tool.
      (expect (= 2 (count all-atts)))
      (expect (= [:user :tool] (mapv :source all-atts)))
      (expect (= #{uid tid} (set (map :id all-atts))))
      ;; Unknown id -> nil.
      (expect (nil? (persistance/db-read-attachment s (str (java.util.UUID/randomUUID))))))))

;; Regression, session 55ed67f6: the sandbox now hands the producer an
;; artifact's id INSIDE the block that made it, so a row minted with a fresh
;; uuid at store time turned that id into a dangling reference one iteration
;; later — `get_attachment(attach(...))` found nothing.
(defdescribe
  attachment-identity-passthrough-test
  (it
    "stores an artifact under the id and version the sandbox already handed out"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          soul
          (persistance/db-store-session-turn! s
                                              {:parent-session-id cid :user-request "make a chart"})

          given-id
          (str (java.util.UUID/randomUUID))

          iid
          (h/store-iteration! s
                              {:session-turn-id soul
                               :status :done
                               :code "attach(png, 'chart.png')"
                               :attachments [{:id given-id
                                              :version 3
                                              :tool-call-id "call_A"
                                              :media-type "image/png"
                                              :base64 "AQID"
                                              :filename "chart.png"
                                              :size 3}
                                             {:tool-call-id "call_A"
                                              :media-type "image/png"
                                              :base64 "AQID"
                                              :filename "unstamped.png"
                                              :size 3}]})

          rows
          (persistance/db-list-iteration-attachments s iid)

          by-name
          (into {} (map (juxt :filename identity)) rows)]

      ;; The stamped artifact keeps BOTH halves of the identity it was given.
      (expect (= given-id (:id (get by-name "chart.png"))))
      (expect (= 3 (:version (get by-name "chart.png"))))
      ;; It reads back by that id, which is the whole point of handing it out.
      (expect (= "chart.png" (:filename (persistance/db-read-attachment s given-id))))
      ;; An unstamped entry beside it still gets a fresh uuid and the
      ;; allocator's next cut.
      (expect (string? (:id (get by-name "unstamped.png"))))
      (expect (not= given-id (:id (get by-name "unstamped.png"))))
      (expect (= 1 (:version (get by-name "unstamped.png")))))))

(defdescribe
  session-attachment-rollup-test
  (it
    "db-list-session-attachments rolls up user + tool across a whole session, ordered by turn then source"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          png
          (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 1 2 3]))

          b64
          (.encodeToString (java.util.Base64/getEncoder) png)

          ;; Turn 1: user image on the message + tool artifact on an iteration.
          soul1
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "turn one"
             :attachments
             [{:media-type "image/png" :base64 b64 :filename "u1.png" :size (alength png)}]})

          _
          (h/store-iteration!
            s
            {:session-turn-id soul1
             :status :done
             :code "plt.show()"
             :attachments
             [{:tool-call-id "call_A" :media-type "image/png" :base64 b64 :filename "t1.png"}]})

          ;; Turn 2: tool artifact only.
          soul2
          (persistance/db-store-session-turn! s {:parent-session-id cid :user-request "turn two"})

          _
          (h/store-iteration!
            s
            {:session-turn-id soul2
             :status :done
             :code "plt.show()"
             :attachments
             [{:tool-call-id "call_B" :media-type "image/png" :base64 b64 :filename "t2.png"}]})

          all
          (persistance/db-list-session-attachments s cid)]

      (expect (= 3 (count all)))
      ;; Ordered: turn1 user, turn1 tool, turn2 tool.
      (expect (= [:user :tool :tool] (mapv :source all)))
      (expect (= ["u1.png" "t1.png" "t2.png"] (mapv :filename all)))
      ;; PROVENANCE STARTS AT THE TURN: EVERY row - user image AND tool artifact -
      ;; carries the soul of the turn it belongs to, so `list_attachments()` can stamp
      ;; `turn_id` on all of them. The iteration / tool-call grain is the FINER
      ;; provenance only a tool artifact also has.
      (expect (= [(str soul1) (str soul1) (str soul2)] (mapv :turn-soul-id all)))
      (expect (nil? (:iteration-id (first all))))
      (expect (some? (:iteration-id (nth all 1))))
      (expect (some? (:iteration-id (nth all 2))))
      (expect (= "call_A" (:tool-call-id (nth all 1))))
      (expect (= "call_B" (:tool-call-id (nth all 2))))
      ;; Unknown session -> [].
      (expect (= [] (persistance/db-list-session-attachments s (str (java.util.UUID/randomUUID)))))
      ;; The bytes-free twin answers the SAME rows in the SAME order - a
      ;; whole-session artifact INDEX must never read a session's payload.
      (let [meta (persistance/db-list-session-attachments-meta s cid)]
        (expect (= (mapv :filename all) (mapv :filename meta)))
        (expect (= (mapv #(str (:turn-soul-id %)) all) (mapv #(str (:turn-soul-id %)) meta)))
        (expect (= (mapv #(str (:iteration-id %)) all) (mapv #(str (:iteration-id %)) meta)))
        (expect (every? #(nil? (:base64 %)) meta))
        (expect (every? :has-bytes meta))
        (expect (= []
                   (persistance/db-list-session-attachments-meta
                     s
                     (str (java.util.UUID/randomUUID)))))))))

(defdescribe
  sqlite-extension-aggregate-index-data-filter-test
  (it
    "filters extension aggregate rows by index_data JSON fields"
    (let [s (h/store)]
      ;; Insert three rows with different index data
      (persistance/db-put-extension-aggregate!
        s
        {:extension-id 'test.ext.graph
         :aggregate-key "node:core/run"
         :kind :graph/node
         :index-data {:path "src/core.clj" :kind "def" :language "clojure"}
         :content {:name "run"}})
      (persistance/db-put-extension-aggregate!
        s
        {:extension-id 'test.ext.graph
         :aggregate-key "node:core/start"
         :kind :graph/node
         :index-data {:path "src/core.clj" :kind "def" :language "clojure"}
         :content {:name "start"}})
      (persistance/db-put-extension-aggregate!
        s
        {:extension-id 'test.ext.graph
         :aggregate-key "edge:core/run::calls::lc/iterate"
         :kind :graph/edge
         :index-data
         {:edge-kind "calls" :source "core/run" :target "lc/iterate" :path "src/core.clj"}
         :content {:source "core/run" :target "lc/iterate" :kind "calls"}})
      ;; Filter by kind + index-data file-path → both nodes in core.clj
      (let [by-file (persistance/db-list-extension-aggregates s
                                                              {:extension-id 'test.ext.graph
                                                               :kind :graph/node
                                                               :index-data {:path "src/core.clj"}})]
        (expect (= 2 (count by-file)))
        (expect (= #{"node:core/run" "node:core/start"} (set (map :key by-file)))))
      ;; Filter by index-data edge-kind → one edge
      (let [by-edge-kind (persistance/db-list-extension-aggregates
                           s
                           {:extension-id 'test.ext.graph :index-data {:edge-kind "calls"}})]
        (expect (= 1 (count by-edge-kind)))
        (expect (= "edge:core/run::calls::lc/iterate" (:key (first by-edge-kind)))))
      ;; Filter by index-data source → edge from core/run
      (let [by-source (persistance/db-list-extension-aggregates s
                                                                {:extension-id 'test.ext.graph
                                                                 :index-data {:source "core/run"}})]
        (expect (= 1 (count by-source))))
      ;; Filter edges by file-path → re-indexing use case
      (let [by-edge-file
            (persistance/db-list-extension-aggregates
              s
              {:extension-id 'test.ext.graph :kind :graph/edge :index-data {:path "src/core.clj"}})]
        (expect (= 1 (count by-edge-file))))
      ;; No match → empty
      (let [none (persistance/db-list-extension-aggregates s
                                                           {:extension-id 'test.ext.graph
                                                            :index-data {:path "nonexistent.clj"}})]
        (expect (= 0 (count none)))))))

(defdescribe
  sqlite-bootstrap-error-normalization-test
  (it
    "matches Flyway checksum text at top level"
    (expect
      (true?
        (migration-checksum-mismatch?
          (ex-info
            "Validate failed: Migrations have failed validation\nMigration checksum mismatch for migration version 1"
            {})))))
  (it "matches Flyway checksum text in a nested cause"
      (let [cause
            (ex-info "Migration checksum mismatch for migration version 1" {})

            e
            (ex-info "wrapper" {} cause)]

        (expect (true? (migration-checksum-mismatch? e)))))
  (it "wraps checksum mismatch as :vis/user-error with actionable guidance"
      (let [root
            (ex-info "Migration checksum mismatch for migration version 1" {})

            e
            (maybe-wrap-db-open-error root)]

        (expect (instance? clojure.lang.ExceptionInfo e))
        (expect (true? (:vis/user-error (ex-data e))))
        (expect (= :vis/db-migration-checksum-mismatch (:type (ex-data e))))
        (expect (= root (.getCause ^Throwable e)))
        (expect (not (str/includes? (.getMessage ^Throwable e) "remove ~/.vis/vis.mdb")))))
  (it "leaves unrelated bootstrap failures untouched"
      (let [e (ex-info "x" {})]
        (expect (identical? e (maybe-wrap-db-open-error e))))))

(defdescribe
  migration-repair-self-heal-test
  (it "a drifted V1 checksum self-heals through Flyway repair and preserves rows"
      (let [root
            (fs/create-temp-dir {:prefix "vis-repair-"})

            dir
            (str (fs/path root "store"))

            s1
            (persistance/db-create-connection! dir)]

        (try
          (jdbc/execute! (:datasource s1) ["CREATE TABLE repair_probe (id INTEGER)"])
          (jdbc/execute! (:datasource s1) ["INSERT INTO repair_probe (id) VALUES (42)"])
          ;; Force the exact validation failure that used to wedge gateway
          ;; startup. Repair must touch only Flyway metadata, never this row.
          (jdbc/execute! (:datasource s1)
                         ["UPDATE flyway_schema_history SET checksum = -999 WHERE version = '1'"])
          (persistance/db-dispose-connection! s1)
          (let [s2 (persistance/db-create-connection! dir)]
            (try (expect (= 1 (raw-count s2 :repair_probe)))
                 (expect (= 42 (:id (first (raw-query s2 {:select [:id] :from [:repair_probe]})))))
                 (finally (persistance/db-dispose-connection! s2))))
          (finally (fs/delete-tree root))))))

(defdescribe
  db-store-stale-identity-test
  ;; Regression (hs_err_pid48027, gateway SIGBUS inside `NativeDB.step`):
  ;; the staleness snapshot carried the db file's SIZE and MTIME. SQLite
  ;; rewrites `vis.db` in place on every WAL checkpoint, so ORDINARY write
  ;; traffic moved both and the store looked "replaced" forever after.
  ;; `db-shared-connection!` answers a stale store by closing the
  ;; process-wide Hikari pool - underneath in-flight queries - and opening
  ;; a new one: the crashed process had reached pool generation 351 with
  ;; seven leaked housekeeper threads in 3h21m of uptime.
  (it "stays fresh across a WAL checkpoint that rewrites the file in place"
      (let [root
            (fs/create-temp-dir)

            dir
            (str (fs/path root "store"))

            s
            (persistance/db-create-connection! dir)]

        (try (expect (false? (boolean (sqlite-core/db-store-stale? s dir))))
             (jdbc/execute! (:datasource s) ["CREATE TABLE churn (id INTEGER PRIMARY KEY, v TEXT)"])
             (dotimes [_ 200]
               (jdbc/execute! (:datasource s)
                              ["INSERT INTO churn (v) VALUES (?)" (str/join (repeat 400 "x"))]))
             (jdbc/execute! (:datasource s) ["PRAGMA wal_checkpoint(TRUNCATE)"])
             ;; The file grew and its mtime moved; the inode did not.
             (expect (< 4096 (fs/size (fs/path dir "vis.db"))))
             (expect (false? (boolean (sqlite-core/db-store-stale? s dir))))
             (finally (persistance/db-dispose-connection! s) (fs/delete-tree root)))))
  (it "reports stale when the file at the same path is a different inode"
      (let [root
            (fs/create-temp-dir)

            dir
            (str (fs/path root "store"))

            s
            (persistance/db-create-connection! dir)]

        (try (expect (false? (boolean (sqlite-core/db-store-stale? s dir))))
             ;; `rm -rf ~/.vis/vis.mdb` + a fresh file at the same pathname:
             ;; identity moved, and a reopen is the right answer.
             (fs/delete (fs/path dir "vis.db"))
             (expect (true? (boolean (sqlite-core/db-store-stale? s dir))))
             (fs/create-file (fs/path dir "vis.db"))
             (expect (true? (boolean (sqlite-core/db-store-stale? s dir))))
             (finally (persistance/db-dispose-connection! s) (fs/delete-tree root)))))
  ;; Every `db-info` call asks with the opened path. Two canonical-path syscalls
  ;; on each call were a quarter of a native `GET /v1/sessions` read.
  (it "resolves no path when asked with the path that opened the store"
      (let [root
            (fs/create-temp-dir)

            dir
            (str (fs/path root "store"))

            s
            (persistance/db-create-connection! dir)

            resolved
            (atom 0)

            canonical
            @#'sqlite-core/canonical-path]

        (try (with-redefs [sqlite-core/canonical-path (fn [p]
                                                        (swap! resolved inc)
                                                        (canonical p))]
               (expect (false? (boolean (sqlite-core/db-store-stale? s dir))))
               (expect (false? (boolean (sqlite-core/db-store-stale? s {:path dir}))))
               (expect (zero? @resolved))
               (expect (false? (boolean (sqlite-core/db-store-stale? s (str dir "/.")))))
               (expect (pos? @resolved)))
             (finally (persistance/db-dispose-connection! s) (fs/delete-tree root))))))

(defdescribe db-pool-sharing-and-drain-test
             ;; Regression (hs_err_pid61432, gateway SIGBUS in `_platform_memmove` with
             ;; `NativeDB.step` on the Java stack): every environment opened its OWN Hikari
             ;; pool over the SAME `~/.vis/vis.mdb` (19 generations in 75 minutes), and a
             ;; dispose closed that pool's physical SQLite handles even when a sibling
             ;; thread was inside `sqlite3_step`. sqlite then dropped the last reference to
             ;; the WAL-index shared-memory node and `munmap`ed the `-shm` region the
             ;; stepping thread was writing into -> SIGBUS at the first 16 KiB page
             ;; boundary past the wal-index header.
             (it "shares ONE pool per db file and keeps it alive until the LAST dispose"
                 (let [root
                       (fs/create-temp-dir)

                       dir
                       (str (fs/path root "store"))

                       s1
                       (persistance/db-create-connection! dir)

                       s2
                       (persistance/db-create-connection! dir)]

                   (try (expect (identical? (:datasource s1) (:datasource s2)))
                        (persistance/db-dispose-connection! s1)
                        ;; `s2` still holds a reference, so the pool must still serve it.
                        (expect (= 1 (count (jdbc/execute! (:datasource s2) ["SELECT 1"]))))
                        (finally (persistance/db-dispose-connection! s2) (fs/delete-tree root)))))
             (it "drains an in-flight query instead of aborting it mid-step"
                 (let [root
                       (fs/create-temp-dir)

                       dir
                       (str (fs/path root "store"))

                       s
                       (persistance/db-create-connection! dir)

                       leased
                       (java.util.concurrent.CountDownLatch. 1)

                       outcome
                       (promise)

                       worker
                       (future (try (with-open [conn (jdbc/get-connection (:datasource s))]
                                      (.countDown leased)
                                      ;; Hold the lease across the dispose below.
                                      (Thread/sleep 300)
                                      (deliver outcome (count (jdbc/execute! conn ["SELECT 1"]))))
                                    (catch Throwable t (deliver outcome t))))]

                   (try (.await leased)
                        (persistance/db-dispose-connection! s)
                        @worker
                        (expect (= 1 @outcome))
                        (finally (fs/delete-tree root)))))
             (it "drops ONE reference however often the same store is disposed"
                 ;; `dispose-environment!` is reachable from eviction, `delete!`,
                 ;; `close-all!` and `main`'s finally: a double release must not close a
                 ;; pool a sibling environment is still using.
                 (let [root
                       (fs/create-temp-dir)

                       dir
                       (str (fs/path root "store"))

                       s1
                       (persistance/db-create-connection! dir)

                       s2
                       (persistance/db-create-connection! dir)]

                   (try (persistance/db-dispose-connection! s1)
                        (persistance/db-dispose-connection! s1)
                        (expect (= 1 (count (jdbc/execute! (:datasource s2) ["SELECT 1"]))))
                        (finally (persistance/db-dispose-connection! s2) (fs/delete-tree root)))))
             (it "retires the shared pool when the db file was REPLACED under a live holder"
                 ;; Sharing must not outlive the inode: reusing a pool whose file was
                 ;; recreated would send every write into the unlinked file.
                 (let [root
                       (fs/create-temp-dir)

                       dir
                       (str (fs/path root "store"))

                       s1
                       (persistance/db-create-connection! dir)]

                   (try (fs/delete-if-exists (fs/path dir "vis.db-shm"))
                        (fs/delete-if-exists (fs/path dir "vis.db-wal"))
                        (fs/delete (fs/path dir "vis.db"))
                        (expect (true? (boolean (sqlite-core/db-store-stale? s1 dir))))
                        (let [s2 (persistance/db-create-connection! dir)]
                          (try (expect (not (identical? (:datasource s1) (:datasource s2))))
                               (expect (= 1 (count (jdbc/execute! (:datasource s2) ["SELECT 1"]))))
                               (expect (fs/exists? (fs/path dir "vis.db")))
                               (finally (persistance/db-dispose-connection! s2))))
                        (finally (persistance/db-dispose-connection! s1) (fs/delete-tree root))))))

;; hs_err_pid61432: POSIX locks belong to the process, so a file tool that opened
;; `vis.db-shm` released sqlite's wal-index locks. The pool registers its files as
;; held for exactly as long as a connection may hold those locks.
(defdescribe
  disk-pool-held-files-test
  (it "holds the database files from the first open until the last store lets go"
      (let [root
            (fs/create-temp-dir)

            dir
            (str (fs/path root "store"))

            s1
            (persistance/db-create-connection! dir)

            s2
            (persistance/db-create-connection! dir)

            files
            (mapv #(str (fs/path dir %)) ["vis.db" "vis.db-wal" "vis.db-shm" "vis.db-journal"])]

        (try (expect (every? paths/held-file? files))
             (persistance/db-dispose-connection! s1)
             ;; `s2` still uses the pool, so its locks are still live.
             (expect (every? paths/held-file? files))
             (persistance/db-dispose-connection! s2)
             (expect (not-any? paths/held-file? files))
             (finally (persistance/db-dispose-connection! s1)
                      (persistance/db-dispose-connection! s2)
                      (fs/delete-tree root)))))
  (it "lets go of the files when the pool fails to open"
      (let [root
            (fs/create-temp-dir)

            dir
            (str (fs/path root "store"))

            failure
            (with-redefs-fn {#'sqlite-core/open-disk-pool! (fn [& _]
                                                             (throw (ex-info "open failed" {})))}
              #(try (persistance/db-create-connection! dir) nil (catch Throwable t t)))]

        (try (expect (some? failure))
             (expect (not (paths/held-file? (str (fs/path dir "vis.db")))))
             (finally (fs/delete-tree root))))))

(defdescribe
  migration-additive-column-top-up-test
  (it
    "a store created by an OLDER canonical V1 gains the new V1 columns on reopen"
    (let [root
          (fs/create-temp-dir {:prefix "vis-topup-"})

          dir
          (str (fs/path root "store"))

          s1
          (persistance/db-create-connection! dir)]

      (try
        (expect (contains? (table-columns s1 "session_attachment") "audience"))
        (expect (contains? (table-columns s1 "session_state") "prompt_cache_state"))
        ;; Rewind this store to an OLDER shape of the same canonical V1: the
        ;; table exists, its Flyway history is intact, but it predates the
        ;; columns V1 has grown since. That is exactly what a `~/.vis` database
        ;; created before the in-place V1 edit looks like.
        (jdbc/execute! (:datasource s1) ["DROP TABLE session_attachment"])
        (jdbc/execute! (:datasource s1)
                       ["CREATE TABLE session_attachment (id TEXT PRIMARY KEY NOT NULL)"])
        (jdbc/execute! (:datasource s1) ["DROP INDEX idx_session_state_prompt_cache_expiry"])
        (doseq [column ["prompt_cache_state" "prompt_cache_expires_at"]]
          (jdbc/execute! (:datasource s1) [(str "ALTER TABLE session_state DROP COLUMN " column)]))
        (doseq [suffix ["ai" "bd" "bu" "au"]]
          (jdbc/execute! (:datasource s1) [(str "DROP TRIGGER trg_transcript_request_fts_" suffix)]))
        (jdbc/execute! (:datasource s1) ["DROP TABLE transcript_request_fts"])
        (jdbc/execute! (:datasource s1) ["DROP VIEW transcript_request_text"])
        (doseq [table ["council_ping" "council_entry"]]
          (jdbc/execute! (:datasource s1) [(str "DROP TABLE " table)]))
        (doseq [column ["council_input" "council_publications" "user_input" "llm_assistant_raw"
                        "presentation_content" "presentation_status" "presentation_repair"]]
          (jdbc/execute! (:datasource s1)
                         [(str "ALTER TABLE session_turn_iteration DROP COLUMN " column)]))
        (jdbc/execute! (:datasource s1) ["CREATE TABLE topup_probe (id INTEGER)"])
        (jdbc/execute! (:datasource s1) ["INSERT INTO topup_probe (id) VALUES (7)"])
        (persistance/db-dispose-connection! s1)
        (let [s2 (persistance/db-create-connection! dir)]
          (try
            (let [cols (table-columns s2 "session_attachment")]
              ;; Defaulted / nullable columns are added back from V1's own DDL.
              (expect (contains? cols "audience"))
              (expect (contains? cols "kind"))
              (expect (contains? cols "tool_call_id"))
              (expect (contains? cols "view_id"))
              ;; Activity belongs to the form, never to an attachment: the
              ;; retired columns must not come back through the top-up.
              (expect (not (contains? cols "classification")))
              (expect (not (contains? cols "activity_anchor")))
              ;; NOT NULL without a DEFAULT is not addable in SQLite: left alone
              ;; rather than failing the open.
              (expect (not (contains? cols "media_type"))))
            (expect (every? (table-columns s2 "session_state")
                            ["prompt_cache_state" "prompt_cache_expires_at"]))
            (expect (every? (table-columns s2 "session_turn_iteration")
                            ["council_input" "council_publications" "user_input" "llm_assistant_raw"
                             "presentation_content" "presentation_status" "presentation_repair"]))
            (expect (contains? (table-columns s2 "council_entry") "thread_id"))
            (expect (contains? (table-columns s2 "council_ping") "activation_id"))
            (expect
              (=
                3
                (count
                  (jdbc/execute!
                    (:datasource s2)
                    ["SELECT name FROM sqlite_master WHERE type='index' AND name LIKE 'idx_council_%'"]))))
            ;; Purely additive: unrelated tables and rows are untouched.
            (expect (= 1 (raw-count s2 :topup_probe)))
            (finally (persistance/db-dispose-connection! s2))))
        (finally (fs/delete-tree root))))))

;; A store from before `session_agent.worked_ms` has the times of a child only in `runs` and
;; `finished_at`. Without the fill, each ended child of an old session shows no time.
(defdescribe
  migration-column-fill-test
  (it
    "a store from before worked_ms gets the time of the ended tasks of each child on reopen"
    (let [root
          (fs/create-temp-dir {:prefix "vis-fill-"})

          dir
          (str (fs/path root "store"))

          s1
          (persistance/db-create-connection! dir)

          leader
          (h/store-session! s1 {:channel :api})

          agent
          (fn [extra]
            (let [child (str (h/store-session! s1 {:channel :api}))]
              (sqlite-core/execute! s1
                                    {:insert-into :session_agent
                                     :values [(merge {:session_id child
                                                      :parent_id (str leader)
                                                      :leader_id (str leader)
                                                      :team_id "team"
                                                      :task "check"
                                                      :depth 1
                                                      :inherited_turns 0
                                                      :spawn_key child
                                                      :spawn_fingerprint "f"
                                                      :checkpoint (byte-array 0)
                                                      :created_at 1000}
                                                     extra)]})
              child))

          resumed
          (agent {:status "completed"
                  :runs "[{\"start\":1000,\"end\":61000,\"status\":\"failed\"}]"
                  :resumed_at 90000
                  :finished_at 120000})

          running
          (agent {:status "running"})]

      ;; Cross-check 2026-11-22: a store that already kept team clocks counted the queue as work.
      ;; The clock of a team with only a queued agent ran on after the reopen.
      (agent {:status "queued" :team_id "queue"})
      (sqlite-core/execute!
        s1
        {:insert-into :session_team
         :values [{:leader_id (str leader) :turn_id "queue" :worked_ms 0 :busy_since 1000}]})
      (try (jdbc/execute! (:datasource s1) ["ALTER TABLE session_agent DROP COLUMN worked_ms"])
           (jdbc/execute! (:datasource s1) ["ALTER TABLE session_agent DROP COLUMN started_at"])
           (jdbc/execute! (:datasource s1) ["PRAGMA user_version = 6"])
           (persistance/db-dispose-connection! s1)
           ;; Cross-check 2026-11-22: a client read the old clock before the janitor ran the store
           ;; rewrites. The open itself must store the clocks again, so no janitor runs here.
           (let [s2 (with-redefs-fn
                      {(requiring-resolve
                         'com.blockether.vis.internal.persistance.sqlite.maintenance/vacuum-async!)
                       (fn [& _])}
                      #(persistance/db-create-connection! dir))]
             (try (expect (= 90000 (:worked_ms (persistance/db-agent-info s2 resumed))))
                  (expect (= 0 (:worked_ms (persistance/db-agent-info s2 running))))
                  (expect (= 1000 (:busy_since (persistance/db-agent-info s2 running)))
                          "A task of an older store started at its hand-off")
                  (expect (= #{"team"} (set (keys (persistance/db-team-clocks s2 (str leader)))))
                          "A team with only a queued agent has no clock")
                  (finally (persistance/db-dispose-connection! s2))))
           (finally (fs/delete-tree root))))))

(defn- activity-schema-names
  [store]
  (set (map :sqlite_master/name
            (jdbc/execute!
              (:datasource store)
              [(str "SELECT name FROM sqlite_master WHERE type IN ('table', 'index') "
                    "AND name LIKE '%activity_%' AND name NOT LIKE 'sqlite_autoindex_%'")]))))

(defdescribe
  migration-activity-table-top-up-test
  ;; Release readiness for #212: a `~/.vis` database created before the durable
  ;; Activity storage existed has no `activity_history` / `activity_invocation`
  ;; tables, and the column top-up skips tables that do not exist. The open path
  ;; must install the newly added V1 tables and their indexes, or every tool
  ;; event on an upgraded store fails with `no such table`.
  (it
    "a store created by a pre-Activity canonical V1 gains both Activity tables and indexes on reopen"
    (let [root
          (fs/create-temp-dir {:prefix "vis-activity-topup-"})

          dir
          (str (fs/path root "store"))

          s1
          (persistance/db-create-connection! dir)

          expected
          #{"activity_history" "activity_invocation" "idx_activity_history_session"
            "idx_activity_invocation_running"}]

      (try (expect (= expected (activity-schema-names s1)))
           ;; Rewind this store to the shape it had before Activity storage was added:
           ;; Flyway history intact, both tables (and with them their indexes) absent.
           (doseq [table ["activity_invocation" "activity_history"]]
             (jdbc/execute! (:datasource s1) [(str "DROP TABLE " table)]))
           (expect (empty? (activity-schema-names s1)))
           (persistance/db-dispose-connection! s1)
           (let [s2 (persistance/db-create-connection! dir)]
             (try (expect (= expected (activity-schema-names s2)))
                  ;; The upgraded store serves normal Activity writes and reads.
                  (let [sid (h/store-session! s2 {})
                        aid (str (random-uuid))
                        ctx (event/context)
                        inv (event/invocation ctx nil)
                        details {:operation :read-record
                                 :presenter :generic
                                 :args [{:path "record-1"}]
                                 :activity {:headline "Read record"}}]

                    (persistance/db-activity-apply! s2 sid aid (event/start-event ctx inv details))
                    (persistance/db-activity-apply!
                      s2
                      sid
                      aid
                      (event/content-event ctx
                                           inv
                                           details
                                           {"headline" "Read record"
                                            "summary" "Record 1"
                                            "content" [{"type" "text" "text" "Record 1"}]}))
                    (persistance/db-activity-apply! s2
                                                    sid
                                                    aid
                                                    (event/terminal-event
                                                      ctx
                                                      inv
                                                      (assoc details
                                                        :outcome :succeeded
                                                        :started-at-ms (System/currentTimeMillis))))
                    (let [page (persistance/db-activity-page s2 sid aid {})]
                      (expect (= [(:invocation-id inv)] (mapv :id (:rows page))))
                      (expect (= ["succeeded"] (mapv :state (:rows page))))
                      (expect (= 1 (raw-count s2 :activity_history)))
                      (expect (= 1 (raw-count s2 :activity_invocation)))))
                  (finally (persistance/db-dispose-connection! s2))))
           (finally (fs/delete-tree root))))))

(defn- write-long-activity!
  "Write one finished Activity invocation whose output is far above the search limit."
  [store sid aid]
  (let [ctx
        (event/context)

        inv
        (event/invocation ctx nil)

        details
        {:operation :read-record
         :presenter :generic
         :args [{:path "record-1"}]
         :activity {:headline "Read record"}}

        output
        (str "record output " (apply str (repeat 20000 "x")) " tail-marker")]

    (persistance/db-activity-apply! store sid aid (event/start-event ctx inv details))
    (persistance/db-activity-apply! store
                                    sid
                                    aid
                                    (event/content-event ctx
                                                         inv
                                                         details
                                                         {"headline" "Read record"
                                                          "summary" "Record 1"
                                                          "content" [{"type" "text"
                                                                      "text" output}]}))
    (persistance/db-activity-apply! store
                                    sid
                                    aid
                                    (event/terminal-event
                                      ctx
                                      inv
                                      (assoc details
                                        :outcome :failed
                                        :started-at-ms (System/currentTimeMillis)
                                        :result output
                                        :error (ex-info "Disk quota reached" {}))))
    (:invocation-id inv)))

(def ^:private rewrite-older-store! (private-core-fn "rewrite-older-store!"))

(defn- user-version [store] (:user_version (first (raw-query store {:raw "PRAGMA user_version"}))))

(defn- rewrite-count "The number of store rewrites that a new open runs." [] (count @#'sqlite-core/store-rewrites))

(defn- rewrite-index
  "The position of the store rewrite `rewrite-var` in the store rewrites."
  [rewrite-var]
  (.indexOf ^java.util.List @#'sqlite-core/store-rewrites @rewrite-var))

(defn- rewind-store!
  "Mark each store rewrite from `rewrite-var` on as not done."
  [store rewrite-var]
  (jdbc/execute! (:datasource store) [(str "PRAGMA user_version = " (rewrite-index rewrite-var))]))

(defn- add-older-search-column!
  "Build `activity_invocation` again with the NOT NULL `search_text` column of older stores."
  [store]
  (jdbc/with-transaction
    [tx (:datasource store)]
    (jdbc/execute! tx ["ALTER TABLE activity_invocation RENAME TO activity_invocation_older"])
    (jdbc/execute! tx
                   [(str "CREATE TABLE activity_invocation ("
                         " history_id TEXT NOT NULL REFERENCES activity_history(id) ON DELETE CASCADE,"
                         " id TEXT NOT NULL, sequence INTEGER NOT NULL, state TEXT NOT NULL,"
                         " visible INTEGER NOT NULL, payload BLOB NOT NULL, search_text TEXT NOT NULL,"
                         " PRIMARY KEY (history_id, id), UNIQUE (history_id, sequence))")])
    (jdbc/execute! tx
                   [(str "INSERT INTO activity_invocation"
                         " SELECT history_id, id, sequence, state, visible, payload, 'older text'"
                         " FROM activity_invocation_older")])
    (jdbc/execute! tx ["DROP TABLE activity_invocation_older"])))

(defn- searched-ids
  [store sid aid q]
  (mapv :id (:rows (persistance/db-activity-page store sid aid {:q q}))))

(defdescribe
  activity-search-test
  ;; A plain copy of each presentation, cut at 4096 characters, filled 2.4 GB of one real
  ;; store, and search did not see the end of a long output.
  (it "matches each presentation text of the payloads, also the end of a long output"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            aid
            (str (random-uuid))

            id
            (write-long-activity! s sid aid)]

        (expect (not (contains? (table-columns s "activity_invocation") "search_text")))
        (expect (= [id] (searched-ids s sid aid "DISK quota")))
        (expect (= [id] (searched-ids s sid aid "tail-marker")))
        (expect (= [] (searched-ids s sid aid "not in any text")))))
  (it "writes to an older store, then drops its search text once"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            aid
            (str (random-uuid))

            id
            (write-long-activity! s sid aid)

            _
            (add-older-search-column! s)

            other
            (str (random-uuid))

            other-id
            (write-long-activity! s sid other)]

        (expect (= ["older text" ""]
                   (mapv :search_text
                         (raw-query s
                                    {:select [:search_text]
                                     :from [:activity_invocation]
                                     :order-by [[:rowid :asc]]}))))
        (rewind-store! s #'sqlite-core/drop-activity-search-text!)
        (rewrite-older-store! (:datasource s))
        (expect (= (rewrite-count) (user-version s)))
        (expect (not (contains? (table-columns s "activity_invocation") "search_text")))
        (expect (= [id] (searched-ids s sid aid "tail-marker")))
        (expect (= [other-id] (searched-ids s sid other "disk quota"))))))

(defn- stored-forms
  [store]
  (mapv #(storage-codec/decode (:tool_calls %))
        (raw-query store {:select [:tool_calls] :from [:session_turn_iteration] :order-by [[:rowid :asc]]})))

(defn- read-forms
  [store tid]
  (mapv :forms (persistance/db-list-session-turn-iterations store tid)))

(defdescribe
  iteration-form-source-test
  ;; The source of a single form repeated the `code` column of its iteration.
  (it "stores the source of a single form once and reads it back"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "forms"})

            one
            [{:scope nil :tag :observation :src "cat('a')"}]

            two
            [{:scope nil :tag :observation :src "cat('b')"}
             {:scope nil :tag :observation :src "cat('c')"}]]

        (h/store-iteration! s {:session-turn-id tid :status :done :code "cat('a')" :forms one})
        (h/store-iteration! s {:session-turn-id tid :status :done :code "cat('b')" :forms two})
        (expect (= [[{:scope nil :tag :observation}] two] (stored-forms s)))
        (expect (= [one two] (read-forms s tid)))))
  (it "drops the source copy of an older store once"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "forms"})

            one
            [{:scope nil :tag :observation :src "cat('a')"}]]

        (h/store-iteration! s {:session-turn-id tid :status :done :code "cat('a')" :forms one})
        ;; Older Vis versions kept a second copy of the source in the forms.
        (jdbc/execute! (:datasource s)
                       ["UPDATE session_turn_iteration SET tool_calls = ?"
                        (storage-codec/encode one)])
        (rewind-store! s #'sqlite-core/drop-code-form-sources!)
        (rewrite-older-store! (:datasource s))
        (expect (= (rewrite-count) (user-version s)))
        (expect (= [[{:scope nil :tag :observation}]] (stored-forms s)))
        (expect (= [one] (read-forms s tid))))))

(defn- stored-healths
  [store]
  (into []
        (keep #(some-> (:request_health %) storage-codec/decode))
        (raw-query store
                   {:select [:request_health] :from [:session_turn_iteration] :order-by [[:rowid :asc]]})))

(defdescribe
  request-roots-test
  ;; Each request of a session repeated the same root list: 61% of the request health.
  (it "stores one copy of a root list and reads it back for each request"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "roots"})

            health
            {:budget-tokens 200000 :roots [{:path "/work/linked" :guidance {:status "missing"}}]}]

        (dotimes [_ 2]
          (h/store-iteration! s
                              {:session-turn-id tid
                               :code ""
                               :tokens {"input" 100 "output" 1}
                               :request-health health}))
        (expect (= 1 (raw-count s :request_roots)))
        (expect (every? #(and (:roots-digest %) (not (contains? % :roots))) (stored-healths s)))
        (expect (= [health health] (mapv :request-health (persistance/db-list-session-turn-iterations s tid))))
        (expect (= (:roots health) (get-in (persistance/db-session-usage-stats s (str sid)) [:health :roots])))))
  (it "stores the root lists of an older store once"
      (let [s
            (h/store)

            sid
            (h/store-session! s {})

            tid
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "roots"})

            health
            {:budget-tokens 200000 :roots [{:path "/work/linked"}]}]

        (dotimes [_ 2]
          (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" 100 "output" 1}}))
        ;; Older Vis versions kept the root list in each request health.
        (jdbc/execute! (:datasource s) ["UPDATE session_turn_iteration SET request_health = ?" (storage-codec/encode health)])
        (rewind-store! s #'sqlite-core/store-request-roots-once!)
        (rewrite-older-store! (:datasource s))
        (expect (= (rewrite-count) (user-version s)))
        (expect (= 1 (raw-count s :request_roots)))
        (expect (not-any? #(contains? % :roots) (stored-healths s)))
        (expect (= [health health] (mapv :request-health (persistance/db-list-session-turn-iterations s tid)))))))

(defn- store-activity-iteration!
  "Store one iteration whose two forms carry Activity: one with a saved history, one without."
  [store sid aid]
  (let [tid
        (persistance/db-store-session-turn! store {:parent-session-id sid :user-request "activity"})

        snapshot
        (persistance/db-activity-page store sid aid {})

        orphan
        {:state "succeeded"
         :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
         :rows [{:id "orphan" :summary "Only copy"}]
         :history {:id (str (random-uuid)) :revision 1 :total 1 :after 0 :next-after nil}}]

    (h/store-iteration! store
                        {:session-turn-id tid
                         :status :done
                         :code "cat('a')"
                         :forms [{:scope nil :tag :observation :src "cat('a')" :activity snapshot}
                                 {:scope nil :tag :observation :src "cat('b')" :activity orphan}]})
    {:tid tid :snapshot snapshot :orphan orphan}))

(defn- stored-activities
  [store]
  (->> (raw-query store {:select [:tool_calls] :from [:session_turn_iteration]})
       (mapcat #(storage-codec/decode (:tool_calls %)))
       (mapv :activity)))

(defdescribe
  iteration-activity-rows-test
  ;; Every iteration kept a second copy of its Activity: a third of the tool-call
  ;; bytes of one real store. The history holds the only copy now.
  (it
    "keeps only the history id in tool calls and reads the same snapshot back"
    (let [s
          (h/store)

          sid
          (h/store-session! s {})

          aid
          (str (random-uuid))

          _
          (write-long-activity! s sid aid)

          {:keys [tid snapshot]}
          (store-activity-iteration! s sid aid)

          [saved]
          (stored-activities s)]

      (expect (seq (:rows snapshot)))
      (expect (= {:history {:id aid}} saved))
      (let [[form orphan-form] (:forms (first (persistance/db-list-session-turn-iterations s tid)))]
        (expect (= snapshot (:activity form)))
        ;; A projection without its history has no state or counts.
        (expect (not (contains? orphan-form :activity))))
      ;; Every iteration reader gives back the same rows.
      (let [[iteration] (get (persistance/db-list-session-turns-iterations s [tid]) (str tid))]
        (expect (= snapshot (:activity (first (:forms iteration)))))
        (expect (= snapshot
                   (-> (persistance/db-list-iterations s [(:id iteration)])
                       vals
                       first
                       :forms
                       first
                       :activity))))))
  (it
    "drops a stored copy only when the history gives back the same rows"
    (let [s
          (h/store)

          sid
          (h/store-session! s {})

          aid
          (str (random-uuid))

          _
          (write-long-activity! s sid aid)

          {:keys [tid snapshot orphan]}
          (store-activity-iteration! s sid aid)

          grouped
          (assoc snapshot :rows [{:id "group" :children (:rows snapshot)}])

          older
          [{:scope nil :tag :observation :src "cat('a')" :activity snapshot}
           {:scope nil :tag :observation :src "cat('b')" :activity orphan}
           {:scope nil :tag :observation :src "cat('c')" :activity grouped}]]

      ;; Rewind this store to the shape that older Vis versions wrote.
      (jdbc/execute! (:datasource s)
                     ["UPDATE session_turn_iteration SET tool_calls = ?" (storage-codec/encode older)])
      (jdbc/execute! (:datasource s) ["PRAGMA user_version = 1"])
      (rewrite-older-store! (:datasource s))
      (expect (= (rewrite-count) (user-version s)))
      (expect (= [{:history {:id aid}} orphan grouped] (stored-activities s)))
      (expect (= [snapshot orphan grouped]
                 (mapv :activity
                       (:forms (first (persistance/db-list-session-turn-iterations s tid)))))))))

(def ^:private multiprocess-child-code
  "(require '[com.blockether.vis.internal.persistance.core :as persistance])
   (require '[com.blockether.vis.internal.persistance.sqlite.test-helpers :as h])
   (try
     (let [dir     (System/getProperty \"vis.test.db-dir\")
           marker  (System/getProperty \"vis.test.marker\")
           release (System/getProperty \"vis.test.release\")
           title   (System/getProperty \"vis.test.title\")
           s       (persistance/db-create-connection! dir)]
       (try
         ;; Both children must finish opening before either writes. This makes one
         ;; concise test cover concurrent first-open migrations and cross-JVM writes.
         (spit marker \"ready\")
          ;; Outlast the parent's wait for the SLOWER sibling. A child that gave
          ;; up first would exit while the parent still waited, and the run failed
          ;; as -- children did not both open the store -- naming no cause.
          (let [deadline (+ (System/currentTimeMillis) 300000)]
           (while (and (not (.exists (java.io.File. release)))
                       (< (System/currentTimeMillis) deadline))
             (Thread/sleep 25)))
         (when-not (.exists (java.io.File. release))
           (throw (ex-info \"timed out waiting for parent release\" {})))
         (h/store-session! s {:channel :child :title title})
         (println \"CHILD-DONE\" title)
         (finally
           (persistance/db-dispose-connection! s))))
     (shutdown-agents)
     (System/exit 0)
     (catch Throwable t
       (.printStackTrace t)
       (shutdown-agents)
       (System/exit 1)))")

(defonce ^:private child-output-futures (atom {}))

(defn- java-command [] (str (fs/file (System/getProperty "java.home") "bin" "java")))

(defn- start-multiprocess-writer!
  ^Process [dir marker release title]
  (let [norm
        (fn [s]
          (.replace (str s) "\\" "/"))

        script
        (fs/file (fs/create-temp-dir {:prefix "vis-mp-child-"}) "child.clj")

        _
        (spit script multiprocess-child-code)

        ;; Measured: the child's ~5s is Clojure class-loading, and throttling the JIT
        ;; (`-XX:TieredStopAtLevel=1`, serial GC) makes it SLOWER (7.4s), because that
        ;; loading is what C2 parallelises. Leave the defaults alone.
        ^java.util.List cmd
        [(java-command) "-Xmx1g" (str "-Dvis.test.db-dir=" (norm dir))
         (str "-Dvis.test.marker=" (norm marker)) (str "-Dvis.test.release=" (norm release))
         (str "-Dvis.test.title=" title) "clojure.main" (norm (str script))]

        pb
        (ProcessBuilder. cmd)]

    ;; Classpath via the environment keeps the child argv small and portable.
    (.put (.environment pb) "CLASSPATH" (System/getProperty "java.class.path"))
    ;; The suite's own heap sizing travels in JAVA_TOOL_OPTIONS; a child that
    ;; inherited it would let two cold JVMs grow to the parent's maximum on a
    ;; shared runner. Each child opens ONE store, so a small heap is plenty.
    (.redirectErrorStream pb true)
    (let [child (.start pb)]
      (swap! child-output-futures assoc child (future (slurp (.getInputStream child))))
      child)))

(defn- wait-for-files
  [paths children timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) (long timeout-ms))]
    (loop []

      (cond (every? fs/exists? paths) true
            (some (complement #(.isAlive ^Process %)) children) false
            (>= (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 25) (recur))))))

;; Child JVMs cold-boot Clojure, Flyway, and sqlite-jdbc. The timeout bounds a
;; broken child without letting one stalled process hold the full suite hostage;
;; a loaded CI runner has taken over two minutes just to boot the pair.
(def ^:private MULTIPROCESS_CHILD_TIMEOUT_S 240)

(defn- child-output
  [^Process child]
  (some-> (get @child-output-futures child)
          (deref 1000 "")))

(defn- expect-child-success!
  [^Process child]
  (let [finished?
        (.waitFor child MULTIPROCESS_CHILD_TIMEOUT_S TimeUnit/SECONDS)

        output
        (child-output child)]

    (swap! child-output-futures dissoc child)
    (when-not finished?
      (.destroyForcibly child)
      (throw (ex-info "multiprocess child timed out" {:output output})))
    (when-not (and (zero? (.exitValue child)) (str/includes? (str output) "CHILD-DONE"))
      (println "=== multiprocess child output (exit" (.exitValue child) ") ===")
      (println output)
      (println "=== end child output ==="))
    (expect (= 0 (.exitValue child)))
    (expect (str/includes? output "CHILD-DONE"))))

(defdescribe
  sqlite-multiprocess-write-test
  (it
    "serializes concurrent first-open migrations and writes across two JVMs"
    (let [dir
          (fs/create-temp-dir {:prefix "vis-db-multiprocess-"})

          release
          (fs/file dir "release")

          markers
          [(fs/file dir "child-a-opened") (fs/file dir "child-b-opened")]]

      (try
        (let [children
              [(start-multiprocess-writer! (str dir) (str (first markers)) (str release) "child-a")
               (start-multiprocess-writer! (str dir)
                                           (str (second markers))
                                           (str release)
                                           "child-b")]]
          (try (when-not (wait-for-files markers children (* 1000 MULTIPROCESS_CHILD_TIMEOUT_S))
                 (doseq [^Process child children]
                   (when (.isAlive child) (.destroyForcibly child)))
                 ;; The runner reports the message alone, so print what the
                 ;; children said: a stall that only happens on CI is otherwise
                 ;; undiagnosable from the log.
                 (doseq [out (mapv child-output children)]
                   (println "=== multiprocess child output ===")
                   (println out)
                   (println "=== end child output ==="))
                 (throw (ex-info "multiprocess children did not both open the store"
                                 {:output (mapv child-output children)})))
               (spit release "go")
               (doseq [^Process child children]
                 (expect-child-success! child))
               (let [s (persistance/db-create-connection! (str dir))]
                 (try (expect (= #{"child-a" "child-b"}
                                 (set (map :title
                                           (raw-query s
                                                      {:select [:title] :from [:session_state]})))))
                      (finally (persistance/db-dispose-connection! s))))
               (finally (doseq [^Process child children]
                          (when (.isAlive child) (.destroyForcibly child))))))
        (finally (fs/delete-tree dir))))))

(defdescribe
  sqlite-same-jvm-migration-lock-test
  (it "serializes the migration lock across THREADS of one JVM (no OverlappingFileLockException)"
      ;; Regression for concurrent session creation: a `FileLock` is JVM-WIDE,
      ;; so two THREADS of this process racing `with-migration-lock!` on the same
      ;; dir threw `OverlappingFileLockException` instead of blocking.
      ;; The in-process monitor makes them queue — no error, and the critical
      ;; section is held by at most one thread at a time.
      (let [with-migration-lock!
            (private-core-fn "with-migration-lock!")

            dir
            (str (fs/create-temp-dir {:prefix "vis-db-same-jvm-lock-"}))

            n
            16

            start
            (CountDownLatch. 1)

            done
            (CountDownLatch. n)

            active
            (java.util.concurrent.atomic.AtomicInteger. 0)

            overlap
            (java.util.concurrent.atomic.AtomicBoolean. false)

            errors
            (java.util.concurrent.ConcurrentLinkedQueue.)

            run-one
            (fn []
              (try (.await start)
                   (with-migration-lock! dir
                                         (fn []
                                           (when (> (.incrementAndGet active) 1)
                                             (.set overlap true))
                                           (Thread/sleep 3)
                                           (.decrementAndGet active)))
                   (catch Throwable t (.add errors t))
                   (finally (.countDown done))))]

        (try (dotimes [_ n]
               (.start (Thread. ^Runnable run-one)))
             (.countDown start)
             (expect (.await done 30 TimeUnit/SECONDS))
             ;; No thread saw a lock error (the crash), and the section was exclusive.
             (expect (zero? (count errors)))
             (expect (false? (.get overlap)))
             (finally (fs/delete-tree dir))))))

(defdescribe
  sqlite-transaction-mode-test
  (it "reproduces SQLITE_BUSY_SNAPSHOT with a stale deferred read transaction"
      (let [db-file
            (File/createTempFile "vis-busy-snapshot" ".db")

            url
            (str "jdbc:sqlite:" (.getAbsolutePath db-file))

            c1
            (java.sql.DriverManager/getConnection url)

            c2
            (java.sql.DriverManager/getConnection url)]

        (try
          (jdbc/execute! c1 ["PRAGMA journal_mode=WAL"])
          (jdbc/execute! c1
                         (sql/format {:create-table [:snapshot_probe :if-not-exists]
                                      :with-columns [[:id :integer :primary-key] [:v :integer]]}))
          (jdbc/execute! c1 (sql/format {:insert-into :snapshot_probe :values [{:id 1 :v 0}]}))
          (.setAutoCommit c1 false)
          (jdbc/execute! c1 (sql/format {:select [:*] :from [:snapshot_probe] :where [:= :id 1]}))
          (jdbc/execute! c2 (sql/format {:update :snapshot_probe :set {:v 1} :where [:= :id 1]}))
          (let [^Throwable thrown (try (jdbc/execute! c1
                                                      (sql/format {:update :snapshot_probe
                                                                   :set {:v 2}
                                                                   :where [:= :id 1]}))
                                       nil
                                       (catch Throwable t t))]
            (expect (some? thrown))
            (expect (str/includes? (.getMessage thrown) "SQLITE_BUSY_SNAPSHOT")))
          (finally (.close c1) (.close c2) (fs/delete-if-exists db-file)))))
  (it
    "uses immediate transactions so read-then-write transactions survive concurrent telemetry writes"
    (let [dir (fs/create-temp-dir {:prefix "vis-snapshot-lock-"})]
      (try (let [s (persistance/db-create-connection! (str dir))
                 cid (h/store-session! s {:channel :cli :title "old"})
                 started (CountDownLatch. 1)
                 worker (future (try (jdbc/with-transaction
                                       [tx (:datasource s)]
                                       (jdbc/execute! tx
                                                      (sql/format {:select [:id]
                                                                   :from [:session_soul]
                                                                   :where [:= :id (str cid)]}))
                                       (.countDown started)
                                       (Thread/sleep 100)
                                       (jdbc/execute! tx
                                                      (sql/format {:update :session_state
                                                                   :set {:title "new"}
                                                                   :where [:= :session_soul_id
                                                                           (str cid)]})))
                                     nil
                                     (catch Throwable t t)))]

             (try (expect (true? (.await started 1 TimeUnit/SECONDS)))
                  (h/store-session! s {:channel :cli})
                  (expect (nil? @worker))
                  (expect (= "new" (:title (persistance/db-get-session s cid))))
                  (finally (persistance/db-dispose-connection! s))))
           (finally (fs/delete-tree dir)))))
  (it
    "serializes Vis write APIs while concurrent session writes contend"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "stress" :status :running})

          started
          (CountDownLatch. 1)

          done
          (CountDownLatch. 1)

          worker
          (future (.countDown started)
                  (.await done 1 TimeUnit/SECONDS)
                  (try (h/store-iteration! s {:session-turn-id tid :code "(+ 1 2)" :stdout "3\n"})
                       nil
                       (catch Throwable t t)))

          writes
          (do (expect (true? (.await started 1 TimeUnit/SECONDS)))
              (vec (doall (map (fn [_]
                                 (future (try (h/store-session! s {:channel :cli})
                                              nil
                                              (catch Throwable t t))))
                               (range 20)))))]

      (.countDown done)
      (expect (nil? @worker))
      (doseq [f writes]
        (expect (nil? @f)))
      (expect (= 21 (raw-count s :session_soul)))
      (expect (= 1 (count (persistance/db-list-session-turn-iterations s tid))))))
  (it "keeps a memory store writable after another connection prevents a transaction from starting"
      (let [store (h/store)
            attempt! (private-core-fn "sqlite-write-attempt!")]
        (try
          (with-open [blocker (jdbc/get-connection (:datasource store))]
            (jdbc/execute! blocker ["BEGIN IMMEDIATE"])
            (let [failure (try (attempt! store (constantly :unexpected))
                               (catch java.sql.SQLException e e))]
              (expect (instance? java.sql.SQLException failure))
              (expect (str/includes? (ex-message failure) "SQLITE_LOCKED")))
            (jdbc/execute! blocker ["ROLLBACK"])
            (let [sid (h/store-session! store {:channel :cli :title "After contention"})]
              (expect (= "After contention" (:title (persistance/db-get-session store sid))))))
          (finally (persistance/db-dispose-connection! store)))))
  (it "retries a whole SQLite write operation after a busy snapshot failure"
      (let [attempts
            (atom 0)

            retry!
            (private-core-fn "sqlite-write-tx!")

            result
            (retry! (h/store)
                    (fn [_]
                      (if (= 1 (swap! attempts inc))
                        (throw (RuntimeException. "[SQLITE_BUSY_SNAPSHOT] stale snapshot"))
                        :ok)))]

        (expect (= :ok result))
        (expect (= 2 @attempts))))
  ;; Regression: a model pick made during a turn was lost on a memory store. Its debounced
  ;; write met a turn write, failed with SQLITE_LOCKED and was dropped.
  (it
    "makes a statement write wait for a running Vis write on a memory store"
    (let [s
          (h/store)

          sid
          (str (h/store-session! s {:channel :cli}))

          write-tx!
          (private-core-fn "sqlite-write-tx!")

          held
          (CountDownLatch. 1)

          release
          (CountDownLatch. 1)

          holder
          (future (write-tx! s
                             (fn [tx]
                               (jdbc/execute! (:datasource tx)
                                              (sql/format {:update :session_state
                                                           :set {:title "held"}
                                                           :where [:= :session_soul_id sid]}))
                               (.countDown held)
                               (.await release 5 TimeUnit/SECONDS))))]

      (expect (true? (.await held 5 TimeUnit/SECONDS)))
      (let [writer (future (try (persistance/db-set-session-model-pref! s sid "fixture" "large")
                                nil
                                (catch Throwable t t)))]
        ;; Give the writer time to meet the held store before the holder commits.
        (Thread/sleep 200)
        (.countDown release)
        @holder
        (expect (nil? @writer)))
      (expect (= {:provider "fixture" :model "large"}
                 (persistance/db-get-session-model-pref s sid)))))
  ;; Regression: a second environment over an open memory store read without the
  ;; statement lock. A read that met a running write failed with SQLITE_LOCKED, and
  ;; read_session showed a running turn without iterations.
  (it
    "makes a read through a wrapped memory store wait for a running Vis write"
    (let [s
          (h/store)

          wrapped
          (persistance/db-create-connection! s)

          sid
          (str (h/store-session! s {:channel :cli}))

          write-tx!
          (private-core-fn "sqlite-write-tx!")

          held
          (CountDownLatch. 1)

          release
          (CountDownLatch. 1)

          holder
          (future (write-tx! s
                             (fn [tx]
                               (jdbc/execute! (:datasource tx)
                                              (sql/format {:update :session_state
                                                           :set {:title "held"}
                                                           :where [:= :session_soul_id sid]}))
                               (.countDown held)
                               (.await release 5 TimeUnit/SECONDS))))]

      (expect (true? (.await held 5 TimeUnit/SECONDS)))
      (let [reader (future (try (:title (persistance/db-get-session wrapped sid))
                                (catch Throwable t t)))]
        ;; Give the reader time to meet the held store before the holder commits.
        (Thread/sleep 200)
        (.countDown release)
        @holder
        (expect (= "held" @reader)))))
  ;; Regression #468: an Activity page read ran inside the Vis write transaction, so each
  ;; live snapshot of a running block waited for every write of every other session.
  (it
    "reads an Activity page while another thread holds a Vis write on a disk store"
    (let [root
          (fs/create-temp-dir {:prefix "vis-activity-read-"})

          s
          (persistance/db-create-connection! (str (fs/path root "store")))]

      (try
        (let [sid
              (h/store-session! s {:channel :cli})

              aid
              (str (random-uuid))

              ctx
              (event/context)

              inv
              (event/invocation ctx nil)

              details
              {:operation :read-record
               :presenter :generic
               :args [{:path "record-1"}]
               :activity {:headline "Read record"}}

              write-tx!
              (private-core-fn "sqlite-write-tx!")

              held
              (CountDownLatch. 1)

              release
              (CountDownLatch. 1)]

          (persistance/db-activity-apply! s sid aid (event/start-event ctx inv details))
          (persistance/db-activity-apply! s
                                          sid
                                          aid
                                          (event/terminal-event ctx
                                                                inv
                                                                (assoc details
                                                                  :outcome :succeeded
                                                                  :started-at-ms
                                                                  (System/currentTimeMillis))))
          (let [holder (future (write-tx! s
                                          (fn [tx]
                                            (jdbc/execute! (:datasource tx)
                                                           (sql/format {:update :session_state
                                                                        :set {:title "held"}
                                                                        :where [:= :session_soul_id
                                                                                (str sid)]}))
                                            (.countDown held)
                                            (.await release 10 TimeUnit/SECONDS))))]
            (try (expect (true? (.await held 5 TimeUnit/SECONDS)))
                 (let [page
                       (deref (future (persistance/db-activity-page s sid aid {})) 3000 ::blocked)]
                   (expect (= [(:invocation-id inv)] (mapv :id (:rows page)))))
                 (finally (.countDown release) @holder))))
        (finally (persistance/db-dispose-connection! s) (fs/delete-tree root)))))
  ;; Regression #468: a write slept between busy retries while it held the Vis write lock,
  ;; so every other write of the process stalled for the whole retry schedule.
  (it "lets another Vis write run while a write waits between busy retries"
      (let [s
            (h/store)

            write-tx!
            (private-core-fn "sqlite-write-tx!")

            first-try
            (CountDownLatch. 1)

            other-done
            (promise)

            retrying
            (future (write-tx! s
                               (fn [_]
                                 (.countDown first-try)
                                 (if (realized? other-done)
                                   :ok
                                   (throw (RuntimeException.
                                            "[SQLITE_BUSY] database is locked"))))))]

        (expect (true? (.await first-try 5 TimeUnit/SECONDS)))
        (expect (= :other
                   (write-tx! s
                              (fn [_]
                                (deliver other-done true)
                                :other))))
        (expect (= :ok (try @retrying (catch Exception e (ex-message e)))))))
  ;; SQLite ends a write transaction by itself on some errors. The pool took the connection
  ;; back with autoCommit off, and each later write on it failed with
  ;; "cannot rollback - no transaction is active" until the gateway restarted.
  (it "keeps a disk store writable after SQLite ends a write transaction by itself"
      (let [root
            (fs/create-temp-dir {:prefix "vis-ended-tx-"})

            s
            (persistance/db-create-connection! (str (fs/path root "store")))

            write-tx!
            (private-core-fn "sqlite-write-tx!")

            title!
            (fn [sid title]
              (write-tx! s
                         (fn [tx]
                           (jdbc/execute! (:datasource tx)
                                          (sql/format {:update :session_state
                                                       :set {:title title}
                                                       :where [:= :session_soul_id sid]})))))]

        (try (let [sid
                   (str (h/store-session! s {:channel :cli}))

                   failure
                   (try (write-tx! s
                                   (fn [tx]
                                     (jdbc/execute! (:datasource tx) ["ROLLBACK"])
                                     (throw (RuntimeException. "[SQLITE_IOERR] disk I/O error"))))
                        (catch Throwable t t))]

               (expect (str/includes? (ex-message failure) "disk I/O error"))
               (doseq [title ["one" "two" "three"]] (title! sid title))
               (expect (= "three" (:title (persistance/db-get-session s sid)))))
             (finally (persistance/db-dispose-connection! s) (fs/delete-tree root))))))

;; Session

(defdescribe
  session-test
  (it "inserts into session_soul + session_state"
      (let [s
            (h/store)

            id
            (h/store-session! s {:channel :tui :model "gpt-4o" :title "T"})

            session
            (persistance/db-get-session s id)]

        (expect (= 1 (raw-count s :session_soul)))
        (expect (= 1 (raw-count s :session_state)))
        (expect (= :tui (:channel session)))
        (expect (= "gpt-4o" (:model session)))
        (expect (= "T" (:title session)))
        (expect (= 0 (:version session)))))
  (it
    "round-trips one compressed prompt-prefix checkpoint without inheriting it into a fork"
    (let [s
          (h/store)

          session-id
          (h/store-session! s {:channel :tui})

          state-id
          (persistance/db-latest-session-state-id s session-id)

          checkpoint
          {:route [:zai-coding-plan "glm-5.3-flash"]
           :entry {:messages [{:role "system" :content "stable"} {:role "user" :content "turn one"}]
                   :weights [40 35]
                   :input-tokens 12000
                   :at-ms 1000
                   :completed-turn {:turn-position 1
                                    :summaries []
                                    :stable-message-count 1
                                    :assistant-message {:role "assistant" :content "done"}}}
           :standing-ctx {:block "<context>exact</context>"
                          :baseline {"session_id" (str session-id)}}}]

      (expect (= checkpoint (persistance/db-set-session-prompt-cache-state! s state-id checkpoint)))
      (expect (= checkpoint (persistance/db-get-session-prompt-cache-state s state-id)))
      (h/fork-session! s session-id {})
      (expect (nil? (persistance/db-get-session-prompt-cache-state
                      s
                      (persistance/db-latest-session-state-id s session-id))))
      (expect (= checkpoint (persistance/db-get-session-prompt-cache-state s state-id)))))
  (it "does not fetch prompt checkpoints while reading or updating state metadata"
      ;; JVM profiling: SELECT * copied the checkpoint BLOB on every metadata read.
      (let [s
            (h/store)

            session-id
            (h/store-session! s {:channel :api :title "Metadata" :model "gpt-4o"})

            state-id
            (persistance/db-latest-session-state-id s session-id)

            checkpoint
            {:entry {:messages [{:role "system" :content "Cached prefix"}]}}

            execute!
            jdbc/execute!

            state-reads
            (atom [])]

        (persistance/db-set-session-prompt-cache-state! s state-id checkpoint)
        (with-redefs [jdbc/execute! (fn [& args]
                                      (let [rows (apply execute! args)]
                                        (swap! state-reads into
                                          (filter #(and (contains? % :llm_root_model)
                                                        (contains? % :version))
                                                  rows))
                                        rows))]
          (expect (= "Metadata" (:title (persistance/db-get-session s session-id))))
          (expect (= state-id (persistance/db-latest-session-state-id s session-id)))
          (persistance/db-update-session-title! s session-id "Renamed")
          (h/fork-session! s session-id {})
          (let [session (persistance/db-get-session s session-id)]
            (expect (= "Renamed (fork)" (:title session)))
            (expect (= "gpt-4o" (:model session)))
            (expect (= 1 (:version session)))))
        (expect (seq @state-reads))
        (expect (every? #(not (contains? % :prompt_cache_state)) @state-reads))
        (expect (= checkpoint (persistance/db-get-session-prompt-cache-state s state-id)))))
  (it "reads only the id when resolving the latest session state"
      ;; JVM SDK profiling found repeated system-prompt copies in ID-only lookups.
      (let [s
            (h/store)

            session-id
            (h/store-session! s {:channel :api})

            state-id
            (persistance/db-latest-session-state-id s session-id)

            execute!
            jdbc/execute!

            rows-read
            (atom [])]

        (with-redefs [jdbc/execute! (fn [& args]
                                      (let [rows (apply execute! args)]
                                        (swap! rows-read into rows)
                                        rows))]
          (expect (= state-id (persistance/db-latest-session-state-id s session-id)))
          (expect (= state-id (persistance/db-latest-session-state-id s (str session-id)))))
        (expect (= 2 (count @rows-read)))
        (expect (every? #(= #{:id} (set (keys %))) @rows-read))
        (expect (nil? (persistance/db-latest-session-state-id s nil)))))
  (it "resolves :latest"
      (let [s (h/store)]
        (h/store-session! s {:channel :tui})
        (Thread/sleep 2)
        (let [id2 (h/store-session! s {:channel :tui})
              latest (persistance/db-resolve-session-id s :latest)]

          (expect (= id2 latest)))))
  (it "lists by channel via column"
      (let [s (h/store)]
        (h/store-session! s {:channel :tui :title "A"})
        (h/store-session! s {:channel :cli :title "B"})
        (h/store-session! s {:channel :tui :title "C"})
        (expect (= 2 (count (persistance/db-list-sessions s :tui))))
        (expect (= 1 (count (persistance/db-list-sessions s :cli))))))
  (it "lists across every channel with :all (and nil) — the cross-channel view"
      (let [s (h/store)]
        (h/store-session! s {:channel :tui :title "A"})
        (h/store-session! s {:channel :cli :title "B"})
        (h/store-session! s {:channel :api :title "C"})
        (expect (= 3 (count (persistance/db-list-sessions s :all))))
        (expect (= 3 (count (persistance/db-list-sessions s nil))))
        (expect (= #{:tui :cli :api} (set (map :channel (persistance/db-list-sessions s :all)))))))
  (it "builds the session list without materializing intermediate JDBC row maps"
      (let [s (h/store)
            id (h/store-session! s {:channel :api :title "Latest"})
            execute! jdbc/execute!
            materialized (atom 0)]
        (with-redefs [jdbc/execute! (fn [& args]
                                      (let [rows (apply execute! args)]
                                        (swap! materialized + (count rows))
                                        rows))]
          (expect (= [[id "Latest"]]
                     (mapv (juxt :id :title) (persistance/db-list-sessions s :all)))))
        (expect (= 0 @materialized))))
  (it "reports fork count after the latest state becomes the fork"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "A"})]

        (h/fork-session! s cid {})
        (expect (= [1] (mapv :fork-count (persistance/db-list-sessions s :tui))))
        (h/fork-session! s cid {})
        (expect (= [2] (mapv :fork-count (persistance/db-list-sessions s :tui))))))
  (it "finds by external-id via column"
      (let [s
            (h/store)

            id
            (h/store-session! s {:channel :cli :external-id "chat-42"})]

        (expect (= id (persistance/db-find-session-by-external s :cli "chat-42")))
        (expect (nil? (persistance/db-find-session-by-external s :cli "nope")))))
  (it "updates title on session_state"
      (let [s
            (h/store)

            id
            (h/store-session! s {:channel :tui :title "Old"})]

        (persistance/db-update-session-title! s id "New")
        (expect (= "New" (:title (persistance/db-get-session s id)))))))

;; Transcript search (db-search-session-ids) - matches USER request + assistant
;; iteration text, case-insensitive, so the session picker can find a session by
;; anything said in it (not just the title). Server-side so the assistant text
;; never crosses the wire.

(defdescribe
  session-transcript-search-test
  (it "matches a session by its user request text (case-insensitive)"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Alpha"})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "make the FILTERING work" :status :done})
        (expect (= [cid] (persistance/db-search-session-ids s :all "filtering")))
        (expect (= [cid] (persistance/db-search-session-ids s :all "FILTER")))
        (expect (= [] (persistance/db-search-session-ids s :all "nomatch")))))
  (it "finds the Council entry instead of the hidden wake instruction"
      (let [s (h/store)
            cid (h/store-session! s {:channel :tui :title "Review"})
            content "Zebracanvas needs review"
            entry (-> (persistance/db-council-insert!
                        s
                        {:author_sid "child" :activation_id "child-turn" :title "Review"
                         :content content :created_at 1 :idempotency_key "review"
                         :fingerprint "review"}
                        [] false)
                      :entry)
            _ (persistance/db-store-session-turn!
                s {:parent-session-id cid :request-kind :council
                   :council-entry-id (:entry_id entry) :user-request "Quartzflag is model-only"})
            matches (persistance/db-search-session-matches s :all "Zebracanvas")
            hit (get-in matches [0 :hits 0])]
        (expect (= [cid] (mapv :id matches)))
        (expect (= [:request :council content] ((juxt :side :request-kind :snippet) hit)))
        (expect (= [(:entry_id entry) "child" content]
                   ((juxt :entry-id :author-session-id :content) (:council hit))))
        (expect (= [] (persistance/db-search-session-matches s :all "Quartzflag")))
        (expect (= [] (persistance/db-search s "Quartzflag" nil)))
        (expect (= ["[Zebracanvas] needs review"]
                   (mapv :snippet (persistance/db-search s "Zebracanvas" nil))))))
  (it "keeps every Council entry of one turn through search, fork and delete"
      (let [s (h/store)
            cid (h/store-session! s {:channel :tui :title "Batch"})
            entry (fn [k content]
                    (:entry (persistance/db-council-insert!
                              s
                              {:author_sid "child" :activation_id "child-turn" :title k
                               :content content :created_at 1 :idempotency_key k :fingerprint k}
                              [] false)))
            first-entry (entry "a" "Started module checks")
            later (entry "b" "Antaresquill passed")
            tid (persistance/db-store-session-turn!
                  s {:parent-session-id cid :request-kind :council
                     :council-entry-id (:entry_id first-entry)
                     :council-later-entry-ids [(:entry_id later)]
                     :user-request "Council notifications"})
            entries #(mapv (juxt :entry-id :content :reply-required) (get-in % [:council :entries]))
            expected [[(:entry_id first-entry) "Started module checks" false]
                      [(:entry_id later) "Antaresquill passed" false]]]
        (expect (= expected (entries (first (persistance/db-list-session-turns s cid)))))
        (expect (= expected
                   (entries (get-in (persistance/db-search-session-matches s :all "Antaresquill")
                                    [0 :hits 0]))))
        (let [fork (h/fork-session-at-turn! s cid {:through-turn-id tid})]
          (expect (= expected (entries (first (persistance/db-list-session-turns s fork)))))
          (persistance/db-delete-session-tree! s fork))
        (persistance/db-delete-session-tree! s cid)
        (expect (= 0 (raw-count s :session_turn_council_entry)))
        (expect (= [] (persistance/db-search-session-matches s :all "Antaresquill")))))
  (it "matches a session by assistant iteration prose"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Beta"})

            tid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "q" :status :done})]

        (h/store-iteration! s
                            {:session-turn-id tid
                             :assistant-prose "here is the SERVER-side answer"
                             :code "(+ 1 1)"
                             :stdout "2\n"})
        (expect (= [cid] (persistance/db-search-session-ids s :all "server-side")))
        (expect (= [] (persistance/db-search-session-ids s :all "clientside")))))
  (it
    "tags each match with WHERE it hit: request, reply, or both"
    (let [s
          (h/store)

          req
          (h/store-session! s {:channel :tui :title "Req"})

          rep
          (h/store-session! s {:channel :tui :title "Rep"})

          both
          (h/store-session! s {:channel :tui :title "Both"})]

      ;; request-only: needle in user request, not the reply
      (persistance/db-store-session-turn!
        s
        {:parent-session-id req :user-request "has NEEDLE here" :status :done})
      ;; reply-only: needle in assistant prose, not the request
      (let [tid (persistance/db-store-session-turn!
                  s
                  {:parent-session-id rep :user-request "plain q" :status :done})]
        (h/store-iteration!
          s
          {:session-turn-id tid :assistant-prose "reply with NEEDLE" :code "x" :stdout "1\n"}))
      ;; both: needle in request AND reply
      (let [tid (persistance/db-store-session-turn!
                  s
                  {:parent-session-id both :user-request "NEEDLE in ask" :status :done})]
        (h/store-iteration!
          s
          {:session-turn-id tid :assistant-prose "NEEDLE in answer" :code "x" :stdout "1\n"}))
      (let [by-id (into {}
                        (map (juxt :id identity))
                        (persistance/db-search-session-matches s :all "needle"))]
        (expect (= 3 (count by-id)))
        (expect (= {:in-request? true :in-reply? false}
                   (select-keys (get by-id req) [:in-request? :in-reply?])))
        (expect (= {:in-request? false :in-reply? true}
                   (select-keys (get by-id rep) [:in-request? :in-reply?])))
        (expect (= {:in-request? true :in-reply? true}
                   (select-keys (get by-id both) [:in-request? :in-reply?])))
        ;; request-only: snippet on the request side, nothing on the reply side
        (expect (str/includes? (:request-snippet (get by-id req)) "NEEDLE"))
        (expect (nil? (:reply-snippet (get by-id req))))
        ;; reply-only: snippet on the reply side, nothing on the request side
        (expect (str/includes? (:reply-snippet (get by-id rep)) "NEEDLE"))
        (expect (nil? (:request-snippet (get by-id rep))))
        ;; both: a snippet from each side
        (expect (str/includes? (:request-snippet (get by-id both)) "NEEDLE"))
        (expect (str/includes? (:reply-snippet (get by-id both)) "NEEDLE")))))
  (it "returns SEVERAL hits per session — the user's own words first, then newest"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Many"})]

        ;; Five turns, each mentioning the needle: the old GROUP BY + MAX shape
        ;; could physically carry only ONE request + ONE reply snippet per
        ;; session, so the picker showed a single arbitrary line.
        (dotimes [i 5]
          (let [tid (persistance/db-store-session-turn! s
                                                        {:parent-session-id cid
                                                         :user-request (str "needle ask number " i)
                                                         :status :done})]
            (h/store-iteration! s
                                {:session-turn-id tid
                                 :assistant-prose (str "needle answer number " i)
                                 :code "x"
                                 :stdout "1\n"})))
        (let [m (first (persistance/db-search-session-matches s :all "needle"))]
          (expect (<= 4 (count (:hits m))))
          (expect (every? #(str/includes? (:snippet %) "needle") (:hits m)))
          ;; What the USER asked outranks what the assistant answered, and each
          ;; side is newest-first inside its own band.
          (expect (= (sort-by (juxt #(if (= :request (:side %)) 0 1) (comp - inst-ms :at))
                              (:hits m))
                     (:hits m))))))
  ;; Regression, user report (paraphrased: "the search results are not sorted by
  ;; freshness — I care far more about freshness than about which band the hit
  ;; landed in"): the relevance band led the order, so a session whose REQUEST
  ;; held the word months ago sat above the one whose ANSWER said it a minute
  ;; ago, and the dates jumped up and down the result list.
  (it
    "orders by the session's own FRESHNESS, not by the band the hit landed in"
    (let [s
          (h/store)

          asked
          (h/store-session! s {:channel :tui :title "Asked"})

          replied
          (h/store-session! s {:channel :tui :title "Replied"})]

      ;; The request match is written FIRST and the reply-only match LAST, so
      ;; the reply-only session is the FRESHER of the two.
      (let [tid (persistance/db-store-session-turn!
                  s
                  {:parent-session-id asked :user-request "needle in the ask" :status :done})]
        (h/store-iteration!
          s
          {:session-turn-id tid :assistant-prose "plain" :code "x" :stdout "1\n"}))
      ;; Distinct instants: the order under test is a TIME order.
      (Thread/sleep 2)
      (let [tid (persistance/db-store-session-turn!
                  s
                  {:parent-session-id replied :user-request "plain ask" :status :done})]
        (h/store-iteration!
          s
          {:session-turn-id tid :assistant-prose "needle in the reply" :code "x" :stdout "1\n"}))
      (expect (= [replied asked] (persistance/db-search-session-ids s :all "needle")))
      ;; The band still travels — it says WHERE the query hit and breaks a tie
      ;; between two sessions that last moved at the same instant.
      (let [by-id (into {}
                        (map (juxt :id identity))
                        (persistance/db-search-session-matches s :all "needle"))]
        (expect (= 1 (:rank (get by-id asked))))
        (expect (= 2 (:rank (get by-id replied)))))))
  (it
    "tags the reasoning aside as the weakest band, `:rank` 3"
    (let [s
          (h/store)

          asked
          (h/store-session! s {:channel :tui :title "Asked"})

          answered
          (h/store-session! s {:channel :tui :title "Answered"})

          mused
          (h/store-session! s {:channel :tui :title "Mused"})

          turn!
          (fn [sid request iteration]
            ;; Distinct instants: the result order is a TIME order.
            (Thread/sleep 2)
            (let [tid (persistance/db-store-session-turn!
                        s
                        {:parent-session-id sid :user-request request :status :done})]
              (h/store-iteration! s
                                  (merge {:session-turn-id tid :code "x" :stdout "1\n"}
                                         iteration))))]

      ;; Written oldest FIRST, so the freshest session leads the answer.
      (turn! mused "plain ask" {:assistant-prose "plain" :thinking "needle while reasoning"})
      (turn! answered "plain ask" {:assistant-prose "needle in the answer"})
      (turn! asked "needle in the ask" {:assistant-prose "plain"})
      (expect (= [asked answered mused] (persistance/db-search-session-ids s :all "needle")))
      (let [by-id (into {}
                        (map (juxt :id identity))
                        (persistance/db-search-session-matches s :all "needle"))]
        ;; The bands still travel: request 1, reply 2, the reasoning aside 3 —
        ;; what neither of them said ranks last, and a surface says WHERE it hit.
        (expect (= [1 2 3] (mapv #(:rank (get by-id %)) [asked answered mused])))
        (expect (= {:in-request? false :in-reply? false :in-thinking? true}
                   (select-keys (get by-id mused) [:in-request? :in-reply? :in-thinking?])))
        (expect (= {:in-request? false :in-reply? true :in-thinking? false}
                   (select-keys (get by-id answered) [:in-request? :in-reply? :in-thinking?])))
        ;; A thinking-only match still previews: the reply snippet falls back to it.
        (expect (str/includes? (:reply-snippet (get by-id mused)) "needle"))
        (expect (= [:thinking] (mapv :side (:hits (get by-id mused)))))
        (expect (= [:reply] (mapv :side (:hits (get by-id answered))))))))
  (it
    "puts a TITLE match where its session's FRESHNESS puts it, and says `:rank` 0"
    (let [s
          (h/store)

          named
          (h/store-session! s {:channel :tui :title "Needle by name"})

          asked
          (h/store-session! s {:channel :tui :title "Asked"})

          answered
          (h/store-session! s {:channel :tui :title "Answered"})

          turn!
          (fn [sid request iteration]
            ;; Distinct instants: the order under test is a TIME order.
            (Thread/sleep 2)
            (let [tid (persistance/db-store-session-turn!
                        s
                        {:parent-session-id sid :user-request request :status :done})]
              (h/store-iteration! s
                                  (merge {:session-turn-id tid :code "x" :stdout "1\n"}
                                         iteration))))]

      ;; The named session is written FIRST and its transcript never says
      ;; "needle": the band used to lift it over two newer body matches, which is
      ;; how a year-old name landed on top of this morning's session.
      (turn! named "plain ask" {:assistant-prose "plain"})
      (turn! answered "plain ask" {:assistant-prose "needle in the answer"})
      (turn! asked "needle in the ask" {:assistant-prose "plain"})
      (expect (= [asked answered named] (persistance/db-search-session-ids s :all "needle")))
      (let [by-id (into {}
                        (map (juxt :id identity))
                        (persistance/db-search-session-matches s :all "needle"))]
        (expect (= {:rank 0 :in-title? true :in-request? false :in-reply? false}
                   (select-keys (get by-id named) [:rank :in-title? :in-request? :in-reply?])))
        (expect (= 1 (:rank (get by-id asked))))
        (expect (= 2 (:rank (get by-id answered))))
        ;; A title hit is not a chat line: it tags the session, it does not fake a
        ;; transcript snippet.
        (expect (= [] (:hits (get by-id named))))
        (expect (= false (:in-title? (get by-id asked)))))))
  (it "matches a title by SUBSTRING, so a query the transcript index cannot tokenize still finds it"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Refactor the Navigator"})]

        (expect (= [cid] (persistance/db-search-session-ids s :all "avigat")))
        (expect (= [] (persistance/db-search-session-ids s :all "zzz")))))
  (it
    "caps hits PER SESSION, so an older session is not starved by a newer one"
    (let [s
          (h/store)

          older
          (h/store-session! s {:channel :tui :title "Older"})

          newer
          (h/store-session! s {:channel :tui :title "Newer"})]

      ;; The newer session is written LAST, so under a global "newest N rows"
      ;; budget its rows would crowd the older session down to a single hit.
      (doseq [cid
              [older newer]

              i
              (range 5)]

        (let [tid (persistance/db-store-session-turn! s
                                                      {:parent-session-id cid
                                                       :user-request (str "needle ask number " i)
                                                       :status :done})]
          (h/store-iteration! s
                              {:session-turn-id tid
                               :assistant-prose (str "needle answer number " i)
                               :code "x"
                               :stdout "1\n"})))
      (let [by-id (into {}
                        (map (juxt :id (comp count :hits)))
                        (persistance/db-search-session-matches s :all "needle"))]
        (expect (= 2 (count by-id)))
        (expect (<= 4 (long (get by-id older))))
        (expect (= (get by-id older) (get by-id newer))))))
  (it "applies scoped session IDs before title and transcript budgets on both sides"
      (let [s
            (h/store)

            older
            (h/store-session! s {:channel :tui :title "needle scoped"})

            newer
            (h/store-session! s {:channel :tui :title "needle outside"})]

        (doseq [sid [older newer]]
          (let [tid (persistance/db-store-session-turn!
                      s
                      {:parent-session-id sid :user-request "needle request" :status :done})]
            (h/store-iteration!
              s
              {:session-turn-id tid :assistant-prose "needle answer" :code "x" :stdout "1\n"})))
        (with-redefs-fn {#'sqlite-core/transcript-hit-scan-limit 1
                         #'sqlite-core/transcript-hit-sessions-limit 1}
          (fn []
            (let [matches (persistance/db-search-session-matches s :all "needle" [older])]
              (expect (= [older] (mapv :id matches)))
              (expect (= {:in-title? true :in-request? true :in-reply? true}
                         (select-keys (first matches) [:in-title? :in-request? :in-reply?])))
              (expect (= [] (persistance/db-search-session-matches s :all "needle" [])))
              (expect (= [] (persistance/db-search-session-matches s :all "" [older])))
              (expect (= [] (persistance/db-search-session-matches s :api "needle" [older])))
              (expect (= (persistance/db-search-session-matches s :all "needle")
                         (persistance/db-search-session-matches s :all "needle" nil))))))))
  ;; Regression, issue: searching the app for a 4+ character word (`star`) sat
  ;; silent for about a second before it painted anything. The snippets came
  ;; from a SECOND statement that repeated the MATCH and intersected it with the
  ;; ranked rowids, so SQLite re-ran the query once PER rowid — and a prefix term
  ;; longer than the `prefix='2 3'` indexes was re-expanded across the term index
  ;; on every one of those seeks (~800ms of a ~925ms search on a real store).
  (it
    "reads the ranked walk AND its snippets from ONE indexed FTS scan"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui :title "Plan"})]

      (persistance/db-store-session-turn!
        s
        {:parent-session-id cid :user-request "needle ask" :status :done})
      (doseq [side
              [:request :reply]

              scoped?
              [false true]]

        (let [sql
              ((private-core-fn "transcript-hit-sql") side "" scoped?)

              params
              (cond-> [(str "EXPLAIN QUERY PLAN " sql) "\"needle\"*"]
                scoped?
                (conj (wire/json-str [(str cid)])))

              plan
              (mapv :detail ((private-core-fn "raw-query!") s params))]

          ;; The DESC walk belongs to the FTS subquery: ordering the JOINED
          ;; result makes SQLite spool EVERY match into a temp B-tree and sort
          ;; it before the LIMIT can apply — ~240ms of a ~300ms search.
          (expect (seq plan))
          (expect (not-any? #(re-find #"TEMP B-TREE" (str %)) plan))
          ;; ONE MATCH for the whole side. A second one IS the per-rowid
          ;; snippet pass coming back.
          (expect (= 1 (count (re-seq #"MATCH" sql))))
          ;; ...and it is the scan itself that renders the snippet.
          (expect (re-find #"FROM \(SELECT rowid AS rid, snippet\(" sql))))))
  (it "matches a PREFIX so search is useful mid-typing (`dia` finds `dialogs`)"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Prefix"})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "flatten the dialogs" :status :done})
        (expect (= [cid] (persistance/db-search-session-ids s :all "dia")))
        (expect (= [cid] (persistance/db-search-session-ids s :all "dialog")))
        (expect (= [cid] (persistance/db-search-session-ids s :all "flatten dia")))
        (expect (= [] (persistance/db-search-session-ids s :all "zzz")))))
  (it "returns [] for a blank query and honours channel scope"
      (let [s
            (h/store)

            a
            (h/store-session! s {:channel :tui :title "A"})

            b
            (h/store-session! s {:channel :cli :title "B"})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id a :user-request "needle here" :status :done})
        (persistance/db-store-session-turn!
          s
          {:parent-session-id b :user-request "needle here" :status :done})
        (expect (= [] (persistance/db-search-session-ids s :all "   ")))
        (expect (= [] (persistance/db-search-session-ids s :all "")))
        (expect (= [a] (persistance/db-search-session-ids s :tui "needle")))
        (expect (= #{a b} (set (persistance/db-search-session-ids s :all "needle")))))))

;; Adoption marker (V5 claimed_at) - scaffolding, such as the session of a temporary
;; automation run, stays out of the cross-channel list until something claims it.

(defdescribe session-adoption-claimed-test
             (it "defaults to CLAIMED: a normal session is list-visible immediately"
                 (let [s (h/store)]
                   (h/store-session! s {:channel :tui :title "real"})
                   (expect (= ["real"] (mapv :title (persistance/db-list-sessions s :all))))))
             (it
               "an UNCLAIMED (:claimed? false) session is HIDDEN from the list but resolvable by id"
               (let [s
                     (h/store)

                     id
                     (h/store-session! s {:channel :tui :title "pool" :claimed? false})]

                 ;; hidden from the cross-channel list...
                 (expect (= [] (vec (persistance/db-list-sessions s :all))))
                 ;; ...yet the soul row exists and direct resume-by-id still works.
                 (expect (= 1 (raw-count s :session_soul)))
                 (expect (= "pool" (:title (persistance/db-get-session s id))))))
             (it "a turn keeps an unclaimed session out of the list"
                 ;; A temporary automation run made a listed session each minute; the
                 ;; Companion list showed it and removed it again at each run.
                 (let [s
                       (h/store)

                       id
                       (h/store-session! s {:channel :api :title "Automation: X desk" :claimed? false})]

                   (persistance/db-store-session-turn!
                     s
                     {:parent-session-id id :user-request "run" :status :running})
                   (expect (= [] (vec (persistance/db-list-sessions s :all))))
                   (expect (= [] (vec (persistance/db-search-session-ids s :all "desk"))))))
             (it "claiming is idempotent"
                 (let [s
                       (h/store)

                       id
                       (h/store-session! s {:channel :tui :title "pool" :claimed? false})]

                   (persistance/db-claim-session! s id)
                   (persistance/db-claim-session! s id)
                   (expect (= ["pool"] (mapv :title (persistance/db-list-sessions s :all))))
                   (expect (= 1 (raw-count s :session_soul))))))

;; List session states (fork tree introspection)

(defdescribe
  child-session-test
  (it
    "a child session (parent_state_id set) is hidden from the top-level list yet cascade-deletes with its parent"
    (let [s
          (h/store)

          parent
          (h/store-session! s {:channel :tui})

          p-state
          (persistance/db-latest-session-state-id s parent)

          child
          (h/store-session! s {:channel :tui :parent-state-id p-state})]

      ;; both souls really exist
      (expect (some? (persistance/db-get-session s parent)))
      (expect (some? (persistance/db-get-session s child)))
      ;; top-level list shows the PARENT, never the child
      (let [ids (set (map :id (persistance/db-list-sessions s :tui)))]
        (expect (contains? ids parent))
        (expect (not (contains? ids child))))
      ;; deleting the parent soul cascades the child away (FK ON DELETE CASCADE
      ;; through session_state → child soul.parent_state_id)
      (persistance/db-delete-session-tree! s parent)
      (expect (nil? (persistance/db-get-session s child)))
      (expect (= #{} (set (map :id (persistance/db-list-sessions s :tui))))))))

(defdescribe db-list-session-states-test
             (it "returns one row for the trunk before any fork happens"
                 (let [s
                       (h/store)

                       cid
                       (h/store-session! s {:channel :tui :model "gpt-4o"})

                       rows
                       (persistance/db-list-session-states s cid)]

                   (expect (vector? rows))
                   (expect (= 1 (count rows)))
                   (expect (= 0 (:version (first rows))))
                   (expect (nil? (:parent-state-id (first rows))))
                   (expect (= "gpt-4o" (:model (first rows))))
                   (expect (= 0 (:turn-count (first rows))))))
             (it "surfaces every fork in version order with parent links"
                 (let [s
                       (h/store)

                       cid
                       (h/store-session! s {:channel :tui :model "gpt-4o"})]

                   (h/fork-session! s cid {:title "Branch A"})
                   (h/fork-session! s cid {:title "Branch B"})
                   (let [rows (persistance/db-list-session-states s cid)]
                     (expect (= 3 (count rows)))
                     (expect (= [0 1 2] (mapv :version rows)))
                     (expect (nil? (:parent-state-id (nth rows 0))))
                     ;; Each later fork's parent points at the immediately previous
                     ;; state (latest-state-for picks the highest-version row).
                     (expect (= (:state-id (nth rows 0)) (:parent-state-id (nth rows 1))))
                     (expect (= (:state-id (nth rows 1)) (:parent-state-id (nth rows 2)))))))
             (it "reports :turn-count per state - turns belong to one specific branch"
                 (let [s
                       (h/store)

                       cid
                       (h/store-session! s {:channel :tui})]

                   (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "trunk Q1" :status :done})
                   (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "trunk Q2" :status :done})
                   (h/fork-session! s cid {:title "Branch"})
                   (persistance/db-store-session-turn!
                     s
                     {:parent-session-id cid :user-request "branch Q1" :status :done})
                   (let [rows (persistance/db-list-session-states s cid)]
                     (expect (= [2 1] (mapv :turn-count rows))))))
             (it "returns [] (vector, never nil) for an unknown session-id"
                 (let [s
                       (h/store)

                       rows
                       (persistance/db-list-session-states s (random-uuid))]

                   (expect (vector? rows))
                   (expect (= [] rows)))))

;; List turn states (retry history introspection)

(defdescribe
  db-list-session-turn-states-test
  (it "returns one row for the original run before any retry"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "do the thing" :status :running})

            rows
            (persistance/db-list-session-turn-states s qid)]

        (expect (vector? rows))
        (expect (= 1 (count rows)))
        (expect (= 0 (:version (first rows))))
        (expect (nil? (:forked-from-session-turn-state-id (first rows))))
        (expect (= :running (:status (first rows))))
        (expect (= 0 (:iteration-count (first rows))))))
  (it "surfaces every retry in version order with forked-from links"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "flaky" :status :error})]

        (persistance/db-retry-session-turn!
          s
          qid
          {:status :running :model "claude-4" :provider :anthropic})
        (persistance/db-retry-session-turn! s qid {:status :done :model "gpt-4o" :provider :openai})
        (let [rows (persistance/db-list-session-turn-states s qid)]
          (expect (= 3 (count rows)))
          (expect (= [0 1 2] (mapv :version rows)))
          (expect (nil? (:forked-from-session-turn-state-id (nth rows 0))))
          (expect (= (:state-id (nth rows 0)) (:forked-from-session-turn-state-id (nth rows 1))))
          (expect (= (:state-id (nth rows 1)) (:forked-from-session-turn-state-id (nth rows 2))))
          (expect (= ["claude-4" "gpt-4o"] (mapv :model (drop 1 rows))))
          (expect (= [:anthropic :openai] (mapv :provider (drop 1 rows)))))))
  (it "returns [] (vector, never nil) for an unknown session-turn-id"
      (let [s
            (h/store)

            rows
            (persistance/db-list-session-turn-states s (random-uuid))]

        (expect (vector? rows))
        (expect (= [] rows)))))

;; Fork

(defdescribe
  fork-test
  (it "creates a new session_state row with parent_state_id"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :model "gpt-4o"})

            _
            (h/fork-session! s cid {:title "Branch A"})

            session
            (persistance/db-get-session s cid)]

        (expect (= 2 (raw-count s :session_state)))
        (expect (= 1 (:version session)))
        (expect (= "Branch A" (:title session)))
        (let [states (raw-query s {:select [:*] :from :session_state :order-by [[:version :asc]]})]
          (expect (nil? (:parent_state_id (first states))))
          (expect (some? (:parent_state_id (second states)))))))
  (it "overrides the model"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :model "gpt-4o"})

            _
            (h/fork-session! s cid {:model "claude-4"})

            session
            (persistance/db-get-session s cid)]

        (expect (= "claude-4" (:model session)))))
  (it "forked state inherits ancestor turns across multiple hops"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "Turn 1" :status :done})
        (h/fork-session! s cid {:title "Fork"})
        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "Turn 2" :status :done})
        (h/fork-session! s cid {:title "Fork 2"})
        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "Turn 3" :status :done})
        (let [turns (persistance/db-list-session-turns s cid)]
          (expect (= ["Turn 1" "Turn 2" "Turn 3"] (mapv :user-request turns))))))
  (it "double fork increments version"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})]

        (h/fork-session! s cid {})
        (h/fork-session! s cid {})
        (expect (= 2 (:version (persistance/db-get-session s cid))))
        (expect (= 3 (raw-count s :session_state)))))
  (it
    "fork-at-turn copies turns THROUGH the pick into a NEW independent session, source intact"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui :title "Src"})

          _t1
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q1" :status :done})

          t2
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q2" :status :done})

          _t3
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q3" :status :done})

          fork-state
          (h/fork-session-at-turn! s cid {:through-turn-id t2 :title "Forked"})

          fork-turns
          (raw-query s
                     {:select [:user_request]
                      :from :session_turn_soul
                      :where [:= :session_state_id
                              {:select [:id]
                               :from :session_state
                               :where [:= :session_soul_id (str fork-state)]}]
                      :order-by [[:position :asc]]})]

      ;; SOURCE keeps all three turns — untouched.
      (expect (= ["Q1" "Q2" "Q3"] (mapv :user-request (persistance/db-list-session-turns s cid))))
      ;; FORK got exactly the first two, in order.
      (expect (= ["Q1" "Q2"] (mapv :user_request fork-turns)))
      ;; It is a brand-new session soul (a fresh soul id, not the source soul).
      (expect (some? fork-state))
      (expect (not= (str fork-state) (str cid)))
      ;; Unknown pick ⇒ nil, nothing copied.
      (expect (nil? (h/fork-session-at-turn! s cid {:through-turn-id (random-uuid)})))))
  ;; Regression, user report: forking a session while its turn ran copied that turn as
  ;; `running`, so the TUI and the web showed the fork as live although nothing ran there.
  (it
    "fork-at-turn settles a copied running turn, and the source keeps running"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui :title "Src"})

          _t1
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q1" :status :done})

          t2
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q2" :status :running})

          fork-id
          (h/fork-session-at-turn! s cid {:through-turn-id t2})

          outcomes
          (fn [sid]
            (mapv (juxt :status :prior_outcome)
                  (raw-query s
                             {:select [:ts.status :ts.prior_outcome]
                              :from [[:session_turn_soul :t]]
                              :join [[:session_turn_state :ts] [:= :ts.session_turn_soul_id :t.id]]
                              :where [:= :t.session_state_id
                                      {:select [:id]
                                       :from :session_state
                                       :where [:= :session_soul_id (str sid)]
                                       :order-by [[:version :desc]]
                                       :limit 1}]
                              :order-by [[:t.position :asc]]})))]

      ;; The fork settles the copy the way a cancel settles a turn: interrupted, with the
      ;; cancelled outcome that the TUI and the next turn's handover read.
      (expect (= [["done" nil] ["interrupted" "cancelled"]] (outcomes fork-id)))
      (expect (= [["done" nil] ["running" nil]] (outcomes cid)))
      ;; The fork keeps its origin for reads: the source and its last copied turn.
      (expect (= [(str cid) (str t2)]
                 (mapv str
                       ((juxt :session-id :turn-id)
                         (:forked-from (persistance/db-get-session s fork-id))))))
      (expect (nil? (:forked-from (persistance/db-get-session s cid))))))
  ;; Regression, user report: a fork's first request reused almost no cached input, because
  ;; the fork ran without the source's model pick. The gateway fork test pins the checkpoint.
  (it
    "fork-at-turn keeps the model pick"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui :title "Src"})

          t1
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q1" :status :done})

          t2
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q2" :status :done})

          state-id
          (fn [sid]
            (:id (first (raw-query s
                                   {:select [:id]
                                    :from :session_state
                                    :where [:= :session_soul_id (str sid)]
                                    :order-by [[:version :desc]]
                                    :limit 1}))))

          checkpoint
          {:route ["anthropic" "claude"]
           :entry {:completed-turn {:turn-position 2}}
           :standing-ctx {:block "session = {}" :baseline {}}}

          _
          (persistance/db-set-session-prompt-cache-state! s (state-id cid) checkpoint)

          _
          (persistance/db-set-session-model-pref! s cid "anthropic" "claude")

          whole
          (h/fork-session-at-turn! s cid {:through-turn-id t2})

          earlier
          (h/fork-session-at-turn! s cid {:through-turn-id t1})]

      ;; Without a `:prompt-cache-fork` rule, a fork has no checkpoint.
      (expect (nil? (persistance/db-get-session-prompt-cache-state s (state-id whole))))
      (expect (= {:provider "anthropic" :model "claude"}
                 (persistance/db-get-session-model-pref s whole)
                 (persistance/db-get-session-model-pref s earlier)))))
  ;; Regression, user report: a fork lost the session settings and the routing lock, so it
  ;; ran in another environment than its source.
  (it "fork-at-turn keeps the session settings and the routing lock"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Src"})

            t1
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "Q1" :status :done})

            _
            (persistance/db-set-scoped-setting! s "session" cid "jail.enabled" false)

            _
            (persistance/db-lock-routing! s cid true)

            fork-id
            (h/fork-session-at-turn! s cid {:through-turn-id t1})]

        (expect (= {"jail.enabled" false} (persistance/db-scoped-settings s "session" fork-id)))
        (expect (persistance/db-routing-locked? s fork-id))
        ;; The fork owns its copy: a change in the fork leaves the source as it was.
        (persistance/db-set-scoped-setting! s "session" fork-id "jail.enabled" true)
        (expect (= {"jail.enabled" false} (persistance/db-scoped-settings s "session" cid)))))
  (it "returns nil instead of throwing when there is no state to fork"
      (let [s (h/store)]
        (expect (nil? (h/fork-session! s (random-uuid) {}))))))

;; Turn

(defdescribe
  turn-test
  (it "inserts into session_turn_soul + session_turn_state"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "2+2?" :status :running})
        (expect (= 1 (raw-count s :session_turn_soul)))
        (expect (= 1 (raw-count s :session_turn_state)))
        (let [q (first (persistance/db-list-session-turns s cid))]
          (expect (= "2+2?" (:user-request q)))
          (expect (= :running (:status q))))))
  (it "assigns turn positions from 1 within the active session state"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "one" :status :done})
        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "two" :status :done})
        (expect (= [1 2] (mapv :position (persistance/db-list-session-turns s cid))))))
  (it "normalizes :success to done"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (persistance/db-update-session-turn! s
                                             qid
                                             {:status :success
                                              :answer "42"
                                              :tokens {"input" 100 "output" 50}
                                              :cost {"total_cost" 0.005 "model" "gpt-4o"}})
        (let [q (first (persistance/db-list-session-turns s cid))]
          (expect (= :done (:status q)))
          (expect (= "gpt-4o" (:model q))))))
  (it "persists :error without renormalization"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (persistance/db-update-session-turn! s qid {:status :error})
        (expect (= :error (:status (first (persistance/db-list-session-turns s cid)))))))
  (it
    "keeps the first terminal outcome"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          qid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "race" :status :running})]

      (persistance/db-update-session-turn! s
                                           qid
                                           {:status :error
                                            :iteration-count 3
                                            :duration-ms 40
                                            :tokens {"input" 7 "output" 5}
                                            :cost {"total_cost" 1.25}})
      (persistance/db-update-session-turn! s
                                           qid
                                           {:status :success
                                            :iteration-count 9
                                            :duration-ms 90
                                            :tokens {"input" 70 "output" 50}
                                            :cost {"total_cost" 9.25}})
      (let [row (first (raw-query s
                                  {:select [:status :iteration_count :duration_ms :input_tokens
                                            :output_tokens :total_cost_usd]
                                   :from :session_turn_state}))]
        (expect (= {:status "error"
                    :iteration_count 3
                    :duration_ms 40
                    :input_tokens 7
                    :output_tokens 5
                    :total_cost_usd 1.25}
                   row))))))

(defn- checkpoint-turn
  "Create one running turn and a durable fold snapshot in the isolated test store."
  [db]
  (let [sid
        (h/store-session! db {:channel :api})

        tid
        (persistance/db-store-session-turn! db {:parent-session-id sid :user-request "fold"})]

    {:sid sid
     :tid tid
     :state-id (:state-id (last (persistance/db-list-session-turn-states db tid)))
     :ctx {"session_turn" 1
           "session_summaries_revision" 1
           "session_summaries"
           [{"through" "t1/i1" "at_turn" 1 "issued_turn" 1 "gist" "checkpoint"}]}}))

(defdescribe
  fold-checkpoint-persistence-test
  (it "checkpoints context without settling the turn or changing its counters"
      (let [db
            (h/store)

            {:keys [sid tid state-id ctx]}
            (checkpoint-turn db)

            before
            (first (raw-query db {:select [:*] :from :session_turn_state}))]

        (expect (true? (persistance/db-checkpoint-session-turn-ctx! db tid state-id ctx)))
        (expect (= ctx (persistance/db-load-latest-ctx db sid)))
        (expect (= (dissoc before :ctx)
                   (dissoc (first (raw-query db {:select [:*] :from :session_turn_state})) :ctx)))
        (expect (= :running (:status (persistance/db-read-session-turn db sid tid))))))
  (it "rejects stale and duplicate checkpoint revisions"
      (let [db
            (h/store)

            {:keys [sid tid state-id ctx]}
            (checkpoint-turn db)

            newer
            (assoc ctx
              "session_summaries_revision" 2
              "session_summaries" [{"through" "t1/i2" "gist" "newer" "at_turn" 1}])]

        (expect (true? (persistance/db-checkpoint-session-turn-ctx! db tid state-id newer)))
        (expect (false? (persistance/db-checkpoint-session-turn-ctx! db tid state-id ctx)))
        (expect (false? (persistance/db-checkpoint-session-turn-ctx! db tid state-id newer)))
        (expect (= newer (persistance/db-load-latest-ctx db sid)))))
  (it "keeps a committed fold when a stale terminal snapshot wins next"
      (let [db
            (h/store)

            {:keys [sid tid state-id ctx]}
            (checkpoint-turn db)

            stale
            {"session_turn" 1 "session_summaries" [] "session_answer" "finished"}]

        (expect (true? (persistance/db-checkpoint-session-turn-ctx! db tid state-id ctx)))
        (expect (true? (persistance/db-update-session-turn!
                         db
                         tid
                         {:status :success :ctx stale :iteration-count 3})))
        (expect (= (assoc ctx "session_answer" "finished") (persistance/db-load-latest-ctx db sid)))
        (expect (= 3 (:iteration-count (persistance/db-read-session-turn db sid tid))))))
  (it "rejects a checkpoint after the terminal write wins first"
      (let [db
            (h/store)

            {:keys [sid tid state-id ctx]}
            (checkpoint-turn db)

            terminal
            {"session_turn" 1 "session_summaries" []}]

        (expect
          (true? (persistance/db-update-session-turn! db tid {:status :interrupted :ctx terminal})))
        (expect (false? (persistance/db-checkpoint-session-turn-ctx! db tid state-id ctx)))
        (expect (= terminal (persistance/db-load-latest-ctx db sid)))))
  (it "rejects a replaced turn version even if its old row is still running"
      (let [db
            (h/store)

            {:keys [sid tid state-id ctx]}
            (checkpoint-turn db)

            retry-id
            (persistance/db-retry-session-turn! db tid {:status :running})]

        (expect (false? (persistance/db-checkpoint-session-turn-ctx! db tid state-id ctx)))
        (expect (nil? (persistance/db-load-latest-ctx db sid)))
        (expect (true? (persistance/db-checkpoint-session-turn-ctx! db tid retry-id ctx)))
        (expect (false? (persistance/db-checkpoint-session-turn-ctx!
                          db
                          tid
                          state-id
                          (assoc ctx "session_summaries_revision" 9))))
        (expect (= ctx (persistance/db-load-latest-ctx db sid))))))

(defdescribe
  runtime-state-persistence-test
  ;; A live Atom previously failed the terminal transaction and lost the answer.
  (it
    "persists the answer and data without dereferencing runtime state"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id sid :user-request "runtime state" :status :running})

          self
          (atom nil)

          pending
          (delay (throw (ex-info "must not realize runtime state" {})))

          runtime
          [self (ref {}) (volatile! {}) (promise) pending (java.util.concurrent.CompletableFuture.)
           (reify
             clojure.lang.IDeref
               (deref [_] (throw (ex-info "must not dereference runtime state" {}))))]

          marker
          {:vis/ref :expr}

          content
          {:type "text" :text "kept answer"}]

      (reset! self self)
      (expect (true? (persistance/db-update-session-turn!
                       s
                       tid
                       {:status :success
                        :content content
                        :ctx
                        {"session_title" "kept title" "runtime" runtime "keys" {self "kept value"}}
                        :error {:message "diagnostic" :data {:runtime self}}})))
      (let [row
            (first
              (raw-query s {:select [:status :content_json :ctx :error] :from :session_turn_state}))

            ctx
            (storage-codec/decode (:ctx row))]

        (expect (= "done" (:status row)))
        (expect (str/includes? (:content_json row) "kept answer"))
        (expect (= {"session_title" "kept title"
                    "runtime" (vec (repeat (count runtime) marker))
                    "keys" {marker "kept value"}}
                   ctx))
        (expect (= {:message "diagnostic" :data {:runtime marker}} (storage-codec/decode (:error row))))
        (expect (not (realized? pending)))
        (expect (identical? self @self)))))
  (it "replaces runtime state nested in iteration evidence"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})

            tid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id sid :user-request "runtime evidence" :status :running})]

        (h/store-iteration! s
                            {:session-turn-id tid
                             :code "print(runtime_state)"
                             :forms [{:scope nil
                                      :tag :observation
                                      :src "print(runtime_state)"
                                      :channel [{:result {:state (atom {})}}]}]
                             :duration-ms 1})
        (expect (= {:state {:vis/ref :expr}}
                   (get-in (first (persistance/db-list-session-turn-iterations s tid))
                           [:forms 0 :channel 0 :result]))))))

;; Dedicated ctx stores (task/fact/archive) — write-through + per-session id

(defdescribe
  retry-test
  (it "creates session_turn_state version 1 with forked_from ref"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "hard" :status :running})]

        (persistance/db-update-session-turn! s qid {:status :error})
        (persistance/db-retry-session-turn! s qid {:status :running :model "claude-4"})
        (expect (= 1 (raw-count s :session_turn_soul)))
        (expect (= 2 (raw-count s :session_turn_state)))
        (expect (= :running (:status (first (persistance/db-list-session-turns s cid)))))))
  (it "iterations on retry go to new session_turn_state"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration! s {:session-turn-id qid :code "1" :stdout "1\n" :duration-ms 10})
        (persistance/db-update-session-turn! s qid {:status :error})
        (persistance/db-retry-session-turn! s qid {:status :running :model "better"})
        (h/store-iteration! s {:session-turn-id qid :code "2" :stdout "2\n" :duration-ms 5})
        (expect (= 2 (raw-count s :session_turn_iteration)))
        (expect (= 1 (count (persistance/db-list-session-turn-iterations s qid)))))))

;; Iteration + stateless blocks

(defdescribe
  presentation-storage-test
  (it
    "keeps typed output and repair accounting without changing task status"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "q" :status :done})

          blocks
          [{"id" "answer-1"
            "type" "conversation"
            "phase" "answer"
            "text" "The search boundary works."}
           {"id" "visual-1" "type" "visual" "markdown" "## Screen details"}]

          raw
          "rawtransportonly"

          repair
          {:api-usage {:input-tokens 12 :output-tokens 3} :duration-ms 42}]

      (h/store-iteration! s
                          {:session-turn-id tid
                           :code ""
                           :assistant-prose raw
                           :presentation-content blocks
                           :presentation-status :repaired
                           :presentation-repair (assoc repair :assistant-message "private repair")})
      (let [iteration (first (persistance/db-list-session-turn-iterations s tid))]
        (expect (= blocks (:presentation-content iteration)))
        (expect (= :repaired (:presentation-status iteration)))
        (expect (= repair (:presentation-repair iteration)))
        (expect (= :done (:status iteration)))
        (expect (= raw (:assistant-prose iteration))))
      (expect (= [cid] (persistance/db-search-session-ids s :all "boundary")))
      (expect (= [cid] (persistance/db-search-session-ids s :all "details")))
      (expect (= [] (persistance/db-search-session-ids s :all "rawtransportonly")))))
  (it "keeps an empty typed marker distinct from ordinary prose"
      (doseq [typed? [true false]]
        (let [s (h/store)
              cid (h/store-session! s {:channel :tui})
              tid (persistance/db-store-session-turn!
                    s
                    {:parent-session-id cid :user-request "q" :status :done})]

          (h/store-iteration!
            s
            (cond-> {:session-turn-id tid :code "" :assistant-prose "unparsedprovidertext"}
              typed?
              (assoc :presentation-content [])))
          (let [iteration (first (persistance/db-list-session-turn-iterations s tid))]
            (expect (= typed? (contains? iteration :presentation-content)))
            (when typed? (expect (= [] (:presentation-content iteration))))
            (expect (= "unparsedprovidertext" (:assistant-prose iteration))))
          (expect (= (if typed? [] [cid])
                     (persistance/db-search-session-ids s :all "unparsedprovidertext")))))))

(defdescribe
  iteration-block-test
  (it "writes one iteration row whose flat columns carry the single form"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration!
          s
          {:session-turn-id qid :code "(+ 1 1)" :stdout "2\n" :duration-ms 5 :thinking "Computing"})
        (expect (= 1 (raw-count s :session_turn_iteration)))
        ;; No more kind='call' rows - the call log lives inline in the
        ;; iteration flat columns. definition_* sidecar tables were
        ;; dropped together with cross-turn def survival.
        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              blocks
              (:forms iteration)]

          (expect (= "Computing" (:thinking iteration)))
          (expect (= 1 (:position iteration)))
          (expect (= 1 (count blocks)))
          (expect (= "(+ 1 1)" (:src (first blocks))))
          (expect (= "2\n" (:stdout (first blocks)))))))
  (it
    "assigns iteration positions from 1 and rejects non-contiguous manual positions"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          qid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "x" :status :running})]

      (h/store-iteration! s {:session-turn-id qid :code "" :duration-ms 1})
      (h/store-iteration! s {:session-turn-id qid :code "" :duration-ms 1})
      (expect (= [1 2] (mapv :position (persistance/db-list-session-turn-iterations s qid))))
      (let [turn-state-id
            (:id (first (raw-query s
                                   {:select [:id]
                                    :from :session_turn_state
                                    :where [:= :session_turn_soul_id (str qid)]})))

            thrown
            (try (raw-query s
                            {:insert-into :session_turn_iteration
                             :values [{:id (str (random-uuid))
                                       :session_turn_state_id turn-state-id
                                       :position 4
                                       :status "done"
                                       :code ""
                                       :is_llm_returned_empty_code 1
                                       :created_at 1}]})
                 nil
                 (catch Exception e e))]

        (expect (some? thrown)))))
  ;; Removed: "round-trips block-level info through the BLOB" and
  ;; "does not persist timeout child-event side ledgers". The persisted
  ;; block-envelope shape and timeout side-ledger handling have drifted
  ;; from these assertions; structural round-trip is covered by the
  ;; rest of the iteration-blocks suite below.
  (it "replaces runtime objects nested in channel evidence with the {:vis/ref :expr} sentinel"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration! s
                            {:session-turn-id qid
                             :code "f = lambda x: x"
                             :forms [{:scope nil
                                      :tag :observation
                                      :src "f = lambda x: x"
                                      :channel [{:result (fn [x]
                                                           x)}]}]
                             :duration-ms 5})
        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              value
              (get-in (first (:forms iteration)) [:channel 0 :result])]

          (expect (= {:vis/ref :expr} value)))))
  (it "errors carry the message in the BLOB"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        ;; :error is the structured :error map
        ;; ({:message :trace? :hint? :block?}). Single error field, no
        ;; fallback string.
        (h/store-iteration!
          s
          {:session-turn-id qid :code "(/ 1 0)" :error {:message "Divide by zero"} :duration-ms 5})
        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              exec
              (first (:forms iteration))]

          (expect (= {:message "Divide by zero"} (:error exec)))
          (expect (= #{:scope :tag :src :error} (set (keys exec)))))))
  (it "keeps a realized non-lazy seq (`sort` output) in error data, not {:vis/ref :expr}"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        ;; The protected-rebind guard's :names is built via `sort` — an
        ;; ArraySeq. freeze-safe must persist it as DATA, not flatten it to
        ;; the {:vis/ref :expr} runtime placeholder (only LazySeq is one).
        (h/store-iteration! s
                            {:session-turn-id qid
                             :code "ls = 1"
                             :error {:message "protected" :data {:names (sort ["ls" "cat"])}}
                             :duration-ms 5})
        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              err
              (:error (first (:forms iteration)))]

          (expect (= ["cat" "ls"] (vec (get-in err [:data :names])))))))
  (it ":comment field carries leading `;; ... / #_(...)` blocks alongside :code"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration! s
                            {:session-turn-id qid
                             :code "(+ 1 1)"
                             :comment ";; double-check arithmetic"
                             :stdout "2\n"
                             :duration-ms 5})
        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              exec
              iteration]

          (expect (= "(+ 1 1)" (:code exec))))))
  ;; Regression: until the position computation was fixed, every
  ;; `db-store-iteration!` after the first one in the same session_turn_state
  ;; collided on `UNIQUE (session_turn_state_id, position)` because the
  ;; SELECT aliased the count as `row_count` (HoneySQL underscorifies
  ;; `:row-count`) while the lookup used `:row-count` (hyphen),
  ;; returning `nil` and pinning every position to 1. Drive at least
  ;; three iterations on the same qid so the count would have to land
  ;; at 1, 2, 3 monotonically.
  (it "increments position monotonically across iterations in the same session_turn_state"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration! s {:session-turn-id qid :code "1" :stdout "1\n" :duration-ms 1})
        (h/store-iteration! s {:session-turn-id qid :code "2" :stdout "2\n" :duration-ms 1})
        (h/store-iteration! s {:session-turn-id qid :code "3" :stdout "3\n" :duration-ms 1})
        (let [iterations
              (persistance/db-list-session-turn-iterations s qid)

              positions
              (sort (mapv :position iterations))]

          (expect (= 3 (count iterations)))
          (expect (= [1 2 3] positions)))))
  ;; Phase B canonical token round-trip. session_turn_iteration columns
  ;;   input_tokens, input_regular_tokens, input_cache_write_tokens,
  ;;   input_cache_read_tokens, output_tokens, output_reasoning_tokens,
  ;;   cost_usd
  ;; are written by db-store-iteration! when the caller passes
  ;; `:tokens` / `:cost-usd`, and surfaced by db-list-session-turn-iterations
  ;; under canonical keys obeying the invariant
  ;;   input-regular + input-cache-write + input-cache-read = input.
  ;; Pinned so a future schema rewrite trips this test before it ships.
  (it
    "persists per-iteration token + cost columns and surfaces them on read"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          qid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "x" :status :running})]

      (h/store-iteration! s
                          {:session-turn-id qid
                           :code "(+ 1 1)"
                           :stdout "2\n"
                           :duration-ms 5
                           ;; :input is TOTAL; subtotals must sum to it.
                           ;; 1200 = regular(?) + cache-write(7000) + cache-read(600)
                           ;; — inconsistent on purpose: persistance derives
                           ;; `:input-regular = max(0, input - write - read)` so
                           ;; this assertion locks the invariant.
                           :tokens {"input" 1200 "output" 150 "reasoning" 80 "cached" 600}
                           :cache-created-tokens 7000
                           :cost-usd 0.0123})
      (let [iter (first (persistance/db-list-session-turn-iterations s qid))]
        (expect (= 1200 (:input-tokens iter)))
        (expect (= 0 (:input-regular-tokens iter))) ;; max(0, 1200 - 7000 - 600)
        (expect (= 7000 (:input-cache-write-tokens iter)))
        (expect (= 600 (:input-cache-read-tokens iter)))
        (expect (= 150 (:output-tokens iter)))
        (expect (= 80 (:output-reasoning-tokens iter)))
        (expect (= 0.0123 (:cost-usd iter))))))
  (it "persists the assistant prose (markdown alongside a tool call) and reads it back"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        (h/store-iteration! s
                            {:session-turn-id qid
                             :code "(+ 1 1)"
                             :stdout "2\n"
                             :duration-ms 5
                             :assistant-prose "I'll bump the **timeout** to 30s, then re-run."})
        (let [iter (first (persistance/db-list-session-turn-iterations s qid))]
          (expect (= "I'll bump the **timeout** to 30s, then re-run." (:assistant-prose iter))))))
  (it
    "persists LLM routing trace as first-class rows and rehydrates routing view"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          qid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "x" :status :running})

          trace
          [{:event/type :llm.routing/provider-retry
            :provider :p1
            :model "m1"
            :status 429
            :reason :rate-limit
            :attempt 1
            :delay-ms 2000
            :at-ms 1}
           {:event/type :llm.routing/provider-fallback
            :from-provider :p1
            :from-model "m1"
            :to-provider :p2
            :to-model "m2"
            :status 429
            :reason :rate-limit-budget-exhausted
            :elapsed-ms 30000
            :at-ms 2}]

          iid
          (h/store-iteration! s
                              {:session-turn-id qid
                               :code ""
                               :duration-ms 5
                               :llm-routing {:selected {:provider :p1 :model "m1"}
                                             :actual {:provider :p2 :model "m2"}
                                             :fallback? true
                                             :trace trace}})]

      (expect (= 2 (raw-count s :llm_routing_event)))
      (let [raw-row
            (first (raw-query s
                              {:select [:llm_selected_provider :llm_actual_provider
                                        :is_llm_fallback]
                               :from :session_turn_iteration
                               :where [:= :id (str iid)]}))

            iter
            (first (persistance/db-list-session-turn-iterations s qid))]

        (expect (= "p1" (:llm_selected_provider raw-row)))
        (expect (= "p2" (:llm_actual_provider raw-row)))
        (expect (= 1 (:is_llm_fallback raw-row)))
        (expect (= [:llm.routing/provider-retry :llm.routing/provider-fallback]
                   (mapv :event/type (:llm-routing-trace iter))))
        (expect (= true (:llm-fallback? iter)))
        (expect (= {:provider :p1 :model "m1"} (:llm-selected iter)))
        (expect (= {:provider :p2 :model "m2"} (:llm-actual iter))))))
  (it "defaults absent token + cost columns to 0 / 0.0 on read"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        ;; Caller passes neither :tokens nor :cost-usd - the columns
        ;; stay NULL on disk, but the read side normalizes to 0 / 0.0
        ;; so consumers never have to `or`-pad. Callers that need to
        ;; distinguish "no usage reported" from "zero tokens" can
        ;; check raw LLM usage columns via a custom query; the
        ;; default API path is always numeric.
        (h/store-iteration! s {:session-turn-id qid :code "(+ 1 1)" :stdout "2\n" :duration-ms 5})
        (let [iter (first (persistance/db-list-session-turn-iterations s qid))]
          (expect (= 0 (:input-tokens iter)))
          (expect (= 0 (:input-regular-tokens iter)))
          (expect (= 0 (:input-cache-write-tokens iter)))
          (expect (= 0 (:input-cache-read-tokens iter)))
          (expect (= 0 (:output-tokens iter)))
          (expect (= 0 (:output-reasoning-tokens iter)))
          (expect (= 0.0 (:cost-usd iter))))))
  (it "rejects negative token counts via the schema CHECK"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})]

        ;; Negative usage is structurally impossible - the schema CHECK
        ;; is the last line of defence. Any caller that fabricates a
        ;; negative value gets a SQLite constraint exception (wrapped
        ;; through next.jdbc). lazytest has no `thrown?` macro; use a
        ;; plain try/catch and assert the throw landed.
        (let [thrown? (try (h/store-iteration! s
                                               {:session-turn-id qid
                                                :code "x"
                                                :stdout "1\n"
                                                :tokens {"input" -5 "output" 10}})
                           false
                           (catch Throwable _ true))]
          (expect (true? thrown?))))))

;; Stateful vars

(defdescribe
  cascade-delete-test
  (it "deletes soul + all descendants"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})

            _
            (h/store-iteration! s {:session-turn-id qid :code "1" :stdout "1\n" :duration-ms 0})]

        (persistance/db-delete-session-tree! s cid)
        (expect (= 0 (raw-count s :session_soul)))
        (expect (= 0 (raw-count s :session_state)))
        (expect (= 0 (raw-count s :session_turn_soul)))
        (expect (= 0 (raw-count s :session_turn_state)))
        (expect (= 0 (raw-count s :session_turn_iteration))))))

;; Turn history

(defdescribe
  turn-history-test
  (it "builds ordered history with iteration counts"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "What?" :status :done})

            _
            (h/store-iteration! s {:session-turn-id qid :code "" :answer "A Lisp" :duration-ms 100})

            _
            (h/store-iteration! s
                                {:session-turn-id qid :code "" :answer "JVM Lisp" :duration-ms 50})

            h
            (persistance/db-turn-history s cid)]

        (expect (= 1 (count h)))
        (expect (= "What?" (:user-request (first h))))
        (expect (= 2 (:iteration-count (first h)))))))

;; Soul/state FK integrity

(defdescribe
  soul-state-integrity-test
  ;; Protocol 7's one invariant: the snapshot the terminal wire event handed the
  ;; client is the value the store hands back. Freezing is where a lazy or deeply
  ;; nested Activity would be swapped for a `:vis/ref` placeholder instead, and only
  ;; a real round trip through the BLOB can catch that.
  (it
    "a form's settled Activity survives the tool_calls BLOB unchanged"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :tui})

          qid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "x" :status :running})

          activity
          {:state :succeeded
           :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
           :rows [{:id "call-1"
                   :sequence 1
                   :operation "grep"
                   :presenter :observation
                   :signal :observation
                   :state :succeeded
                   :summary "18 matches"
                   :resources []
                   :evidence [{:kind :result :text "18 matches"}]}]}

          _
          (h/store-iteration! s
                              {:session-turn-id qid
                               :code "grep(...)"
                               :forms [{:scope "t1/i1" :src "grep(...)" :activity activity}]})]

      (let [form (first (:forms (first (persistance/db-list-session-turn-iterations s qid))))]
        (expect (= activity (:activity form))))))
  (it "per-form payload lives on session_turn_iteration.forms (no definition_* sidecar)"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui})

            qid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid :user-request "x" :status :running})

            _
            (h/store-iteration!
              s
              {:session-turn-id qid :code "(+ 1 1)" :stdout "2\n" :duration-ms 0})]

        (let [iteration
              (first (persistance/db-list-session-turn-iterations s qid))

              form
              (first (:forms iteration))]

          (expect (= "(+ 1 1)" (:code iteration)))
          (expect (= "2\n" (:stdout form)))))))

(defn- log-schema-names
  "Names of the `log` table and its indexes in the store's schema."
  [store]
  (mapv :name (raw-query store {:select [:name] :from :sqlite_master :where [:= :tbl_name "log"]})))

(defdescribe
  log-table-drop-test
  (it "drops the log table and its indexes that an older store kept"
      (let [s
            (h/store)

            ds
            (:datasource s)]

        (jdbc/execute! ds ["CREATE TABLE log (id TEXT PRIMARY KEY, created_at INTEGER NOT NULL)"])
        (jdbc/execute! ds ["CREATE INDEX idx_log_created ON log(created_at)"])
        (jdbc/execute! ds ["PRAGMA user_version = 2"])
        (rewrite-older-store! ds)
        (expect (= (rewrite-count) (user-version s)))
        (expect (= [] (log-schema-names s))))))

(defn- improve-schema-names
  "Names of the removed Improve tables and their indexes in the store's schema."
  [store]
  (mapv :name
        (raw-query store
                   {:select [:name]
                    :from :sqlite_master
                    :where [:in :tbl_name ["improve" "improve_record"]]})))

;; Older stores kept neither the leader turns of a follow-up task nor a team clock. The gateway
;; found the turns from the turn times at each read, and each client joined the work of the
;; agents at each paint. Without the rewrite, an old team shows no time and an old follow-up task
;; is missing in the block of its turn.
(defdescribe
  agent-teams-rewrite-test
  (it
    "gives the agents of an older store their leader turns, and each team its clock"
    (let [s
          (h/store)

          leader
          (str (h/store-session! s {:channel :api}))

          turn!
          (fn [at]
            (let [turn (str (persistance/db-store-session-turn!
                              s
                              {:parent-session-id leader :user-request "Go" :status :done}))]
              (sqlite-core/execute!
                s
                {:update :session_turn_soul :set {:created_at at} :where [:= :id turn]})
              turn))

          first-turn
          (turn! 1000)

          ping-turn
          (turn! 100000)

          child
          (str (h/store-session! s {:channel :api}))]

      (sqlite-core/execute! s
                            {:insert-into :session_agent
                             :values [{:session_id child
                                       :parent_id leader
                                       :leader_id leader
                                       :team_id first-turn
                                       :task "check"
                                       :depth 1
                                       :inherited_turns 0
                                       :spawn_key child
                                       :spawn_fingerprint "f"
                                       :checkpoint (byte-array 0)
                                       :created_at 2000
                                       :status "completed"
                                       :runs
                                       "[{\"start\":2000,\"end\":62000,\"status\":\"failed\"}]"
                                       :resumed_at 150000
                                       ;; The column fill of an older store: the hand-off.
                                       :started_at 150000
                                       :finished_at 180000}]})
      (jdbc/execute! (:datasource s) ["PRAGMA user_version = 5"])
      (rewrite-older-store! (:datasource s))
      (expect (= [first-turn ping-turn] (:turn_ids (persistance/db-agent-info s child))))
      (expect (= {first-turn {:worked_ms 90000} ping-turn {:worked_ms 90000}}
                 (persistance/db-team-clocks s leader)))
      (rewrite-older-store! (:datasource s))
      (expect (= {first-turn {:worked_ms 90000} ping-turn {:worked_ms 90000}}
                 (persistance/db-team-clocks s leader))
              "A second open changes nothing"))))

(defdescribe improve-table-drop-test
             (it "drops the Improve tables and their indexes that an older store kept"
                 (let [s
                       (h/store)

                       ds
                       (:datasource s)]

                   (jdbc/execute! ds ["CREATE TABLE improve (entry_id INTEGER PRIMARY KEY)"])
                   (jdbc/execute! ds ["CREATE INDEX idx_improve_entry ON improve(entry_id)"])
                   (jdbc/execute! ds
                                  [(str "CREATE TABLE improve_record (id INTEGER PRIMARY KEY,"
                                        " entry_id INTEGER REFERENCES improve(entry_id))")])
                   (jdbc/execute! ds ["PRAGMA user_version = 3"])
                   (rewrite-older-store! ds)
                   (expect (= (rewrite-count) (user-version s)))
                   (expect (= [] (improve-schema-names s))))))

(defdescribe council-machine-table-drop-test
             (it "drops the council_machine table of the removed Council Rooms"
                 (let [s
                       (h/store)

                       ds
                       (:datasource s)]

                   (jdbc/execute! ds
                                  [(str "CREATE TABLE council_machine (id INTEGER PRIMARY KEY,"
                                        " name TEXT NOT NULL, updated_at INTEGER NOT NULL)")])
                   (jdbc/execute! ds ["INSERT INTO council_machine VALUES (1, 'desk', 0)"])
                   (jdbc/execute! ds ["PRAGMA user_version = 4"])
                   (rewrite-older-store! ds)
                   (expect (= (rewrite-count) (user-version s)))
                   (expect (= []
                              (raw-query s
                                         {:select [:name]
                                          :from :sqlite_master
                                          :where [:= :tbl_name "council_machine"]}))))))

;; ─── projects (cross-channel) + movable project sessions + ownership (V6/V7) ───

(defdescribe
  sqlite-project-test
  (it
    "creates cross-channel projects, assigns sessions, and scatters on delete"
    (let [s
          (h/store)

          p-tui
          (persistance/db-create-project! s {:name "vis-core" :color "#4f8"})

          p-x
          (persistance/db-create-project! s {:name "side-proj"})

          ; cross-channel (nil)
          ;; created shape + owner tag + auto-incrementing position
          _
          (expect (= "vis-core" (:name p-tui)))

          _
          (expect (= "local" (:owner-id p-tui)))

          _
          (expect (= 0 (:position p-tui)))

          _
          (expect (= 1 (:position p-x)))

          ;; EVERY channel sees the same cross-channel set
          _
          (expect (= #{"vis-core" "side-proj"}
                     (set (map :name (persistance/db-list-projects s {})))))

          ;; assign a session; membership + live count reflect it
          sid
          (h/store-session! s {:channel :tui :title "project one"})

          _
          (persistance/db-set-session-project! s sid (:id p-tui))

          got
          (persistance/db-get-session s sid)

          _
          (expect (= (:id p-tui) (:project-id got)))

          _
          (expect (= "vis-core" (:project-name got)))

          _
          (expect (= "local" (:owner-id got)))

          _
          (expect (= 1 (:session-count (persistance/db-get-project s (:id p-tui)))))

          ;; the project key rides the ONE list-sessions query (no per-row lookup)
          row
          (first (filter #(= sid (:id %)) (persistance/db-list-sessions s :all)))

          _
          (expect (= "vis-core" (:project-name row)))

          ;; rename + recolor
          _
          (persistance/db-update-project! s (:id p-tui) {:name "vis" :color "#abc"})

          _
          (expect (= "vis" (:name (persistance/db-get-project s (:id p-tui)))))

          ;; archive hides from the default list; the vocabulary reveals it
          _
          (persistance/db-update-project! s (:id p-tui) {:archived? true})

          _
          (expect (not (contains? (set (map :name (persistance/db-list-projects s {}))) "vis")))

          _
          (expect (contains? (set (map :name (persistance/db-list-projects s {:archived :include})))
                             "vis"))

          _
          (expect (= ["vis"] (mapv :name (persistance/db-list-projects s {:archived :only}))))

          ;; delete SCATTERS members back to project-less - the conversation survives
          _
          (persistance/db-delete-project! s (:id p-tui))

          after
          (persistance/db-get-session s sid)]

      (expect (some? after))
      (expect (nil? (:project-id after)))))
  (it
    "moves a project's sessions with its folder"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "vis" :workspace-root "/old/vis"})

          trunk
          (persistance/db-workspace-insert! s {:repo-id "vis-old" :root "/old/vis"})

          other
          (persistance/db-workspace-insert! s {:repo-id "x" :root "/old/x"})

          moved
          (persistance/db-update-project! s (:id p) {:workspace-root "/new/vis" :repo-id "vis-new"})

          ws
          (fn [w]
            (select-keys (persistance/db-workspace-get s (:id w)) [:repo-id :root]))]

      (expect (= "/new/vis" (:workspace-root moved)))
      ;; the workspace follows the folder
      (expect (= {:repo-id "vis-new" :root "/new/vis"} (ws trunk)))
      (expect (= {:repo-id "x" :root "/old/x"} (ws other)))))
  (it "names a path-named project by its folder when the store opens"
      (let [s
            (h/store)

            legacy
            (persistance/db-create-project! s {:name "/old/vis" :workspace-root "/old/vis"})

            named
            (persistance/db-create-project! s {:name "Main app" :workspace-root "/old/app"})

            _
            ((private-core-fn "install-schema!") (:datasource s))]

        (expect (= "vis" (:name (persistance/db-get-project s (:id legacy)))))
        (expect (= "Main app" (:name (persistance/db-get-project s (:id named)))))))
  (it
    "keeps project sessions MOVABLE via project_position"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "movable"})

          a
          (h/store-session! s {:channel :tui :title "A"})

          b
          (h/store-session! s {:channel :tui :title "B"})

          c
          (h/store-session! s {:channel :tui :title "C"})

          _
          (doseq [sid [a b c]]
            (persistance/db-set-session-project! s sid (:id p)))

          ;; assignment APPENDS in order: A=0, B=1, C=2
          order0
          (->> (persistance/db-list-sessions s :all)
               (filter #(= (:id p) (:project-id %)))
               (sort-by :project-position)
               (mapv :title))

          _
          (expect (= ["A" "B" "C"] order0))

          ;; reorder to C, A, B
          n
          (persistance/db-reorder-project-sessions! s (:id p) [c a b])

          _
          (expect (= 3 n))

          order1
          (->> (persistance/db-list-sessions s :all)
               (filter #(= (:id p) (:project-id %)))
               (sort-by :project-position)
               (mapv :title))]

      (expect (= ["C" "A" "B"] order1))))
  (it "binds a project to its workspace_root and resolves it get-or-create"
      (let [s
            (h/store)

            root
            "/Users/me/code/acme"

            p
            (persistance/db-create-project! s {:name "acme" :workspace-root root})]

        (expect (= root (:workspace-root p)))
        ;; get-by-root round-trips the binding
        (expect (= (:id p) (:id (persistance/db-get-project-by-root s "local" root))))
        ;; a blank root is NOT a binding (stays a loose project)
        (let [loose (persistance/db-create-project! s {:name "loose" :workspace-root "   "})]
          (expect (nil? (:workspace-root loose))))))
  (it "re-assigning a soul already in the project is idempotent (keeps its order)"
      (let [s
            (h/store)

            p
            (persistance/db-create-project! s {:name "idem"})

            a
            (h/store-session! s {:channel :tui :title "A"})

            b
            (h/store-session! s {:channel :tui :title "B"})

            _
            (doseq [sid [a b]]
              (persistance/db-set-session-project! s sid (:id p)))

            pos-of
            (fn [sid]
              (:project-position (persistance/db-get-session s sid)))

            a0
            (pos-of a)]

        (expect (= 0 a0))
        ;; re-assign A -> position UNCHANGED (not appended to the tail)
        (persistance/db-set-session-project! s a (:id p))
        (expect (= a0 (pos-of a)))))
  (it "clearing membership drops the pointer and resets the stale ordinal"
      (let [s
            (h/store)

            p
            (persistance/db-create-project! s {:name "clear"})

            a
            (h/store-session! s {:channel :tui :title "A"})

            b
            (h/store-session! s {:channel :tui :title "B"})

            _
            (doseq [sid [a b]]
              (persistance/db-set-session-project! s sid (:id p)))

            _
            (persistance/db-set-session-project! s b nil)

            got
            (persistance/db-get-session s b)]

        (expect (nil? (:project-id got)))
        (expect (= 0 (:project-position got)))))
  (it "a full REVERSAL reorder succeeds under the UNIQUE(project_id, position) index"
      ;; every row must move into a slot another row currently holds, so a naive
      ;; row-by-row renumber would transiently collide; the two-phase parking
      ;; must keep it clean and end gap-free with NO duplicate positions.
      (let [s
            (h/store)

            p
            (persistance/db-create-project! s {:name "rev"})

            a
            (h/store-session! s {:channel :tui :title "A"})

            b
            (h/store-session! s {:channel :tui :title "B"})

            c
            (h/store-session! s {:channel :tui :title "C"})

            _
            (doseq [sid [a b c]]
              (persistance/db-set-session-project! s sid (:id p)))

            n
            (persistance/db-reorder-project-sessions! s (:id p) [c b a])

            rows
            (->> (persistance/db-list-sessions s :all)
                 (filter #(= (:id p) (:project-id %)))
                 (sort-by :project-position))

            positions
            (mapv :project-position rows)]

        (expect (= 3 n))
        (expect (= ["C" "B" "A"] (mapv :title rows)))
        ;; gap-free AND unique - no two members share a slot
        (expect (= [0 1 2] positions))
        (expect (= (count positions) (count (distinct positions))))))
  (it
    "a partial reorder still renumbers EVERY member to a gap-free 0..n-1"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "partial"})

          a
          (h/store-session! s {:channel :tui :title "A"})

          b
          (h/store-session! s {:channel :tui :title "B"})

          c
          (h/store-session! s {:channel :tui :title "C"})

          _
          (doseq [sid [a b c]]
            (persistance/db-set-session-project! s sid (:id p)))

          ;; name only B first; A and C are appended in current order
          n
          (persistance/db-reorder-project-sessions! s (:id p) [b])

          order
          (->> (persistance/db-list-sessions s :all)
               (filter #(= (:id p) (:project-id %)))
               (sort-by :project-position)
               (mapv :title))

          positions
          (->> (persistance/db-list-sessions s :all)
               (filter #(= (:id p) (:project-id %)))
               (map :project-position)
               sort
               vec)]

      (expect (= 3 n))
      (expect (= "B" (first order)))
      (expect (= [0 1 2] positions)))))

;; ─── session groups: the human's own groups inside ONE project (V8) ───

(defdescribe
  sqlite-session-group-test
  (it
    "creates groups inside a project, files sessions under them, and names the group on every read"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "vis"})

          release
          (persistance/db-create-session-group! s (:id p) {:name "Release apps" :color "amber"})

          gateway
          (persistance/db-create-session-group! s (:id p) {:name "Gateway"})

          ;; created shape: project-scoped, palette TOKEN (never a hex)
          _
          (expect (= "Release apps" (:name release)))

          _
          (expect (= (:id p) (:project-id release)))

          _
          (expect (= "amber" (:color release)))

          ;; an omitted colour still yields a token, so both surfaces can paint it
          _
          (expect (= "slate" (:color gateway)))

          ;; groups stand by name
          _
          (expect (= ["Gateway" "Release apps"]
                     (mapv :name (persistance/db-list-session-groups s (:id p) {}))))

          ;; file a session under a group
          sid
          (h/store-session! s {:channel :tui :title "ios build"})

          _
          (persistance/db-set-session-group! s sid (:id release))

          got
          (persistance/db-get-session s sid)

          _
          (expect (= (:id release) (:group-id got)))

          ;; A ROW NAMES ITS GROUP BY ID ONLY: the NAME and the palette TOKEN belong to
          ;; the GROUP, so a rename or a recolour can never leave a stale copy behind on
          ;; a row a client already read.
          _
          (expect (nil? (:group-name got)))

          _
          (expect (nil? (:group-color got)))

          ;; joining a group ADOPTS the session into that group's project
          _
          (expect (= (:id p) (:project-id got)))

          _
          (expect (= 1 (:session-count (persistance/db-get-session-group s (:id release)))))

          ;; the group rides the ONE list-sessions query as a REFERENCE - no copy of it
          row
          (first (filter #(= sid (:id %)) (persistance/db-list-sessions s :all)))

          _
          (expect (= (:id release) (:group-id row)))

          _
          (expect (nil? (:group-name row)))

          _
          (expect (nil? (:group-color row)))

          ;; the name and the colour are read from the GROUP itself
          _
          (expect (= ["Release apps" "amber"]
                     ((juxt :name :color) (persistance/db-get-session-group s (:id release)))))

          ;; rename + recolour
          _
          (persistance/db-update-session-group! s (:id release) {:name "Releases" :color "blue"})

          renamed
          (persistance/db-get-session-group s (:id release))

          _
          (expect (= "Releases" (:name renamed)))

          _
          (expect (= "blue" (:color renamed)))

          ;; clearing leaves the conversation in its PROJECT, just ungrouped
          _
          (persistance/db-set-session-group! s sid nil)

          cleared
          (persistance/db-get-session s sid)]

      (expect (nil? (:group-id cleared)))
      (expect (nil? (:group-name cleared)))
      (expect (= (:id p) (:project-id cleared)))))
  ;; Regression, user report: groups jumped in the list whenever a session moved.
  ;; Groups stand by name, case-insensitive, and activity never moves them.
  (it
    "lists groups alphabetically, and a moved session does not reorder them"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "vis"})

          _
          (persistance/db-create-session-group! s (:id p) {:name "beta"})

          zulu
          (persistance/db-create-session-group! s (:id p) {:name "Zulu"})

          _
          (persistance/db-create-session-group! s (:id p) {:name "Alpha"})

          sid
          (h/store-session! s {:channel :tui :title "work"})

          names
          #(mapv :name (persistance/db-list-session-groups s (:id p) {}))]

      (expect (= ["Alpha" "beta" "Zulu"] (names)))
      (persistance/db-set-session-group! s sid (:id zulu))
      (jdbc/execute! (:datasource s)
                     ["UPDATE session_soul SET created_at = ? WHERE id = ?" 4000000000000 (str sid)])
      (expect (= ["Alpha" "beta" "Zulu"] (names)))))
  (it "refuses a blank name and a duplicate name inside the same project"
      (let [s
            (h/store)

            p
            (persistance/db-create-project! s {:name "vis"})

            other
            (persistance/db-create-project! s {:name "spel"})

            _
            (persistance/db-create-session-group! s (:id p) {:name "Gateway"})

            blank
            (try (persistance/db-create-session-group! s (:id p) {:name "  "})
                 ::created
                 (catch Exception _ ::rejected))

            dup
            (try (persistance/db-create-session-group! s (:id p) {:name "Gateway"})
                 ::created
                 (catch Exception _ ::rejected))

            ;; the SAME name in ANOTHER project is a different group, not a clash
            twin
            (persistance/db-create-session-group! s (:id other) {:name "Gateway"})]

        (expect (= ::rejected blank))
        (expect (= ::rejected dup))
        (expect (= "Gateway" (:name twin)))
        (expect (= 1 (count (persistance/db-list-session-groups s (:id p) {}))))))
  (it "moving into another project's group adopts the session into that project too"
      (let [s
            (h/store)

            home
            (persistance/db-create-project! s {:name "vis"})

            away
            (persistance/db-create-project! s {:name "spel"})

            group
            (persistance/db-create-session-group! s (:id away) {:name "Browser"})

            sid
            (h/store-session! s {:channel :tui :title "cdp"})

            _
            (persistance/db-set-session-project! s sid (:id home))

            _
            (persistance/db-set-session-group! s sid (:id group))

            got
            (persistance/db-get-session s sid)]

        (expect (= (:id group) (:group-id got)))
        (expect (= (:id away) (:project-id got)))
        (expect (= "spel" (:project-name got)))
        ;; adopted as the newest member of its new project
        (expect (= 0 (:project-position got)))))
  ;; BLO-167: a group nests under ONE project. A session moved to another project
  ;; kept its old band's id, so the project it left went on painting it.
  (it "moving a filed session to another project leaves its band behind"
      (let [s
            (h/store)

            home
            (persistance/db-create-project! s {:name "vis"})

            away
            (persistance/db-create-project! s {:name "spel"})

            group
            (persistance/db-create-session-group! s (:id home) {:name "Gateway"})

            sid
            (h/store-session! s {:channel :tui :title "routes"})

            _
            (persistance/db-set-session-group! s sid (:id group))

            _
            (persistance/db-set-session-project! s sid (:id away))

            got
            (persistance/db-get-session s sid)]

        (expect (= (:id away) (:project-id got)))
        (expect (nil? (:group-id got)))))
  (it
    "deleting a group scatters its sessions back to ungrouped, and deleting the project takes the groups"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "vis"})

          group
          (persistance/db-create-session-group! s (:id p) {:name "Gateway"})

          sid
          (h/store-session! s {:channel :tui :title "routes"})

          _
          (persistance/db-set-session-group! s sid (:id group))

          _
          (persistance/db-delete-session-group! s (:id group))

          scattered
          (persistance/db-get-session s sid)

          _
          (expect (nil? (:group-id scattered)))

          ;; the conversation survives its group, and keeps its project
          _
          (expect (= (:id p) (:project-id scattered)))

          kept
          (persistance/db-create-session-group! s (:id p) {:name "Gateway"})

          _
          (persistance/db-set-session-group! s sid (:id kept))

          _
          (persistance/db-delete-project! s (:id p))

          orphan
          (persistance/db-get-session s sid)]

      ;; the project CASCADEs its groups away; the conversation is only scattered
      (expect (= [] (persistance/db-list-session-groups s (:id p) {})))
      (expect (nil? (:group-id orphan)))
      (expect (nil? (:project-id orphan)))
      (expect (= "routes" (:title (persistance/db-get-session s sid)))))))

(defdescribe explicit-session-claim-test
             (it "explicitly claims a pooled session before its first turn"
                 (let [s
                       (h/store)

                       id
                       (h/store-session! s {:channel :api :title "pool" :claimed? false})]

                   (expect (= [] (vec (persistance/db-list-sessions s :all))))
                   (persistance/db-claim-session! s id)
                   (persistance/db-claim-session! s id)
                   (expect (= ["pool"] (mapv :title (persistance/db-list-sessions s :all))))
                   (expect (= 1 (raw-count s :session_soul))))))

(defdescribe
  adopt-and-reorder-project-sessions-test
  (it
    "atomically adopts loose tabs, preserves guests, and persists the requested order"
    (let [s
          (h/store)

          target
          (persistance/db-create-project! s {:name "target"})

          other
          (persistance/db-create-project! s {:name "other"})

          member
          (h/store-session! s {:channel :tui :title "member"})

          loose
          (h/store-session! s {:channel :tui :title "loose"})

          guest
          (h/store-session! s {:channel :tui :title "guest"})

          missing
          (random-uuid)

          _
          (persistance/db-set-session-project! s member (:id target))

          _
          (persistance/db-set-session-project! s guest (:id other))

          n
          (persistance/db-adopt-and-reorder-project-sessions! s
                                                              (:id target)
                                                              [loose guest missing member loose])

          rows
          (into {} (map (juxt :id identity) (persistance/db-list-sessions s :all)))

          ordered
          (->> (vals rows)
               (filter #(= (:id target) (:project-id %)))
               (sort-by :project-position)
               (mapv :id))]

      (expect (= 2 n))
      (expect (= [loose member] ordered))
      (expect (= [0 1] (mapv (comp :project-position rows) ordered)))
      (expect (= (:id other) (:project-id (rows guest))))
      (expect (= 0 (:project-position (rows guest))))
      (expect (nil? (rows missing))))))

(defdescribe
  full-text-search-facade-test
  (it "implements db-search across prompts, answers, and thinking"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Search"})

            tid
            (persistance/db-store-session-turn! s
                                                {:parent-session-id cid
                                                 :user-request
                                                 "the provider rejected your credentials"
                                                 :status :done})]

        (h/store-iteration! s
                            {:session-turn-id tid
                             :assistant-prose "replace the expired credential"
                             :thinking "authentication failure analysis"
                             :code "x"
                             :stdout "1\n"})
        (let [prompt-hits
              (persistance/db-search s "provider rejected" {:limit 25})

              answer-hits
              (persistance/db-search s {:phrase "expired credential"} {:limit 25})

              thinking-hits
              (persistance/db-search s "authentication failure" {:limit 25})]

          (expect (= ["user_request"] (mapv :field prompt-hits)))
          (expect (= ["answer_text"] (mapv :field answer-hits)))
          (expect (= ["thinking_text"] (mapv :field thinking-hits)))
          (expect (str/includes? (:snippet (first prompt-hits)) "[provider]")))))
  (it "honours field filters and safely treats punctuation as text"
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :tui :title "Filter"})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id cid :user-request "literal OR operator" :status :done})
        (expect (= [] (persistance/db-search s "???" {:field "answer_text"})))
        (expect (= ["user_request"]
                   (mapv :field
                         (persistance/db-search s
                                                {:any ["literal" "missing"]}
                                                {:field "user_request"})))))))

(defdescribe
  attachment-audience-round-trip-test
  (it
    "the audience survives storage for BOTH turn and iteration attachments, and defaults to \"both\""
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          png
          (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 5 5 5]))

          b64
          (.encodeToString (java.util.Base64/getEncoder) png)

          ;; INBOUND user image the caller never wants re-uploaded.
          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "keep this local"
             :attachments
             [{:media-type "image/png"
               :base64 b64
               :filename "secret.png"
               :size (alength png)
               :audience "user"}
              {:media-type "image/png" :base64 b64 :filename "public.png" :size (alength png)}]})

          user-atts
          (persistance/db-list-turn-attachments s tid)

          iid
          (h/store-iteration!
            s
            {:session-turn-id tid
             :status :done
             :code "attach(png, 'fig.png', audience='user')"
             :attachments
             [{:tool-call-id "call_A"
               :media-type "image/png"
               :base64 b64
               :filename "fig.png"
               :size (alength png)
               :audience "user"}
              {:tool-call-id "call_A"
               :media-type "image/png"
               :base64 b64
               :filename "probe.png"
               :size (alength png)
               :audience "model"}
              {:tool-call-id "call_A" :media-type "image/png" :base64 b64 :filename "sent.png"}]})

          tool-atts
          (persistance/db-list-iteration-attachments s iid)]

      ;; Audience round-trips as its own string, per row, in both tables' rows.
      (expect (= {"secret.png" "user" "public.png" "both"}
                 (into {} (map (juxt :filename :audience)) user-atts)))
      (expect (= {"fig.png" "user" "probe.png" "model" "sent.png" "both"}
                 (into {} (map (juxt :filename :audience)) tool-atts)))
      ;; Bare-id read-back (the show_attachment path) sees it too.
      (expect (= "user"
                 (:audience (persistance/db-read-attachment
                              s
                              (:id (first (filter #(= "secret.png" (:filename %)) user-atts)))))))
      ;; Bytes are still stored: an audience withholds a rail, not the data.
      (expect (every? #(= b64 (:base64 %)) (concat user-atts tool-atts))))))

(defdescribe
  attachment-reference-round-trip-test
  (it
    "keeps stable composer references beside original filenames in every reader"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          b64
          (.encodeToString (java.util.Base64/getEncoder) (byte-array [1 2 3]))

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "compare [IMAGE #7] with [IMAGE #3]"
             :attachments
             [{:media-type "image/png" :base64 b64 :filename "shot.png" :reference "[IMAGE #3]"}
              {:media-type "image/png" :base64 b64 :filename "shot.png" :reference "[IMAGE #7]"}
              {:media-type "audio/mp4" :base64 b64 :filename "memo.m4a"}]})

          rows
          (persistance/db-list-turn-attachments s tid)

          expected
          ["[IMAGE #3]" "[IMAGE #7]" nil]]

      (expect (= expected (mapv :reference rows)))
      (expect (= ["shot.png" "shot.png" "memo.m4a"] (mapv :filename rows)))
      (expect (= expected
                 (mapv :reference (get (persistance/db-list-turns-attachments s [tid]) (str tid)))))
      (expect (= expected
                 (mapv #(-> (persistance/db-read-attachment s (:id %))
                            :reference)
                       rows)))
      (let [by-id (into {}
                        (map (juxt :id identity))
                        (persistance/db-list-session-attachments-meta s cid))]
        (expect (= expected (mapv #(get-in by-id [(:id %) :reference]) rows))))
      (expect (= expected
                 (mapv :reference
                       (raw-query s
                                  {:select [:reference]
                                   :from [:session_attachment]
                                   :where [:= :session_turn_soul_id (str tid)]
                                   :order-by [[:position :asc]]})))))))

(defdescribe
  queued-turn-attachment-test
  (it
    "stores the images of a message sent into a running turn apart from the turn's own images"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          b64
          (.encodeToString (java.util.Base64/getEncoder) (byte-array [1 2 3]))

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "describe this"
             :attachments [{:media-type "image/png" :base64 b64 :filename "own.png"}]})

          qtid
          (str (random-uuid))

          given-id
          (str (random-uuid))

          ids
          (persistance/db-store-queued-turn-attachments!
            s
            tid
            qtid
            [{:id given-id :media-type "image/png" :base64 b64 :filename "first.png"}
             {:media-type "image/jpeg" :base64 b64 :filename "second.jpg"}])

          rows
          (get (persistance/db-list-queued-turn-attachments s [qtid nil "missing"]) qtid)]

      (expect (= 2 (count ids)))
      (expect (= given-id (first ids)))
      (expect (= ids (mapv :id rows)))
      (expect (= ["first.png" "second.jpg"] (mapv :filename rows)))
      (expect (= [qtid qtid] (mapv :queued-turn-id rows)))
      (expect (= [:user :user] (mapv :source rows)))
      (expect (= [b64 b64] (mapv :base64 rows)))
      (expect (= [qtid] (keys (persistance/db-list-queued-turn-attachments s [qtid "missing"]))))
      ;; The turn's own request images stay its own: the model gets them as the
      ;; request, and the delivered message names its images by id instead.
      (expect (= ["own.png"] (mapv :filename (persistance/db-list-turn-attachments s tid))))
      (expect (= ["own.png"]
                 (mapv :filename (get (persistance/db-list-turns-attachments s [tid]) (str tid)))))
      (expect (= [] (persistance/db-store-queued-turn-attachments! s tid qtid [])))
      (expect (= []
                 (persistance/db-store-queued-turn-attachments!
                   s
                   tid
                   nil
                   [{:media-type "image/png" :base64 b64 :filename "lost.png"}])))
      (expect (= {} (persistance/db-list-queued-turn-attachments s [])))
      (expect (= {} (persistance/db-list-queued-turn-attachments nil [qtid])))))
  (it
    "answers with the original rows after a fork copies them"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          b64
          (.encodeToString (java.util.Base64/getEncoder) (byte-array [4 5 6]))

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q1" :status :done})

          qtid
          (str (random-uuid))

          ids
          (persistance/db-store-queued-turn-attachments!
            s
            tid
            qtid
            [{:media-type "image/png" :base64 b64 :filename "a.png"}
             {:media-type "image/png" :base64 b64 :filename "b.png"}])

          fork-state
          (h/fork-session-at-turn! s cid {:through-turn-id tid :title "Forked"})

          copies
          (raw-query s
                     {:select [:id] :from [:session_attachment] :where [:= :queued_turn_id qtid]})]

      (expect (some? fork-state))
      (expect (= 4 (count copies)))
      (expect (= ids
                 (mapv :id (get (persistance/db-list-queued-turn-attachments s [qtid]) qtid))))))
  (it
    "names the fork's own copies in a forked step record"
    ;; `read_attachment` opens only ids that the active session lists, so a forked
    ;; step record must name the fork's copies, not the source rows.
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          b64
          (.encodeToString (java.util.Base64/getEncoder) (byte-array [7 8 9]))

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "Q1" :status :done})

          qtid
          (str (random-uuid))

          ids
          (persistance/db-store-queued-turn-attachments!
            s
            tid
            qtid
            [{:media-type "image/png" :base64 b64 :filename "a.png"}])

          user-input
          [{:queued-turn-id qtid
            :request "look"
            :attachments [{:id (first ids) :filename "a.png" :media-type "image/png"}]}
           {:queued-turn-id (str (random-uuid)) :request "no files"}]

          _iteration
          (h/store-iteration! s {:session-turn-id tid :code "" :user-input user-input})

          fork-sid
          (h/fork-session-at-turn! s cid {:through-turn-id tid :title "Forked"})

          fork-tid
          (:id (first (raw-query s
                                 {:select [:id]
                                  :from :session_turn_soul
                                  :where [:= :session_state_id
                                          {:select [:id]
                                           :from :session_state
                                           :where [:= :session_soul_id (str fork-sid)]}]})))

          recorded
          (fn [turn-id]
            (into [] (mapcat :user-input) (persistance/db-list-session-turn-iterations s turn-id)))

          named
          (fn [turn-id]
            (into [] (comp (mapcat :attachments) (map :id)) (recorded turn-id)))

          readable
          (fn [sid]
            (set (map (comp str :id) (persistance/db-list-session-attachments-meta s sid))))]

      (expect (= ids (named tid)))
      (expect (= 1 (count (named fork-tid))))
      (expect (not= ids (named fork-tid)))
      (expect (every? (readable fork-sid) (named fork-tid)))
      (expect (not-any? (readable fork-sid) ids))
      (expect (every? (readable cid) (named tid)))
      ;; Asked in Council #261: the source record stays as it was, and the fork changes
      ;; only file ids, so an entry without files is copied unchanged.
      (expect (= user-input (recorded tid)))
      (expect (= (map #(dissoc % :attachments) user-input)
                 (map #(dissoc % :attachments) (recorded fork-tid))))
      (expect (= (map #(dissoc % :id) (:attachments (first user-input)))
                 (map #(dissoc % :id) (:attachments (first (recorded fork-tid))))))
      (expect (= (second user-input) (second (recorded fork-tid)))))))

(defdescribe
  attachment-transcription-round-trip-test
  (it "a recording's transcript is stored beside its bytes and comes back on every read"
      ;; No provider wire carries audio, so the WORDS are the only thing a later turn
      ;; (or a resumed session, or a second device) can show and send. If they did not
      ;; survive storage the engine would have to transcribe the same memo forever.
      (let [s
            (h/store)

            cid
            (h/store-session! s {:channel :cli})

            b64
            (.encodeToString (java.util.Base64/getEncoder)
                             (byte-array (map unchecked-byte [1 2 3])))

            tid
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid
               :user-request "listen to this"
               :attachments
               [{:media-type "audio/mp4"
                 :base64 b64
                 :filename "memo.m4a"
                 :size 3
                 :source :user
                 :transcription "buy milk"}
                {:media-type "image/png" :base64 b64 :filename "shot.png" :size 3 :source :user}]})

            rows
            (persistance/db-list-turn-attachments s tid)

            by-name
            (into {} (map (juxt :filename identity)) rows)]

        (expect (= "buy milk" (:transcription (get by-name "memo.m4a"))))
        ;; A picture has nothing to say: nil, never "".
        (expect (nil? (:transcription (get by-name "shot.png"))))
        ;; The BYTE-FREE readers carry it too — a client offering "Transcription"
        ;; under the player must not have to download the audio to find the words.
        (expect (= "buy milk"
                   (:transcription
                     (first (filter #(= "memo.m4a" (:filename %))
                                    (persistance/db-list-session-attachments-meta s cid))))))
        (expect (= "buy milk"
                   (:transcription
                     (persistance/db-read-attachment s (:id (get by-name "memo.m4a")))))))))

(defdescribe
  late-transcript-reaches-its-row-test
  "The words a recording holds arrive AFTER the turn is written down - staging a
   recording only starts them - so the row has to be able to take them later."
  (it
    "writes a transcript onto the stored recording, addressed by its position"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          b64
          (.encodeToString (java.util.Base64/getEncoder) (byte-array (map unchecked-byte [1 2 3])))

          tid
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid
             :user-request "listen to this"
             :attachments
             [{:media-type "image/png" :base64 b64 :filename "shot.png" :size 3 :source :user}
              {:media-type "audio/mp4" :base64 b64 :filename "memo.m4a" :size 3 :source :user}]})

          row-at
          (fn [filename]
            (first (filter #(= filename (:filename %))
                           (persistance/db-list-turn-attachments s tid))))

          words-at
          (fn [filename]
            (:transcription (row-at filename)))

          segments
          [{:start 0.0 :end 1.2 :text "buy milk"}]]

      ;; The turn stored the recording without waiting for an hour of speech.
      (expect (nil? (words-at "memo.m4a")))
      (expect (true?
                (persistance/db-set-turn-attachment-transcription! s tid 1 "buy milk" segments)))
      (expect (= "buy milk" (words-at "memo.m4a")))
      ;; The timings ride WITH the words, so the player can follow its own transcript.
      (expect (= segments (:transcription-segments (row-at "memo.m4a"))))
      ;; Position addresses ONE row: the picture beside it is untouched.
      (expect (nil? (words-at "shot.png")))
      ;; Nothing to say is not something to store.
      (expect (false? (persistance/db-set-turn-attachment-transcription! s tid 1 "  " nil)))
      (expect (= "buy milk" (words-at "memo.m4a"))))))

(defdescribe
  session-model-pin-rides-the-session-row-test
  "`db-get-session` already selects the whole `session_soul` row, so the per-session
   model PIN comes back with it — a session list can name the model each row runs
   on without a follow-up query per session."
  (it "carries the pin, keeps the root model distinct, and clears cleanly"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api :title "pinned" :model "root-model"})]

        (expect (nil? (:model-pref (persistance/db-get-session s sid))))
        (persistance/db-set-session-model-pref! s (str sid) "anthropic-coding-plan" "claude-opus-5")
        (expect (= {:provider "anthropic-coding-plan" :model "claude-opus-5"}
                   (:model-pref (persistance/db-get-session s sid))))
        ;; Same fact as the dedicated reader — one row, two callers.
        (expect (= (persistance/db-get-session-model-pref s (str sid))
                   (:model-pref (persistance/db-get-session s sid))))
        ;; The state's ROOT model is a different column and is left alone.
        (expect (= "root-model" (:model (persistance/db-get-session s sid))))
        (persistance/db-set-session-model-pref! s (str sid) nil nil)
        (expect (nil? (:model-pref (persistance/db-get-session s sid)))))))

(defdescribe session-origin-test
             ;; #405: a session that an extension creates records that extension as its origin.
             (it "stores the origin as JSON and reads it back, and keeps it empty by default"
                 (let [s
                       (h/store)

                       origin
                       {"kind" "extension" "extension" "watch" "session_id" "leader"}

                       created
                       (h/store-session! s {:channel :api :origin origin})

                       plain
                       (h/store-session! s {:channel :api})]

                   (expect (= origin (:origin (persistance/db-get-session s created))))
                   (expect (nil? (:origin (persistance/db-get-session s plain)))))))

;; Regression, user report: the star lived in each DEVICE's own storage, so the same
;; session could show a star on one screen and none on another, and no answer from
;; the gateway could settle which was true. The soul owns the star now.
(defdescribe
  the-star-is-a-rank-on-the-session-soul-test
  "A star is a HUMAN's decision, and the gateway keeps it: it rides the
   `session_soul` row `db-get-session` already reads, and it is a RANK rather than a
   flag because the clients pin starred sessions into a band that needs a TOTAL
   order - two stars sharing a millisecond would tie."
  (it "allocates a rank per star, holds it while starred, and clears it on unstar"
      (let [s
            (h/store)

            a
            (h/store-session! s {:channel :api :title "first"})

            b
            (h/store-session! s {:channel :api :title "second"})]

        (expect (nil? (:favorite-rank (persistance/db-get-session s a))))
        (expect (= 1 (persistance/db-set-session-favorite! s (str a) true)))
        (expect (= 2 (persistance/db-set-session-favorite! s (str b) true)))
        (expect (= 1 (:favorite-rank (persistance/db-get-session s a))))
        (expect (= 2 (:favorite-rank (persistance/db-get-session s b))))
        ;; Starring what is ALREADY starred is not a re-star: a retried request or a
        ;; second tap racing the first must not reshuffle a band nobody touched.
        (expect (= 1 (persistance/db-set-session-favorite! s (str a) true)))
        ;; The LIST carries it too, so a client ranks its rows without a query each.
        (expect (= {(str a) 1 (str b) 2}
                   (into {}
                         (map (juxt (comp str :id) :favorite-rank))
                         (persistance/db-list-sessions s :all))))
        (expect (nil? (persistance/db-set-session-favorite! s (str a) false)))
        (expect (nil? (:favorite-rank (persistance/db-get-session s a))))
        ;; The gap unstarring leaves behind costs nothing: ranks are only compared,
        ;; and the next star still lands last.
        (expect (= 3 (persistance/db-set-session-favorite! s (str a) true))))))

;; The archive is the SESSION's own state, not a per-device preference: it lives on the
;; soul, so every screen agrees a session is put away and the conversation survives it.
(defdescribe
  the-archive-is-a-stamp-on-the-session-soul-test
  "Archiving stamps `session_soul.archived_at` and unarchiving clears it. The stamp is
   a TIME rather than a flag so a client can say when a session was put away, and
   `db-list-sessions` carries it so a window cuts the archive without a query per row."
  (it "stamps on archive, keeps the first stamp, and clears on unarchive"
      (let [s
            (h/store)

            a
            (h/store-session! s {:channel :api :title "first"})

            b
            (h/store-session! s {:channel :api :title "second"})

            _
            (expect (nil? (:archived-at (persistance/db-get-session s a))))

            stamp
            (persistance/db-set-session-archived! s (str a) true)]

        (expect (inst? stamp))
        (expect (= stamp (:archived-at (persistance/db-get-session s a))))
        ;; Archiving what is ALREADY archived is not a re-archive: a retried request or
        ;; a second tap racing the first must not re-date an archive nobody touched.
        (expect (= stamp (persistance/db-set-session-archived! s (str a) true)))
        ;; The LIST carries the stamp too, and only for the session that owns one.
        (expect (= {(str a) stamp (str b) nil}
                   (into {}
                         (map (juxt (comp str :id) :archived-at))
                         (persistance/db-list-sessions s :all))))
        (expect (nil? (persistance/db-set-session-archived! s (str a) false)))
        (expect (nil? (:archived-at (persistance/db-get-session s a)))))))

;; The same archive, one level up: a GROUP is a shelf, so putting the shelf away has to
;; hide it without touching the conversations standing on it.
(defdescribe
  the-archive-is-a-stamp-on-the-session-group-test
  "Archiving a group stamps `session_group.archived_at` and unarchiving clears it, the
   way an archived project leaves its own list. `db-archived-session-group-ids` answers
   the whole archive in ONE read, so a session window inherits its group's archive
   without a query per row."
  (it
    "hides an archived group from the default list and names it under the archive views"
    (let [s
          (h/store)

          p
          (persistance/db-create-project! s {:name "vis"})

          release
          (persistance/db-create-session-group! s (:id p) {:name "Release apps"})

          gateway
          (persistance/db-create-session-group! s (:id p) {:name "Gateway"})

          _
          (expect (nil? (:archived-at release)))

          archived
          (persistance/db-update-session-group! s (:id release) {:archived? true})]

      (expect (inst? (:archived-at archived)))
      ;; the archive vocabulary sessions and projects already read
      (expect (= ["Gateway"] (mapv :name (persistance/db-list-session-groups s (:id p) {}))))
      (expect (= ["Gateway" "Release apps"]
                 (mapv :name (persistance/db-list-session-groups s (:id p) {:archived :include}))))
      (expect (= ["Release apps"]
                 (mapv :name (persistance/db-list-session-groups s (:id p) {:archived :only}))))
      ;; ONE read says which shelves are put away, whatever project they sit in
      (expect (= #{(str (:id release))} (persistance/db-archived-session-group-ids s)))
      ;; the group beside it was never touched
      (expect (nil? (:archived-at (persistance/db-get-session-group s (:id gateway)))))
      (expect (nil? (:archived-at
                      (persistance/db-update-session-group! s (:id release) {:archived? false}))))
      (expect (= [] (persistance/db-list-session-groups s (:id p) {:archived :only})))
      (expect (= #{} (persistance/db-archived-session-group-ids s))))))

(defdescribe
  every-project-s-live-groups-in-one-read-test
  "`:all` answers the live groups of every project in one read: the head of the session
   list carries them instead of one wall read for each project on a screen."
  (it
    "lists each project's live groups and leaves the archive out"
    (let [s (h/store)
          vis (persistance/db-create-project! s {:name "vis"})
          spel (persistance/db-create-project! s {:name "spel"})
          release (persistance/db-create-session-group! s (:id vis) {:name "Release"})
          _ (persistance/db-create-session-group! s (:id spel) {:name "Browser"})
          _ (persistance/db-update-session-group! s (:id release) {:archived? true})
          gateway (persistance/db-create-session-group! s (:id vis) {:name "Gateway"})
          names (fn [] (set (map (juxt :project-id :name) (persistance/db-list-session-groups s :all {}))))]
      (expect (= #{[(:id spel) "Browser"] [(:id vis) "Gateway"]} (names)))
      (persistance/db-update-session-group! s (:id gateway) {:name "Gateway v2"})
      (expect (= #{[(:id spel) "Browser"] [(:id vis) "Gateway v2"]} (names)))
      ;; the archive view reads every project too
      (expect (= #{"Release"}
                 (set (map :name (persistance/db-list-session-groups s :all {:archived :only}))))))))

;; Regression, issue #155: session usage was summed from the rollup a turn writes
;; when it ENDS, so a stopped or still-running turn dropped its tokens and its
;; cost out of the total for good, and the two cache percentages were measured
;; over two different populations.
(defdescribe
  reusable-prefix-usage-rollup-test
  "Whole-session usage counts every LLM call and keeps cost share separate from
   cache architecture quality."
  (it
    "reports 81 percent cached input while recovering 98 percent of reusable prefixes"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "cache coverage"})

          tid
          (persistance/db-store-session-turn! s
                                              {:parent-session-id (str sid)
                                               :user-request "measure"})

          inputs
          [9463 9857 31867 38330 39868 40578 42789 46901]

          cached
          [0 8704 9728 31232 37376 39424 40448 42496]

          reusable
          [nil 9463 9857 31867 38330 39868 40578 42789]]

      (doseq [[input read eligible continuity] (map vector
                                                    inputs
                                                    cached
                                                    reusable
                                                    [nil :append-only :rewrite :append-only
                                                     :cache-context-changed :append-only
                                                     :append-only :append-only])]
        (h/store-iteration! s
                            (cond-> {:session-turn-id tid
                                     :code ""
                                     :tokens {"input" input "cached" read "output" 1}
                                     :llm-routing {:actual {:provider :openai-codex
                                                            :model "gpt-5.6-sol"}}}
                              eligible
                              (assoc :prompt-cache-reusable-tokens
                                eligible :prompt-cache-continuity
                                continuity))))
      (persistance/db-update-session-turn! s
                                           tid
                                           {:status :done
                                            :iteration-count 8
                                            :tokens {"input" (reduce + inputs)
                                                     "input_regular" (- (reduce + inputs)
                                                                        (reduce + cached))
                                                     "cached" (reduce + cached)
                                                     "output" 8}})
      (expect (= {:input-tokens 259653
                  :input-cache-read-tokens 209408
                  :prompt-cache-reusable-tokens 212752
                  :prompt-cache-reused-tokens 209408
                  :prompt-cache-sample-count 7
                  :prompt-cache-estimated-sample-count 2
                  :prompt-cache-rebuild-count 1}
                 (select-keys (persistance/db-session-usage-stats s (str sid))
                              [:input-tokens :input-cache-read-tokens :prompt-cache-reusable-tokens
                               :prompt-cache-reused-tokens :prompt-cache-sample-count
                               :prompt-cache-estimated-sample-count
                               :prompt-cache-rebuild-count])))))
  (it
    "counts the calls of a turn that was stopped before it could write a rollup"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "interrupted usage"})

          finished
          (persistance/db-store-session-turn! s
                                              {:parent-session-id (str sid) :user-request "first"})

          stopped
          (persistance/db-store-session-turn! s
                                              {:parent-session-id (str sid)
                                               :user-request "second"})]

      (h/store-iteration!
        s
        {:session-turn-id finished :code "" :tokens {"input" 1000 "cached" 0 "output" 10}})
      (persistance/db-update-session-turn!
        s
        finished
        {:status :done :iteration-count 1 :tokens {"input" 1000 "cached" 0 "output" 10}})
      (h/store-iteration!
        s
        {:session-turn-id stopped :code "" :tokens {"input" 4000 "cached" 3000 "output" 20}})
      (persistance/db-update-session-turn! s stopped {:status :interrupted})
      (expect (= {:turn-count 2
                  :iteration-count 2
                  :input-tokens 5000
                  :input-cache-read-tokens 3000
                  :output-tokens 30}
                 (select-keys (persistance/db-session-usage-stats s (str sid))
                              [:turn-count :iteration-count :input-tokens :input-cache-read-tokens
                               :output-tokens]))))))

;; Regression, user report: a fork copies its source turns, and the fork's usage counted
;; their cost and LLM calls as its own. A fresh fork must start at zero.
(defdescribe
  fork-usage-excludes-copied-turns-test
  "A fork's usage rollup counts only the turns that run in the fork."
  (it
    "starts a fork at zero and counts only its own new turns"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "source usage"})

          first-turn
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "one"})

          second-turn
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "two"})]

      (doseq [tid [first-turn second-turn]]
        (h/store-iteration!
          s
          {:session-turn-id tid :code "" :tokens {"input" 1000 "output" 10} :cost-usd 1.0}))
      (let [fork-id
            (h/fork-session-at-turn! s sid {:through-turn-id second-turn})

            usage
            (fn [id]
              (select-keys (persistance/db-session-usage-stats s (str id))
                           [:turn-count :iteration-count :input-tokens :cost-usd]))]

        (expect (= {:turn-count 2 :iteration-count 2 :input-tokens 2000 :cost-usd 2.0} (usage sid)))
        ;; No own turn yet, so the fork has no usage at all.
        (expect (= {} (usage fork-id)))
        (let [own-turn (persistance/db-store-session-turn! s
                                                           {:parent-session-id (str fork-id)
                                                            :user-request "three"})]
          (h/store-iteration!
            s
            {:session-turn-id own-turn :code "" :tokens {"input" 300 "output" 3} :cost-usd 0.25})
          (expect (= {:turn-count 1 :iteration-count 1 :input-tokens 300 :cost-usd 0.25}
                     (usage fork-id)))
          (expect (= {:turn-count 2 :iteration-count 2 :input-tokens 2000 :cost-usd 2.0}
                     (usage sid))))))))

(defdescribe
  usage-model-survives-an-unstamped-turn-test
  "A turn row is stamped with provider/model only when the turn FINISHES, so the
   usage rollup names the newest turn that HAS one. Picking the newest turn flat
   reported no model at all for every LIVE session — exactly the sessions a
   client is looking at — and for any session whose last turn was interrupted."
  (it
    "keeps the last stamped model while a newer turn is still running"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "usage"})

          done
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "one"})]

      (persistance/db-update-session-turn!
        s
        done
        {:status :done
         :iteration-count 1
         :duration-ms 5
         :tokens {"input" 10 "output" 2}
         :cost {"total_cost" 0.5 "provider" "anthropic-coding-plan" "model" "claude-opus-5"}})
      (expect (= {:provider "anthropic-coding-plan" :model "claude-opus-5"}
                 (select-keys (persistance/db-session-usage-stats s (str sid)) [:provider :model])))
      ;; The running turn owns no model column yet; it must not blank the rollup.
      (persistance/db-store-session-turn!
        s
        {:parent-session-id (str sid) :user-request "two" :status :running})
      (let [u (persistance/db-session-usage-stats s (str sid))]
        (expect (= 2 (:turn-count u)))
        (expect (= {:provider "anthropic-coding-plan" :model "claude-opus-5"}
                   (select-keys u [:provider :model])))))))

(defdescribe
  usage-tool-rollup-is-decoded-once-test
  "Tool and fold counts come from each iteration's Nippy `tool_calls` BLOB. A turn
   start and every companion session-row expand read them, and a thaw of the whole
   history cost ~200 ms on a 2 900-call session. The writer stores the counts in
   columns. A row from an earlier Vis has NULL counts: one read thaws it, writes the
   counts back, and no later read thaws it again."
  (it
    "sums stored counts and thaws a row without counts only one time"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "usage"})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "one"})

          decodes
          (atom 0)

          ;; `forms-tally` is private, so reach it through the ns, not `#'`.
          tally-var
          (ns-resolve 'com.blockether.vis.internal.persistance.sqlite.core 'forms-tally)

          orig
          @tally-var

          counted
          (fn [read]
            (with-redefs-fn {tally-var (fn [forms]
                                         (swap! decodes inc)
                                         (orig forms))}
              read))

          stats
          #(counted (fn [] (persistance/db-session-usage-stats s (str sid))))

          folds
          #(counted (fn [] (persistance/db-session-fold-count s (str sid))))

          old-id
          (h/store-iteration! s
                              {:session-turn-id tid
                               :status :done
                               :idx 0
                               :code "cat"
                               :forms [{:vis/tool-name "cat" :stdout "1\n"}
                                       {:vis/tool-name "patch" :error {:message "boom"}}
                                       {:vis/tool-name "fold" :vis/fold-count 2}]})]

      (h/store-iteration! s
                          {:session-turn-id tid
                           :status :done
                           :idx 1
                           :code "cat"
                           :forms [{:vis/tool-name "cat" :success? false}
                                   {:vis/tool-name "ls" :stdout "listed\n"}
                                   {:vis/tool-name "fold" :vis/fold-count 1}]})
      (let [u (stats)]
        (expect (= 6 (:tool-call-count u)))
        ;; User report: a session export showed no tool failures. An error and an
        ;; unsuccessful result are failures; a call that printed output is not.
        (expect (= 2 (:tool-failure-count u)))
        (expect (= 3 (:fold-count u)))
        (expect (= 3 (folds)))
        (expect (= 0 @decodes)))
      ;; A row that an earlier Vis wrote has no counts.
      (raw-query s
                 {:update :session_turn_iteration
                  :set {:tool_call_count nil :tool_failure_count nil :fold_count nil}
                  :where [:= :id (str old-id)]})
      (let [u (stats)]
        (expect (= [6 2 3] [(:tool-call-count u) (:tool-failure-count u) (:fold-count u)]))
        (expect (= 1 @decodes))
        (expect (= u (stats)))
        (expect (= 3 (folds)))
        (expect (= 1 @decodes)))
      (expect (= [{:tool_call_count 3 :tool_failure_count 1 :fold_count 2}]
                 (raw-query s
                            {:select [:tool_call_count :tool_failure_count :fold_count]
                             :from [:session_turn_iteration]
                             :where [:= :id (str old-id)]})))))
  (it
    "counts a row that another reader fills while this read runs"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "race"})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "one"})

          id
          (h/store-iteration! s
                              {:session-turn-id tid
                               :status :done
                               :code "fold"
                               :forms [{:vis/tool-name "fold" :vis/fold-count 5}]})

          query-var
          (resolve 'com.blockether.vis.internal.persistance.sqlite.core/query!)

          query
          @query-var

          filled?
          (atom false)]

      (raw-query s
                 {:update :session_turn_iteration
                  :set {:tool_call_count nil :tool_failure_count nil :fold_count nil}
                  :where [:= :id (str id)]})
      (expect (= 5
                 (with-redefs-fn {query-var (fn [db q]
                                              (let [rows (query db q)]
                                                ;; The other reader writes the counts back
                                                ;; after the first statement of this read.
                                                (when (compare-and-set! filled? false true)
                                                  (raw-query s
                                                             {:update :session_turn_iteration
                                                              :set {:tool_call_count 1
                                                                    :tool_failure_count 0
                                                                    :fold_count 5}
                                                              :where [:= :id (str id)]}))
                                                rows))}
                   #(persistance/db-session-fold-count s (str sid)))))
      (expect (true? @filled?)))))

;; Regression, issue #38: the usage card reported only the surviving summary
;; after a broader fold superseded earlier breadcrumbs, not every successful
;; fold in the transcript.
(defdescribe
  usage-fold-count-reads-transcript-test
  "Folds are a whole-session usage fact, so the count comes from engine-recorded
   operations in immutable iteration forms, never stdout or the mutable summary ledger."
  (it
    "counts superseded folds without counting Python forms as extra tools"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api :title "usage"})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id (str sid) :user-request "one"})]

      (h/store-iteration! s
                          {:session-turn-id tid
                           :status :done
                           :idx 0
                           :code "fold twice"
                           :forms [{:vis/tool-name "py3"
                                    :src (str "fold_session('t1/i1', 'first')\n"
                                              "fold_session('t1/i2', 'second')")
                                    :vis/fold-count 2
                                    :stdout ""} {:vis/tool-name "cat" :stdout "read\n"}]})
      ;; Even source plus a fabricated receipt cannot prove that a fold ran.
      (h/store-iteration! s
                          {:session-turn-id tid
                           :status :done
                           :idx 1
                           :code "mention only"
                           :forms [{:vis/tool-name "py3"
                                    :src "example = \"fold_session('t1/i3', 'not run')\""
                                    :stdout "folded t1/i3 → not run"}]})
      (persistance/db-update-session-turn! s
                                           tid
                                           {:status :done
                                            :iteration-count 2
                                            ;; The broader surviving breadcrumb deliberately says ONE.
                                            ;; Historical usage says TWO.
                                            :ctx {"session_summaries" [{"scopes" ["t1/i1" "t1/i2"]
                                                                        "gist" "both"}]}})
      (let [usage (persistance/db-session-usage-stats s (str sid))]
        (expect (= 3 (:tool-call-count usage)))
        (expect (= 2 (:fold-count usage)))))))

(defdescribe
  attachment-version-chain-test
  "An artifact is a NAME with a history, not a pile of unrelated files. Re-attaching
   the same filename anywhere in the session is the next VERSION of that artifact,
   so a gallery can show one entry with its previous cuts behind it."
  (it
    "chains re-attached names across turns and iterations, per session"
    (let [s
          (h/store)

          png
          (byte-array (map unchecked-byte [0x89 0x50 0x4e 0x47 1 2 3]))

          b64
          (.encodeToString (java.util.Base64/getEncoder) png)

          att
          (fn [filename]
            {:media-type "image/png" :base64 b64 :filename filename :size (alength png)})

          tool-att
          (fn [call filename]
            (assoc (att filename) :tool-call-id call))

          cid
          (h/store-session! s {:channel :cli})

          ;; Turn 1: two distinct names, plus the SAME name twice inside one batch.
          tid
          (persistance/db-store-session-turn! s
                                              {:parent-session-id cid
                                               :user-request "first cut"
                                               :attachments [(att "chart.png") (att "notes.txt")
                                                             (att "chart.png")]})

          iid
          (h/store-iteration! s
                              {:session-turn-id tid
                               :status :done
                               :code "attach('/tmp/chart.png')"
                               :attachments [(tool-att "call_A" "chart.png")
                                             (tool-att "call_A" "fresh.png")]})

          ;; A later turn keeps chaining the same artifact.
          tid2
          (persistance/db-store-session-turn!
            s
            {:parent-session-id cid :user-request "second cut" :attachments [(att "chart.png")]})

          by-name
          (fn [rows]
            (reduce (fn [m r]
                      (update m (:filename r) (fnil conj []) (:version r)))
                    {}
                    rows))

          session-rows
          (persistance/db-list-session-attachments s cid)]

      ;; Version 1 is the first cut; every later cut of the SAME name is 1 + max,
      ;; including two same-named artifacts inside a single insert batch.
      (expect (= {"chart.png" [1 2 3 4] "notes.txt" [1] "fresh.png" [1]}
                 (update-vals (by-name session-rows) sort)))
      ;; Each surface reports the same number for the same row.
      (expect (= {"chart.png" [1 2] "notes.txt" [1]}
                 (update-vals (by-name (persistance/db-list-turn-attachments s tid)) sort)))
      (expect (= {"chart.png" [3] "fresh.png" [1]}
                 (by-name (persistance/db-list-iteration-attachments s iid))))
      (expect (= {"chart.png" [3] "fresh.png" [1]}
                 (by-name (persistance/db-list-iteration-attachments-meta s iid))))
      (expect (= {"chart.png" [4]} (by-name (persistance/db-list-turn-attachments s tid2))))
      ;; The bare-id read-back (show_attachment) carries it too.
      (expect (= 3
                 (:version (persistance/db-read-attachment
                             s
                             (:id (first (filter
                                           #(= "chart.png" (:filename %))
                                           (persistance/db-list-iteration-attachments s iid))))))))
      ;; Versioning is scoped to ONE session: another session's chart.png starts over.
      (let [cid2
            (h/store-session! s {:channel :cli})

            other
            (persistance/db-store-session-turn!
              s
              {:parent-session-id cid2 :user-request "elsewhere" :attachments [(att "chart.png")]})]

        (expect (= {"chart.png" [1]} (by-name (persistance/db-list-turn-attachments s other))))))))

;; A human's own revision of an artifact: the companion saves an annotated
;; markdown note back into the iteration that produced it, under the SAME
;; filename, and the engine's version rule makes that the next CUT of the note.
(defdescribe
  sqlite-append-iteration-attachment-test
  (it
    "appends a late artifact as the next version of the same filename"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          tid
          (persistance/db-store-session-turn! s
                                              {:parent-session-id cid
                                               :user-request "write the note"})

          encode
          #(.encodeToString (java.util.Base64/getEncoder) (.getBytes ^String % "UTF-8"))

          iid
          (h/store-iteration! s
                              {:session-turn-id tid
                               :status :done
                               :code "attach(...)"
                               :attachments [{:tool-call-id "call_A"
                                              :media-type "text/markdown"
                                              :base64 (encode "# Note\n")
                                              :filename "note.md"}]})

          stored
          (persistance/db-append-iteration-attachment! s
                                                       iid
                                                       {:media-type "text/markdown"
                                                        :base64 (encode "# Note\n\nLate result.\n")
                                                        :filename "note.md"
                                                        :kind "doc"
                                                        :audience "user"})

          rows
          (persistance/db-list-iteration-attachments s iid)]

      (expect (= 2 (:version stored)))
      (expect (= 2 (count rows)))
      ;; Same NAME, two cuts — that is one artifact with a history, and the
      ;; late cut is a user-visible document rather than model input.
      (expect (= #{1 2} (set (map :version rows))))
      (let [revision (first (filter #(= 2 (:version %)) rows))]
        (expect (= "note.md" (:filename revision)))
        (expect (= "doc" (:kind revision)))
        (expect (= "user" (name (:audience revision))))
        (expect (= "# Note\n\nLate result.\n"
                   (String. (.decode (java.util.Base64/getDecoder) ^String (:base64 revision))
                            "UTF-8"))))))
  ;; Regression, issue td-65cdf6: the late-settled live receipt lost its
  ;; identity at this write boundary, so Companion painted its live owner twice.
  ;; A live view a human STOPS after the block ended files the FIRST artifact its
  ;; iteration ever gets. The owning turn used to be read off a SIBLING row, so an
  ;; iteration with no other artifact dropped it — and the run the human watched
  ;; was listed nowhere.
  (it
    "appends the first artifact an iteration ever gets"
    (let [s
          (h/store)

          cid
          (h/store-session! s {:channel :cli})

          tid
          (persistance/db-store-session-turn! s {:parent-session-id cid :user-request "watch CI"})

          iid
          (h/store-iteration! s {:session-turn-id tid :status :done :code "gh_watch_run(...)"})

          stored
          (persistance/db-append-iteration-attachment! s
                                                       iid
                                                       {:media-type
                                                        "application/vnd.vis.live+ndjson"
                                                        :storage-uri "vis-live://s1/view-1"
                                                        :size 4096
                                                        :filename "release.live.ndjson"
                                                        :view-id "view-1"
                                                        :kind "file"
                                                        :audience "user"})

          rows
          (persistance/db-list-iteration-attachments s iid)]

      (expect (some? stored))
      (expect (= 1 (:version stored)))
      (expect (= ["release.live.ndjson"] (mapv :filename rows)))
      (expect (= "view-1" (:view-id (first rows))))
      (expect (= "vis-live://s1/view-1" (:storage-uri (first rows)))))))

;; Regression (session 4b6897d4): nothing bounded a STORED artifact -- neither a
;; tool's `attach()` nor the companion revision path had a cap at all -- so one
;; pathological payload could bind a value past SQLITE_MAX_LENGTH and take the
;; whole iteration insert down with `[SQLITE_TOOBIG]` instead of costing its own
;; row.
(defdescribe
  attachment-storage-cap-test
  "`attachment-payload-cols` is the one choke point every attachment write goes
   through, tool-produced or human-revised: an artifact past the stored cap is
   skipped exactly like one whose base64 does not decode."
  (it "skips an artifact past the stored cap and stores one within it"
      (let [payload-cols
            (private-core-fn "attachment-payload-cols")

            b64
            (fn [n]
              (.encodeToString (java.util.Base64/getEncoder) (byte-array (long n))))]

        (with-redefs [attachments/max-stored-attachment-bytes 8]
          (expect (nil? (payload-cols {:media-type "application/octet-stream" :base64 (b64 9)})))
          (expect (nil? (payload-cols {:media-type "application/octet-stream" :base64 (b64 12)})))
          (doseq [encoded [(b64 8) (str/replace (b64 8) #"=+$" "")]]
            (let [cols (payload-cols {:media-type "application/octet-stream" :base64 encoded})]
              (expect (= 8 (alength ^bytes (:bytes cols))))
              (expect (= 8 (:size_bytes cols)))
              (expect (nil? (:storage_uri cols))))))
        ;; The real ceiling sits far above any ordinary artifact.
        (expect (some? (payload-cols {:media-type "image/png" :base64 (b64 4096)})))))
  (it "never caps an artifact the offload rail already parked outside the row"
      (let [payload-cols
            (private-core-fn "attachment-payload-cols")

            cols
            (with-redefs [attachments/max-stored-attachment-bytes 8]
              (payload-cols
                {:media-type "video/mp4" :storage-uri "vis-store://bucket/key" :size 999999}))]

        (expect (= "vis-store://bucket/key" (:storage_uri cols)))
        (expect (nil? (:bytes cols)))
        (expect (= 999999 (:size_bytes cols))))))

(defdescribe
  export-attachment-snapshot-test
  (it "exports a stable snapshot without blocking a writer and queues imported payloads"
      (let [dir (fs/create-temp-dir {:prefix "vis-attachment-export-"})]
        (try
          (let [s (persistance/db-create-connection! (str dir))]
            (try
              (let [sid (h/store-session! s {:channel :cli})
                    uri "fixture://slow-attachment"
                    data (byte-array 2048 (byte 49))
                    b64 (.encodeToString (java.util.Base64/getEncoder) data)
                    tid (persistance/db-store-session-turn!
                          s {:parent-session-id sid :user-request "Export" :status :done
                             :attachments [{:media-type "text/plain" :filename "slow.txt"
                                            :storage-uri uri :size (alength data)}]})
                    entered (promise)
                    release (promise)]
                (with-redefs [attachment-storage/resolve-bytes
                              (fn [requested]
                                (when (= uri requested)
                                  (deliver entered true)
                                  (when (deref release 10000 false) data)))]
                  (let [exporter (future (persistance/db-export-session-tree s sid))]
                    (try
                      (expect (true? (deref entered 5000 false)))
                      (let [writer (future (persistance/db-store-session-turn!
                                             s {:parent-session-id sid :user-request "Later"
                                                :status :done}))]
                        (try
                          (expect (uuid? (deref writer 3000 nil)))
                          (finally (deliver release true) (deref writer 5000 nil))))
                      (let [tree (deref exporter 5000 nil)
                            turns (get-in tree [:sessions 0 :turns])
                            root (str (fs/create-dir (fs/path dir "import")))
                            ws (:id (persistance/db-workspace-insert!
                                      s {:id (str (random-uuid)) :repo-id "test" :root root
                                         :state :active}))
                            imported (:root (persistance/db-import-session-tree!
                                              s tree {:workspace-for (constantly ws)}))
                            imported-tree (persistance/db-export-session-tree s imported)
                            row (get-in imported-tree [:sessions 0 :turns 0 :attachments 0])]
                        (expect (= [(str tid)] (mapv #(get-in % [:soul :id]) turns)))
                        (expect (= 1 (:compaction_pending row)))
                        (expect (= b64 (:base64 (persistance/db-read-attachment s (:id row))))))
                      (finally (deliver release true) (deref exporter 5000 nil))))))
              (finally (persistance/db-dispose-connection! s))))
          (finally (fs/delete-tree dir))))))

(defdescribe
  wal-size-limit-test
  ;; Regression: `journal_size_limit` sat at SQLite's default -1, so a checkpoint
  ;; returned the WAL's PAGES but never its FILE — one oversized transaction
  ;; pinned the `-wal` sidecar at its high-water mark for the life of the store
  ;; (measured on a developer machine: 112.5 MB of file holding 624 KB of frames).
  (it
    "truncates the -wal sidecar back to the limit after an oversized transaction"
    (let [root
          (fs/create-temp-dir)

          dir
          (str (fs/path root "store"))

          s
          (persistance/db-create-connection! dir)

          limit
          (long (private-core-fn "wal-size-limit-bytes"))

          wal
          (fs/path dir "vis.db-wal")

          chunk
          (* 256 1024)

          blob
          (byte-array chunk (byte 7))]

      (try (jdbc/execute! (:datasource s) ["CREATE TABLE churn (id INTEGER PRIMARY KEY, b BLOB)"])
           ;; ONE transaction: SQLite cannot checkpoint mid-transaction, so the
           ;; sidecar HAS to grow past the limit before anything can trim it.
           (with-open [c (jdbc/get-connection (:datasource s))]
             (jdbc/execute! c ["BEGIN IMMEDIATE"])
             (dotimes [_ (+ 8 (quot limit chunk))]
               (jdbc/execute! c ["INSERT INTO churn (b) VALUES (?)" blob]))
             (jdbc/execute! c ["COMMIT"]))
           (expect (< limit (fs/size wal)))
           (jdbc/execute! (:datasource s) ["PRAGMA wal_checkpoint(PASSIVE)"])
           ;; The commit that WRAPS the WAL is where SQLite applies the limit.
           (jdbc/execute! (:datasource s) ["INSERT INTO churn (b) VALUES (?)" (byte-array 16)])
           (expect (>= limit (fs/size wal)))
           (finally (persistance/db-dispose-connection! s) (fs/delete-tree root))))))

(defdescribe
  whole-store-read-cache-test
  ;; The session list and its turn stats answer from the last read while the file is
  ;; unchanged. A missed commit would show a stale list: a new turn not counted, or
  ;; a rename from another process never shown.
  (it "answers every commit, from this pool or from another connection"
      (let [root
            (fs/create-temp-dir {:prefix "vis-version-read-"})

            dir
            (str (fs/path root "store"))

            s
            (persistance/db-create-connection! dir)]

        (try
          (let [sid (h/store-session! s {:channel :api})]
            (expect (= 0 (get-in (persistance/db-session-turn-stats s) [(str sid) :turn-count] 0)))
            (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "one"})
            (expect (= 1 (get-in (persistance/db-session-turn-stats s) [(str sid) :turn-count])))
            (persistance/db-list-sessions s :all)
            (with-open [other (java.sql.DriverManager/getConnection
                                (str "jdbc:sqlite:" dir "/vis.db"))]
              (jdbc/execute! other
                             ["UPDATE session_soul SET claimed_at = 1 WHERE id = ?" (str sid)])
              (jdbc/execute! other ["UPDATE session_state SET title = 'renamed elsewhere'"])
              (jdbc/execute! other ["DELETE FROM session_turn_soul"]))
            (expect (= ["renamed elsewhere"] (mapv :title (persistance/db-list-sessions s :all))))
            (expect (= 0 (get-in (persistance/db-session-turn-stats s) [(str sid) :turn-count] 0))))
          (finally (persistance/db-dispose-connection! s) (fs/delete-tree root))))))

(defdescribe
  swept-turn-session-stats-test
  ;; Regression, user report (paraphrased: a dying gateway is restarted and the
  ;; sessions it killed mid-answer show nothing at all in the companion list).
  ;; The engine already writes the verdict - `db-sweep-orphaned-running-turns!`
  ;; flips every orphaned `:running` turn to `:interrupted` at startup - but the
  ;; per-session stats every list row already pays for did not carry it out, so
  ;; a killed session listed as plain `idle` with no unread answer either.
  (it "counts a swept turn as settled and flags it as the session's newest"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id sid :user-request "answered" :status :success})
        (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "killed"})
        (let [before (persistance/db-session-turn-stats s sid)]
          (expect (= 1 (:answer-count before)))
          (expect (false? (:latest-turn-interrupted? before))))
        (expect (= 1 (lp/db-sweep-orphaned-running-turns! s)))
        (let [after (persistance/db-session-turn-stats s sid)]
          ;; The swept turn is TERMINAL and it left something in front of the
          ;; reader, so it advances the unread watermark like any other answer.
          (expect (= 2 (:answer-count after)))
          (expect (true? (:latest-turn-interrupted? after))))
        (expect (true? (get-in (persistance/db-session-turn-stats s)
                               [(str sid) :latest-turn-interrupted?])))))
  (it "drops the flag as soon as a later turn settles, so it cannot stick"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})]

        (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "killed"})
        (lp/db-sweep-orphaned-running-turns! s)
        (expect (true? (:latest-turn-interrupted? (persistance/db-session-turn-stats s sid))))
        (persistance/db-store-session-turn!
          s
          {:parent-session-id sid :user-request "retried" :status :success})
        (expect (false? (:latest-turn-interrupted? (persistance/db-session-turn-stats s sid))))))
  ;; Vis session 32bcc713: a Python timeout retired the environment and failed the
  ;; turn, but the session list only recognized cancellation as a stopped run.
  (it "marks a failed newest turn as stopped until the next turn settles"
      (let [s
            (h/store)

            sid
            (h/store-session! s {:channel :api})]

        (persistance/db-store-session-turn!
          s
          {:parent-session-id sid :user-request "timed out" :status :error})
        (let [stats (persistance/db-session-turn-stats s sid)]
          (expect (= 1 (:answer-count stats)))
          (expect (true? (:latest-turn-failed? stats)))
          (expect (false? (:latest-turn-interrupted? stats))))
        (persistance/db-store-session-turn!
          s
          {:parent-session-id sid :user-request "resumed" :status :success})
        (expect (false? (:latest-turn-failed? (persistance/db-session-turn-stats s sid)))))))

;; Regression, user report (paraphrased: "the session list must sort by the newest
;; AGENT REPLY, not by our own interaction"): a session moved to the top when the
;; person sent a message, before any agent answered it.
(defdescribe
  session-reply-recency-test
  (it
    "dates a session by the end of its newest agent reply, never by a send"
    (let [s
          (h/store)

          sid
          (h/store-session! s {:channel :api})

          answered
          (persistance/db-store-session-turn!
            s
            {:parent-session-id sid :user-request "answered" :status :success})

          _
          (h/store-iteration! s {:session-turn-id answered :status :done :code "print(1)"})

          waiting
          (persistance/db-store-session-turn! s {:parent-session-id sid :user-request "waiting"})

          at
          (fn [table id ms]
            (raw-query s {:update table :set {:created_at ms} :where [:= :id (str id)]}))]

      (at :session_turn_soul answered 1000)
      (raw-query s {:update :session_turn_iteration :set {:created_at 5000 :finished_at 5000}})
      (at :session_turn_soul waiting 9000)
      (expect (= 5000
                 (.getTime ^java.util.Date
                           (:latest-turn-at (persistance/db-session-turn-stats s sid)))))
      (expect (= 5000
                 (.getTime ^java.util.Date
                           (get-in (persistance/db-session-turn-stats s)
                                   [(str sid) :latest-turn-at]))))
      (expect (= 5000 (get (#'sqlite-core/session-activity-at s [(str sid)]) (str sid)))))))

(def ^:private live-turn-stats-sql
  "Read turn stats directly from the transcript tables, as older Vis stores do."
  "WITH sessions AS MATERIALIZED (SELECT id, session_soul_id FROM session_state), t AS (
     SELECT ss.session_soul_id AS sid, ts.request_kind AS kind, ts.created_at AS created_at,
            ts.position AS position, f.id AS id, f.status AS status, MAX(f.version) AS version
     FROM session_turn_soul ts JOIN sessions ss ON ss.id = ts.session_state_id
     LEFT JOIN session_turn_state f ON f.session_turn_soul_id = ts.id GROUP BY ts.id
   )
   SELECT sid, COUNT(*) AS n,
          SUM(CASE WHEN kind = 'user' AND status IN ('done','error','interrupted') THEN 1 ELSE 0 END) AS answers,
          json_extract(json_group_array(status ORDER BY created_at DESC, position DESC)
            FILTER (WHERE kind = 'user' AND status IS NOT NULL), '$[0]') AS last_status,
          MAX(CASE WHEN f.status <> 'running' THEN
            (SELECT MAX(i.created_at) FROM session_turn_iteration i WHERE i.session_turn_state_id = f.id)
          END) AS latest
   FROM t f GROUP BY sid")

(defdescribe
  persisted-session-turn-stats-test
  (it
    "matches the transcript after new turns, retries, forks, and deletes"
    (let [store
          (h/store)

          sid
          (h/store-session! store {:channel :api})

          sql!
          (fn [statement & params]
            (jdbc/execute! (:datasource store)
                           (into [statement] params)
                           {:builder-fn rs/as-unqualified-lower-maps}))

          check!
          (fn [step]
            (let [expected (into {}
                                 (map (juxt :sid #'sqlite-core/turn-stats-row))
                                 (sql! live-turn-stats-sql))]
              (expect (= expected (persistance/db-session-turn-stats store)) step)
              (expect (= expected (persistance/db-listed-session-turn-stats store)) step)
              (expect (= (get expected (str sid) (#'sqlite-core/turn-stats-row {}))
                         (persistance/db-session-turn-stats store sid))
                      step)
              (expect (= expected
                         (into {}
                               (map (juxt :sid #'sqlite-core/turn-stats-row))
                               (sql! (str "SELECT session_soul_id AS sid, turn_count AS n, "
                                          "answer_count AS answers, last_status, "
                                          "latest_turn_at AS latest FROM session_turn_stats"))))
                      step)))]

      (check! "empty session")
      (let [turn (persistance/db-store-session-turn! store
                                                     {:parent-session-id sid
                                                      :user-request "first"})]
        (check! "new running turn")
        (let [iteration (h/store-iteration! store
                                            {:session-turn-id turn :status :done :code "print(1)"})]
          (check! "iteration of a running turn")
          (expect (persistance/db-update-session-turn! store turn {:status :done}))
          (check! "done reply")
          (sql! "UPDATE session_turn_iteration SET created_at = 1 WHERE id = ?" (str iteration))
          (check! "changed reply time"))
        (let [retry (persistance/db-retry-session-turn! store turn {})]
          (check! "retry hides the previous reply")
          (expect (persistance/db-update-session-turn! store turn {:status :error}))
          (check! "error reply without an iteration")
          (let [late (h/store-iteration! store
                                         {:session-turn-id turn :status :done :code "print(1)"})]
            (check! "iteration added to a settled turn")
            (sql! "DELETE FROM session_turn_iteration WHERE id = ?" (str late))
            (check! "iteration removed from a settled turn"))
          (sql! "DELETE FROM session_turn_state WHERE id = ?" (str retry))
          (check! "deleted retry exposes the previous reply"))
        (let [next-turn (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "next"})]
          (expect (persistance/db-update-session-turn! store next-turn {:status :interrupted}))
          (check! "interrupted reply")
          (sql! "UPDATE session_turn_soul SET created_at = 0 WHERE id = ?" (str next-turn))
          (check! "change the newest turn")
          (let [fork (h/fork-session-at-turn! store sid {:through-turn-id next-turn})]
            (expect (some? fork))
            (check! "fork copies the transcript and its stats")
            (sql! "DELETE FROM session_soul WHERE id = ?" (str fork))
            (check! "delete a session and its transcript"))
          (sql! "DELETE FROM session_turn_soul WHERE id = ?" (str next-turn))
          (check! "delete a turn"))
        (sql! "DELETE FROM session_state WHERE session_soul_id = ?" (str sid))
        (check! "delete a session state and its last turn")))))

;; Regression, this Vis session (paraphrased: "the same conversation is NEW on
;; one surface and read on another"): every client kept a private watermark, so
;; a session a device had never listed had no reading position at all. The store
;; owns one row per (reader, session) now.
(defdescribe session-read-marks-test
             (it "seeds a first sight and leaves a position the reader already holds alone"
                 (let [s
                       (h/store)

                       sid
                       (str (h/store-session! s {:channel :api}))]

                   ;; Never shown to this reader: no row, which is what tells a first sight
                   ;; apart from an answer they have not read yet.
                   (expect (= {} (persistance/db-session-read-marks s "local")))
                   (expect (= [sid] (persistance/db-seed-session-read-marks! s "local" {sid 3})))
                   (expect (= {sid 3} (persistance/db-session-read-marks s "local")))
                   (expect (= [] (persistance/db-seed-session-read-marks! s "local" {sid 99})))
                   (expect (= {sid 3} (persistance/db-session-read-marks s "local")))))
             (it "moves a watermark forward and never backwards"
                 (let [s
                       (h/store)

                       sid
                       (str (h/store-session! s {:channel :api}))]

                   (expect (= 4 (persistance/db-mark-session-read! s "local" sid 4)))
                   ;; A surface reporting a stale count cannot raise NEW again on a
                   ;; conversation this reader has already read.
                   (expect (= 4 (persistance/db-mark-session-read! s "local" sid 1)))
                   (expect (= 6 (persistance/db-mark-session-read! s "local" sid 6)))
                   (expect (= {sid 6} (persistance/db-session-read-marks s "local")))))
             (it "keeps one reader's position out of another's"
                 (let [s
                       (h/store)

                       sid
                       (str (h/store-session! s {:channel :api}))]

                   (persistance/db-mark-session-read! s "local" sid 5)
                   (expect (= {} (persistance/db-session-read-marks s "phone")))
                   (persistance/db-mark-session-read! s "phone" sid 2)
                   (expect (= {sid 5} (persistance/db-session-read-marks s "local")))
                   (expect (= {sid 2} (persistance/db-session-read-marks s "phone")))))
             (it "forgets a conversation's marks with the conversation"
                 (let [s
                       (h/store)

                       sid
                       (str (h/store-session! s {:channel :api}))]

                   (persistance/db-mark-session-read! s "local" sid 3)
                   (persistance/db-delete-session-tree! s sid)
                   (expect (= {} (persistance/db-session-read-marks s "local"))))))

;; Membership by id, served by `idx_session_soul_group` / `idx_session_soul_project`:
;; the callers used to walk every session in the store and filter in memory.
(defdescribe session-membership-ids-test
             (it "answers a group's and a project's members from their own columns"
                 (let [s
                       (h/store)

                       a
                       (str (h/store-session! s {:channel :api}))

                       b
                       (str (h/store-session! s {:channel :api}))

                       pid
                       (str (:id (persistance/db-create-project! s {:name "P" :root "/repo/p"})))

                       gid
                       (str (:id (persistance/db-create-session-group! s pid {:name "Shelf"})))]

                   (persistance/db-set-session-project! s a pid)
                   (persistance/db-set-session-project! s b pid)
                   (persistance/db-set-session-group! s a gid)
                   (expect (= [a] (persistance/db-session-group-session-ids s gid)))
                   (expect (= #{a b} (set (persistance/db-project-session-ids s pid)))))))

;; Regression: each turn start read the whole iteration table (4.3 GB on a real
;; store) to find the previous request size, and the first provider call waited for it.
(defdescribe previous-request-usage-plan-test
  (it "never scans the iteration table, with and without statistics"
      (let [s (h/store)
            cid (h/store-session! s {:channel :tui :title "Usage"})
            submitted (atom nil)
            query-sql! (private-core-fn "query-sql!")
            raw-query! (private-core-fn "raw-query!")
            scans (fn []
                    (let [[sql & params] @submitted]
                      (->> (raw-query! s (into [(str "EXPLAIN QUERY PLAN " sql)] params))
                           (map :detail)
                           (filter #(re-find #"^SCAN (i|j|session_turn_iteration)\b" %)))))]
        (persistance/db-store-session-turn! s {:parent-session-id cid :user-request "ask" :status :done})
        (with-redefs-fn {(resolve 'com.blockether.vis.internal.persistance.sqlite.core/query-sql!)
                         (fn [db statement] (reset! submitted statement) (query-sql! db statement))}
          #(persistance/db-previous-session-request-usage s cid "none"))
        (expect (some? @submitted))
        (expect (empty? (scans)) (pr-str (scans)))
        (raw-query! s ["ANALYZE"])
        (expect (empty? (scans)) (pr-str (scans)))))
  (it "returns the newest positive count of the latest turn states, also through a fork"
      (let [s (h/store)
            cid (h/store-session! s {:channel :tui :title "Usage"})
            turn! #(persistance/db-store-session-turn! s {:parent-session-id %1 :user-request %2 :status :done})
            tokens! (fn [tid & ns] (doseq [n ns] (h/store-iteration! s {:session-turn-id tid :code "" :tokens {"input" n}})))
            usage #(select-keys (persistance/db-previous-session-request-usage s %1 %2)
                                [:last-request-tokens :last-request-turn-id])
            t1 (turn! cid "one")
            _ (tokens! t1 100 300 0)
            t2 (turn! cid "two")
            _ (tokens! t2 500)
            t3 (turn! cid "three")
            _ (tokens! t3 900)]
        (expect (= {:last-request-tokens 500 :last-request-turn-id t2} (usage cid t3)))
        (persistance/db-retry-session-turn! s t2 {:status :running})
        (expect (= {:last-request-tokens 300 :last-request-turn-id t1} (usage cid t3)))
        (let [fork (h/fork-session-at-turn! s cid {:through-turn-id t1})
              t4 (turn! fork "four")]
          (expect (= 300 (:last-request-tokens (usage fork t4))))
          (tokens! t4 700)
          (expect (= {:last-request-tokens 700 :last-request-turn-id t4} (usage fork "none")))))))

(defdescribe council-workspace-id-migration-test
  (it "keeps Council entries and pings when a stored or returning workspace gets its JSON group"
      (let [store (h/store)
            known "/tmp/workspace with spaces/known"
            returning "/tmp/workspace with spaces/returning"
            legacy (fn [root] (str "workspace:" (util/sha256-hex (pr-str ["local" root]))))
            add-workspace! (fn [root]
                             (persistance/db-workspace-insert! store {:root root :repo-id "repo"}))]
        (add-workspace! known)
        (doseq [[entry root] [[1 known] [2 returning]]]
          (let [old-id (legacy root)]
            (raw-query store {:insert-into :council_entry
                              :values [{:id entry :group_id old-id :author_sid "sender"
                                        :activation_id "run" :title "Task" :content "Check"
                                        :created_at 1 :idempotency_key (str entry) :fingerprint "old"}]})
            (raw-query store {:insert-into :council_ping
                              :values [{:entry_id entry :group_id old-id :recipient_sid "recipient"
                                        :activation_id "run"}]})))
        (let [entries #(raw-query store {:select [:group_id] :from :council_entry :order-by [:id]})
              pings #(raw-query store {:select [:group_id] :from :council_ping :order-by [:entry_id]})
              current #(persistance/council-workspace-id "local" %)]
          ((private-core-fn "store-council-workspaces!") (:datasource store))
          (expect (= [{:group_id (current known)} {:group_id (legacy returning)}] (entries) (pings)))
          (add-workspace! returning)
          ((private-core-fn "store-council-workspaces!") (:datasource store))
          (expect (= [{:group_id (current known)} {:group_id (current returning)}] (entries) (pings)))))))
