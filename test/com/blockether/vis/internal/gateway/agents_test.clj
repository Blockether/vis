(ns com.blockether.vis.internal.gateway.agents-test
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.model :as smodel]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.policy :as policy]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [next.jdbc :as jdbc]
            [reitit.core :as r])
  (:import [java.io ByteArrayInputStream]
           [java.lang.management ManagementFactory]))

;; Each published event payload must match its payload schema (#487).
(set-ns-context! [(around-each [f] (event-check/checked f))])

(wiring/install!)

(h/use-mem-store! {"subagents" true})

(defn- await-count
  "Wait up to 3 s until `events` holds `n` items. The push thread sends team events."
  [events n]
  (loop [left 300]
    (when (and (< (count @events) (long n)) (pos? left)) (Thread/sleep 10) (recur (dec left)))))

(defn- drain!
  "Wait until the push thread ran each job that is queued now and each job that those jobs queue."
  []
  (dotimes [_ 3]
    (let [done (promise)]
      (#'state/run-team! #(deliver done true))
      (deref done 3000 nil))))

(defn- push-statements
  "Run `f` and answer the SQL statements that the push thread ran meanwhile."
  [f]
  (let [n
        (atom 0)

        count!
        (fn [run]
          (fn [& args]
            (when (str/starts-with? (.getName (Thread/currentThread)) "vis-team-push")
              (swap! n inc))
            (apply run args)))]

    (with-redefs [jdbc/execute!
                  (count! jdbc/execute!)

                  jdbc/execute-one!
                  (count! jdbc/execute-one!)]

      (f)
      (drain!))
    @n))

(def ^:private test-router
  "A router that needs no provider of this machine. CI has no provider configuration."
  (delay (svar/make-router [{:id :lmstudio
                              :api-key "test"
                              :base-url "http://127.0.0.1:1234/v1"
                              :models [{:name "model"}]}])))

(defn- with-team
  "Run `f` with a leader and one child for each status of `statuses`, in a store and a journal
   directory of this test. `f` gets `{:db :leader :children :events}`. `events` collects each
   `session.team_updated` as `[sid event]`. With `watched?`, a client stream watches the leader.
   `task` is the task of each child. Steps are not rate limited. The router is a test router."
  [{:keys [statuses watched? task files]} f]
  (let [db
        (h/store)

        leader
        (str (h/store-session! db {:channel :api}))

        turn
        (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Parent"})

        children
        (mapv (fn [status]
                (str (h/fork-session-at-turn! db
                                              leader
                                              {:through-turn-id turn
                                               :agent {:parent_id leader
                                                       :leader_id leader
                                                       :team_id (str turn)
                                                       :task (or task "Check evidence")
                                                        :files files
                                                       :status status
                                                       :iteration_budget 4
                                                       :spawn_key (str (random-uuid))
                                                       :spawn_fingerprint "f"
                                                       :checkpoint [{:role :user
                                                                     :content "Context"}]}})))
              statuses)

        events
        (atom [])

        registry
        @#'state/registry

        saved
        @registry

        journal
        (.toPath (java.io.File. (test-temp/temp-dir "team-push") "events"))]

    (with-redefs [lp/db-info
                  (constantly db)

                  loop-router/get-router
                  (fn [& _] @test-router)

                  journal/publish!
                  (fn [& _])

                  journal/next-seq!
                  (fn [_ previous] (inc (long previous)))

                  journal/events-dir
                  (constantly journal)

                  state/team-step-ms
                  0]

      (try (reset! @#'journal/watch-cache {})
           (state/add-event-tap! ::spy
                                 (fn [sid event]
                                   (when (= "session.team_updated" (get event "type"))
                                     (swap! events conj [sid event]))))
           (when watched?
             (swap! registry assoc-in
               [leader :subscribers "client"]
               (fn [_])))
           (f {:db db :leader leader :children children :events events})
           (finally (state/remove-event-tap! ::spy)
                    (state/stop-team-pusher!)
                    (reset! registry saved)
                    (reset! @#'journal/watch-cache {}))))))

(defn- apply-team-event
  "The team `rows` after one `session.team_updated` `event`, as a client applies it: the whole
   rows of `agents` first, then each key of `changes`, where null removes the key."
  [rows event]
  (let [at
        (fn [rows id]
          (first (keep-indexed #(when (= id (get %2 "session_id")) %1) rows)))

        rows
        (reduce (fn [rows row]
                  (if-let [i (at rows (get row "session_id"))]
                    (assoc rows i row)
                    (conj rows row)))
                (vec rows)
                (get event "agents"))]

    (reduce (fn [rows change]
              (if-let [i (at rows (get change "session_id"))]
                (update rows
                        i
                        #(reduce-kv (fn [row k v]
                                      (if (nil? v) (dissoc row k) (assoc row k v)))
                                    %
                                    change))
                rows))
            rows
            (get event "changes"))))

(defn- event-ids
  "The session ids of the children that one team `event` changes."
  [event]
  (mapv #(get % "session_id") (concat (get event "agents") (get event "changes"))))

(defn- last-row
  "The row of `child` after each team event of `events`, as a client has it, or nil."
  [events child]
  (some #(when (= child (get % "session_id")) %) (reduce apply-team-event [] (map second @events))))

(defn- request
  [method path body & [query-params]]
  (let [match
        (r/match-by-path (#'server/router "test-token" []) path)

        handler
        (get-in match [:data method :handler])]

    (expect (some? handler))
    (handler {:request-method method
              :uri path
              :path-params (:path-params match)
              :query-params query-params
              :body (when body (ByteArrayInputStream. (.getBytes ^String body "UTF-8")))})))

(defdescribe
  canonical-agent-routes-and-validation-test
  (it "canonical agent routes and validation"
      (doseq [[path methods]
              [["/v1/sessions/:sid/agents" [:post]] ["/v1/sessions/:sid/agents/answer" [:post]]
               ["/v1/sessions/:sid/tasks/:task-id/cancel" [:post]] ["/v1/sessions/:sid/agents/deny" [:post]]
               ["/v1/sessions/:sid/agents/extend" [:post]]
               ["/v1/sessions/:sid/agents/grant" [:post]] ["/v1/sessions/:sid/agents/route" [:post]]
               ["/v1/sessions/:sid/agents/run" [:post]] ["/v1/sessions/:sid/tasks/:task-id" [:get]]
               ["/v1/sessions/:sid/agents/:child-id/timeline" [:get]]]

              method
              methods]

        (expect (some? (contract/operation method path))))
      ;; A follow-up task is a Council ping now, so the contract has no resume route.
      (expect (nil? (contract/operation :post "/v1/sessions/:sid/agents/resume")))
      ;; The subscription.ready frame carries the team, so the contract has no team read.
      (expect (nil? (contract/operation :get "/v1/sessions/:sid/agents")))
      (let [db
            (h/store)

            leader
            (str (h/store-session! db {:channel :api}))

            path
            (str "/v1/sessions/" leader "/agents")]

        (with-redefs [lp/db-info
                      (constantly db)

                      lp/env-for
                      (fn [_]
                        (expect false "A refused request must not bootstrap a session"))]

          (doseq [body ["[]" "not json" "{}" (json/write-json-str {:task " "})
                        "{\"task\":\"Work\",\"iteration_budget\":0}"]]
            (expect (= 400 (:status (request :post path body))) body))
          (expect (= 404 (:status (request :get (str path "/missing/timeline") nil)))
                  "A timeline needs a subagent of the session")))))

;; Regression for #405: every managed-child operation has a gateway route.
(defdescribe
  managed-child-control-routes-test
  (it
    "validates each control before it changes state and refuses a foreign child"
    (let [db
          (h/store)

          leader
          (str (h/store-session! db {:channel :api}))

          other
          (str (h/store-session! db {:channel :api}))

          post
          (fn [operation body]
            (request :post (str "/v1/sessions/" leader "/agents/" operation) body))]

      (with-redefs [lp/db-info (constantly db)]
        (doseq [[operation body] [["run" "{}"] ["run" "{\"tasks\":[]}"]
                                  ["run" "{\"tasks\":[\"Work\"],\"timeout_secs\":0}"]
                                  ["extend" "{\"session_id\":\"x\"}"] ["deny" "{}"]
                                  ["grant" "{\"session_id\":\"x\"}"]]]
          (expect (= 400 (:status (post operation body))) (pr-str [operation body])))
        (doseq [[operation body] [["extend" {:session_id other :iterations 5}]
                                  ["deny" {:session_id other :reason "No"}]
                                  ["grant" {:session_id other :files {:read_only ["/tmp/x"]}}]]]
          (let [response (post operation (json/write-json-str body))]
            (expect (= 409 (:status response)) operation)
            (expect (= "not-owner" (get-in (json/read-json (:body response)) ["error" "type"]))
                    operation)))
        (let [path (str "/v1/sessions/" leader "/tasks/t7")]
          (expect (= 404 (:status (request :get path nil))))
          (expect (= 404 (:status (request :post (str path "/cancel") nil)))))))))

(defdescribe
  routing-is-local-and-respects-human-locks-through-http-test
  (it
    "routing is local and respects human locks through http"
    (let [db
          (h/store)

          leader
          (str (h/store-session! db {:channel :api}))

          other
          (str (h/store-session! db {:channel :api}))

          path
          (str "/v1/sessions/" leader "/agents/route")

          router
          {:providers [{:id :p :models [{:name "small"} {:name "large"}] :root "large"}]}]

      (with-redefs [lp/db-info
                    (constantly db)

                    loop-router/get-router
                    (constantly router)

                    lp/env-for
                    (fn [_]
                      (expect false "Routing a team must not bootstrap a session"))]

        (expect (= 200 (:status (request :post path "{\"provider\":\"p\",\"model\":\"small\"}"))))
        (expect (= {:provider "p" :model "small"} (smodel/model-of db leader)))
        (expect (nil? (smodel/model-of db other)))
        (expect (= 409
                   (:status (request :post
                                     path
                                     (json/write-json-str
                                       {:provider "p" :model "large" :session_id other})))))
        (smodel/set-model! db leader "p" "small")
        (expect (ps/db-routing-locked? db leader) "An idempotent human pick locks agent routing")
        (expect (= 409
                   (:status (request :post path "{\"provider\":\"p\",\"model\":\"large\"}"))))))))

(defdescribe
  agent-activity-test
  ;; The replay ring holds event descriptors, not events. A test that put whole events
  ;; in the ring passed while the now column of every live team row stayed empty.
  (it
    "shows the latest Activity line of an agent, a running row first"
    (let [sid
          "agent-activity-child"

          tid
          "agent-activity-turn"

          registry
          @#'state/registry

          saved
          @registry

          row
          (fn [state headline summary]
            {:state state :presentation {:headline headline :summary summary}})

          activity!
          (fn [form-index rows store?]
            (state/append-event!
              sid
              "block.activity"
              {:turn_id tid :iteration 1 :form_index form-index :activity {:rows rows}}
              {:store? store?}))]

      (with-redefs [journal/publish! (fn [& _])]
        (try (reset! registry {sid {:next-seq 0 :current-turn tid :turns {tid {:turn_id tid}}}})
             (expect (nil? (#'state/agent-activity sid)))
             (activity! 0 [(row "succeeded" "Read" "~/a.clj")] true)
             (state/append-event! sid
                                  "block.output"
                                  {:turn_id tid :iteration 1 :form_index 0 :stdout "ok"})
             (expect (= "Read ~/a.clj" (#'state/agent-activity sid)))
             (activity! 1
                        [(row "running" "Run tests" "agents-test")
                         (row "succeeded" "Patched" "~/b.clj")]
                        false)
             (expect (= "Run tests agents-test" (#'state/agent-activity sid)))
             (activity! 1 [(row "succeeded" "Patched" "~/b.clj")] false)
             (expect (= "Patched ~/b.clj" (#'state/agent-activity sid)))
             (finally (reset! registry saved)))))))

;; Regression: the Companion app showed a running team only after its 3 s team poll, and
;; after a session switch only after a new read. The session row and a live event now
;; carry the team summary, so each client knows at once whether subagents work.
(defdescribe
  team-summary-test
  (it
    "puts the team summary in the leader row and sends it live when a child changes"
    (let [db
          (h/store)

          leader
          (str (h/store-session! db {:channel :api}))

          turn
          (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Parent"})

          child
          (str (h/fork-session-at-turn! db
                                        leader
                                        {:through-turn-id turn
                                         :agent {:parent_id leader
                                                 :leader_id leader
                                                 :team_id (str turn)
                                                 :task "Check evidence"
                                                 :iteration_budget 4
                                                 :spawn_key "k"
                                                 :spawn_fingerprint "f"
                                                 :checkpoint [{:role :user :content "Context"}]}}))

          events
          (atom [])

          registry
          @#'state/registry

          saved
          @registry]

      (with-redefs [lp/db-info
                    (constantly db)

                    journal/publish!
                    (fn [& _])

                    journal/next-seq!
                    (fn [_ previous] (inc (long previous)))]

        (try (expect (= {"active" 1 "total" 1} (get (state/soul leader) "team")))
             (expect (= {"active" 0 "total" 0} (get (state/soul child) "team"))
                     "A subagent leads no team")
             (state/add-event-tap! ::spy
                                   (fn [sid event]
                                     (when (= "session.team_updated" (get event "type"))
                                       (swap! events conj [sid event]))))
             ;; A client watches the leader, so the gateway builds and sends rows.
             (swap! registry assoc-in
               [leader :subscribers "client"]
               (fn [_]))
             (ps/db-agent-update! db child {:status "completed"})
             (state/append-event! child "turn.completed" {:turn_id "child-turn"})
             (await-count events 1)
             (let [[sid event] (last @events)]
               (expect (= leader sid) "The leader stream gets the event")
               (expect (= {"active" 0 "total" 1} (get event "team")))
               (expect (= child (get event "child_id"))))
             (expect (= {"active" 0 "total" 1} (get (state/soul leader) "team")))
             (finally (state/remove-event-tap! ::spy) (reset! registry saved)))))))

;; The TUI polled the team every 5 s and the Companion every 3 s, and each poll built every row
;; again. A step pushes the row instead, at most once every two seconds for each child, and the last
;; step of a burst is always sent.
(defdescribe
  team-step-rate-test
  (it
    "sends the first step at once, holds the next ones in one timer and lets a lifecycle pass"
    (let [mark
          #'state/team-mark

          due
          #'state/team-due

          take
          #'state/team-take

          q0
          @#'state/empty-team-queue

          [q1 a1]
          (mark q0 "lead" "c1" 0 false :full)

          q2
          (take q1 "lead" 0)

          [q3 a3]
          (mark q2 "lead" "c1" 200 false :activity)

          [q4 a4]
          (mark q3 "lead" "c1" 400 false :activity)

          [q5 a5]
          (due q4 "lead" "c1")]

      (expect (= :push a1))
      (expect (= {"c1" :full} (get-in q1 [:pending "lead"])))
      (expect (= [:timer 1800] a3) "A step inside two seconds waits for the rest of them")
      (expect (nil? a4) "A second step in the same wait adds no work")
      (expect (= q3 q4))
      (expect (= :push a5) "The timer sends the last step")
      (expect (= {"c1" :activity} (get-in q5 [:pending "lead"])))
      (let [[q a] (mark q3 "lead" "c1" 300 true :activity)]
        (expect (= :push a) "A lifecycle or request change goes at once")
        (expect (= {"c1" :urgent} (get-in q [:pending "lead"]))
                "An urgent change rebuilds the row and sends it whole")
        (expect (empty? (:timers q)))
        (expect (= [q nil] (due q "lead" "c1"))
                "The timer that the urgent push replaced sends nothing"))
      (expect (= [(update q2 :pending assoc "lead" {"c1" :activity}) :push]
                 (mark q2 "lead" "c1" 2000 false :activity))
              "A step two seconds after the last push goes at once")
      (expect (empty? (:sent (take q2 "lead" 5000))) "An old send time is dropped"))))

;; Most child steps are `block.activity`, which change only the Activity line of a row. Each
;; one rebuilt the whole row with 17 statements. Only a step that changes more rebuilds it.
(defdescribe
  team-change-kind-test
  (it "keeps the strongest change kind of a child until its push"
      (let [mark
            #'state/team-mark

            due
            #'state/team-due

            q0
            (first (mark @#'state/empty-team-queue "lead" "c1" 0 false :activity))]

        (expect (= {"c1" :activity} (get-in q0 [:pending "lead"])))
        (expect (= {"c1" :full}
                   (get-in (first (mark q0 "lead" "c1" 1 false :full)) [:pending "lead"]))
                "A full change wins over an Activity change")
        (expect (= {"c1" :full}
                   (-> q0
                       (mark "lead" "c1" 1 false :full)
                       first
                       (mark "lead" "c1" 2 false :activity)
                       first
                       (get-in [:pending "lead"])))
                "An Activity change does not weaken a pending one")
        (let [timed (-> @#'state/empty-team-queue
                        (assoc :sent {"c1" 0})
                        (mark "lead" "c1" 100 false :activity)
                        first
                        (mark "lead" "c1" 200 false :full)
                        first)]
          (expect (= {"c1" :full} (:timers timed)) "A timer keeps the strongest step of its wait")
          (expect (= {"c1" :full} (get-in (first (due timed "lead" "c1")) [:pending "lead"]))))))
  (it
    "reuses only a cached row for an Activity change and keeps rows of live children"
    (let [plan
          #'state/team-plan

          remember
          #'state/team-remember

          running
          {:session_id "c1" :status "running" :created_at 1}

          done
          {:session_id "c2" :status "completed" :created_at 2}

          cache
          (remember @#'state/empty-team-cache
                    "lead"
                    ["c1" "c2"]
                    [running done]
                    {:active 1 :total 2})]

      (expect (= {:rows {"c1" running} :teams {"lead" {:active 1 :total 2}}}
                 (select-keys cache [:rows :teams]))
              "A finished row and a team without active children are not kept")
      (expect (= {:full ["c2"] :reuse [running]} (plan cache {"c1" :activity "c2" :activity}))
              "An Activity change without a cached row rebuilds the row")
      (expect (= {:full ["c1"] :reuse []} (plan cache {"c1" :full})))
      (expect (= {:rows {} :teams {}}
                 (select-keys
                   (remember cache "lead" ["c1"] [(assoc running :status "completed")] {:active 0})
                   [:rows :teams]))
              "A child that ended leaves the cache")
      (expect (= {:rows {} :teams {}}
                 (select-keys (#'state/team-forget cache "lead" ["c1"]) [:rows :teams])))))
  (it "keeps each full change of the last 10 s for a new watcher"
      (let [note
            #'state/team-note

            cache
            (note @#'state/empty-team-cache "lead" {"c1" :full "c2" :activity} 1000)]

        (expect (= {"c1" ["lead" 1000]} (:recent cache)) "An Activity change is not an end")
        (expect (= [["lead" "c1"]] (#'state/team-recent cache #{"lead"} 5000)))
        (expect (empty? (#'state/team-recent cache #{"other"} 5000)) "Only the watched leader")
        (expect (= {"c3" ["lead" 12000]} (:recent (note cache "lead" {"c3" :full} 12000)))
                "A change older than 10 s goes"))))

;; The clients rendered the team from `GET /agents` reads. Each change now pushes the changed rows
;; in `session.team_updated`, so the payload must be a valid `team_update` for each trigger.
(defdescribe
  team-push-test
  (it
    "pushes the changed rows for a start, a step, a request and both cancel paths"
    (let [db
          (h/store)

          leader
          (str (h/store-session! db {:channel :api}))

          turn
          (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Parent"})

          child!
          (fn []
            (str (h/fork-session-at-turn! db
                                          leader
                                          {:through-turn-id turn
                                           :agent {:parent_id leader
                                                   :leader_id leader
                                                   :team_id (str turn)
                                                   :task "Check evidence"
                                                   :status "running"
                                                   :iteration_budget 4
                                                   :spawn_key (str (random-uuid))
                                                   :spawn_fingerprint "f"
                                                   :checkpoint [{:role :user
                                                                 :content "Context"}]}})))

          [a b c]
          (repeatedly 3 child!)

          events
          (atom [])

          registry
          @#'state/registry

          saved
          @registry

          questions
          @#'agents/questions

          seen
          (atom [])

          push!
          (fn [n f]
            (reset! events [])
            (f)
            (await-count events n)
            (expect (= n (count @events)) (pr-str @events))
            (doseq [[sid event] @events]
              (expect (= leader sid))
              (expect (document/valid-json? "gateway"
                                            "team_update"
                                            (select-keys event
                                                         ["team" "agents" "changes" "child_id"]))
                      (pr-str event)))
            (mapv second @events))

          ;; The rows that a client has after `event`, for the children of `event`.
          rows
          (fn [event]
            (let [ids
                  (set (event-ids event))

                  upto
                  (concat (take-while #(not (identical? event %)) (map second @seen)) [event])]

              (->> (reduce apply-team-event [] upto)
                   (filter #(contains? ids (get % "session_id")))
                   (mapv #(select-keys % ["session_id" "status" "question"])))))]

      (with-redefs [lp/db-info
                    (constantly db)

                    journal/publish!
                    (fn [& _])

                    journal/next-seq!
                    (fn [_ previous] (inc (long previous)))]

        (try (state/add-event-tap! ::spy
                                   (fn [sid event]
                                     (when (= "session.team_updated" (get event "type"))
                                       (swap! seen conj [sid event])
                                       (swap! events conj [sid event]))))
             ;; A client watches the leader, so the gateway builds and sends rows.
             (swap! registry assoc-in
               [leader :subscribers "client"]
               (fn [_]))
             (let [[event] (push! 1 #(state/append-event! a "turn.started" {:turn_id "a-turn"}))]
               (expect (= a (get event "child_id")))
               (expect (= [{"session_id" a "status" "running"}] (rows event))))
             ;; The start was the last push of `a`, so this step waits for its timer. A step claims
             ;; its iteration first, as a child turn does: a step that changes no key sends nothing.
             (let [[event]
                   (push! 1
                          #(do (ps/db-agent-claim-iteration! db a)
                               (state/append-event! a "iteration.completed" {:turn_id "a-turn"})))]
               (expect (= [1]
                          (keep #(when (= a (get % "session_id")) (get % "iterations_used"))
                                (concat (get event "agents") (get event "changes"))))
                       "The step pushes the used iteration"))
             (let [[opened]
                   (push! 1 #(swap! questions assoc b {:question "May I?" :entry_id 7}))

                   [closed]
                   (push! 1 #(swap! questions dissoc b))]

               (expect (= [{"session_id" b "status" "running" "question" "May I?"}] (rows opened)))
               (expect (= [{"session_id" b "status" "running"}] (rows closed))
                       "A closed question leaves the row"))
             (let [[event] (push! 1 #(#'state/cancel-child! {:db-info db} {:session_id a}))]
               (expect (= [{"session_id" a "status" "cancelled"}] (rows event)))
               (expect (= {"active" 2 "total" 3} (get event "team"))))
             (swap! registry update
               leader
               merge
               {:turns {"lt" {:turn_id "lt"
                              :session_id leader
                              :status "running"
                              :cancel-token (cancellation/cancellation-token)}}
                :current-turn "lt"})
              (reset! events [])
              (let [env {:db-info db :session-id leader}
                    waiting (:id (#'state/register-agent-attempt! env (agents/info db b) nil))
                    background (:id (#'state/register-agent-attempt! env (agents/info db c) nil))]
                (task/await! leader waiting {:block "b" :token "await"})
                (state/cancel-turn! leader "lt")
                ;; The interpreter cancels the waits for the stopped block as it unwinds.
                (doseq [id (task/awaited-ids leader "b")]
                  (task/cancel! leader id :turn :interrupt))
                (await-count events 1)
                (expect (= "cancelled" (get-in (task/status leader waiting) [:record :status])))
                (expect (= :cancelled (get-in (task/status leader background) [:task :state]))
                        "A stop of the leader also cancels a child that the leader does not wait for"))
               (doseq [[sid event] @events]
                 (expect (= leader sid))
                 (expect (document/valid-json?
                           "gateway"
                           "team_update"
                           (select-keys event ["team" "agents" "changes" "child_id"])))
                 (expect (= (= 1 (count (event-ids event))) (contains? event "child_id"))
                         "Only an event of one child names it"))
                (expect (= {"active" 0 "total" 3} (get (second (peek @events)) "team")))
             (finally (state/remove-event-tap! ::spy) (reset! registry saved)))))))

;; With the client polls gone, these child changes reached no client: a model or routing-lock
;; change, an open or closed form for the person, a file grant and a plain budget extend.
(defdescribe
  team-trigger-test
  (it "pushes the child row when its model or routing lock changes"
      (with-team {:statuses ["running"] :watched? true}
                 (fn [{:keys [db children events]}]
                   (let [[child] children]
                     (smodel/set-model! db child "p" "small" :agent-routing)
                     (drain!)
                     (expect (= "small" (get (last-row events child) "model")))
                     (expect (false? (get (last-row events child) "routing_locked")))
                     (state/set-session-model! child "p" "small")
                     (drain!)
                     (expect (true? (get (last-row events child) "routing_locked"))
                             "A human pick of the same model locks routing")))))
  (it "pushes the child row when a form for the person opens and closes"
      ;; The leader session shows the form of the child (issue #494), so the marker
      ;; of the leader holds it, with the child as the session that asks.
      (let [waiting (atom {})]
        (with-redefs [journal/waiting-requests (fn []
                                             @waiting)]
          (with-team {:statuses ["running" "running"] :watched? true}
                     (fn [{:keys [leader children events]}]
                       (let [[child other] children]
                         (reset! waiting {leader [{"id" "req" "session_id" child}
                                                  {"id" "own" "session_id" leader}]})
                         (state/input-changed! child)
                         (state/input-changed! other)
                         (drain!)
                         (expect (= 1 (get (last-row events child) "pending_input_count")))
                         (expect (true? (get (last-row events child) "pending_input")))
                         (expect (false? (get (last-row events other) "pending_input"))
                                 "A form of another session of the team is not its form")
                         (reset! waiting {})
                         (state/input-changed! child)
                         (drain!)
                         (expect (false? (get (last-row events child) "pending_input")))))))))
  (it "pushes the child row after a file grant and a plain extend"
      (with-team {:statuses ["running"] :watched? true}
                 (fn [{:keys [db leader children events]}]
                   (let [[child] children]
                     (with-redefs [state/agent-files (fn [_ _ files]
                                                       files)
                                   jail/grant-jail! (fn [& _])
                                   policy/restrict (fn [& _]
                                                     {})]

                       (#'state/agent-grant
                        {:db-info db :session-id leader :security-policy {}}
                        {:session_id child :files {:read_only ["/tmp/team-grant"]}}))
                     (drain!)
                     (expect (= ["/tmp/team-grant"]
                                (get-in (last-row events child) ["files" "read_only"])))
                     (state/agents-operation! leader :extend {:session_id child :iterations 3})
                     (drain!)
                     (expect (= 7 (get (last-row events child) "iteration_budget"))))))))

;; Most child steps are `block.activity`. Each rebuilt the row with 17 statements, but it changes
;; only the Activity line, which is in memory.
(defdescribe
  team-activity-push-test
  (it "reuses the cached row for an Activity step and rebuilds it for an iteration"
      (with-team
        {:statuses ["running"] :watched? true}
        (fn [{:keys [children events]}]
          (let [[child]
                children

                activity!
                (fn [headline]
                  (state/append-event! child
                                       "block.activity"
                                       {:turn_id "t"
                                        :iteration 1
                                        :form_index 0
                                        :activity {:rows [{:state "running"
                                                           :presentation {:headline headline}}]}}
                                       {:store? false}))]

            (expect (pos? (long (push-statements
                                  #(state/append-event! child "turn.started" {:turn_id "t"})))))
            (expect (zero? (long (push-statements #(activity! "Read")))))
            (expect (= "Read" (get (last-row events child) "activity")))
            (expect (= {"active" 1 "total" 1} (get (second (last @events)) "team")))
            (expect (pos? (long (push-statements #(state/append-event! child
                                                                       "iteration.completed"
                                                                       {:turn_id "t"})))))
            (expect (= "Read" (get (last-row events child) "activity"))))))))

;; Session 18979591: each push sent the whole row of each child again, with its 8.8 KB task, up to
;; every 2 s. One Council run wrote 641 pushes of ~12 KB each (7.6 MB) to the event journal.
(defdescribe
  team-change-push-test
  (it
    "sends only the changed keys of a known row, and sends a cleared key as null"
    (with-team
      {:statuses ["running"] :watched? true :task (apply str (repeat 9000 "t"))}
      (fn [{:keys [leader children events]}]
        (let [[child]
              children

              activity!
              (fn [headline]
                (state/append-event! child
                                     "block.activity"
                                     {:turn_id "t"
                                      :iteration 1
                                      :form_index 0
                                      :activity {:rows [{:state "running"
                                                         :presentation {:headline headline}}]}}
                                     {:store? false}))

              last-event
              #(second (last @events))]

          (state/append-event! child "turn.started" {:turn_id "t"})
          (drain!)
          (expect (= [child] (mapv #(get % "session_id") (get (last-event) "agents")))
                  "The first push of a child has its whole row")
          (expect (= 9000 (count (get (last-row events child) "task"))))
          (activity! "Read a.clj")
          (drain!)
          (let [event
                (last-event)

                size
                (count (.getBytes (json/write-json-str event) "UTF-8"))]

            (expect (empty? (get event "agents")) (pr-str event))
            (expect (= [{"session_id" child "activity" "Read a.clj"}] (get event "changes")))
            (expect (< size 1024) (str "A push of " size " bytes"))
            (expect (document/valid-json? "gateway"
                                          "team_update"
                                          (select-keys event
                                                       ["team" "agents" "changes" "child_id"]))))
          (expect (= 9000 (count (get (last-row events child) "task")))
                  "The client keeps the task that the change does not name")
          ;; Without an Activity line, the row has no `activity` key.
          (with-redefs-fn {#'state/agent-activity (constantly nil)}
            #(do (activity! "Gone") (drain!)))
          (expect (= [{"session_id" child "activity" nil}] (get (last-event) "changes"))
                  "A key that went away comes as null")
          (expect (not (contains? (last-row events child) "activity")))
          (let [n (count @events)]
            (state/subscribe! leader
                              "client-2"
                              (fn [_])
                              0)
            (activity! "Again")
            (drain!)
            (expect (= (inc n) (count @events)))
            (expect (= [child] (mapv #(get % "session_id") (get (last-event) "agents")))
                    "After a new client stream, the next push has the whole row again"))))))
  (it
    "sends an urgent change and a row older than the bound whole"
    (with-team
      {:statuses ["running"] :watched? true}
      (fn [{:keys [leader children events]}]
        (let [[child]
              children

              activity!
              (fn [headline]
                (state/append-event! child
                                     "block.activity"
                                     {:turn_id "t"
                                      :iteration 1
                                      :form_index 0
                                      :activity {:rows [{:state "running"
                                                         :presentation {:headline headline}}]}}
                                     {:store? false})
                (drain!))

              whole?
              #(= [child]
                  (mapv (fn [row]
                          (get row "session_id"))
                        (get (second (last @events)) "agents")))]

          (state/append-event! child "turn.started" {:turn_id "t"})
          (drain!)
          (activity! "Read a.clj")
          (expect (not (whole?)) "A step goes as its change")
          (state/append-event! child "turn.started" {:turn_id "t"})
          (drain!)
          (expect (whole?) "A lifecycle change after a change goes whole")
          (expect (empty? (get (second (last @events)) "changes")))
          (activity! "Read b.clj")
          (expect (not (whole?)))
          ;; The last whole row of the child is as old as the bound.
          (swap! @#'state/team-cache update-in
            [:pushed leader :whole child]
            -
            @#'state/team-whole-ms)
          (activity! "Read c.clj")
          (expect (whole?) "A step after the bound goes whole")
          (activity! "Read d.clj")
          (expect (not (whole?)) "The whole row starts the bound again")))))
  (it "sends the whole row when a child that ended resumes"
      (with-team {:statuses ["running"] :watched? true}
                 (fn [{:keys [db leader children events]}]
                   (let [[child] children]
                     (state/append-event! child "turn.started" {:turn_id "t"})
                     (drain!)
                     (ps/db-agent-update! db child {:status "completed" :result "Done."})
                     (state/append-event! child "turn.completed" {:turn_id "t"})
                     (drain!)
                     (expect (= "completed" (get (last-row events child) "status")))
                     (expect (nil? (get-in @@#'state/team-cache [:pushed leader]))
                             "A team without an active child keeps no base rows")
                     (ps/db-agent-update! db child {:status "running"})
                     (state/append-event! child "turn.started" {:turn_id "t2"})
                     (drain!)
                     (expect (= "running" (get (last-row events child) "status"))
                             "The client shows the resumed child as running")))))
  (it "treats null and a missing key as the same"
      (let [change #'state/team-change]
        (expect (nil? (change {"session_id" "c1" "a" 1} {"session_id" "c1" "a" 1 "b" nil})))
        (expect (nil? (change {"session_id" "c1" "b" nil} {"session_id" "c1"})))
        (expect (= {"session_id" "c1" "b" nil}
                   (change {"session_id" "c1" "b" 2} {"session_id" "c1" "b" nil}))))))

(defn- ready-frame
  "The `subscription.ready` frame that a new stream of session `sid` gets first."
  [sid]
  (with-open [out (java.io.ByteArrayOutputStream.)]
    (#'server/sse-ready! out sid 0 [] (state/soul sid))
    (->> (str/split-lines (.toString out "UTF-8"))
         (some #(when (str/starts-with? % "data:") (subs % 5)))
         json/read-json)))

;; A team pushed rows to nobody: without an open client, each child step still read the store.
;; The clients then read the team with GET /agents. The ready frame of each stream holds it now.
(defdescribe subscription-ready-read-count-test
  (it "reads the roster and clocks once and batches notes for the visible live children"
      (with-team
        {:statuses ["running" "running" "completed"]}
        (fn [{:keys [db leader children]}]
          (let [[one two ended] children
                turn (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Other team"})
                other (str (h/fork-session-at-turn! db leader {:through-turn-id turn
                                                               :agent {:parent_id leader
                                                                       :leader_id leader
                                                                       :team_id (str turn)
                                                                       :status "running"
                                                                       :task "Other task"
                                                                       :spawn_key (str (random-uuid))
                                                                       :spawn_fingerprint "f"
                                                                       :checkpoint [{:role :user :content "Context"}]
                                                                       :iteration_budget 4}}))
                _ (doseq [[sid label] [[one "First"] [two "Second"] [ended "Ended"] [other "Hidden"]]]
                    (let [turn (ps/db-store-session-turn! db {:parent-session-id sid :user-request label})]
                      (ps/db-store-iteration! db {:session-turn-id turn :code "" :assistant-prose label})
                      (ps/db-store-iteration! db {:session-turn-id turn :code "" :assistant-prose " "})))
                sql (atom [])
                run jdbc/execute!
                owner (Thread/currentThread)
                ;; Count JDBC reads only in the ready frame, not in the supplied soul.
                frame (with-redefs [state/soul (constantly {})
                                    jdbc/execute! (fn [ds statement & opts]
                                                    (when (identical? owner (Thread/currentThread))
                                                      (swap! sql conj statement))
                                                    (apply run ds statement opts))]
                        (ready-frame one))
                queries (map first @sql)
                notes (filter #(str/includes? (first %) "llm_assistant_prose") @sql)
                old-agents (wire/canonical (mapv (fn [sid] (#'state/agent-view db (agents/info db sid))) children))]
            (expect (document/valid-json? "gateway" "subscription_ready" frame))
            (expect (= {one "First" two "Second" ended nil}
                       (into {} (map (juxt #(get % "session_id") #(get % "note")))
                             (get frame "agents"))))
            (expect (= old-agents (get frame "agents")))
            (expect (= 1 (count (filter #(str/includes? % "FROM session_agent WHERE session_id = ?") queries))))
            (expect (= 1 (count notes)))
            (expect (= #{one two} (set (keys (wire/parse-json (second (first notes)))))))
            (expect (= 1 (count (filter #(str/includes? % "FROM session_agent WHERE leader_id = ? ORDER BY") queries))))
            (expect (= 1 (count (filter #(str/includes? % "FROM session_team WHERE") queries)))))))))

(defdescribe
  team-watcher-test
  (it "builds nothing without a watcher and gives the whole team in the ready frame of a stream"
      (with-team
        {:statuses ["running" "completed"]}
        (fn [{:keys [db leader children events]}]
          (let [[running] children]
            (state/append-event! running "turn.started" {:turn_id "t"})
            (drain!)
            (expect (zero? (long (push-statements #(state/append-event! running
                                                                        "iteration.completed"
                                                                        {:turn_id "t"})))))
            (expect (empty? @events))
            (state/subscribe! leader
                              "client-1"
                              (fn [_])
                              0)
            (let [frame (ready-frame leader)]
              (expect (document/valid-json? "gateway" "subscription_ready" frame))
              (expect (= (set children) (set (map #(get % "session_id") (get frame "agents"))))
                      "The frame has each child, the ended one too")
              (expect (= #{leader} (set (map #(get % "parent_id") (get frame "agents"))))))
            (expect (= (set children)
                       (set (map #(get % "session_id") (get (ready-frame running) "agents"))))
                    "A subagent stream gets its team")
            (expect (not (contains? (ready-frame (str (h/store-session! db {:channel :api})))
                                    "agents"))
                    "A session without a team has no rows")
            (expect (.exists (#'journal/watch-file leader)) "Other processes see the watcher")
            (state/unsubscribe! leader "client-1")
            (expect (not (.exists (#'journal/watch-file leader))))))))
  (it "counts the watch marker of another live process and deletes one of a dead process"
      (with-team
        {:statuses ["running"]}
        (fn [{:keys [leader children events]}]
          (let [[child]
                children

                dir
                (#'journal/watch-dir)

                marker!
                (fn [pid]
                  (let [f (.toFile (.resolve dir (str leader "." pid ".json")))]
                    (java.nio.file.Files/createDirectories
                      dir
                      (make-array java.nio.file.attribute.FileAttribute 0))
                    (spit f (json/write-json-str {"schema" 1 "session_id" leader "owner_pid" pid}))
                    (reset! @#'journal/watch-cache {})
                    f))

                dead
                (marker! 2147483646)]

            (state/append-event! child "turn.started" {:turn_id "t"})
            (drain!)
            (expect (empty? @events) "A marker of a dead process does not count")
            (expect (not (.exists dead)))
            (marker! (.pid (.get (.parent (java.lang.ProcessHandle/current)))))
            (state/append-event! child "turn.completed" {:turn_id "t"})
            (drain!)
            (expect (= [child] (event-ids (second (last @events)))) (pr-str @events))))))
  ;; Leader follow-up #9234: a push in the second before a scan saw a new watcher in another
  ;; process was skipped, so a child that then waited for the person kept a stale row there.
  (it
    "pushes the open rows once when a live process starts to watch the leader"
    (with-team
      {:statuses ["running"]}
      (fn [{:keys [leader children events]}]
        (let [[child]
              children

              dir
              (#'journal/watch-dir)]

          (reset! @#'journal/watch-seen #{})
          (state/append-event! child "turn.started" {:turn_id "t"})
          (swap! @#'state/registry assoc-in [child :current-turn] "t")
          (drain!)
          (#'journal/watch-tick!)
          (drain!)
          (expect (empty? @events) "Nobody watches the leader yet")
          (java.nio.file.Files/createDirectories dir
                                                 (make-array java.nio.file.attribute.FileAttribute
                                                             0))
          (spit (.toFile (.resolve dir
                                   (str leader
                                        "."
                                        (.pid (.get (.parent (java.lang.ProcessHandle/current))))
                                        ".json")))
                (json/write-json-str {"schema" 1
                                      "session_id" leader
                                      "owner_pid"
                                      (.pid (.get (.parent (java.lang.ProcessHandle/current))))}))
          (reset! @#'journal/watch-cache {})
          (#'journal/watch-tick!)
          (drain!)
          (expect (= [[child]]
                     (mapv #(mapv (fn [row]
                                    (get row "session_id"))
                                  (get (second %) "agents"))
                           @events))
                  "The new watcher gets the row without another change")
          (reset! @#'journal/watch-cache {})
          (#'journal/watch-tick!)
          (drain!)
          (expect (= 1 (count @events)) "A watcher that stays gets no second push")))))
  ;; Leader follow-up #9243: a child that ended in the second before a new watcher in another
  ;; process stayed running there for ever, because nothing changed it again.
  (it
    "pushes a child that ended just before a live process starts to watch, not an older one"
    (with-team
      {:statuses ["completed" "completed"]}
      (fn [{:keys [leader children events]}]
        (let [[fresh old]
              children

              dir
              (#'journal/watch-dir)

              pid
              (.pid (.get (.parent (java.lang.ProcessHandle/current))))]

          (reset! @#'journal/watch-seen #{})
          (doseq [child children]
            (state/append-event! child "turn.completed" {:turn_id "t"}))
          (drain!)
          (expect (empty? @events) "Nobody watches the leader when the children end")
          ;; The end of `old` is long before the watcher comes; the end of `fresh` is 2 s before.
          (swap! @#'state/team-cache
            (fn [cache]
              (-> cache
                  (assoc-in [:recent fresh] [leader (- (System/currentTimeMillis) 2000)])
                  (assoc-in [:recent old] [leader (- (System/currentTimeMillis) 11000)]))))
          (java.nio.file.Files/createDirectories dir
                                                 (make-array java.nio.file.attribute.FileAttribute
                                                             0))
          (spit (.toFile (.resolve dir (str leader "." pid ".json")))
                (json/write-json-str {"schema" 1 "session_id" leader "owner_pid" pid}))
          (reset! @#'journal/watch-cache {})
          (#'journal/watch-tick!)
          (drain!)
          (expect (= [[fresh]]
                     (mapv #(mapv (fn [row]
                                    (get row "session_id"))
                                  (get (second %) "agents"))
                           @events))
                  "Only the child that ended recently is pushed")
          (expect (= "completed" (get (last-row events fresh) "status"))))))))

;; Council run dependencies: a task with after starts only when its after tasks complete, once.
(defdescribe
  task-dependencies-test
  (it
    "starts a ready dependent once and does not restart a blocked Task"
    (let [db
          (h/store)

          leader
          (str (h/store-session! db {:channel :api}))

          turn
          (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Parent"})

          spawn!
          (fn [status after]
            (str (h/fork-session-at-turn! db
                                          leader
                                          {:through-turn-id turn
                                           :agent {:parent_id leader
                                                   :leader_id leader
                                                   :team_id (str turn)
                                                   :task "Check evidence"
                                                   :status status
                                                   :after after
                                                   :iteration_budget 4
                                                   :spawn_key (str (random-uuid))
                                                   :spawn_fingerprint "f"
                                                   :checkpoint [{:role :user
                                                                 :content "Context"}]}})))

          a1
          (spawn! "running" nil)

          a2
          (spawn! "waiting" [1])

          a3
          (spawn! "waiting" [2])

          delivered
          (atom [])

          status
          #(:status (agents/info db %))

          settle!
          #(#'state/settle-dependents! db leader)

          read-task
          (fn [id] (request :get (str "/v1/sessions/" leader "/tasks/" id) nil {"include_record" "true"}))

          env {:db-info db :session-id leader}
          id (:id (#'state/register-agent-attempt! env (agents/info db a3) nil))]

      (with-redefs-fn {#'lp/db-info (constantly db)
                       #'loop-router/get-router (fn [& _] @test-router)
                       #'state/broadcast-team! (fn [& _])
                       #'state/deliver-task! (fn [_ _ child-id _]
                                               (swap! delivered conj child-id))}
        (fn []
          (expect (= ["a1" "a2" "a3"] (mapv #(:id (agents/info db %)) [a1 a2 a3])))
          (expect (= ["a2"] (:after (agents/info db a3))))
          (settle!)
          (expect (= ["running" "waiting" "waiting"] (mapv status [a1 a2 a3])))
          (expect (empty? @delivered) "A task does not start before its after task completes")
          (ps/db-agent-update! db a1 {:status "completed"})
          (settle!)
          (settle!)
          (expect (= [a2] @delivered) "The task starts once, also after a repeated settle")
          (expect (= ["queued" "waiting"] (mapv status [a2 a3])))
          (ps/db-agent-update! db a2 {:status "failed"})
          (settle!)
          (expect (= "blocked" (status a3)))
          (let [record (get (json/read-json (:body (read-task id))) "record")]
            (expect (= [a3 "a3" "blocked" ["a2"] "dependency_failed"]
                       (conj (mapv #(get record %) ["session_id" "id" "status" "after"])
                             (get-in record ["error" "code"])))))
          (expect (= 404 (:status (read-task "t999"))))
          ;; A terminal Task is not admitted again when its dependency takes a follow-up.
          (ps/db-agent-update! db a2 {:status "queued"})
          (settle!)
          (expect (= "blocked" (status a3)))
          (ps/db-agent-update! db a2 {:status "completed"})
          (settle!)
          (expect (= [a2] @delivered))
          (expect (= "blocked" (status a3)))
          (expect (= "blocked" (get-in (json/read-json (:body (read-task id))) ["record" "status"]))))))))

(defdescribe
  task-id-control-test
  (it
    "takes a task id wherever a child id goes, and blocks the tasks after a cancelled task"
    (with-team
      {:statuses ["running"]}
      (fn [{:keys [db leader children]}]
        (let [[a1]
              children

              turn
              (:team_id (agents/info db a1))

              a2
              (str (h/fork-session-at-turn! db
                                            leader
                                            {:through-turn-id (parse-uuid turn)
                                             :agent {:parent_id leader
                                                     :leader_id leader
                                                     :team_id turn
                                                     :task "Verify"
                                                     :status "waiting"
                                                     :after [1]
                                                     :iteration_budget 4
                                                     :spawn_key (str (random-uuid))
                                                     :spawn_fingerprint "f"
                                                     :checkpoint [{:role :user
                                                                   :content "Context"}]}}))

              env {:db-info db :session-id leader}
              id (:id (#'state/register-agent-attempt! env (agents/info db a1) nil))
              path (str "/v1/sessions/" leader "/tasks/" id)
              foreign (str "/v1/sessions/" a1 "/tasks/" id)]
          (expect (= 404 (:status (request :get foreign nil))))
          (expect (= 404 (:status (request :post (str foreign "/cancel") nil))))
          (let [cancel (request :post (str path "/cancel") nil)]
            (expect (= 200 (:status cancel)))
            (expect (= {"requested" true} (json/read-json (:body cancel)))))
          (task/await! leader id {:timeout-ms 5000})
          (let [status (json/read-json (:body (request :get path nil {"include_record" "true"})))]
            (expect (document/valid-json? "task" "status" status))
            (expect (= [id leader "cancelled" a1]
                       [(get-in status ["task" "id"]) (get-in status ["task" "session_id"])
                        (get-in status ["task" "state"]) (get-in status ["record" "session_id"])])))
          (loop [n 50]
            (when (and (pos? n) (not= "blocked" (:status (agents/info db a2))))
              (Thread/sleep 20)
              (recur (dec n))))
          (expect (= ["cancelled" "blocked"] (mapv #(:status (agents/info db %)) [a1 a2])))
          (expect (= {"requested" false "reason" "already_ended"}
                     (json/read-json (:body (request :post (str path "/cancel") nil)))))))))
  (it "stops the child when the owning worker loses its Task registry"
      (with-team {:statuses ["running" "waiting"]}
        (fn [{:keys [db leader children]}]
          (let [[active waiting] children
                env {:db-info db :session-id leader}
                id (:id (#'state/register-agent-attempt! env (agents/info db active) nil))]
            (expect (= [[:worker_death id]]
                       (mapv (juxt :cancel-reason :id) (task/sweep! leader :worker_death))))
            (loop [n 50]
              (when (and (pos? n) (not= "cancelled" (:status (agents/info db active))))
                (Thread/sleep 20)
                (recur (dec n))))
            (expect (nil? (task/status leader id)))
            (expect (= "cancelled" (:status (agents/info db active))))
            (expect (not= "cancelled" (:status (agents/info db waiting)))))))))

(defdescribe follow-up-file-grant-test
  (it "runs each follow-up in its own scope or the original spawn scope"
      (let [spawn-files {:read_only ["/tmp/stage3-spawn.txt"]}
            follow-up-files {:write ["/tmp/stage3-audit.txt"]}
            granted-files (assoc follow-up-files :read_only ["/tmp/stage3-extra.txt"])]
        (with-team {:statuses ["completed"] :files spawn-files}
          (fn [{:keys [db leader children]}]
            (let [[child] children
                  env {:db-info db :session-id leader :security-policy {}}
                  observed (atom [])
                  reject? (atom false)
                  run! (fn [spec]
                         (let [response (request :post (str "/v1/sessions/" leader "/agents/run")
                                                 (json/write-json-str
                                                   {:tasks [(assoc spec :child child)]}))
                               body (json/read-json (:body response))]
                           (expect (= 200 (:status response)) (pr-str body))
                           (get-in body [0 "task_id"])))]
              (with-redefs [state/live-env (constantly env)
                            state/agent-files (fn [_ _ files] files)
                            state/agent-publish (fn [_ _]
                                                   (swap! observed conj (:files (agents/info db child)))
                                                   {:replies [{:state (if @reject? "unavailable" "delivered")}]})
                            jail/grant-jail! (fn [& _])
                            policy/restrict (fn [& _] {})]
                (expect (= spawn-files (:files (agents/info db child))))
                (let [b (run! {:task "Audit" :files follow-up-files})]
                  (expect (string? b))
                  (#'state/agent-grant env {:session_id child :files (select-keys granted-files [:read_only])})
                  (ps/db-agent-update! db child {:status "completed"})
                  (reset! reject? true)
                  (let [rejected (run! {:task "Cannot publish"})]
                    (expect (= :done (:state (task/await! leader rejected {}))))
                    (expect (= granted-files (:files (agents/info db child)))))
                  (reset! reject? false)
                  (let [c (run! {:task "Use spawn scope"})]
                    (expect (and (string? c) (not= b c)))
                    (expect (= [follow-up-files spawn-files spawn-files] @observed))
                    (expect (= spawn-files (:files (agents/info db child)))))))))))))

(defdescribe orphaned-follow-up-test
  (it "does not replay the original task after the gateway lost the queued follow-up"
      (with-team {:statuses ["waiting"]}
        (fn [{:keys [db leader children]}]
          (let [[child] children]
            (ps/db-agent-update! db child {:resumed_at (System/currentTimeMillis)})
            (#'state/settle-dependents! db leader)
            (expect (= "failed" (:status (agents/info db child)))))))))

;; User request 2026-11-07: a person stops subagents only through the leader. The stop of the
;; leader turn stops its children; a subagent session itself has no stop.
(defdescribe
  subagent-turn-cancel-test
  (it "refuses a turn cancel in a subagent session and keeps the child running"
      (with-team
        {:statuses ["running"]}
        (fn [{:keys [children]}]
          (let [[child]
                children

                token
                (cancellation/cancellation-token)

                registry
                @#'state/registry]

            (swap! registry assoc
              child
              {:current-turn "child-turn"
               :turns {"child-turn" {:status "running" :cancel-token token :idempotency_key "k"}}})
            (let [by-id
                  (request :post (str "/v1/sessions/" child "/turns/child-turn/cancel") nil)

                  current
                  (request :post
                           (str "/v1/sessions/" child "/cancel-current")
                           (json/write-json-str {:idempotency_key "k"}))]

              (expect (= [409 409] (mapv :status [by-id current])))
              (expect (= ["subagent-stop" "subagent-stop"]
                         (mapv #(get-in (json/read-json (:body %)) ["error" "type"])
                               [by-id current])))
              (expect (not (cancellation/cancelled? token)) "The child keeps working")
              (expect (= "running" (:status (agents/info (lp/db-info) child))))))))))

;; User report 2026-11-05: the team block of a turn came after the rest of the transcript. The
;; transcript had no team rows, so each client read them with a second request.
(defdescribe
  transcript-team-test
  (it
    "puts the team rows of a turn into that turn of each transcript read"
    (with-team
      {:statuses ["completed" "running"]}
      (fn [{:keys [db leader children]}]
        (let [status
              (zipmap children ["completed" "running"])

              ;; One spawn batch can share a millisecond. Spawn the children against their id
              ;; order, so that an order by id alone shows the wrong order.
              spawned
              (vec (sort #(compare %2 %1) children))

              _
              (doseq [[i sid] (map-indexed vector spawned)]
                (h/raw-query db
                             {:update :session_agent
                              ;; New task numbers above the stored ones: (parent_id, ordinal) is unique.
                              :set {:created_at 1 :ordinal (+ 10 i)}
                              :where [:= :session_id sid]}))

              quiet
              (str (ps/db-store-session-turn! db
                                              {:parent-session-id leader :user-request "No team"}))

              reads
              [(:turns (state/transcript-page leader {:limit 10 :iteration-limit 8}))
               (:turns (state/transcript-page leader {})) (state/transcript leader)]]

          (doseq [turns
                  reads

                  :let [by-id
                        (into {} (map (juxt #(get % "turn_id") identity)) turns)

                        [team-row]
                        (remove #(= quiet (get % "turn_id")) turns)]]

            (expect (= 2 (count turns)))
            (expect (= spawned (mapv #(get % "session_id") (get team-row "agents"))))
            (expect (= (mapv status spawned) (mapv #(get % "status") (get team-row "agents"))))
            (expect (not (contains? (get by-id quiet) "agents"))
                    "A turn without subagents has no agents key"))
          (expect (every? #(not (contains? % "agents")) (state/transcript (first children)))
                  "A child session shows no team in its own turns"))))))

;; User report 2026-11-19: a turn that pinged its agents with a follow-up task showed no team. The
;; team block stood only in the turn that started the agents.
(defdescribe
  transcript-follow-up-team-test
  (it
    "shows an agent in the turn that started it and in the turn of each follow-up ping"
    (with-team
      {:statuses ["completed"]}
      (fn [{:keys [db leader children]}]
        (let [child
              (first children)

              team
              (get (ps/db-agent-info db child) :team_id)

              ping
              (str (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Ping"}))

              _
              (ps/db-agent-resume! db child 1 (System/currentTimeMillis))

              _
              (Thread/sleep 5)

              quiet
              (str (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Quiet"}))

              by-id
              (into {} (map (juxt #(get % "turn_id") identity)) (state/transcript leader))]

          (expect (= [child] (mapv #(get % "session_id") (get-in by-id [team "agents"]))))
          (expect (= [child] (mapv #(get % "session_id") (get-in by-id [ping "agents"]))))
          (expect (= [team ping] (get-in by-id [ping "agents" 0 "turn_ids"])))
          (expect (not (contains? (get by-id quiet) "agents"))
                  "A turn without a ping has no agents key")
          (expect (= [[team ping]] (mapv :turn_ids (state/agent-rows leader)))
                  "The live team rows name the same turns"))))))

;; User report 2026-11-22: each client joined the work of the agent rows to get the time of a
;; team. The store keeps that time, and the gateway only carries it.
(defdescribe
  team-clock-wire-test
  (it
    "gives the stored clock of a team in the ready frame, in the push of an end and in its turn"
    (with-team
      {:statuses ["running" "running"] :watched? true}
      (fn [{:keys [db leader children events]}]
        (let [[one two]
              children

              {team :team_id start :created_at}
              (ps/db-agent-info db one)

              end!
              (fn [child after-ms]
                (ps/db-agent-update! db
                                     child
                                     {:status "completed"
                                      :finished_at (+ (long start) (long after-ms))})
                (state/append-event! child "turn.completed" {:turn_id "t"})
                (drain!)
                (second (last @events)))

              busy
              {"turn_id" team "worked_ms" 0 "busy_since" start}

              _
              (doseq [child children]
                (ps/db-agent-update! db child {:started_at start}))

              frame
              (ready-frame leader)]

          (expect (document/valid-json? "gateway" "subscription_ready" frame))
          (expect (= [[start nil] [start nil]]
                     (mapv (juxt #(get % "busy_since") #(get % "started_at")) (get frame "agents")))
                  "An agent row gives the start of the work that runs now, as its team does")
          (expect (= [busy] (get frame "team_clocks")))
          (expect (= [busy] (get (ready-frame one) "team_clocks"))
                  "A subagent stream gets the clock of its team")
          (doseq [child children]
            (state/append-event! child "turn.started" {:turn_id "t"}))
          (drain!)
          (expect (= [busy] (get (end! one 4000) "team_clocks"))
                  "The team works while one of its agents works")
          (let [event
                (end! two 9000)

                done
                {"turn_id" team "worked_ms" 9000}]

            (expect (document/valid-json?
                      "gateway"
                      "team_update"
                      (select-keys event ["team" "agents" "changes" "team_clocks" "child_id"])))
            (expect (= [done] (get event "team_clocks"))
                    "Two agents that worked at the same time count once")
            (expect (= done
                       (some #(when (= team (get % "turn_id")) (get % "team_clock"))
                             (state/transcript leader)))))))))
  ;; Cross-check 2026-11-22: the delete of a working child removed its stored clock, and the open
  ;; stream of the leader got nothing. The row and its clock ran on until the next connect.
  (it
    "tells the leader that a deleted child is gone and stops the clock of its team"
    (with-team
      {:statuses ["queued" "queued"] :watched? true}
      (fn [{:keys [db leader children events]}]
        (let [[working waiting]
              children

              team
              (:team_id (ps/db-agent-info db working))]

          (expect (ps/db-agent-claim-iteration! db working))
          (expect (some #(get % "busy_since") (get (ready-frame leader) "team_clocks")))
          (with-redefs-fn {#'state/teardown-session-async! (constantly nil)}
            #(state/close-session! working))
          (drain!)
          (let [event (second (last @events))]
            (expect (document/valid-json? "gateway"
                                          "team_update"
                                          (select-keys event
                                                       ["team" "agents" "removed" "team_clocks"])))
            (expect (= [working] (get event "removed")))
            (expect (= {"active" 1 "total" 1} (get event "team")))
            (expect
              (= [{"turn_id" team "worked_ms" 0}] (get event "team_clocks"))
              "Only a queued agent is left, so the clock of the team has no time and does not run")
            (expect (= [waiting]
                       (mapv #(get % "session_id") (get (ready-frame leader) "agents")))))))))
  ;; Cross-check 2026-11-22: an open subagent session kept the rows and the clock of its team from
  ;; the moment it opened. Each push went to the stream of the leader only.
  (it
    "sends each change of a team to the open stream of each subagent of that team"
    (with-team
      {:statuses ["running" "queued"]}
      (fn [{:keys [db children events]}]
        (let [[working waiting]
              children

              {team :team_id start :created_at}
              (ps/db-agent-info db working)

              to-waiting
              (fn []
                (keep (fn [[sid event]]
                        (when (= waiting (str sid)) event))
                      @events))]

          (ps/db-agent-update! db working {:started_at start})
          (state/subscribe! waiting
                            "client-1"
                            (fn [_])
                            0)
          (drain!)
          (ps/db-agent-update! db working {:status "completed" :finished_at (+ (long start) 4000)})
          (state/append-event! working "turn.completed" {:turn_id "t"})
          (drain!)
          (let [event (last (to-waiting))]
            (expect (document/valid-json? "gateway"
                                          "team_update"
                                          (select-keys event
                                                       ["team" "agents" "changes" "team_clocks"
                                                        "removed" "child_id"])))
            (expect (= [working] (mapv #(get % "session_id") (get event "agents"))))
            (expect (= [{"turn_id" team "worked_ms" 4000}] (get event "team_clocks"))
                    "The clock of the team stops at the subagent too")
            (expect (= {"active" 0 "total" 0} (get event "team"))
                    "The summary is the team of the subagent itself, not of its leader"))
          (with-redefs-fn {#'state/teardown-session-async! (constantly nil)}
            #(state/close-session! working))
          (drain!)
          (expect (= [working] (get (last (to-waiting)) "removed")))
          (state/unsubscribe! waiting "client-1"))))))

(defdescribe leader-stop-admission-test
  (it "orders the leader stop mark and the child follow-up write"
      (with-team {:statuses ["cancelled"]}
        (fn [{:keys [db leader children]}]
          (let [[child] children
                registry @#'state/registry
                stop-thread (promise)
                stop-marked (promise)
                stop-result (promise)
                resume! ps/db-agent-resume!
                mark! @#'state/update-existing-session!
                agent-lock @#'state/agent-lock]
            (swap! registry assoc leader
                   {:turns {"leader-turn" {:status "running"
                                            :cancel-token (cancellation/cancellation-token)}}})
            (with-redefs-fn
              {#'council/enabled? (constantly true)
               #'state/council-wake-eligible? (constantly true)
               #'state/entry-wakes? (constantly true)
               #'state/rate-limit-hold-ms (constantly nil)
               #'state/register-agent-attempt! (fn [& _])
               #'agents/settle-task! (fn [& _])
               #'state/submit-turn! (fn [& _] {:status "queued"})
               #'state/update-existing-session!
               (fn [sid f]
                 (let [[_ after :as change] (mark! sid f)]
                   (when (some #(get-in % [:turns "leader-turn" :cancelling_at]) (vals after))
                     (deliver stop-marked true))
                   change))
               #'state/start-cancel-terminal-backstop! (fn [& _])
               #'state/drop-cancelled-backlog! (fn [& _])
               #'ps/db-agent-resume!
               (fn [db sid turns now]
                 (future
                   (deliver stop-thread (Thread/currentThread))
                   (deliver stop-result (state/cancel-turn! leader "leader-turn")))
                 (let [^Thread stopper (deref stop-thread 3000 nil)
                       mx (ManagementFactory/getThreadMXBean)
                       deadline (+ (System/nanoTime) 3000000000)]
                   (loop []
                     (let [lock (some-> (.getThreadInfo mx (.getId stopper)) .getLockInfo)]
                       (when-not (or (realized? stop-marked)
                                     (and lock (= (System/identityHashCode agent-lock)
                                                  (.getIdentityHashCode lock))))
                         (when (> (System/nanoTime) deadline)
                           (throw (ex-info "Stop did not reach admission" {})))
                         (Thread/yield)
                         (recur))))
                   (let [row (resume! db sid turns now)]
                     (expect (not (and (= "queued" (:status row)) (realized? stop-marked))))
                     row)))}
              (fn []
                (expect (= {:status "queued"}
                           (state/council-wake! db child {:entry_id 1 :author_session_id leader})))
                (expect (= {:status "cancelling"} (deref stop-result 3000 nil))))))))))
