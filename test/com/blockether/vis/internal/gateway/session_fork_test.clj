(ns com.blockether.vis.internal.gateway.session-fork-test
  "Gateway-owned session forking: the wire twin of the TUI's fork / fork-at-turn.

   The companion's slide offers both, so both must be answerable from the daemon
   without a terminal: fork the whole session, or fork THROUGH one turn."
  (:require [com.blockether.vis.internal.gateway.replay-helpers :as replay]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [charred.api :as json]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.persistance.sqlite.core :as ps]
            [com.blockether.vis.internal.activity.event :as activity-event]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gateway-view]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.env :as python-env]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [com.blockether.vis.test-temp :as test-temp]
            [next.jdbc :as jdbc]))

;; Each published event payload must match its payload schema (#487).
(set-ns-context! [(around-each [f] (event-check/checked f))])

(defn- temp-dir
  [prefix]
  (.getCanonicalPath (test-temp/temp-dir prefix)))

(defn- seeded-session!
  "A session pinned to a trunk workspace, carrying `requests` as turns in order.
   Returns `{:sid :turn-ids}`."
  [store requests]
  (let [root
        (temp-dir "vis-gateway-fork")

        trunk
        (ps/db-workspace-insert! store {:repo-id "fork-repo" :root root :state :active})

        sid
        (str (random-uuid))

        state-id
        (str (random-uuid))

        ds
        (:datasource store)]

    (spit (io/file root "seed.txt") "seed")
    (jdbc/execute! ds
                   ["INSERT INTO session_soul (id, channel, created_at) VALUES (?,?,?)" sid "api"
                    1])
    (jdbc/execute!
      ds
      ["INSERT INTO session_state (id, session_soul_id, workspace_id, version, title, created_at) VALUES (?,?,?,?,?,?)"
       state-id sid (:id trunk) 0 "Trunk talk" 1])
    {:sid sid
     :turn-ids (mapv (fn [request]
                       (str (ps/db-store-session-turn!
                              store
                              {:parent-session-id sid :user-request request :status :success})))
                     requests)}))

(defn- store-completed-activity!
  [store sid tid]
  (let [aid (str (random-uuid))
        ctx (activity-event/context)
        inv (activity-event/invocation ctx nil)
        details {:operation :read-record :presenter :generic
                 :activity {:headline "Read record" :show-start true}}]
    (ps/db-activity-apply! store sid aid (activity-event/start-event ctx inv details))
    (ps/db-activity-apply!
      store sid aid (activity-event/terminal-event ctx inv (assoc details
                                                            :outcome :succeeded
                                                            :started-at-ms (System/currentTimeMillis))))
    (ps/db-store-iteration!
      store {:session-turn-id tid :code "pass"
             :forms [{:tag :observation :src "pass" :stdout "done"
                      :activity {:history {:id aid}}}]})
    aid))

(defdescribe
  fork-during-open-views-test
  (it "keeps the source's open views and running state out of the fork"
      (let [store (ps/db-open! :memory)
            home (temp-dir "vis-fork-open-views")
            fleet (atom [])
            wire-state ["status" "live" "current_turn_id" "is_awaiting_input"]]
        (try
          (with-redefs [lp/db-info (constantly store)
                        paths/vis-home (constantly home)
                        state/fleet-sinks (atom {"fork-test" #(swap! fleet conj %)})]
            (gateway-view/install!)
            (let [{:keys [sid]} (seeded-session! store [])
                  tid (str (ps/db-store-session-turn!
                             store {:parent-session-id sid :user-request "Inspect" :status :running}))
                  aid (store-completed-activity! store sid tid)
                  rid (str (random-uuid))]
              (state/append-event! sid "turn.started" {:turn_id tid :request "Inspect"})
              (let [live-id (:id (view/open-live! {:session-id sid :placement :inline :title "Work"
                                                  :nodes [{:id "status" :type "status"
                                                           :text "Working" :tone "running"}]}))
                    answer (future (view/request! {:id rid :session-id sid :title "Continue?"
                                                   :nodes [{:id "confirm" :type "checkbox"
                                                            :label "Confirm"}]
                                                   :timeout-ms 20000}))]
                (try
                  (expect (loop [left 1000]
                            (cond (some #(= rid (get-in % ["view" "id"]))
                                      (replay/events-since sid 0)) true
                                  (zero? left) false
                                  :else (do (Thread/sleep 10) (recur (dec left))))))
                  (expect (= ["running" true tid true] (mapv (state/soul sid) wire-state)))
                  (expect (= [rid] (mapv :id (gateway-view/input-views sid))))
                  (expect (= [live-id] (mapv :id (gateway-view/live-views sid :inline))))
                  (let [soul (state/fork-session! sid nil)
                        fid (get soul "id")
                        sub (str (random-uuid))
                        frames (atom [])
                        replay (state/subscribe! fid sub #(swap! frames conj %) 0)]
                    (try
                      (doseq [row [soul (state/soul fid)]]
                        (expect (= ["idle" false nil false] (mapv row wire-state))))
                      (expect (empty? (gateway-view/input-views fid)))
                      (expect (empty? (gateway-view/live-views fid)))
                      (expect (empty? replay))
                      (let [turn (last (state/transcript fid))
                            fork-aid (get-in turn ["iterations" 0 "forms" 0 "activity" "history" "id"])]
                        (expect (= "interrupted" (get turn "status")))
                        (expect (= ["turn_forked"] (mapv #(get % "code") (get turn "content"))))
                        (expect (string? fork-aid))
                        (expect (not= aid fork-aid))
                        (expect (= ["succeeded"]
                                   (mapv :state (:rows (ps/db-activity-page store fid fork-aid {}))))))
                      (let [created (filterv #(= ["session.created" fid]
                                                 [(get % "type") (get % "session_id")]) @fleet)]
                        (expect (= 1 (count created)))
                        (expect (empty? (select-keys (first created) wire-state))))
                      (expect (= [rid] (mapv :id (gateway-view/input-views sid))))
                      (expect (= [live-id] (mapv :id (gateway-view/live-views sid :inline))))
                      (view/cancel! rid "Test complete")
                      (expect (not= ::timeout (deref answer 2000 ::timeout)))
                      (view/close-live! live-id)
                      (expect (empty? @frames))
                      (expect (empty? (replay/events-since fid 0)))
                      (finally (state/unsubscribe! fid sub))))
                  (finally
                    (view/cancel! rid "Test cleanup")
                    (deref answer 2000 ::timeout)
                    (view/close-live! live-id))))))
          (finally (ps/db-close! store))))))

(defdescribe
  gateway-session-fork-test
  (it "lists lean fork points and forks through the picked turn into a new session"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid turn-ids]} (seeded-session! store
                                                           ["first ask" "second ask" "third ask"])]
               (with-redefs [lp/db-info (constantly store)]
                 (let [points (state/fork-points sid)]
                   (expect (= turn-ids (mapv #(get % "turn_id") points)))
                   (expect (= ["first ask" "second ask" "third ask"]
                              (mapv #(get % "request") points))))
                 ;; Fork AT the second turn: the fork keeps two turns, the source keeps three.
                 (let [forked (state/fork-session! sid (second turn-ids))
                       fork-id (get forked "id")]

                   (expect (string? fork-id))
                   (expect (not= sid fork-id))
                   (expect (= ["first ask" "second ask"]
                              (mapv :user-request (ps/db-list-session-turns store fork-id))))
                   (expect (= 3 (count (ps/db-list-session-turns store sid)))))
                 ;; A plain fork (no turn named) copies the session THROUGH its last turn.
                 (let [whole (state/fork-session! sid nil)]
                   (expect (= 3 (count (ps/db-list-session-turns store (get whole "id"))))))
                 ;; A turn from another session is refused rather than silently forking everything.
                 (expect (= :session/unknown-turn
                            (try (state/fork-session! sid (str (random-uuid)))
                                 nil
                                 (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
             (finally (ps/db-close! store)))))
  ;; Regression (session 80230818): a fork through an earlier turn missed the source's
  ;; provider prefix cache, because it kept no prefix checkpoint.
  (it
    "keeps the source's prefix checkpoint cut to the last copied turn"
    (let [store (ps/db-open! :memory)]
      (try
        (let [{:keys [sid turn-ids]} (seeded-session! store ["first ask" "second ask" "third ask"])
              opening (fn [turn]
                        (first (prompt/assemble-initial-messages
                                 {:initial-user-content (str "ask " turn)
                                  :turn-context (str "session[\"turn\"] = " turn)})))
              request [{:role "system" :content "system"} (opening 1)
                       {:role "assistant" :content "answer 1"} (opening 2)
                       {:role "assistant" :content "answer 2"} (opening 3)]]

          (ps/db-set-session-prompt-cache-state!
            store
            (ps/db-latest-session-state-id store sid)
            {:route ["anthropic" "claude-test"]
             :entry {:messages request
                     :weights (vec (repeat (count request) 1))
                     :input-tokens 600
                     :at-ms 1
                     :completed-turn {:turn-position 3
                                      :stable-message-count 1
                                      :assistant-message {:role "assistant" :content "answer 3"}}}
             :standing-ctx {:block "<context/>" :baseline {"turn" 3}}})
          (with-redefs [lp/db-info (constantly store)]
            (let [fork-id (get (state/fork-session! sid (second turn-ids)) "id")
                  entry (:entry (ps/db-get-session-prompt-cache-state
                                  store
                                  (ps/db-latest-session-state-id store fork-id)))]

              (expect (= (subvec request 0 4) (:messages entry)))
              (expect (= {:role "assistant" :content "answer 2"}
                         (get-in entry [:completed-turn :assistant-message])))
              (expect (= 2 (get-in entry [:completed-turn :turn-position]))))
            (let [whole (get (state/fork-session! sid nil) "id")
                  checkpoint (fn [id]
                               (ps/db-get-session-prompt-cache-state
                                 store
                                 (ps/db-latest-session-state-id store id)))]

              (expect (= (checkpoint sid) (checkpoint whole))))))
        (finally (ps/db-close! store)))))
  (it
    "lists the start of each prose answer with its fork point"
    (let [store (ps/db-open! :memory)]
      (try
        (let [{:keys [sid]} (seeded-session! store [])
              answered!
              (fn [request content]
                (let [tid (ps/db-store-session-turn!
                            store
                            {:parent-session-id sid :user-request request :status :running})]
                  (ps/db-update-session-turn! store tid {:content content :status :success})))]

          (answered! "short" [{"id" "p" "type" "prose" "markdown" "**Done.**"}])
          (answered! "code only" [{"id" "c" "type" "code" "text" "(+ 1 2)"}])
          (answered! "long" [{"id" "p" "type" "prose" "markdown" (apply str (repeat 500 "a"))}])
          ;; User report (paraphrased): the C-x s pane showed `**The old key i…` raw.
          ;; The cut must close the span that it leaves open.
          (answered! "cut strong"
                     [{"id" "p"
                       "type" "prose"
                       "markdown" (str (apply str (repeat 390 "a")) " **The old key is gone.**")}])
          (answered! "cut code"
                     [{"id" "p"
                       "type" "prose"
                       "markdown" (str "`x` and **y**\n\n"
                                       (apply str (repeat 380 "b"))
                                       " `some/long/path.clj`")}])
          (answered! "cut fence"
                     [{"id" "p"
                       "type" "prose"
                       "markdown" (str "Run:\n\n```\n" (apply str (repeat 450 "c")) "\n```")}])
          (with-redefs [lp/db-info (constantly store)]
            (let [points (state/fork-points sid)]
              (expect (= "**Done.**" (get-in points [0 "answer"])))
              ;; Code is not an answer that a person reads in a list.
              (expect (not (contains? (points 1) "answer")))
              (expect (= 400 (count (get-in points [2 "answer"]))))
              (expect (= "…" (str (last (get-in points [2 "answer"])))))
              (expect (str/ends-with? (get-in points [3 "answer"]) "…**"))
              (expect (= 2 (count (re-seq #"\*\*" (get-in points [3 "answer"])))))
              (expect (str/ends-with? (get-in points [4 "answer"]) "…`"))
              ;; A cut inside a fence renders as an open code block, so it stays as cut.
              (expect (str/ends-with? (get-in points [5 "answer"]) "c…")))))
        (finally (ps/db-close! store)))))
  ;; Regression, user report in this Vis session: a fork of the session or at a turn
  ;; started with an empty sandbox. It lost the helpers and variables of the source.
  (it "gives the fork the sandbox state of the source at the picked turn"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid turn-ids]} (seeded-session! store ["first ask" "second ask"])
                   defs (fn [id slot]
                          (let [dir (io/file (str (paths/sandbox-defs-file id) ".snapshot"))
                                catalog (json/read-json (slurp (io/file dir "catalog.json")))
                                rev (get-in catalog slot)]
                            (slurp (io/file dir "revisions" rev "helpers.py"))))]

               ;; Turn 1 left `helper` at 1, turn 2 changed it to 2. A later block wrote
               ;; 3 to the live snapshot, after the fork point.
               (let [stage! (fn [n]
                              (let [code (str "def helper():\n    return " n "\n")]
                                (get (checkpoint/stage! sid nil python-env/snapshot-format "helpers.py"
                                                        1024 (.getBytes code "UTF-8") (constantly {}))
                                     "revision")))
                     turns (zipmap (map str turn-ids) (map stage! [1 2]))]
                 (checkpoint/write-catalog! sid (assoc (checkpoint/read-catalog sid)
                                                  "turns" turns "live" (stage! 3))))
               (with-redefs [lp/db-info (constantly store)]
                 (let [at-first (get (state/fork-session! sid (first turn-ids)) "id")
                       whole (get (state/fork-session! sid nil) "id")
                       first-copy (str (:id (first (ps/db-list-session-turns store whole))))]

                   (expect (= "def helper():\n    return 1\n" (defs at-first ["live"])))
                   (expect (= "def helper():\n    return 2\n" (defs whole ["live"])))
                   ;; The fork keeps the turn state under its own turn id, so a fork of
                   ;; the fork works too.
                   (expect (= "def helper():\n    return 1\n"
                              (defs whole ["turns" first-copy])))
                   (doseq [id [sid at-first whole]]
                     (checkpoint/delete-session-state! id)))))
             (finally (ps/db-close! store)))))
  (it "gives each fork point the wire status of its turn"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid]} (seeded-session! store [])]
               (doseq [status [:success :running :cancelled :error]]
                 (ps/db-store-session-turn!
                   store
                   {:parent-session-id sid :user-request (name status) :status status}))
               (with-redefs [lp/db-info (constantly store)]
                 (expect (= ["completed" "streaming" "cancelled" "failed"]
                            (mapv #(get % "status") (state/fork-points sid))))))
             (finally (ps/db-close! store)))))
  ;; Regression, user report in this Vis session: a fork of a LIVE session looked live
  ;; in the TUI and the web, because the copied turn kept its running status.
  (it "settles a copied running turn so the fork of a live session is idle"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid]} (seeded-session! store ["first ask"])]
               (ps/db-store-session-turn!
                 store
                 {:parent-session-id sid :user-request "still running" :status :running})
               (with-redefs [lp/db-info (constantly store)]
                 (let [forked (state/fork-session! sid nil)
                       fork-id (get forked "id")]

                   (expect (false? (get forked "live")))
                   (expect (= "idle" (get forked "status")))
                   ;; The web and the TUI read a running turn from these statuses.
                   (expect (= ["completed" "cancelled"]
                              (mapv #(get % "status") (state/fork-points fork-id))))
                   ;; The web outline names the fork from this flag, not a cancel.
                   (expect (= [nil true] (mapv #(get % "is_forked") (state/fork-points fork-id))))
                   ;; The TUI history shows a cancel notice only from the prior outcome.
                   (expect (= "cancelled" (get (last (state/transcript fork-id)) "prior_outcome")))
                   ;; The web fixture of this turn has the same transcript status.
                   (expect (= "interrupted" (get (last (state/transcript fork-id)) "status")))
                   ;; Regression, user report in this Vis session: the settled copy said
                   ;; "Cancelled by user." Its notice names the fork, which the TUI and the
                   ;; web show instead of a cancel notice.
                   (expect
                     (= [{"type" "notice" "code" "turn_forked" "message" "Forked from this point."}]
                        (mapv #(dissoc % "id") (get (last (state/transcript fork-id)) "content"))))
                   ;; The source turn keeps running.
                   (expect (= ["completed" "streaming"]
                              (mapv #(get % "status") (state/fork-points sid)))))))
             (finally (ps/db-close! store)))))
  (it "keeps ordinary forks in the source session group"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid turn-ids]} (seeded-session! store ["first ask" "second ask"])
                   project (ps/db-create-project! store {:name "Fork project"})
                   group (ps/db-create-session-group! store (:id project) {:name "Fork group"})]

               (ps/db-set-session-group! store sid (:id group))
               (with-redefs [lp/db-info (constantly store)]
                 (doseq [through [(first turn-ids) nil]]
                   (let [forked (state/fork-session! sid through)
                         fork-id (get forked "id")
                         saved (ps/db-get-session store fork-id)]

                     (expect (= (str (:id group)) (str (:group-id saved))))
                     (expect (= (str (:id project)) (str (:project-id saved))))
                     (expect (= (str (:id group)) (get forked "group_id")))
                     (expect (= (str (:id project)) (get forked "project_id"))))))
               (expect (= 3 (count (ps/db-session-group-session-ids store (:id group))))))
             (finally (ps/db-close! store)))))
  (it "keeps forks of an ungrouped project session in its project and Council group"
      ;; Regression for #350: a fork lost the project, so Council refused to ping it.
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid]} (seeded-session! store ["first ask"])
                   project (ps/db-create-project! store {:name "Fork project"})]

               (ps/db-set-session-project! store sid (:id project))
               (with-redefs [lp/db-info (constantly store)]
                 (let [fork-id (get (state/fork-session! sid nil) "id")
                       saved (ps/db-get-session store fork-id)]

                   (expect (= (str (:id project)) (str (:project-id saved))))
                   (expect (nil? (:group-id saved)))
                   (expect (= (council/default-group store sid)
                              (council/default-group store fork-id))))))
             (finally (ps/db-close! store)))))
  ;; Regression, user report in this Vis session: a fork reached its session group in
  ;; the sidebar only at the next list poll, because no fleet frame announced it.
  (it
    "announces the fork to fleet watchers after it joins the source group"
    (let [store
          (ps/db-open! :memory)

          frames
          (atom [])]

      (try (let [{:keys [sid]}
                 (seeded-session! store ["first ask"])

                 project
                 (ps/db-create-project! store {:name "Fork project"})

                 group
                 (ps/db-create-session-group! store (:id project) {:name "Fork group"})]

             (ps/db-set-session-group! store sid (:id group))
             (with-redefs [lp/db-info
                           (constantly store)

                           state/fleet-sinks
                           (atom {"watch" (fn [frame]
                                            (swap! frames conj
                                              [(get frame "type") (get frame "session_id")
                                               (some-> (ps/db-get-session store
                                                                          (get frame "session_id"))
                                                       :group-id
                                                       str) (get frame "project_id")
                                               (get frame "group_id")]))})]

               (let [fork-id (get (state/fork-session! sid nil) "id")]
                 ;; The frame names the project and the group, so a list reads only them.
                 ;; An earlier test can still broadcast another session's status here.
                 (expect (= [["session.created" fork-id (str (:id group)) (str (:id project))
                              (str (:id group))]]
                            (filterv #(= fork-id (second %)) @frames))))))
           (finally (ps/db-close! store))))))

;; Regression, user report in this Vis session: turn states grew with each turn of a
;; long session, an archived session kept them, and `vis session delete` kept the whole
;; sandbox state of the session.
(defn- turn-states!
  "Write a live state and one turn state for each id in `turn-ids` for session `sid`."
  [sid turn-ids]
  (doseq [tid turn-ids]
    (paths/spit-private! (io/file (paths/sandbox-turns-dir sid) (str tid ".py")) "X = 1\n"))
  (paths/spit-private! (io/file (paths/sandbox-defs-file sid)) "X = 1\n"))

(defn- turn-state-names [sid] (set (.list (io/file (paths/sandbox-turns-dir sid)))))

(defdescribe
  session-sandbox-housekeeping-test
  (it "drops the turn states of an archived session or group and keeps its live state"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid turn-ids]} (seeded-session! store ["first ask" "second ask"])
                   grouped (:sid (seeded-session! store ["grouped ask"]))
                   grouped-turns (mapv (comp str :id) (ps/db-list-session-turns store grouped))
                   project (ps/db-create-project! store {:name "Housekeeping"})
                   group (ps/db-create-session-group! store (:id project) {:name "Old work"})]

               (ps/db-set-session-group! store grouped (:id group))
               (turn-states! sid turn-ids)
               (turn-states! grouped grouped-turns)
               (with-redefs [lp/db-info (constantly store)]
                 (state/set-archived! sid true)
                 (state/update-session-group! (:id group) {:archived? true}))
               (doseq [id [sid grouped]]
                 (expect (not (.exists (io/file (paths/sandbox-turns-dir id)))))
                 (expect (.isFile (io/file (paths/sandbox-defs-file id))))
                 (checkpoint/delete-session-state! id)))
             (finally (ps/db-close! store)))))
  (it "prunes old turn states and those of archived sessions at gateway start"
      (let [store (ps/db-open! :memory)]
        (try (let [{long-sid :sid long-turns :turn-ids} (seeded-session! store
                                                                         ["one" "two" "three"])
                   {archived :sid archived-turns :turn-ids} (seeded-session! store ["old"])
                   unknown (str (random-uuid))]

               (turn-states! long-sid long-turns)
               (turn-states! archived archived-turns)
               (turn-states! unknown ["t1"])
               (ps/db-set-session-archived! store archived true)
               (with-redefs [lp/db-info (constantly store)
                             python-env/turn-states-kept 1]

                 (state/sweep-turn-states!))
               ;; The newest turn is the window; the turn before it carries the state.
               (expect (= #{(str (nth long-turns 1) ".py") (str (nth long-turns 2) ".py")}
                          (turn-state-names long-sid)))
               (expect (not (.exists (io/file (paths/sandbox-turns-dir archived)))))
               ;; A session with no row can belong to another database: doctor reports it.
               (expect (= #{"t1.py"} (turn-state-names unknown)))
               (doseq [id [long-sid archived unknown]]
                 (checkpoint/delete-session-state! id)))
             (finally (ps/db-close! store)))))
  (it "deletes the whole sandbox state of a session that `vis session delete` deletes"
      (let [store (ps/db-open! :memory)]
        (try (let [{:keys [sid turn-ids]} (seeded-session! store ["first ask"])]
               (turn-states! sid turn-ids)
               (paths/spit-private! (io/file (paths/sandbox-spill-dir sid) "index.json") "{}")
               (with-redefs [lp/db-info (constantly store)]
                 (lp/delete! sid))
               (expect (not-any? #(.exists (io/file %))
                                 [(paths/sandbox-defs-file sid) (paths/sandbox-spill-dir sid)
                                  (paths/sandbox-turns-dir sid)])))
             (finally (ps/db-close! store))))))

(defdescribe sweep-during-turn-admission-test
  (it "refuses a fork at a checkpoint that falls out of the window while the sweep waits"
      (let [dir (temp-dir "vis-sweep-turn-admission")
            store (ps/db-open! (str dir "/db"))
            started (promise)]
        (try
          (with-redefs [lp/db-info (constantly store)
                        paths/sandbox-defs-dir (constantly (str dir "/sandbox"))
                        python-env/turn-states-kept 1]
            (let [{:keys [sid turn-ids]} (seeded-session! store ["one" "two"])
                  lock (checkpoint/defs-lock sid)]
              (turn-states! sid turn-ids)
              (let [sweep (checkpoint/with-defs-lock sid
                            (let [job (future
                                        (deliver started (Thread/currentThread))
                                        (state/sweep-turn-states!))
                                  thread (deref started 5000 nil)]
                              (expect (some? thread))
                              (loop [n 500]
                                (when (and (pos? n) (not (.hasQueuedThread lock thread)))
                                  (Thread/sleep 10)
                                  (recur (dec n))))
                              (expect (.hasQueuedThread lock thread))
                              (ps/db-store-session-turn!
                                store {:parent-session-id sid :user-request "three" :status :running})
                              job))]
                (expect (not= ::timeout (deref sweep 5000 ::timeout))))
              (expect (= :checkpoint-pruned
                         (try (state/fork-session! sid (first turn-ids))
                              (catch clojure.lang.ExceptionInfo ex
                                (-> ex ex-cause ex-data :snapshot-error)))))))
          (finally (ps/db-close! store))))))

(defdescribe fork-snapshot-publication-test
  (it "rolls back the workspace and fork when the before-commit callback fails"
      (let [store (ps/db-open! (str (temp-dir "vis-fork-hook") "/db"))
            workspace-id (volatile! nil)
            observed (volatile! nil)
            failure (ex-info "Injected before-commit failure" {})]
        (try
          (let [{:keys [sid turn-ids]} (seeded-session! store ["first"])
                result (try
                         (ps/db-fork-session-at-turn!
                           store sid
                           {:through-turn-id (first turn-ids)
                            :create-workspace-id!
                            (fn [tx]
                              (vreset! workspace-id
                                       (:id (ps/db-workspace-insert!
                                              tx {:repo-id "fork-hook" :root (temp-dir "vis-fork-hook-root")
                                                  :state :active}))))
                            :before-commit!
                            (fn [tx fork-id remap whole?]
                              (vreset! observed {:id fork-id :pairs remap :whole? whole?
                                                 :turns (mapv (comp str :id)
                                                              (ps/db-list-session-turns tx fork-id))})
                              (throw failure))})
                         (catch Exception e e))
                {:keys [id pairs whole? turns]} @observed]
            (expect (identical? failure result))
            (expect (some? id))
            (expect (= (mapv vector turn-ids turns) pairs))
            (expect whole?)
            (expect (nil? (ps/db-get-session store id)))
            (expect (some? @workspace-id))
            (expect (nil? (ps/db-workspace-get store @workspace-id))))
          (finally (ps/db-close! store)))))

  (it "does not expose a fork until its snapshot copy is complete"
      (let [dir (temp-dir "vis-fork-publication")
            store (ps/db-open! (str dir "/db"))
            ready (promise)
            resume (promise)
            copy! python-env/fork-session-defs!]
        (try
          (with-redefs [lp/db-info (constantly store)
                        paths/sandbox-defs-dir (constantly (str dir "/sandbox"))
                        python-env/fork-session-defs!
                        (fn [sid fork-id ids whole?]
                          (deliver ready fork-id)
                          (when-not (deref resume 5000 nil)
                            (throw (ex-info "Test did not release copy" {})))
                          (copy! sid fork-id ids whole?))]
            (let [{:keys [sid]} (seeded-session! store ["first"])
                  result (future (state/fork-session! sid nil))]
              (try
                (let [fork-id (deref ready 5000 nil)]
                  (expect (some? fork-id))
                  (expect (nil? (ps/db-get-session store fork-id))))
                (finally (deliver resume true) (deref result 5000 nil)))
              (expect (some? (ps/db-get-session store @ready)))))
          (finally (ps/db-close! store)))))

  (it "rolls back the destination row when snapshot copy fails"
      (let [dir (temp-dir "vis-fork-rollback")
            store (ps/db-open! (str dir "/db"))
            pending (promise)]
        (try
          (with-redefs [lp/db-info (constantly store)
                        paths/sandbox-defs-dir (constantly (str dir "/sandbox"))
                        python-env/fork-session-defs!
                        (fn [_ fork-id _ _]
                          (deliver pending fork-id)
                          (throw (java.io.IOException. "Injected copy failure")))]
            (let [{:keys [sid]} (seeded-session! store ["first"])]
              (try (state/fork-session! sid nil) (catch Exception _ nil))
              (let [fork-id (deref pending 1000 nil)]
                (expect (some? fork-id))
                (expect (nil? (ps/db-get-session store fork-id))))))
          (finally (ps/db-close! store))))))
