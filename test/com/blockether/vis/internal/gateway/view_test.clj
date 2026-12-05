(ns com.blockether.vis.internal.gateway.view-test
  "An extension blocked on a typed human-input request must reach the COMPANION
   APP, not only the TUI.

   These tests pin the whole app path: the request defaults to both surfaces,
   it names its session, the gateway bridge turns it into `view.open`
   / `view.close` session events, the REST endpoints the phone actually
   calls answer it, the push tap alerts a phone that a run is parked, and the
   JSON fixture the companion's own suite parses is the engine's own projection.

   The matching TUI half — one request driving the terminal dialog and this
   bridge at the same time — is the standalone app suite under `apps/vis-tui/test`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.worker-package-test :as worker-package]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.fixture-answers :as fixture]
            [com.blockether.vis.internal.gateway.client :as client]
            [com.blockether.vis.internal.gateway.push :as push]
            [com.blockether.vis.internal.gateway.server.turns :as turns-api]
            [com.blockether.vis.internal.gateway.server.views :as views-api]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gw-hi]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.view.core :as hi]
            [com.blockether.vis.internal.view.materializer :as live]
            [com.blockether.vis.internal.view.sink :as sink]
            [com.blockether.vis.contract.view :as hi-spec]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [reitit.ring :as ring]
            [ring.adapter.jetty9 :as jetty]
            [ring.core.protocols :as ring-protocols])
  (:import [java.net URLEncoder]
           [org.eclipse.jetty.server Server ServerConnector]))

;; Each published event payload must match its payload schema (#487).
(set-ns-context! [(around-each [f] (event-check/checked f))])

(defn- spec
  [& {:as overrides}]
  (merge
    {:title "Deploy?" :nodes [{:id "confirm" :type "checkbox" :label "Confirm"}] :timeout-ms 4000}
    overrides))

(defn- await-true
  "Poll `pred` for up to ten seconds. Requests settle on another thread, and the
   first `view.open` of a cold JVM also opens the shared store for its origin."
  [pred]
  (loop [attempts 2000]
    (cond (pred) true
          (zero? attempts) false
          :else (do (Thread/sleep 5) (recur (dec attempts))))))

(defn- with-events
  "Call `f` with an atom collecting `[sid event]` for every session event
   appended while it runs."
  [f]
  (let [seen
        (atom [])

        k
        (keyword "human-input-test" (str (System/nanoTime)))]

    (state/add-event-tap! k
                          (fn [sid event]
                            (swap! seen conj [(str sid) event])))
    (try (f seen) (finally (state/remove-event-tap! k)))))

(defn- events-of
  "Every collected event of `type` naming `view-id`. Scoped by View id so a
   sibling test's traffic can never satisfy an assertion here."
  [seen type view-id]
  (filterv (fn [[_ event]]
             (and (= type (get event "type"))
                  (= view-id (or (get-in event ["view" "id"]) (get event "view_id")))))
    @seen))

(defdescribe human-input-request-shape-test
             (it "a request reaches BOTH surfaces unless the caller narrows it"
                 (expect (= [:tui :app] (:channel-ids (hi/normalize-request (spec)))))
                 (expect (= [:tui]
                            (:channel-ids (hi/normalize-request (spec :channel-ids [:tui])))))
                 (expect (= [:app] (:channel-ids (hi/normalize-request (spec :channel-id :app)))))))

(defdescribe
  app-sees-and-answers-a-blocked-run-test
  (it "app sees and answers a blocked run"
      (gw-hi/install!)
      (let [sid
            (str (random-uuid))

            rid
            (str "req-" (random-uuid))]

        (with-events
          (fn [seen]
            (let [answer (future (hi/request! (spec :id rid :session-id sid)))]
              (try
                ;; the pause becomes a session event, so SSE + replay carry it
                (expect (await-true #(seq (events-of seen "view.open" rid))))
                (let [[event-sid event] (first (events-of seen "view.open" rid))]
                  (expect (= sid event-sid))
                  (expect (= "input" (get event "kind")))
                  (expect (= "Deploy?" (get-in event ["view" "title"])))
                  (expect (= sid (get-in event ["view" "session_id"])))
                  (expect (= ["confirm"] (mapv #(get % "id") (get-in event ["view" "nodes"])))))
                ;; a client that connects later still finds the open form
                (let [view (first (filterv #(= rid (:id %)) (gw-hi/input-views sid)))]
                  (expect (some? view))
                  (expect (= "Deploy?" (:title view))))
                ;; an answer is scoped to the session that owns the request
                (expect (some? (gw-hi/input-view-of sid rid)))
                (expect (nil? (gw-hi/input-view-of (str (random-uuid)) rid)))
                ;; the app's answer releases the blocked extension
                (expect (true? (:is-accepted
                                 (gw-hi/action! rid {:action :submit :values {"confirm" true}}))))
                (let [result (deref answer 2000 ::timeout)]
                  (expect (true? (:is-submitted result)))
                  (expect (= true (get-in result [:values "confirm"]))))
                ;; the close event tells every OTHER client to drop the form
                (expect (await-true #(seq (events-of seen "view.close" rid))))
                (let [[event-sid event] (first (events-of seen "view.close" rid))]
                  (expect (= sid event-sid))
                  (expect (= "input" (get event "kind")))
                  (expect (= "submitted" (get-in event ["result" "reason"]))))
                (finally (hi/cancel! rid "cleanup")))))))))

;; Issue #494: a form that a subagent raises reaches the person in the session of its
;; leader. Issue #392: in the session of the subagent, which nobody watches, such a form
;; hung its run for hours.
(defn- with-team
  "Call `f` while each session in the atom `children` is a managed subagent of
   `leader` and the wired ask gate decides."
  [leader children f]
  (let [db
        (Object.)

        previous
        @(var-get #'hi/ask-gate)]

    (hi/set-ask-gate! #'wiring/may-ask?)
    (try (with-redefs-fn {#'lp/db-info (constantly db)
                          #'agents/info (fn [d sid]
                                          (when (and (identical? db d) (contains? @children sid))
                                            {:parent_id leader :leader_id leader}))}
           f)
         (finally (hi/set-ask-gate! previous)))))

(defdescribe
  subagent-form-shows-in-the-leader-session-test
  (it "shows a subagent form only in the leader session, where the person answers it"
      (gw-hi/install!)
      (let [leader
            (str (random-uuid))

            child
            (str (random-uuid))

            rid
            (str "req-" (random-uuid))]

        (with-team
          leader
          (atom #{child})
          (fn []
            (with-events
              (fn [seen]
                (let [answer (future (hi/request! (spec :id rid :session-id child)))]
                  (try (expect (await-true #(seq (events-of seen "view.open" rid))))
                       (expect (= [leader] (mapv first (events-of seen "view.open" rid))))
                       (let [view (get (second (first (events-of seen "view.open" rid))) "view")]
                         (expect (= child (get view "session_id")))
                         (expect (= {"session_id" child "parent_session_id" leader}
                                    (select-keys (get view "origin")
                                                 ["session_id" "parent_session_id"]))))
                       ;; a client that connects later finds the form in the leader session
                       (expect
                         (= [rid]
                            (into [] (comp (map :id) (filter #{rid})) (gw-hi/input-views leader))))
                       (expect (empty? (gw-hi/input-views child)))
                       ;; the answer goes through the session that shows the form
                       (expect (nil? (gw-hi/input-view-of child rid)))
                       (expect (nil? (gw-hi/input-view-of (str (random-uuid)) rid)))
                       (expect (some? (gw-hi/input-view-of leader rid)))
                       (expect (true? (:is-accepted (gw-hi/action! rid
                                                                   {:action :submit
                                                                    :values {"confirm" true}}))))
                       (expect (= true (get-in (deref answer 2000 ::timeout) [:values "confirm"])))
                       (expect (await-true #(seq (events-of seen "view.close" rid))))
                       (expect (= [leader] (mapv first (events-of seen "view.close" rid))))
                       (finally (hi/cancel! rid "cleanup"))))))))))
  (it "pushes the team row of the subagent at the open and at the close of its form"
      (gw-hi/install!)
      (let [leader
            (str (random-uuid))

            child
            (str (random-uuid))

            rid
            (str "req-" (random-uuid))

            pushed
            (atom [])]

        (with-team leader
                   (atom #{child})
                   (fn []
                     (with-redefs [state/input-changed! #(swap! pushed conj (str %))]
                       (let [answer (future (hi/request! (spec :id rid :session-id child)))]
                         (try (expect (await-true #(= [child] @pushed)))
                              (gw-hi/action! rid {:action :cancel})
                              (expect (= "cancelled" (:reason (deref answer 2000 ::timeout))))
                              (expect (await-true #(= [child child] @pushed)))
                              (finally (hi/cancel! rid "cleanup")))))))))
  (it "cancels the forms that a deleted session raised or shows, and no other form"
      (gw-hi/install!)
      (let [leader
            (str (random-uuid))

            child
            (str (random-uuid))

            stranger
            (str (random-uuid))

            ask
            (fn [sid]
              (let [rid (str "req-" (random-uuid))]
                ;; A delete also ends a form that refuses a cancel.
                {:rid rid
                 :answer (future (hi/request!
                                   (spec :id rid :session-id sid :is-cancellable false)))}))]

        (with-team leader
                   (atom #{child})
                   (fn []
                     (let [[own shown other :as asks] (mapv ask [leader child stranger])]
                       (try (expect (await-true #(every? (comp hi/pending-request :rid) asks)))
                            (state/append-event! leader "session.deleted" {} {:store? false})
                            (expect (= ["session deleted" "session deleted"]
                                       (mapv #(:reason (deref (:answer %) 2000 ::parked))
                                             [own shown])))
                            (expect (some? (hi/pending-request (:rid other))))
                            (finally (hi/cancel-all! "cleanup"))))))))
  (it
    "puts the close after the open when a form ends while its open is on the way"
    (gw-hi/install!)
    (let [leader
          (str (random-uuid))

          child
          (str (random-uuid))

          rid
          (str "req-" (random-uuid))

          entered
          (promise)

          resume
          (promise)

          append!
          state/append-event!]

      (with-team leader
                 (atom #{child})
                 (fn []
                   (with-events
                     (fn [seen]
                       (with-redefs [state/append-event!
                                     (fn [sid type & more]
                                       (when (and (= gateway-contract/view-open-event type)
                                                  (= rid (str (:view-id (first more)))))
                                         (deliver entered true)
                                         (deref resume 2000 nil))
                                       (apply append! sid type more))]
                         (let [answer (future (hi/request! (spec :id rid :session-id child)))]
                           (try (expect (deref entered 2000 false))
                                (hi/cancel! rid "stopped")
                                (deliver resume true)
                                (expect (= "stopped" (:reason (deref answer 2000 ::parked))))
                                (expect (await-true #(seq (events-of seen "view.close" rid))))
                                (expect (= [[leader "view.open"] [leader "view.close"]]
                                           (into []
                                                 (comp (filter (fn [[_ event]]
                                                                 (= rid
                                                                    (or (get-in event ["view" "id"])
                                                                        (get event "view_id")))))
                                                       (map (fn [[sid event]]
                                                              [sid (get event "type")])))
                                                 @seen)))
                                (expect (zero? (long (journal/raised-waiting-count child))))
                                (finally (deliver resume true) (hi/cancel! rid "cleanup")))))))))))
  (it "shows no form that ends, or that loses its leader, before its open has a home"
      (gw-hi/install!)
      (doseq [[reason end!] [["stopped"
                              (fn [rid _]
                                (hi/cancel! rid "stopped"))]
                             ;; A delete of the leader removes the rows of its subagents first.
                             ["session deleted"
                              (fn [_ children]
                                (reset! children #{}))]]]
        (let [leader (str (random-uuid))
              child (str (random-uuid))
              children (atom #{child})
              rid (str "req-" (random-uuid))
              entered (promise)
              resume (promise)
              origin-of @#'gw-hi/origin-of]

          (with-team leader
                     children
                     (fn []
                       (with-events
                         (fn [seen]
                           (with-redefs-fn {#'gw-hi/origin-of (fn [sid]
                                                                (when (= child sid)
                                                                  (deliver entered true)
                                                                  (deref resume 2000 nil))
                                                                (origin-of sid))}
                             (fn []
                               (let [answer (future (hi/request! (spec :id rid :session-id child)))]
                                 (try (expect (deref entered 2000 false))
                                      (end! rid children)
                                      (deliver resume true)
                                      (expect (= reason (:reason (deref answer 2000 ::parked))))
                                      (expect (empty? (events-of seen "view.open" rid)))
                                      (expect (not (contains? @@#'gw-hi/input-homes rid)))
                                      (expect (zero? (long (journal/raised-waiting-count child))))
                                      (finally (deliver resume true)
                                               (hi/cancel! rid "cleanup")))))))))))))
  (it
    "gives each answer to its own call when many subagents ask at the same time"
    (gw-hi/install!)
    (let [leader
          (str (random-uuid))

          asks
          (vec (for [child
                     (repeatedly 6 #(str (random-uuid)))

                     _
                     (range 2)]

                 {:child child :rid (str "req-" (random-uuid))}))

          rids
          (mapv :rid asks)]

      (with-team
        leader
        (atom (into #{} (map :child) asks))
        (fn []
          (with-events
            (fn [seen]
              (let [answers (mapv (fn [{:keys [child rid]}]
                                    (future (hi/request!
                                              {:id rid
                                               :session-id child
                                               :title (str "Code for " rid)
                                               :nodes [{:id "who" :type "plaintext" :label "Who"}]
                                               :timeout-ms 10000})))
                                  asks)]
                (try (expect (await-true #(= (set rids)
                                             (into #{}
                                                   (comp (map :id) (filter (set rids)))
                                                   (gw-hi/input-views leader)))))
                     ;; every other form is cancelled, the rest are submitted, all in parallel
                     (let [verdicts (mapv (fn [[n rid]]
                                            (future (gw-hi/action! rid
                                                                   (if (odd? (long n))
                                                                     {:action :cancel}
                                                                     {:action :submit
                                                                      :values {"who" rid}}))))
                                          (shuffle (map-indexed vector rids)))]
                       (expect (every? #(true? (:is-accepted (deref % 5000 nil))) verdicts)))
                     (expect (= (map-indexed (fn [n rid]
                                               (if (odd? (long n)) [false nil] [true rid]))
                                             rids)
                                (map (fn [answer]
                                       (let [result (deref answer 5000 nil)]
                                         [(:is-submitted result) (get-in result [:values "who"])]))
                                     answers)))
                     (expect (await-true #(= (count rids)
                                             (count (mapcat (fn [rid]
                                                              (events-of seen "view.close" rid))
                                                            rids)))))
                     (expect (= #{leader}
                                (into #{}
                                      (comp (mapcat #(concat (events-of seen "view.open" %)
                                                             (events-of seen "view.close" %)))
                                            (map first))
                                      rids)))
                     (expect (empty? (filterv (comp (set rids) :id) (gw-hi/input-views leader))))
                     (finally (run! #(hi/cancel! % "cleanup") rids))))))))))
  (it "closes the form in the leader session when the subagent is gone from the team at the close"
      (gw-hi/install!)
      (let [leader
            (str (random-uuid))

            child
            (str (random-uuid))

            rid
            (str "req-" (random-uuid))

            children
            (atom #{child})]

        (with-team leader
                   children
                   (fn []
                     (with-events
                       (fn [seen]
                         (let [answer (future (hi/request! (spec :id rid :session-id child)))]
                           (try (expect (await-true #(seq (events-of seen "view.open" rid))))
                                (reset! children #{})
                                (expect (some? (gw-hi/input-view-of leader rid)))
                                (expect (true? (:is-accepted (gw-hi/action! rid
                                                                            {:action :cancel}))))
                                (expect (= "cancelled" (:reason (deref answer 2000 ::timeout))))
                                (expect (await-true #(seq (events-of seen "view.close" rid))))
                                (expect (= [leader] (mapv first (events-of seen "view.close" rid))))
                                (finally (hi/cancel! rid "cleanup")))))))))))

(defdescribe rejected-answer-keeps-the-request-open-test
             (it "rejected answer keeps the request open"
                 (gw-hi/install!)
                 (let [sid
                       (str (random-uuid))

                       rid
                       (str "req-" (random-uuid))

                       answer
                       (future (hi/request! {:title "Key?"
                                             :id rid
                                             :session-id sid
                                             :timeout-ms 4000
                                             :nodes
                                             [{:id "key" :type "plaintext" :is-required true}]}))]

                   (try (expect (await-true #(some? (gw-hi/input-view-of sid rid))))
                        ;; validation is the engine's, so app and TUI accept the same answers
                        (let [outcome (gw-hi/action! rid {:action :submit :values {"key" "   "}})]
                          (expect (false? (:is-accepted outcome)))
                          (expect (contains? (:errors outcome) "key")))
                        (expect (some? (gw-hi/input-view-of sid rid)))
                        ;; cancelling releases the waiter
                        (expect (true? (:is-accepted (gw-hi/action! rid {:action :cancel}))))
                        (expect (false? (:is-submitted (deref answer 2000 ::timeout))))
                        (expect (nil? (gw-hi/input-view-of sid rid)))
                        (finally (hi/cancel! rid "cleanup"))))))

(defdescribe sessionless-request-is-refused-test
             (it "the engine refuses it before anything blocks"
                 ;; Regression, issue #104: a request that named no session was dropped here in
                 ;; silence — the companion app never learned the run was parked and nothing in
                 ;; the logs said a request had been thrown away. Issue #113: it is refused at
                 ;; the source now, so no caller ever parks on a dialog only this process could
                 ;; answer.
                 (gw-hi/install!)
                 (let [rid (str "req-" (random-uuid))]
                   (with-events (fn [seen]
                                  (let [ex (try (hi/request! (spec :id rid))
                                                nil
                                                (catch clojure.lang.ExceptionInfo e e))]
                                    (expect (= :vis/view-invalid-request (:type (ex-data ex))))
                                    (expect (nil? (hi/pending-request rid)))
                                    (expect (empty? (events-of seen "view.open" rid)))))))))

(defdescribe push-alerts-a-parked-run-test
             (it "push alerts a parked run"
                 ;; The describer stays installed for every case below: a session title is
                 ;; minted from whatever opened the session, so it must never reach the alert.
                 (let [prev @@#'push/describe-session]
                   (try (push/set-session-describer! (fn [_sid _tid]
                                                       {:title "Ship the parser"}))
                        ;; the title demands action and then asks the question; the body is the detail
                        (let [n (#'push/input-view-notification
                                 "sid-9"
                                 {"type" "view.open"
                                  "kind" "input"
                                  "view" {"id" "req-1"
                                          "title" "Approve the deploy"
                                          "description" "v1.2.3 to production"}})]
                          (expect (= "v1.2.3 to production" (:body n)))
                          (expect (= "sid-9" (:thread-id n)))
                          (expect (= "sid-9:input-view" (:collapse-id n)))
                          (expect (= "view.open" (get-in n [:data :type])))
                          (expect (= "req-1" (get-in n [:data :view_id])))
                          (expect (= "sid-9" (get-in n [:data :session_id]))))
                        (finally (push/set-session-describer! prev))))))

;; The endpoints the phone actually calls
;;
;; `gw-hi/action!` is the in-process seam; the app only ever sees the shared HTTP
;; handler and its JSON. These drive the real ring handler so a routing, path-param
;; or encoding slip cannot hide behind a green in-process test.

(defn- rv
  "Resolve a (private) var in the gateway server namespace."
  [sym]
  (requiring-resolve (symbol "com.blockether.vis.internal.gateway.server" (name sym))))

(defn- body-stream
  [m]
  (java.io.ByteArrayInputStream. (.getBytes ^String (wire/json-str m) "UTF-8")))

(defn- json-body [response] (wire/parse-json (:body response)))

(defn- view-action-response
  "Apply one action through the exact shared HTTP handler the Companion calls."
  [sid view-id action]
  (#'views-api/view-action-handler
   {:path-params {:sid sid :view-id view-id} :body (body-stream action)}))

(defdescribe
  the-app-answers-a-parked-run-over-http-test
  (it
    "the app answers a parked run over http"
    (gw-hi/install!)
    (let [sid
          (str (random-uuid))

          rid
          (str "req-" (random-uuid))

          answer
          (future (hi/request!
                    (spec :id rid
                          :session-id sid
                          :nodes
                          [{:id "note" :type "plaintext" :label "Note" :is-required true}])))]

      (try (expect (await-true #(some? (gw-hi/input-view-of sid rid))))
           ;; a phone that starts cold still finds the open form, snake_case
           (let [response
                 (#'views-api/list-input-views-handler {:path-params {:sid sid}})

                 request
                 (first (get (json-body response) "requests"))]

             (expect (= 200 (:status response)))
             (expect (= "application/json" (get-in response [:headers "Content-Type"])))
             (expect (= rid (get request "id")))
             (expect (= sid (get request "session_id")))
             (expect (= "Deploy?" (get request "title")))
             (expect (= ["note"] (mapv #(get % "id") (get request "nodes"))))
             (expect (true? (get-in request ["nodes" 0 "is_required"]))))
           ;; the engine's validation answers the app, and the run stays parked
           (let [body (json-body
                        (view-action-response sid rid {:action "submit" :values {"note" "   "}}))]
             (expect (false? (get body "is_accepted")))
             (expect (= "submit" (get body "action")))
             (expect (= rid (get body "view_id")))
             (expect (contains? (get body "errors") "note"))
             (expect (some? (gw-hi/input-view-of sid rid))))
           ;; another session may not answer this View
           (expect (= 404
                      (:status (view-action-response (str (random-uuid))
                                                     rid
                                                     {:action "submit" :values {"note" "ship"}}))))
           ;; an accepted answer releases the blocked extension
           (let [body
                 (json-body
                   (view-action-response sid rid {:action "submit" :values {"note" "ship it"}}))]
             (expect (true? (get body "is_accepted")))
             (expect (= "submit" (get body "action")))
             (expect (= "ship it" (get-in (deref answer 2000 ::timeout) [:values "note"]))))
           ;; a settled request is gone from the snapshot and answerable no more
           (expect (empty? (get (json-body (#'views-api/list-input-views-handler
                                            {:path-params {:sid sid}}))
                                "requests")))
           (expect (= 404 (:status (view-action-response sid rid {:action "cancel"}))))
           (finally (hi/cancel! rid "cleanup"))))))

(defdescribe the-app-cancels-a-parked-run-over-http-test
             (it "the app cancels a parked run over http"
                 (gw-hi/install!)
                 (let [sid
                       (str (random-uuid))

                       rid
                       (str "req-" (random-uuid))

                       answer
                       (future (hi/request! (spec :id rid :session-id sid)))]

                   (try (expect (await-true #(some? (gw-hi/input-view-of sid rid))))
                        (let [body (json-body (view-action-response sid rid {:action "cancel"}))]
                          (expect (true? (get body "is_accepted")))
                          (expect (= "cancel" (get body "action")))
                          (expect (= rid (get body "view_id")))
                          (expect (false? (:is-submitted (deref answer 2000 ::timeout))))
                          (expect (empty? (gw-hi/input-views sid))))
                        (finally (hi/cancel! rid "cleanup"))))))

;; Cross-language contract
;;
;; The companion's own unit tests parse `human-input.fixture.json`. That file is
;; the engine's projection, byte for byte — so a change to `request->view` that
;; the app cannot read fails HERE, in Clojure, instead of silently shipping a
;; dialog the phone renders empty.

(def ^:private fixture-spec
  "The request whose wire projection the companion app's fixture holds."
  {:id "req-1"
   :session-id "sid-1"
   :title "Deploy?"
   :description "prod"
   :timeout-ms 300000
   ;; Two DECORATIONS lead the form: they answer nothing, so the app must render
   ;; them and keep them out of its values map.
   :nodes
   [{:type "heading" :text "Target"} {:type "paragraph" :text "Staging pages nobody."}
    {:name "env"
     :type "select"
     :label "Env"
     :description "Where this deploy lands"
     :default "prod"
     :options [{:value "prod"} {:value "stg" :label "Staging"}]}
    {:name "key" :type "password" :is-required true :max-length 40}
    {:id "ok" :type "checkbox" :label "Confirm" :default true}
    {:id "tags" :type "select" :is-multiple true :options ["a" "b"] :default []}
    {:id "risk"
     :type "range"
     :label "Risk budget"
     :description "How much of the error budget this may spend"
     :min 0
     :max 10
     :step 0.5
     :default 2.5}
    {:id "code"
     :type "otp"
     :label "One-time code"
     :description "From the authenticator on your phone"
     :is-required true
     :min-length 4
     :max-length 6}
    {:id "notify"
     :type "plaintext"
     :label "Notify"
     :validate (fn [value]
                 (when (> (count value) 60) "keep it short"))}
    {:id "notes" :type "multiline" :label "Notes" :placeholder "Anything the on-call should know"}
    {:id "due"
     :type "datetime"
     :label "Due"
     :description "The last day this deploy may land"
     :mode "date"
     :min "2026-01-01"
     :max "2026-12-31"
     :default "2026-03-14"}
    {:id "server"
     :type "section"
     :label "Server"
     :description "Where the pool dials out"
     :children [{:name "host" :label "Host" :is-required true}
                {:id "server-fields"
                 :type "flex"
                 :direction "column"
                 :children [{:name "port"
                             :label "Port"
                             :validate (fn [value]
                                         (when-not (re-matches #"\d+" value) "digits only"))}
                            {:name "tls" :type "checkbox" :label "TLS"}]}]}
    {:id "more" :type "collapsible" :label "More options"
     :children [{:id "options" :type "grid" :min-width "xs"
                 :children [{:name "regions" :type "toggle" :label "Regions"
                             :is-multiple true :default ["eu"]
                             :options [{:value "eu" :label "Europe"} {:value "us" :label "US"}]}]}]}]})

(defn- fixture-file
  "`apps/vis-companion/src/lib/human-input.fixture.json`, found from the working
   directory upwards so the test runs from the repo root or a sub-project."
  []
  (loop [dir (.getCanonicalFile (io/file (System/getProperty "user.dir")))]
    (when dir
      (let [f (io/file dir "apps/vis-companion/src/lib/human-input.fixture.json")]
        (if (.isFile f) f (recur (.getParentFile dir)))))))

(defn- node-types
  "Every `type` in a request view's field tree, groups and decorations included."
  [fields]
  (into #{}
        (mapcat (fn [{:keys [type children]}]
                  (cons type (node-types children))))
        fields))

(defdescribe
  the-app-fixture-is-the-engines-own-projection-test
  (it "the app fixture is the engines own projection"
      (let [view (hi/request->view (hi/normalize-request fixture-spec))]
        ;; the companion parses engine bytes, not a hand-written lookalike
        (let [file (fixture-file)]
          (expect (some? file))
          (when file
            (expect (= (wire/parse-json (slurp file)) (wire/parse-json (wire/json-str view))))))
        ;; The app's own suite renders this fixture and asserts a control for every
        ;; node in it. That proof is only worth the vocabulary it covers, so the
        ;; fixture holds ONE OF EVERY KIND the engine can send: a type added to the
        ;; spec and left out of the fixture would otherwise ship an app that paints
        ;; a hole in a dialog which has already stopped somebody's run.
        ;; and holds one node of every kind the engine can send
        (expect (= (into #{:flex :grid :section :collapsible :heading :paragraph} (vals hi-spec/field-types))
                   (node-types (:nodes view)))))))

(defdescribe the-companion-urls-route-to-the-shared-view-action-handler-test
             (it "the URLs `gateway.ts` builds are the URLs this router serves"
                 (let [match-by-path
                       (requiring-resolve 'reitit.core/match-by-path)

                       router
                       ((rv 'router) "token" [])

                       sid
                       (str (random-uuid))

                       rid
                       "req 1"

                       ;; `encodeURIComponent`, exactly as the companion client escapes an id.
                       encoded
                       "req%201"

                       match
                       (fn [path]
                         (match-by-path router path))]

                   (expect (= @#'views-api/list-input-views-handler
                              (get-in (match (str "/v1/sessions/" sid "/views/input"))
                                      [:data :get :handler])))
                   (let [m (match (str "/v1/sessions/" sid "/views/" encoded "/actions"))]
                     (expect (= @#'views-api/view-action-handler (get-in m [:data :post :handler])))
                     ;; and hand the shared handler the View id it acts on
                     (expect (= sid (str (get-in m [:path-params :sid]))))
                     (expect (= rid (get-in m [:path-params :view-id])))))))

(defdescribe
  a-hostile-body-cannot-park-or-settle-a-run-test
  (it
    "a hostile body cannot park or settle a run"
    (gw-hi/install!)
    (let [sid
          (str (random-uuid))

          ;; An extension may name its own request, including characters the app has
          ;; to `encodeURIComponent` before it can even build the URL.
          rid
          "req/one two"

          answer
          (future (hi/request! (spec :id rid
                                     :session-id sid
                                     :nodes [{:id "note" :type "plaintext" :label "Note"}])))]

      (try (expect (await-true #(some? (gw-hi/input-view-of sid rid))))
           ;; a malformed body is a 400 — never a 500, never a settled run
           (doseq [body [{:action "submit" :values "text"} {:action "submit" :values [1 2]}
                         {:action "submit" :values 42} {:action "submit" :values nil}
                         {:values {"note" "missing action"}} {:action "unknown"} nil]]
             (expect (= 400 (:status (view-action-response sid rid body)))))
           (expect (= 400
                      (:status (#'views-api/view-action-handler
                                {:path-params {:sid sid :view-id rid}}))))
           (expect (= 400
                      (:status (#'views-api/view-action-handler
                                {:path-params {:sid sid :view-id rid}
                                 :body (java.io.ByteArrayInputStream. (.getBytes "not json"
                                                                                 "UTF-8"))}))))
           (expect (some? (gw-hi/input-view-of sid rid)))
           ;; a structured value is rejected, not stringified into the answer
           (let [body (json-body
                        (view-action-response sid rid {:action "submit" :values {"note" {"a" 1}}}))]
             (expect (false? (get body "is_accepted")))
             (expect (= "must be text" (get-in body ["errors" "note"])))
             (expect (some? (gw-hi/input-view-of sid rid))))
           ;; the escaped id still routes, and the same handler answers it
           (let [match ((requiring-resolve 'reitit.core/match-by-path)
                         ((rv 'router) "token" [])
                         (str "/v1/sessions/" sid "/views/req%2Fone%20two/actions"))]
             (expect (= rid (get-in match [:path-params :view-id])))
             (expect (= @#'views-api/view-action-handler (get-in match [:data :post :handler])))
             (expect (true? (get (json-body (#'views-api/view-action-handler
                                             {:path-params (:path-params match)
                                              :body (body-stream {:action "submit"
                                                                  :values {"note" "typed"}})}))
                                 "is_accepted"))))
           (expect
             (= {:is-submitted true :reason "submitted" :request-id rid :values {"note" "typed"}}
                (deref answer 2000 ::stuck)))
           (finally (hi/cancel! rid))))))

(defdescribe
  a-storm-of-answers-settles-a-parked-run-exactly-once-test
  (it
    "a storm of answers settles a parked run exactly once"
    (gw-hi/install!)
    (with-events
      (fn [seen]
        (let [sid
              (str (random-uuid))

              rid
              (str "storm-" (random-uuid))

              answer
              (future (hi/request! (spec :id rid
                                         :session-id sid
                                         :timeout-ms 10000
                                         :nodes
                                         [{:id "note" :type "plaintext" :is-required true}])))

              _
              (expect (await-true #(some? (gw-hi/input-view-of sid rid))))

              ;; Every surface fires at once: valid answers, blank ones, cancels.
              gate
              (java.util.concurrent.CountDownLatch. 1)

              racers
              (doall
                (concat
                  (for [i (range 6)]
                    (future (.await gate)
                            [:submit
                             (gw-hi/action! rid {:action :submit :values {"note" (str "v" i)}})]))
                  (for [_ (range 3)]
                    (future (.await gate)
                            [:blank (gw-hi/action! rid {:action :submit :values {"note" "   "}})]))
                  (for [_ (range 3)]
                    (future (.await gate) [:cancel (gw-hi/action! rid {:action :cancel})]))))

              _
              (.countDown gate)

              results
              (mapv deref racers)

              winners
              (filterv (fn [[_ outcome]]
                         (true? (:is-accepted outcome)))
                results)

              final
              (deref answer 5000 ::stuck)]

          ;; exactly one answer wins and the extension is released once
          (expect (= 1 (count winners)))
          (expect (= rid (:request-id final)))
          (expect (= (if (= :cancel (ffirst winners)) "cancelled" "submitted") (:reason final)))
          ;; and every surface is told exactly once that the form is gone
          (expect (await-true #(= 1 (count (events-of seen "view.close" rid)))))
          (expect (= 1 (count (events-of seen "view.open" rid))))
          (expect (empty? (gw-hi/input-views sid)))
          (expect (nil? (gw-hi/input-view-of sid rid)))
          (expect (= {:action :submit :view-id rid :is-accepted false :reason "unknown"}
                     (gw-hi/action! rid {:action :submit :values {"note" "late"}})))
          (expect
            (= 404
               (:status
                 (view-action-response sid rid {:action "submit" :values {"note" "late"}})))))))))

(defdescribe
  a-request-that-refuses-cancellation-refuses-the-app-too-test
  (it
    "a request that refuses cancellation refuses the app too"
    (gw-hi/install!)
    (let [sid
          (str (random-uuid))

          rid
          (str "must-answer-" (random-uuid))

          answer
          (future (hi/request! (spec :id rid
                                     :session-id sid
                                     :is-cancellable false
                                     :nodes [{:id "note" :type "plaintext" :is-required true}])))]

      (try (expect (await-true #(some? (gw-hi/input-view-of sid rid))))
           ;; the app is refused the escape hatch the TUI dialog also denies
           (let [response (view-action-response sid rid {:action "cancel"})]
             (expect (= 200 (:status response)))
             (expect (= "not_cancellable" (get (json-body response) "reason")))
             (expect (false? (:is-cancellable (gw-hi/input-view-of sid rid))))
             (expect (some? (gw-hi/input-view-of sid rid))))
           ;; answering it is still the way out
           (expect
             (true? (get (json-body
                           (view-action-response sid rid {:action "submit" :values {"note" "yes"}}))
                         "is_accepted")))
           (expect (true? (:is-submitted (deref answer 2000 ::stuck))))
           (finally (hi/cancel! rid))))))

;; -- A live view: the interaction the app WATCHES -----------------------------
;;
;; Nothing is parked here and nobody owes an answer, so none of this is a
;; question: what the app owes the operator is the PICTURE. These pin the three
;; events on the session stream, the resync a client reads after joining late,
;; the log page it scrolls back through, and the one button it has — stop.

(def ^:private live-views-dir
  "The private var every view record hangs under, redefined per test so nothing
   here writes anywhere near the developer's own `~/.vis`."
  (requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir))

(defn- recorded
  "Run `f` with every view record under a temp directory of its own."
  [f]
  (with-redefs-fn {live-views-dir (constantly (io/file (System/getProperty "java.io.tmpdir")
                                                       (str "vis-views-" (random-uuid))))}
    f))

(defn- live-events-of
  "Every collected event of `type` naming `view-id`. Scoped by view id so a
   sibling test's traffic can never satisfy an assertion here."
  [seen type view-id]
  (filterv (fn [[_ event]]
             (and (= type (get event "type")) (= view-id (get event "view_id"))))
    @seen))

(def ^:private live-flush-ms
  "The bridge's own tick. Redefined per test through [[unhurried]], so what a view
   HOLDS stays held until something asks for it."
  (requiring-resolve 'com.blockether.vis.internal.gateway.view/live-flush-ms))

(defn- unhurried
  "Run `f` with the flush tick pushed out of reach. These pin WHO publishes a held
   patch; how long the window is, is [[gw-hi/live-flush-ms]]'s own business."
  [f]
  (with-redefs-fn {live-flush-ms (* 60 1000)} f))

(defdescribe canvas-selection-frame-test
             (it "clears selection when one frame disables and enables it"
                 (let [view
                       (live/materialize (hi/normalize-live-view {:title "Board"
                                                                  :nodes [{:id "board"
                                                                           :type :canvas
                                                                           :cards [{:id "a"
                                                                                    :title "Plan"}]
                                                                           :is-selectable true
                                                                           :selected-ids ["a"]}]}))

                       off
                       {:op :set :node-id "board" :is-selectable false}

                       on
                       (assoc off :is-selectable true)

                       ops
                       (reduce @#'gw-hi/coalesce [] [off on])

                       patch
                       (hi/landed-patch view ops)

                       board
                       (first (:nodes (live/apply-patch view patch)))]

                   (expect (true? (:is-selectable board)))
                   (expect (empty? (:selected-ids board))))))

(defdescribe late-view-close-record-test
  (it "names the turn only after the late record is stored"
      (gw-hi/install!)
      (let [store (db/db-create-connection! :memory)]
        (try
          (with-redefs [lp/db-info (constantly store)]
            (recorded
              (fn []
                (with-events
                  (fn [seen]
                    (let [sid (h/store-session! store {:channel :api})
                          tid (db/db-store-session-turn! store {:parent-session-id sid :user-request "Watch"})
                          iid (h/store-iteration! store {:session-turn-id tid :status :done :code ""})
                          previous @(var-get #'hi/late-artifact-filer)]
                      (try
                        (hi/set-late-artifact-filer! #'state/append-iteration-attachment!)
                        (let [view (hi/open-live! {:title "CI" :session-id (str sid)
                                                  :nodes [{:id "now" :type "status" :text "Running"}]})
                              id (:id view)]
                          (hi/adopt-open-views! (str sid) iid)
                          (hi/close-live! id)
                          (let [[[_ close]] (live-events-of seen gateway-contract/view-close-event id)
                                [step] (state/turn-trace sid tid)]
                            (expect (= (str tid) (get close "record_turn_id")))
                            (expect (= [id] (mapv #(get % "view_id") (get step "attachments"))))))
                        (finally (hi/set-late-artifact-filer! previous)))))))))
          (finally (db/db-dispose-connection! store))))))

(defdescribe
  the-app-watches-a-live-view-test
  (it
    "the app watches a live view"
    (gw-hi/install!)
    (recorded
      (fn []
        (with-events
          (fn [seen]
            (let [sid
                  (str (random-uuid))

                  view
                  (hi/open-live! {:title "CI"
                                  :description "Blockether/vis · 42"
                                  :session-id sid
                                  :nodes
                                  [{:id "now" :type "status" :text "Polling…" :tone "running"}
                                   {:id "tail" :type "log"}]})

                  view-id
                  (:id view)]

              (try
                ;; the open crosses as an ordinary session event, in snake_case
                (expect (await-true
                          #(seq (live-events-of seen gateway-contract/view-open-event view-id))))
                (let [[[event-sid event]]
                      (live-events-of seen gateway-contract/view-open-event view-id)]
                  (expect (= sid event-sid))
                  (expect (= "CI" (get-in event ["view" "title"])))
                  (expect (= ["now" "tail"] (mapv #(get % "id") (get-in event ["view" "nodes"])))))
                (hi/patch-live! view-id [{:op "append" :node-id "tail" :lines ["one" "two"]}])
                (hi/patch-live! view-id
                                [{:op "append" :node-id "tail" :lines ["three"]}
                                 {:op "set" :node-id "now" :text "Building"}])
                ;; patches ride ONE coalesced frame that says which of them it carries
                (gw-hi/flush-live-patches!)
                (expect (await-true
                          #(seq (live-events-of seen gateway-contract/view-patch-event view-id))))
                (let [frames
                      (live-events-of seen gateway-contract/view-patch-event view-id)

                      [_ event]
                      (first frames)]

                  (expect (= 1 (count frames)))
                  (expect (= 1 (get event "first_seq")))
                  (expect (= 2 (get-in event ["patch" "seq"])))
                  ;; Two appends on one node became one; the `set` on the OTHER node
                  ;; kept its place, because merging across nodes would reorder the run.
                  (expect (= [["append" "tail"] ["set" "now"]]
                             (mapv (juxt #(get % "op") #(get % "node_id"))
                                   (get-in event ["patch" "ops"]))))
                  (expect (= ["one" "two" "three"] (get-in event ["patch" "ops" 0 "lines"]))))
                (finally (hi/close-live! view-id)))
              ;; and the ending carries the picture the model reads, not a rendering of it
              (expect (await-true
                        #(seq (live-events-of seen gateway-contract/view-close-event view-id))))
              (let [[[_ event]] (live-events-of seen gateway-contract/view-close-event view-id)]
                (expect (true? (get-in event ["result" "is_completed"])))
                (expect (contains? event "record_turn_id"))
                (expect (nil? (get event "record_turn_id")))
                (expect (= "completed" (get-in event ["result" "reason"])))
                (expect (= ["now" "tail"]
                           (mapv #(get % "id") (get-in event ["result" "view" "nodes"]))))
                (expect (nil? (get-in event ["result" "markdown"])))))))))))

;; The bridge holds a view's patches for one flush window, so a gateway that goes
;; away mid-stream would swallow whatever the window still had. `stop!` in
;; `com.blockether.vis.internal.gateway.server` is [[gw-hi/uninstall!]]'s one
;; caller, and this is what calling it buys.
(defdescribe
  a-gateway-going-away-publishes-what-it-still-holds-test
  (it "a gateway going away publishes what it still holds"
      (gw-hi/install!)
      (recorded
        (fn []
          (unhurried
            (fn []
              (with-events
                (fn [seen]
                  (let [sid
                        (str (random-uuid))

                        view
                        (hi/open-live!
                          {:title "CI" :session-id sid :nodes [{:id "tail" :type "log"}]})

                        view-id
                        (:id view)]

                    (try (hi/patch-live! view-id [{:op "append" :node-id "tail" :lines ["one"]}])
                         ;; a patch waits for the tick, and the tick is nowhere near due
                         (expect (empty?
                                   (live-events-of seen gateway-contract/view-patch-event view-id)))
                         ;; so the gateway leaving is what publishes it
                         ;; Subscribe again at once: the bus is process-local, so this one
                         ;; listener is also serving every sibling test's view.
                         (gw-hi/uninstall!)
                         (gw-hi/install!)
                         (let [frames
                               (live-events-of seen gateway-contract/view-patch-event view-id)

                               [[_ event]]
                               frames]

                           (expect (= 1 (count frames)))
                           (expect (= ["one"] (get-in event ["patch" "ops" 0 "lines"]))))
                         (finally (hi/close-live! view-id))))))))))))

(defdescribe
  the-app-reads-a-live-view-back-over-http-test
  (it
    "the app reads a live view back over http"
    (gw-hi/install!)
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              view
              (hi/open-live! {:title "CI" :session-id sid :nodes [{:id "tail" :type "log"}]})

              view-id
              (:id view)]

          (try
            (hi/patch-live!
              view-id
              [{:op "append" :node-id "tail" :lines (mapv #(str "line " %) (range 1 10))}
               {:op "append" :node-id "tail" :lines ["line 10"] :tone "warn"}
               {:op "append" :node-id "tail" :lines (mapv #(str "line " %) (range 11 21))}])
            ;; a phone that starts cold reads the CURRENT picture, not a stream it missed
            (let [response
                  (#'views-api/list-live-views-handler {:path-params {:sid sid}})

                  answered
                  (first (get (json-body response) "views"))]

              (expect (= 200 (:status response)))
              (expect (= "application/json" (get-in response [:headers "Content-Type"])))
              (expect (= view-id (get answered "id")))
              (expect (= sid (get answered "session_id")))
              (expect (= ["tail"] (mapv #(get % "id") (get answered "nodes")))))
            ;; and scrolls back through output whose patches it never received
            (let [body (json-body (#'views-api/live-view-log-handler
                                   {:path-params {:sid sid :view-id view-id}
                                    :query-params {"node" "tail" "from" "5" "limit" "3"}}))]
              (expect (document/valid-json? "gateway" "view_log" body))
              (expect (= "tail" (get body "node_id")))
              (expect (= 5 (get body "from")))
              (expect (= 20 (get body "total")))
              (expect (= ["line 6" "line 7" "line 8"] (get body "lines"))))
            ;; search pages use match offsets and retain original line numbers
            (let [body (json-body (#'views-api/live-view-log-handler
                                   {:path-params {:sid sid :view-id view-id}
                                    :query-params
                                    {"node" "tail" "query" "LINE 1" "from" "1" "limit" "2"}}))]
              (expect (document/valid-json? "gateway" "view_log" body))
              (expect (= 11 (get body "matched")))
              (expect (= [0 3] (get body "page_offsets")))
              (expect (not (document/valid-json? "gateway"
                                                 "view_log"
                                                 (assoc body "page_offsets" [-1 3]))))
              (expect (= 20 (get body "total")))
              (expect (= [10 11] (get body "line_numbers")))
              (expect (= ["warn" nil] (get body "line_tones")))
              (expect (not (document/valid-json? "gateway"
                                                 "view_log"
                                                 (assoc body "line_tones" ["unknown" nil]))))
              (expect (= ["line 10" "line 11"] (get body "lines"))))
            ;; a view id belonging to another session is not stoppable from here
            (expect (= 404
                       (:status
                         (view-action-response (str (random-uuid)) view-id {:action "interrupt"}))))
            ;; the app's stop action carries the words typed with it
            (let [body
                  (json-body
                    (view-action-response sid view-id {:action "interrupt" :note "wrong subnet"}))]
              (expect (true? (get body "is_accepted")))
              (expect (= "interrupt" (get body "action")))
              (expect (= view-id (get body "view_id")))
              (expect (nil? (gw-hi/live-view-of sid view-id)))
              (expect (empty? (gw-hi/live-views sid))))
            ;; a view that already ended answers 404 instead of pretending to stop again
            (expect (= 404 (:status (view-action-response sid view-id {:action "interrupt"}))))
            ;; and its record still answers, which is what makes a finished log readable
            (let [body (json-body (#'views-api/live-view-log-handler
                                   {:path-params {:sid sid :view-id view-id}
                                    :query-params {"node" "tail"}}))]
              (expect (= 20 (get body "total")))
              (expect (= 20 (count (get body "lines")))))
            ;; a closed record remains searchable
            (let [body (json-body (#'views-api/live-view-log-handler
                                   {:path-params {:sid sid :view-id view-id}
                                    :query-params {"node" "tail" "query" "LINE 20"}}))]
              (expect (= ["line 20"] (get body "lines")))
              (expect (= [20] (get body "line_numbers")))
              (expect (= [nil nil] (get body "page_offsets")))
              (expect (= 1 (get body "matched"))))
            (finally (hi/close-live! view-id))))))))

(defdescribe
  a-log-node-named-like-a-path-still-answers-over-http-test
  (it
    "the node rides the query string: a `/` in a node id is no route business"
    (gw-hi/install!)
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              ;; A Jenkins job is `folder/job`; a surface that keys its log by the job
              ;; name used to leave the record unreachable — the gateway refused the
              ;; encoded separator inside a path segment before any route matched.
              node-id
              "glms-tests/glms-test-data#6064 · console"

              view
              (hi/open-live! {:title "CI" :session-id sid :nodes [{:id node-id :type "log"}]})

              view-id
              (:id view)

              ;; The real server's query parsing around the real router: the whole
              ;; HTTP path, with Jetty's own URI checks in front of it.
              gateway
              (jetty/run-jetty
                ((rv 'wrap-scoped-params) (ring/ring-handler ((rv 'router) nil [])) [])
                {:host "127.0.0.1" :port 0 :join? false})

              port
              (.getLocalPort ^ServerConnector (first (.getConnectors ^Server gateway)))

              log-page
              (fn [& {:as params}]
                (let [response (client/request!
                                 :get
                                 (str "/v1/sessions/" sid
                                      "/views/live/" view-id
                                      "/log?"
                                      (str/join
                                        "&"
                                        (map (fn [[k v]]
                                               (str k "=" (URLEncoder/encode (str v) "UTF-8")))
                                             params)))
                                 {:timeout-ms 2000})]
                  {:status (:status response) :json (wire/parse-json (:body response))}))]

          (try (hi/patch-live! view-id
                               [{:op "append"
                                 :node-id node-id
                                 :lines ["Started by user" "Building" "Finished: SUCCESS"]}])
               (with-redefs-fn {#'client/ensure-gateway! (constantly {:host "127.0.0.1" :port port})
                                #'client/ensure-client! (constantly "test-client")}
                 (fn []
                   (let [{:keys [status json]} (log-page "node" node-id "query" "finished")]
                     (expect (= 200 status) (pr-str json))
                     (expect (= node-id (get json "node_id")))
                     (expect (= ["Finished: SUCCESS"] (get json "lines")))
                     (expect (= [3] (get json "line_numbers")))
                     (expect (= 3 (get json "total"))))
                   ;; a page without a node is a bad request, not a mystery 404
                   (expect (= 400 (:status (log-page "query" "finished"))))))
               (finally (.stop ^Server gateway) (hi/close-live! view-id))))))))

;; Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: tapping a CI job
;; had no engine action, so the visible selection and the log could never follow the tap.
(defdescribe
  the-app-selects-a-live-table-row-over-http-test
  (it
    "the app selects a live table row over http"
    (gw-hi/install!)
    (let [sid
          (str (random-uuid))

          view
          (hi/open-live! {:title "CI"
                          :session-id sid
                          :nodes [{:id "jobs"
                                   :type "table"
                                   :is-selectable true
                                   :selected-ids ["a"]
                                   :columns [{:id "job" :label "Job"}]
                                   :rows [{:id "a" :cells ["A"]} {:id "b" :cells ["B"]}]}]})

          view-id
          (:id view)]

      (try
        ;; the selected ids become ordinary durable live state
        (let [response
              (view-action-response sid view-id {:action "select" :node_id "jobs" :item_ids ["b"]})

              body
              (json-body response)]

          (expect (= 200 (:status response)))
          (expect (true? (get body "is_accepted")))
          (expect (= "select" (get body "action")))
          (expect (= ["b"] (get body "item_ids")))
          (expect (= ["b"] (get-in (gw-hi/live-view-of sid view-id) [:nodes 0 :selected-ids]))))
        ;; a stale row id is refused without moving the selection
        (let [response (view-action-response
                         sid
                         view-id
                         {:action "select" :node_id "jobs" :item_ids ["missing"]})]
          (expect (= 400 (:status response)))
          (expect (= ["b"] (get-in (gw-hi/live-view-of sid view-id) [:nodes 0 :selected-ids]))))
        ;; another session cannot select in this view
        (expect (= 404
                   (:status (view-action-response
                              (str (random-uuid))
                              view-id
                              {:action "select" :node_id "jobs" :item_ids ["a"]}))))
        (finally (hi/close-live! view-id))))))

(defdescribe
  a-live-view-is-always-stoppable-and-the-stop-carries-its-words-test
  (it
    "a live view is always stoppable and the stop carries its words"
    (gw-hi/install!)
    (recorded
      (fn []
        (with-events
          (fn [seen]
            (let [sid
                  (str (random-uuid))

                  view
                  (hi/open-live!
                    {:title "Migration"
                     :session-id sid
                     :nodes [{:id "now" :type "status" :text "Writing rows" :tone "running"}]})

                  view-id
                  (:id view)]

              (try
                ;; no view refuses the stop: it asks nothing, so nothing is left unanswered
                (let [body (json-body (view-action-response sid
                                                            view-id
                                                            {:action "interrupt"
                                                             :note
                                                             "wrong subnet — I will re-run it"}))]
                  (expect (true? (get body "is_accepted")))
                  (expect (= "interrupt" (get body "action")))
                  (expect (nil? (gw-hi/live-view-of sid view-id))))
                ;; and the run reads WHO stopped it, and why, before it reads the picture
                (expect (await-true
                          #(seq (live-events-of seen gateway-contract/view-close-event view-id))))
                (let [[[_ event]] (live-events-of seen gateway-contract/view-close-event view-id)]
                  (expect (= "interrupted" (get-in event ["result" "reason"])))
                  (expect (true? (get-in event ["result" "is_from_human"])))
                  (expect (= "wrong subnet — I will re-run it" (get-in event ["result" "note"])))
                  (expect (= ["now"]
                             (mapv #(get % "id") (get-in event ["result" "view" "nodes"])))))
                (finally (hi/close-live! view-id))))
            (let [sid
                  (str (random-uuid))

                  bare
                  (:id (hi/open-live! {:title "Sweep"
                                       :session-id sid
                                       :nodes [{:id "now" :type "status" :text "Sweeping"}]}))]

              (try
                ;; a stop with no note still says a person sent it
                (let [body (json-body (view-action-response sid bare {:action "interrupt"}))]
                  (expect (true? (get body "is_accepted")))
                  (expect (= "interrupt" (get body "action"))))
                (expect (await-true
                          #(seq (live-events-of seen gateway-contract/view-close-event bare))))
                (let [[[_ event]] (live-events-of seen gateway-contract/view-close-event bare)]
                  (expect (true? (get-in event ["result" "is_from_human"])))
                  (expect (nil? (get-in event ["result" "note"]))))
                (finally (hi/close-live! bare))))))))))

(defdescribe
  view-actions-use-one-kind-independent-route-test
  (it
    "a View kind is policy, not part of the action resource address"
    (let [match-by-path
          (requiring-resolve 'reitit.core/match-by-path)

          router
          ((rv 'router) "token" [])

          sid
          (str (random-uuid))

          view-id
          (str (random-uuid))

          match
          (fn [path]
            (match-by-path router path))

          action-handler
          #'views-api/view-action-handler

          action-match
          (match (str "/v1/sessions/" sid "/views/" view-id "/actions"))]

      (expect (some? action-handler))
      (expect (some? action-match))
      (expect (= (some-> action-handler
                         deref)
                 (get-in action-match [:data :post :handler])))
      ;; the obsolete kind/action-specific endpoints are gone
      (expect (nil? (match (str "/v1/sessions/" sid "/views/input/" view-id "/actions/submit"))))
      (expect (nil? (match (str "/v1/sessions/" sid "/views/live/" view-id "/actions/focus"))))
      (expect (nil? (match
                      (str "/v1/sessions/" sid "/views/live/" view-id "/actions/interrupt")))))))

;; The companion's own unit tests parse `live-view.fixture.json`, exactly as they
;; parse the form fixture above. That file is not written by hand either: it is
;; what the engine actually projects onto the wire for a view holding ONE OF EVERY
;; node kind, so a node type added to the spec and left out of the app ships as a
;; failure here rather than as a hole in somebody's running build.

(def ^:private live-fixture-spec
  "The live view whose wire projection the companion app's fixture holds."
  {:title "Fleet scan"
   :description "3 hosts · started 12:04"
   :session-id "5f0f4d0e-2f6f-4c8e-9a0e-2f9a1c0b7d31"
   :source "vis-fleet"
   :nodes
   [{:id "now" :type "status" :text "Scanning db-2" :detail "host 2 of 3" :tone "running"}
    {:id "swept" :type "progress" :label "Swept" :done 2 :total 3}
    {:id "score"
     :type "stat"
     :label "Findings"
     :stats [{:id "critical" :label "Critical" :value-text "1" :tone "error"}
             {:id "warnings" :label "Warnings" :value-text "4" :tone "warn"}]}
    {:id "phases"
     :type "steps"
     :label "Phases"
     :steps [{:id "collect" :label "Collect inventory" :tone "ok" :detail "3 hosts"}
             {:id "scan" :label "Scan packages" :tone "running"}
             {:id "report" :label "Write report" :tone "idle"}]}
    {:id "tail"
     :type "log"
     :label "Output"
     :lines ["db-1 · 0 critical" "db-2 · 1 critical (openssl)"]}
    ;; The one ROW in the fixture: the table and the paragraph that explains it
    ;; stand together, so a surface's layout is the ENGINE's projection and not
    ;; the app's guess — and the sentence carries the inline marks a human
    ;; string may hold.
    {:id "reading"
     :type "flex"
     :direction "row"
     :is-wrapping true
     :children
     [{:id "hosts"
       :type "table"
       :label "Hosts"
       :columns [{:id "host" :label "Host"} {:id "state" :label "State"}
                 {:id "findings" :label "Findings" :align "right"}]
       :rows [{:id "db-1" :cells ["db-1" "clean" "0"] :tone "ok"}
              {:id "db-2" :cells ["db-2" "critical" "1"] :tone "error"}]}
      {:id "why"
       :type "status"
       :label "Why"
       :tone "warn"
       :text
       "`db-2` needs **openssl 3.0.13**: its `libssl` is two releases behind the rest of the fleet, so the scan stopped short of writing the report."}]}
    {:id "links"
     :type "link"
     :label "Elsewhere"
     :links [{:id "run" :label "The run on GitHub" :target "https://example.com/run/42"}
             {:id "report" :label "report.md" :target-kind "path" :target "/tmp/report.md"}]}]})

(defn- companion-fixture-file
  "A Companion engine fixture, found from the repository root or a sub-project."
  [filename]
  (loop [dir (.getCanonicalFile (io/file (System/getProperty "user.dir")))]
    (when dir
      (let [f (io/file dir "apps/vis-companion/src/lib" filename)]
        (if (.isFile f) f (recur (.getParentFile dir)))))))

(defn- live-fixture-file [] (companion-fixture-file "live-view.fixture.json"))

(defn- without-mint
  "The view without the two values every view mints for ITSELF."
  [m]
  (dissoc m "id" "created_at"))

(defdescribe
  the-app-live-fixture-is-the-engines-own-projection-test
  (it
    "the app live fixture is the engines own projection"
    (let [view
          (live/materialize (hi/normalize-live-view live-fixture-spec))

          file
          (live-fixture-file)

          fixture
          (some-> file
                  slurp
                  wire/parse-json)]

      (expect (some? file))
      (when fixture
        ;; the companion parses engine bytes, not a hand-written lookalike
        (expect (= (without-mint (wire/parse-json (wire/json-str view))) (without-mint fixture)))
        ;; the two minted values are still there, because the app keys on them
        (expect (some? (parse-uuid (get fixture "id"))))
        (expect (pos-int? (get fixture "created_at")))
        ;; the engine and shared presentation fixtures cover every node type
        (let [presentation
              (wire/parse-json (slurp (io/resource "vis-contract/fixtures/live-primitives.json")))

              covered
              (set (map #(get % "type")
                        (mapcat #(tree-seq map?
                                           (fn [node]
                                             (get node "children"))
                                           %)
                                (concat (get fixture "nodes") (get presentation "nodes")))))]

          ;; every display, data and action component, and every layout group
          (expect (every? covered
                          (set (keys hi-spec/live-node-types))))
          ;; and an input inside a live view
          (expect (some (set (keys hi-spec/field-types)) covered)))))))

(defn- app-activity-fixture
  []
  (wire/->wire
    (activity/presentation
      {:state :running
       :counts {:running 1 :succeeded 1 :failed 0 :cancelled 0}
       :rows [{:id "call-1"
               :sequence 1
               :operation :grep
               :presenter :observation
               :classification :observation
               :state :succeeded
               :summary "18 matches"
               :duration-ms 41
               :resources []
               :evidence [{:kind :arguments :text "[{query: needle}]"}
                          {:kind :result :text "18 matches"}]}
              {:id "call-2"
               :sequence 2
               :operation :suite
               :presenter :tests
               :classification :verification
               :state :running
               :summary "suite"
               :result-summary "24 passed"
               :resources []
               :evidence [{:kind :arguments :text "suite"}]}]})))

(defn regenerate-activity-fixture!
  "Write the Activity fixture from the engine projection."
  []
  (spit "packages/vis-contract/resources/vis-contract/fixtures/activity.json"
        (str (json/write-str (app-activity-fixture) :indent true :escape-slash false) "\n")))

(defdescribe
  the-app-activity-fixture-is-the-host-projection-test
  (it
    "the app activity fixture is the host projection"
    (let [file (io/resource "vis-contract/fixtures/activity.json")]
      (expect (some? file))
      (when file
        (expect (= (app-activity-fixture) (wire/parse-json (slurp file)))
                "Run view-test/regenerate-activity-fixture! to write the fixture again.")))))

(defdescribe
  live-buttons-use-the-shared-http-action-test
  (it "live buttons use the shared http action"
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view
                (hi/open-live! {:title "Review"
                                :session-id sid
                                :nodes
                                [{:id "go" :type :button :label "Continue"}
                                 {:id "off" :type :button :label "Unavailable" :is-disabled true}]})

                id
                (:id view)]

            (try
              (expect (= 404
                         (:status (view-action-response (str (random-uuid))
                                                        id
                                                        {:action "activate" :node_id "go"}))))
              (expect (= 0 (get-in (gw-hi/live-view-of sid id) [:nodes 0 :clicks])))
              (let [response (view-action-response sid id {:action "activate" :node_id "go"})]
                (expect (= 200 (:status response)))
                (expect (true? (get (json-body response) "is_accepted")))
                (expect (= 1 (get-in (gw-hi/live-view-of sid id) [:nodes 0 :clicks]))))
              (let [response (view-action-response sid id {:action "activate" :node_id "off"})]
                (expect (= 200 (:status response)))
                (expect (false? (get (json-body response) "is_accepted")))
                (expect (= 0 (get-in (gw-hi/live-view-of sid id) [:nodes 1 :clicks]))))
              (expect (= 400
                         (:status
                           (view-action-response sid id {:action "activate" :node_id "missing"}))))
              (hi/close-live! id)
              (expect
                (= 404 (:status (view-action-response sid id {:action "activate" :node_id "go"}))))
              (finally (hi/close-live! id))))))))

(defdescribe
  owned-views-reach-the-app-over-http-test
  "A panel view lists under its session with the placement filter. No route
   lists or drives a view outside a session."
  (it
    "lists panel views by placement and has no machine view routes"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              router
              ((rv 'router) "token" [])

              match
              (fn [path]
                ((requiring-resolve 'reitit.core/match-by-path) router path))

              panel
              (binding [hi/*live-owner* {:extension "forge" :context (Object.)}]
                (hi/open-live! {:title "Agents"
                                :session-id sid
                                :placement "panel"
                                :key "agents"
                                :nodes [{:id "count" :type :stat :label "Agents" :value 2}]}))

              listed
              (fn [placement]
                (#'views-api/list-live-views-handler
                 {:path-params {:sid sid} :query-params {"placement" placement}}))

              ids
              (fn [response]
                (mapv #(get % "id") (get (json-body response) "views")))]

          (try (expect (= [(:id panel)] (ids (listed "panel"))))
               (expect (= [] (ids (listed "inline"))))
               (expect (= 400 (:status (listed "header"))))
               (expect (nil? (get-in (match "/v1/views/live") [:data :get :handler])))
               (expect (nil? (get-in (match (str "/v1/views/" (:id panel) "/actions"))
                                     [:data :post :handler])))
               (finally (hi/close-live! (:id panel)) (hi/flush-owned!))))))))

;; #421: an app is a live view attached to its session. People save drafts and Send
;; over the shared action route, and the app keeps its state after a restart.

(def ^:private app-patch
  (str "diff --git a/src/a.py b/src/a.py\n--- a/src/a.py\n+++ b/src/a.py\n"
       "@@ -1,2 +1,2 @@\n x = 1\n-y = 2\n+y = 3\n"))

(def ^:private app-line {"path" "src/a.py" "side" "new" "line" 2})

;; T18 user report: the review app needs its scope menu and actions in the diff
;; toolbar, and each of them must still press.
(defdescribe
  diff-toolbar-buttons-use-the-shared-http-action-test
  (it "buttons in a diff toolbar and its menu use the shared http action"
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                id
                (:id (hi/open-live! {:title "Review"
                                     :session-id sid
                                     :nodes [{:id "change"
                                              :type "diff"
                                              :patch app-patch
                                              :children
                                              [{:id "scope"
                                                :type "menu"
                                                :label "This session"
                                                :children
                                                [{:id "all" :type "button" :label "All changes"}]}
                                               {:id "refresh" :type "button" :label "Refresh"}]}]}))

                clicks
                (fn [path]
                  (get-in (gw-hi/live-view-of sid id) (into [:nodes 0 :children] path)))]

            (try (doseq [node-id ["refresh" "all"]]
                   (expect (true? (get (json-body (view-action-response sid
                                                                        id
                                                                        {:action "activate"
                                                                         :node_id node-id}))
                                       "is_accepted"))))
                 (expect (= 1 (clicks [1 :clicks])))
                 (expect (= 1 (clicks [0 :children 0 :clicks])))
                 (let [bad (hi/open-live! {:title "Bad"
                                           :session-id sid
                                           :nodes [{:id "d2"
                                                    :type "diff"
                                                    :patch app-patch
                                                    :children
                                                    [{:id "s" :type "status" :text "no"}]}]})]
                   (try (expect (= [:status :error] ((juxt :type :tone) (first (:nodes bad)))))
                        (finally (hi/close-live! (:id bad)))))
                 (finally (hi/close-live! id))))))))

(defn- app-op!
  "Cross one owner envelope of the py3 sandbox through the live seam."
  [envelope]
  (wire/parse-json (hi/live-json! (wire/json-str envelope) nil)))

(defn- open-app!
  "Open an app with a diff and a thread in session `sid`, and answer its view id.
   The diff shows `patch`."
  ([sid] (open-app! sid app-patch))
  ([sid patch]
   (get (app-op! {"op" "open"
                  "view" {"title" "Review"
                          "session_id" sid
                          "placement" "attachment"
                          "nodes"
                          [{"id" "change" "type" "diff" "patch" patch "new_revision" "def5678"}
                           {"id" "general" "type" "thread" "messages" []}]}})
        "view_id")))

(defn- app-view
  "The response of the one-view route for app `view-id` of session `sid`."
  [sid view-id]
  (#'views-api/live-view-handler {:path-params {:sid sid :view-id view-id}}))

(defn- app-node
  [response node-id]
  (some #(when (= node-id (get % "id")) %) (get-in (json-body response) ["view" "nodes"])))

(defn- app-ids
  "The ids of the apps that session `sid` lists: the archived ones with `archived`."
  [sid archived]
  (mapv #(get % "id")
        (get (json-body (#'views-api/list-live-views-handler
                         {:path-params {:sid sid}
                          :query-params {"placement" "attachment" "archived" (str archived)}}))
             "views")))

(defn- forget-app!
  "Drop the memory of app `view-id`, as a gateway restart does. Its record stays."
  [view-id]
  (swap! @#'hi/pending dissoc view-id)
  (swap! @#'hi/closed-apps dissoc view-id))

(defn- stored-patches
  "The `view.patch` events of `view-id` that the replay of session `sid` keeps."
  [sid view-id]
  (filterv #(and (= gateway-contract/view-patch-event (get % "type")) (= view-id (get % "view_id")))
    (state/events-since sid 0)))

(defn- journal-types
  "The event types of session `sid` in its cross-process journal file. A durable
   marker goes in first, so the FIFO writer has written every earlier frame."
  [sid]
  (state/append-event! sid "session.title_updated" {:title "marker"})
  (let [f (#'journal/session-file sid)]
    (mapv #(get (wire/parse-json %) "type") (str/split-lines (slurp f)))))

;; A game patches its app on every tick. Each frame was stored in the session
;; journal, so a long game filled the replay of the transcript with its frames.
(defdescribe
  app-patches-stay-out-of-the-journal-test
  (it "streams an app patch live and keeps it out of the replay and the journal"
      (gw-hi/install!)
      (recorded
        (fn []
          (with-events
            (fn [seen]
              (let [sid
                    (str (random-uuid))

                    view-id
                    (open-app! sid)]

                (app-op! {"op" "patch"
                          "view_id" view-id
                          "patch" {"ops" [{"op" "set"
                                           "node_id" "change"
                                           "patch" app-patch
                                           "new_revision" "fff0000"}]}})
                (gw-hi/flush-live-patches!)
                (expect (await-true
                          #(seq (live-events-of seen gateway-contract/view-patch-event view-id))))
                (expect (= [] (stored-patches sid view-id)))
                (let [types (journal-types sid)]
                  (expect (some #{"session.title_updated"} types))
                  (expect (not-any? #{gateway-contract/view-patch-event} types)))
                (journal/forget! sid)))))))
  (it "keeps the patch of a live view that is no app in the replay"
      (gw-hi/install!)
      (recorded (fn []
                  (let [sid
                        (str (random-uuid))

                        view-id
                        (:id (hi/open-live!
                               {:title "CI" :session-id sid :nodes [{:id "tail" :type "log"}]}))]

                    (try (hi/patch-live! view-id [{:op "append" :node-id "tail" :lines ["one"]}])
                         (gw-hi/flush-live-patches!)
                         (expect (= 1 (count (stored-patches sid view-id))))
                         (finally (hi/close-live! view-id))))))))

;; Report: a session with a long review opened slowly on a phone. The list of its
;; views carried the whole patch of the review, also when nobody opened the review.
(defdescribe
  app-list-summary-test
  (it "lists an app without its body on request, and another live view whole"
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                live-id
                (:id (hi/open-live!
                       {:title "CI" :session-id sid :nodes [{:id "tail" :type "log"}]}))

                answer
                (fn [summary]
                  (#'views-api/list-live-views-handler
                   {:path-params {:sid sid} :query-params {"summary" summary}}))

                listed
                (fn [summary]
                  (into {}
                        (map (juxt #(get % "id") identity))
                        (get (json-body (answer summary)) "views")))]

            (try (let [whole
                       (get (listed "false") view-id)

                       summary
                       (get (listed "true") view-id)]

                   (expect (seq (get whole "nodes")))
                   (expect (document/valid-json? "view" "live_view_summary" summary))
                   (expect (= "Review" (get summary "title")))
                   (expect (= (dissoc summary "is_summary")
                              (select-keys whole (keys (dissoc summary "is_summary")))))
                   ;; The body of an app is one read away.
                   (expect (some? (app-node (app-view sid view-id) "change")))
                   ;; A transcript shows a live view in place, so its entry stays whole.
                   (expect (seq (get-in (listed "true") [live-id "nodes"])))
                   (expect (= (get (listed "false") live-id) (get (listed "true") live-id)))
                   (expect (= 400 (:status (answer "yes")))))
                 (finally (hi/close-live! live-id))))))))

(def ^:private large-app-patch
  "A patch with more characters than a stream sends that asked for elided app patches."
  (str "diff --git a/big.txt b/big.txt\n--- /dev/null\n+++ b/big.txt\n@@ -0,0 +1,2000 @@\n"
       (apply str (repeat 2000 "+a line of the change\n"))))

(defn- set-app-patch!
  "Give the diff of app `view-id` the patch `patch`, and publish the frame."
  [view-id patch revision]
  (app-op! {"op" "patch"
            "view_id" view-id
            "patch" {"ops"
                     [{"op" "set" "node_id" "change" "patch" patch "new_revision" revision}]}})
  (gw-hi/flush-live-patches!))

;; Report: each step of a session sent the whole patch of the review to the phone,
;; also while the review was closed: 900,000 characters a step on a mobile network.
(defdescribe
  large-app-patch-elision-test
  (it "leaves the patch out of a large app frame, and says which seq the view has"
      (gw-hi/install!)
      (recorded
        (fn []
          (with-events
            (fn [seen]
              (let [sid
                    (str (random-uuid))

                    view-id
                    (open-app! sid)

                    frames
                    #(mapv second (live-events-of seen gateway-contract/view-patch-event view-id))]

                (set-app-patch! view-id app-patch "fff0000")
                (expect (await-true #(= 1 (count (frames)))))
                (set-app-patch! view-id large-app-patch "fff0001")
                (expect (await-true #(= 2 (count (frames)))))
                (let [[small large]
                      (frames)

                      elided
                      (gw-hi/elided-app-patch large)]

                  (expect (= small (gw-hi/elided-app-patch small)))
                  (expect (not (contains? elided "patch")))
                  (expect (= (get-in large ["patch" "seq"]) (get elided "last_seq")))
                  (expect (= (dissoc large "patch") (dissoc elided "is_elided" "last_seq")))
                  (expect (document/valid-json? "view"
                                                "patch_event"
                                                (select-keys elided
                                                             ["kind" "view_id" "first_seq"
                                                              "is_elided" "last_seq"])))
                  (expect (document/valid-json?
                            "view"
                            "patch_event"
                            (select-keys small ["kind" "view_id" "first_seq" "patch"]))))
                (journal/forget! sid)))))))
  (it "keeps a large patch of a live view that is no app"
      (gw-hi/install!)
      (recorded
        (fn []
          (with-events
            (fn [seen]
              (let [sid
                    (str (random-uuid))

                    view-id
                    (:id (hi/open-live!
                           {:title "CI" :session-id sid :nodes [{:id "tail" :type "log"}]}))]

                (try (hi/patch-live! view-id
                                     [{:op "append"
                                       :node-id "tail"
                                       :lines (vec (repeat 500 (apply str (repeat 60 "x"))))}])
                     (gw-hi/flush-live-patches!)
                     (expect (await-true #(seq (live-events-of seen
                                                               gateway-contract/view-patch-event
                                                               view-id))))
                     (let [frame (second (first (live-events-of seen
                                                                gateway-contract/view-patch-event
                                                                view-id)))]
                       (expect (= frame (gw-hi/elided-app-patch frame))))
                     (finally (hi/close-live! view-id)))))))))
  (it
    "elides only on a stream that asked with app_patches=elided"
    (gw-hi/install!)
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              view-id
              (open-app! sid)

              handler
              (requiring-resolve 'com.blockether.vis.internal.gateway.server/multi-events-handler)

              stream
              (fn [query]
                (let [out (java.io.ByteArrayOutputStream.)]
                  {:out out
                   :pump (future (try (ring-protocols/write-body-to-stream
                                        (:body (handler {:query-params (assoc query "sids" sid)
                                                         :headers {}}))
                                        {}
                                        out)
                                      (catch Throwable _ nil)))}))

              text
              #(String. (.toByteArray ^java.io.ByteArrayOutputStream (:out %)) "UTF-8")]

          (with-redefs-fn {#'state/soul (constantly {"id" sid})
                           #'state/session-exists? (constantly true)
                           #'instance/server-state (atom {})}
            (fn []
              (let [asked
                    (stream {"app_patches" "elided"})

                    plain
                    (stream {})]

                (try (expect (await-true #(every? (fn [one]
                                                    (str/includes? (text one) "subscription.ready"))
                                                  [asked plain])))
                     (set-app-patch! view-id large-app-patch "fff0001")
                     (expect (await-true #(every? (fn [one]
                                                    (str/includes? (text one) "view.patch"))
                                                  [asked plain])))
                     (expect (str/includes? (text asked) "\"is_elided\":true"))
                     (expect (not (str/includes? (text asked) "a line of the change")))
                     (expect (str/includes? (text plain) "a line of the change"))
                     (expect (not (str/includes? (text plain) "is_elided")))
                     (finally (run! #(future-cancel (:pump %)) [asked plain])
                              (journal/forget! sid)))))))))))

;; Report: a gateway restart sent the whole view of a large app to each stream two
;; times, only to say that its owner left and came back: 932,000 bytes each time.
(defdescribe
  large-app-open-summary-test
  (it "sends a large app without its body in view.open, and keeps a small app whole"
      (gw-hi/install!)
      (recorded
        (fn []
          (with-events
            (fn [seen]
              (let [sid
                    (str (random-uuid))

                    opened
                    #(second (first (live-events-of seen gateway-contract/view-open-event %)))

                    small
                    (opened (open-app! sid))

                    large
                    (opened (open-app! sid large-app-patch))

                    summary
                    (gw-hi/summarized-app-open large)]

                (expect (= small (gw-hi/summarized-app-open small)))
                (expect (seq (get-in large ["view" "nodes"])))
                (expect (= (dissoc (get large "view") "nodes" "log" "submissions" "agent_note")
                           (dissoc (get summary "view") "is_summary")))
                (expect (= (dissoc large "view") (dissoc summary "view")))
                (expect (document/valid-json? "view" "live_view_summary" (get summary "view")))
                (doseq [event [large summary]]
                  (expect (document/valid-json? "view"
                                                "open_event"
                                                (select-keys event ["kind" "view_id" "view"]))))
                (journal/forget! sid)))))))
  (it "keeps a large live view that is no app"
      (gw-hi/install!)
      (recorded
        (fn []
          (with-events
            (fn [seen]
              (let [sid
                    (str (random-uuid))

                    view-id
                    (:id (hi/open-live! {:title "CI"
                                         :session-id sid
                                         :nodes [{:id "note"
                                                  :type "text"
                                                  :text (apply str (repeat 30000 "x"))}]}))]

                (try (let [frame (second (first (live-events-of seen
                                                                gateway-contract/view-open-event
                                                                view-id)))]
                       (expect (some? frame))
                       (expect (= frame (gw-hi/summarized-app-open frame))))
                     (finally (hi/close-live! view-id)))))))))
  (it "summarizes only on a stream that asked with app_opens=summary"
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                handler
                (requiring-resolve 'com.blockether.vis.internal.gateway.server/multi-events-handler)

                stream
                (fn [query]
                  (let [out (java.io.ByteArrayOutputStream.)]
                    {:out out
                     :pump (future (try (ring-protocols/write-body-to-stream
                                          (:body (handler {:query-params (assoc query "sids" sid)
                                                           :headers {}}))
                                          {}
                                          out)
                                        (catch Throwable _ nil)))}))

                text
                #(String. (.toByteArray ^java.io.ByteArrayOutputStream (:out %)) "UTF-8")]

            (with-redefs-fn {#'state/soul (constantly {"id" sid})
                             #'state/session-exists? (constantly true)
                             #'instance/server-state (atom {})}
              (fn []
                (let [asked
                      (stream {"app_opens" "summary"})

                      plain
                      (stream {})]

                  (try (expect (await-true #(every? (fn [one]
                                                      (str/includes? (text one)
                                                                     "subscription.ready"))
                                                    [asked plain])))
                       (open-app! sid large-app-patch)
                       (expect (await-true #(every? (fn [one]
                                                      (str/includes? (text one) "view.open"))
                                                    [asked plain])))
                       (expect (str/includes? (text asked) "\"is_summary\":true"))
                       (expect (not (str/includes? (text asked) "a line of the change")))
                       (expect (str/includes? (text plain) "a line of the change"))
                       (expect (not (str/includes? (text plain) "is_summary")))
                       (finally (run! #(future-cancel (:pump %)) [asked plain])
                                (journal/forget! sid)))))))))))

;; Report: a phone that showed a long review read the whole view again after each
;; change of one file: 955,000 characters a step.
(defn- held-in
  "The value that the view of route answer `response` has for a node id and a wire
   key, as [[hi-spec/resolved-delta]] asks for it."
  [response]
  (let [nodes
        (fn nodes [node]
          (cons node (mapcat nodes (get node "children"))))

        by-id
        (into {}
              (map (juxt #(get % "id") identity))
              (mapcat nodes (get-in (json-body response) ["view" "nodes"])))]

    (fn [id k]
      (get-in by-id [id k]))))

(defn- app-patch!
  "Send the operations `ops` to app `view-id` as one patch, and publish the frame."
  [view-id ops]
  (app-op! {"op" "patch" "view_id" view-id "patch" {"ops" ops}})
  (gw-hi/flush-live-patches!))

(defn- app-answer
  "The answer of the one-view route for app `view-id` to a reader that has seq `since`."
  [sid view-id since]
  (#'views-api/live-view-handler
   {:path-params {:sid sid :view-id view-id}
    :query-params (cond-> {}
                    since
                    (assoc "since" (str since)))}))

(defn- with-large-app
  "Call `f` with a session id, the id of an app whose diff has `large-app-patch`, and
   the answer of a whole read of it."
  [f]
  (gw-hi/install!)
  (recorded (fn []
              (let [sid
                    (str (random-uuid))

                    view-id
                    (open-app! sid)]

                (set-app-patch! view-id large-app-patch "fff0001")
                (f sid view-id (app-answer sid view-id nil))))))

(def ^:private large-app-lines (str/split-lines large-app-patch))

(defn- large-patch-with
  "`large-app-patch` with line `line` before each line index of `places`."
  [line & places]
  (str (str/join "\n"
                 (reduce (fn [lines at]
                           (into (conj (subvec lines 0 at) line) (subvec lines at)))
                         large-app-lines
                         (sort > places)))
       "\n"))

(defdescribe
  app-view-delta-test
  (it
    "answers a reader that is behind with the edits of the long string"
    (with-large-app
      (fn [sid view-id first-read]
        (let [answer
              #(app-answer sid view-id %)

              first-seq
              (get-in (json-body first-read) ["view" "seq"])

              second-patch
              (large-patch-with "+one new line" 900)

              _
              (set-app-patch! view-id second-patch "fff0002")

              body
              (json-body (answer first-seq))

              [delta]
              (get body "patches")

              [splice]
              (get delta "splices")]

          (expect (= 1 (count (get body "patches"))))
          (expect (document/valid-json? "view" "view_delta" delta))
          (expect (= [{"op" "set" "node_id" "change" "new_revision" "fff0002"}]
                     (get-in delta ["patch" "ops"])))
          (expect (= (.hashCode ^String large-app-patch) (get splice "base_hash")))
          (expect (= second-patch (hi-spec/edited-string large-app-patch (get splice "edits"))))
          (expect (< (count (wire/json-str body)) 1000))
          ;; Two frames behind: both frames come, oldest first.
          (set-app-patch! view-id large-app-patch "fff0003")
          (let [deltas (get (json-body (answer first-seq)) "patches")]
            (expect (= ["fff0002" "fff0003"]
                       (mapv #(get-in % ["patch" "ops" 0 "new_revision"]) deltas)))
            (expect (= large-app-patch
                       (reduce (fn [text delta]
                                 (hi-spec/edited-string text (get-in delta ["splices" 0 "edits"])))
                               large-app-patch
                               deltas)))
            ;; A reader that has the newest frame has nothing to apply.
            (expect (= {"patches" []} (json-body (answer (get-in (peek deltas) ["patch" "seq"]))))))
          ;; The frames after seq 0 hold the whole patch: the view is not longer.
          (expect (= large-app-patch (get (app-node (answer 0) "change") "patch")))
          (expect (= 400 (:status (answer "soon"))))))))
  (it "gives one edit for each changed place, so the text between them stays out"
      (with-large-app
        (fn [sid view-id first-read]
          (let [target
                (large-patch-with "+a new line" 100 1900)

                _
                (set-app-patch! view-id target "fff0002")

                body
                (json-body (app-answer sid view-id (get-in (json-body first-read) ["view" "seq"])))

                edits
                (get-in body ["patches" 0 "splices" 0 "edits"])]

            (expect (= 2 (count edits)))
            (expect (= target (hi-spec/edited-string large-app-patch edits)))
            (expect (< (count (wire/json-str body)) 1000))))))
  (it
    "has the base of the first frame after a restart"
    (with-large-app
      (fn [sid view-id first-read]
        ;; A restart drops the kept frames. The app has its strings.
        (reset! @#'gw-hi/deltas {})
        (let [target
              (large-patch-with "+a new line" 900)

              _
              (set-app-patch! view-id target "fff0002")

              body
              (json-body (app-answer sid view-id (get-in (json-body first-read) ["view" "seq"])))]

          (expect (= target
                     (hi-spec/edited-string large-app-patch
                                            (get-in body ["patches" 0 "splices" 0 "edits"]))))
          (expect (< (count (wire/json-str body)) 1000))))))
  (it "gives a node that comes again as edits of the string that it had"
      (with-large-app
        (fn [sid view-id first-read]
          (let [target
                (large-patch-with "+a new line" 900)

                _
                (app-patch! view-id
                            [{"op" "remove-node" "node_id" "change"}
                             {"op" "add-node"
                              "node_spec"
                              {"id" "change" "type" "diff" "label" "Again" "patch" target}}])

                body
                (json-body (app-answer sid view-id (get-in (json-body first-read) ["view" "seq"])))

                [delta]
                (get body "patches")

                patch
                (hi-spec/resolved-delta (held-in first-read) delta)]

            (expect (document/valid-json? "view" "view_delta" delta))
            (expect (= ["change"] (mapv #(get % "node_id") (get delta "splices"))))
            (expect (< (count (wire/json-str body)) 1000))
            (expect (document/valid-json? "view" "live_patch" patch))
            (expect (= target (get-in patch ["ops" 1 "node_spec" "patch"])))
            (expect (= target (get (app-node (app-answer sid view-id nil) "change") "patch")))
            ;; A reader whose string is another one gets no patch from the delta.
            (expect (nil? (hi-spec/resolved-delta (constantly target) delta)))))))
  (it "answers a reader that is many small frames behind"
      (with-large-app
        (fn [sid view-id first-read]
          (dotimes [n 40]
            (app-patch! view-id [{"op" "set" "node_id" "change" "new_revision" (str "rev" n)}]))
          (let [since
                (get-in (json-body first-read) ["view" "seq"])

                deltas
                (get (json-body (app-answer sid view-id since)) "patches")]

            (expect (= (mapv #(str "rev" %) (range 40))
                       (mapv #(get-in % ["patch" "ops" 0 "new_revision"]) deltas)))))))
  (it "gives the frame of the shared samples that the Companion and the TUI apply"
      (let [{:strs [delta delta_fold]}
            (wire/parse-json (slurp (io/resource "vis-contract/fixtures/view.json")))

            {:strs [base target frame]}
            delta

            [splice]
            (get frame "splices")]

        (expect (document/valid-json? "view" "view_delta" frame))
        (expect (= (.hashCode ^String base) (get splice "base_hash")))
        (expect (= (get splice "edits") (wire/->wire (gw-hi/string-edits base target))))
        (let [{:strs [view frame patch]}
              delta_fold

              held
              (held-in {:body (wire/json-str {"view" view})})

              base
              (held "change" "patch")]

          (expect (document/valid-json? "view" "view_delta" frame))
          (expect (document/valid-json? "view" "live_patch" patch))
          (expect (= patch (hi-spec/resolved-delta held frame)))
          (expect (= (get-in frame ["splices" 0 "edits"])
                     (wire/->wire
                       (gw-hi/string-edits base (get-in patch ["ops" 1 "node_spec" "patch"]))))))))
  (it
    "gives edits that rebuild the target, also next to surrogate pairs"
    (let [random
          (java.util.Random. 7)

          pieces
          ["a" "b" "\n" "é" "😀" "𝄞"]

          text
          (fn [most]
            (apply str
              (repeatedly (.nextInt random (int most))
                          #(nth pieces (.nextInt random (count pieces))))))

          rebuilds?
          (fn [base target]
            (let [edits (wire/->wire (gw-hi/string-edits base target))]
              (and (= target (hi-spec/edited-string base edits))
                   ;; An edit that splits a pair does not come back from UTF-8 as it was.
                   (every? #(= (get % "insert")
                               (String. (.getBytes ^String (get % "insert") "UTF-8") "UTF-8"))
                           edits))))]

      (dotimes [_ 3000]
        (let [start (text 8)
              end (text 8)]

          (expect (rebuilds? (str start (text 8) end) (str start (text 8) end)))))
      ;; Texts of many lines, with changes in some places.
      (dotimes [_ 300]
        (let [lines (vec (repeatedly 40 #(text 6)))
              changed (reduce (fn [lines _]
                                (let [at (.nextInt random (count lines))]
                                  (case (.nextInt random 3)
                                    0
                                    (assoc lines at (text 6))

                                    1
                                    (into (conj (subvec lines 0 at) (text 6)) (subvec lines at))

                                    (into (subvec lines 0 at) (subvec lines (inc at))))))
                              lines
                              (range (.nextInt random 6)))]

          (expect (rebuilds? (str/join "\n" lines) (str/join "\n" changed)))))
      ;; More changed lines than the search for the shortest change takes.
      (expect (rebuilds? (apply str (map #(str "old " % "\n") (range 2000)))
                         (apply str (map #(str "new " % "\n") (range 2000))))))))

;; Review of this release: a reader that folded a `since` answer got another view
;; than a whole read gives.
(defdescribe
  app-view-delta-order-test
  (it "keeps a set after the group of its node comes again"
      (with-large-app
        (fn [sid view-id _]
          (let [box
                (fn [text]
                  {"id" "box"
                   "type" "flex"
                   "children" [{"id" "note" "type" "paragraph" "text" text}]})

                _
                (app-patch! view-id [{"op" "add-node" "node_spec" (box "zero")}])

                since
                (get-in (json-body (app-answer sid view-id nil)) ["view" "seq"])

                _
                (app-patch! view-id
                            [{"op" "set" "node_id" "note" "text" "one"}
                             {"op" "remove-node" "node_id" "box"}
                             {"op" "add-node" "node_spec" (box "two")}
                             {"op" "set" "node_id" "note" "text" "three"}])

                ops
                (get-in (json-body (app-answer sid view-id since)) ["patches" 0 "patch" "ops"])]

            (expect (= {"op" "set" "node_id" "note" "text" "three"} (last ops)))))))
  ;; Review: the frame took the string that its own `add-node` gave as the string
  ;; before the frame. No reader holds it, so each reader took the whole app.
  (it "gives a reader a patch for a node that one frame adds and then changes"
      ;; The tick publishes a frame 100 ms after its first patch. Stop the tick, so that a
      ;; slow machine cannot put the two patches into two frames.
      (with-redefs-fn {#'gw-hi/live-flush-ms 3600000}
        #(with-large-app
           (fn [sid view-id first-read]
             (let [text
                   (apply str (repeat 3600 "ten chars "))

                   _
                   (app-op! {"op" "patch"
                             "view_id" view-id
                             "patch" {"ops" [{"op" "add-node"
                                              "node_spec"
                                              {"id" "note" "type" "paragraph" "text" text}}]}})

                   _
                   (app-patch! view-id [{"op" "set" "node_id" "note" "text" (str text "more")}])

                   [delta]
                   (get (json-body
                          (app-answer sid view-id (get-in (json-body first-read) ["view" "seq"])))
                        "patches")

                   patch
                   (hi-spec/resolved-delta (held-in first-read) delta)]

               (expect (= (str text "more") (get-in patch ["ops" 1 "text"]))))))))
  (it "gives the whole app to a reader after a new owner changes its icon"
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                open!
                (fn [icon]
                  (get (app-op! {"op" "open"
                                 "view" (cond-> {"title" "Review"
                                                 "session_id" sid
                                                 "placement" "attachment"
                                                 "key" "review"
                                                 "nodes" [{"id" "change"
                                                           "type" "diff"
                                                           "patch" app-patch
                                                           "new_revision" "def5678"}]}
                                          icon
                                          (assoc "icon" icon))})
                       "view_id"))

                view-id
                (open! nil)

                _
                (set-app-patch! view-id large-app-patch "fff0001")

                held
                (get-in (json-body (app-answer sid view-id nil)) ["view" "seq"])]

            (try (expect (= view-id (open! "review")))
                 (expect (= [(inc held) "review"]
                            (mapv #(get-in (json-body (app-answer sid view-id held)) ["view" %])
                                  ["seq" "icon"])))
                 (finally (hi/close-live! view-id))))))))

;; A game's app froze in every surface after a few minutes while its record kept
;; growing: a flush that took the frame during a patch left the next frame without
;; a scheduled flush, and no later patch scheduled one.
(defdescribe
  live-patch-flush-race-test
  (it
    "schedules a flush for a frame that a flush emptied during the patch"
    (let [buffered
          @#'gw-hi/buffered

          sid
          (str (random-uuid))

          view-id
          (str (random-uuid))

          buffer!
          (fn [n]
            (#'gw-hi/buffer-patch!
             sid
             view-id
             {:seq n :ops [{:op :set :node-id "state" :text (str n)}]}
             true
             false
             nil))

          coalesce
          @#'gw-hi/coalesce

          raced
          (atom false)]

      (buffer! 1)
      (with-redefs [gw-hi/coalesce (fn [ops op]
                                     ;; The first fold waits until the scheduled flush has taken
                                     ;; the frame, as the flusher thread does in a live game.
                                     (when (compare-and-set! raced false true)
                                       (await-true #(nil? (get @buffered view-id))))
                                     (coalesce ops op))]
        (buffer! 2))
      (expect (await-true #(nil? (get @buffered view-id))))
      (journal/forget! sid))))

(defdescribe
  app-attachments-over-http-test
  (it "acks a saved draft with its seq and restores it after a restart"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                ack
                (json-body
                  (view-action-response
                    sid
                    view-id
                    {"action" "draft" "node_id" "change" "anchor" app-line "body" "Rename y"}))

                seq-now
                #(get-in (json-body (app-view sid view-id)) ["view" "seq"])]

            (expect (true? (get ack "is_accepted")))
            (expect (string? (get ack "thread_id")))
            (expect (= (get ack "seq") (seq-now)))
            (forget-app! view-id)
            (expect (= "Rename y"
                       (get-in (app-node (app-view sid view-id) "change") ["threads" 0 "draft"])))
            (expect (= (get ack "seq") (seq-now)))))))
  ;; User report: the status of an app could not end when a person answered a comment.
  (it
    "gives the owner one draft event for each draft that changed a thread"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              view-id
              (open-app! sid)

              draft!
              #(json-body
                 (view-action-response sid view-id (merge {"action" "draft" "node_id" "change"} %)))

              thread-id
              (get (draft! {"anchor" app-line "body" "Rename y"}) "thread_id")

              ;; The same text changes nothing, so the owner hears nothing.
              _
              (draft! {"thread_id" thread-id "body" "Rename y"})

              events
              (get (app-op! {"op" "events" "view_id" view-id "after" 0 "timeout_ms" 0}) "events")]

          (expect (= [["draft" "change" thread-id]]
                     (mapv (juxt #(get % "type") #(get % "node_id") #(get % "thread_id"))
                           events)))))))
  ;; User report: a comment on several lines failed with "Failed" in the app.
  (it "saves a draft on a range of lines and keeps its first line"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                lines
                {"path" "src/a.py" "side" "new" "start_line" 1 "line" 2}

                ack
                (json-body (view-action-response
                             sid
                             view-id
                             {"action" "draft" "node_id" "change" "anchor" lines "body" "Join"}))]

            (expect (true? (get ack "is_accepted")))
            (expect (= lines
                       (get-in (app-node (app-view sid view-id) "change")
                               ["threads" 0 "anchor"])))))))
  ;; User request: a review comment shows in the composer, goes with the next
  ;; message and is gone after the send.
  (it
    "puts the drafts that the composer sends into the turn and removes them"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              view-id
              (get (app-op!
                     {"op" "open"
                      "view" {"title" "Review"
                              "session_id" sid
                              "placement" "attachment"
                              "nodes" [{"id" "change"
                                        "type" "diff"
                                        "patch" app-patch
                                        "new_revision" "def5678"
                                        "threads" [{"id" "finding"
                                                    "anchor" app-line
                                                    "messages" [{"id" "m1"
                                                                 "author" {"kind" "extension"
                                                                           "name" "vis-review"}
                                                                 "created_at" 1
                                                                 "body"
                                                                 "error ruff: unused import"}]}]}
                                       {"id" "general" "type" "thread" "messages" []}]}})
                   "view_id")

              draft!
              #(view-action-response sid view-id (merge {"action" "draft" "node_id" "change"} %))

              comment
              (get (json-body (draft! {"anchor"
                                       {"path" "src/a.py" "side" "new" "start_line" 1 "line" 2}
                                       "body" "Join these"}))
                   "thread_id")

              _
              (draft! {"thread_id" "finding" "body" ""})

              _
              (view-action-response sid
                                    view-id
                                    {"action" "draft" "node_id" "general" "body" "Not yet"})

              chips
              (fn []
                (->> (gw-hi/live-views sid nil false true)
                     (some #(when (= view-id (:id %)) (:drafts %)))
                     (mapv :thread-id)))

              turns
              (atom [])]

          (expect (= ["finding" comment "general"] (chips)))
          (with-redefs [state/submit-turn! (fn [_ opts]
                                             (swap! turns conj opts)
                                             {:turn (fixture/turn {:turn_id "t1"})})]
            (#'turns-api/submit-turn-handler
             {:path-params {:sid sid}
              :body (body-stream {"request" "Fix [COMMENT a.py:1-2] these"
                                  "display_request" "Fix [COMMENT a.py:1-2] these"
                                  "comments" [{"view_id" view-id
                                               "node_id" "change"
                                               "thread_id" comment
                                               "reference" "[COMMENT a.py:1-2]"}
                                              {"view_id" view-id
                                               "node_id" "change"
                                               "thread_id" "finding"}]})}))
          (expect (= (str "Fix [COMMENT a.py:1-2] these\n\nComments in Review:\n"
                          "- src/a.py:2: error ruff: unused import\n"
                          "- [COMMENT a.py:1-2] src/a.py:1-2: Join these")
                     (:request (first @turns))))
          (expect (= (:request (first @turns)) (:display-request (first @turns))))
          (expect (= ["general"] (chips)))
          (expect (= ["finding"]
                     (mapv #(get % "id")
                           (get (app-node (app-view sid view-id) "change") "threads"))))))))
  (it "restores the value of each input type after a restart"
      ;; #421: a replayed record kept the field type as text. A saved value then
      ;; failed its domain check, and the app list of the session threw.
      (recorded
        (fn []
          (doseq [[node value] [[{"type" "multiline"} "First line\nSecond line"]
                                [{"type" "plaintext"} "abc"] [{"type" "checkbox"} true]
                                [{"type" "select"
                                  "options" [{"value" "a" "label" "A"} {"value" "b" "label" "B"}]}
                                 "b"]]]
            (let [sid (str (random-uuid))
                  view-id (get (app-op! {"op" "open"
                                         "view" {"title" "Form"
                                                 "session_id" sid
                                                 "placement" "attachment"
                                                 "nodes"
                                                 [(merge {"id" "in" "label" "In"} node)
                                                  {"id" "general" "type" "thread" "messages" []}]}})
                               "view_id")
                  changed (view-action-response sid
                                                view-id
                                                {"action" "change" "node_id" "in" "value" value})]

              (expect (= 200 (:status changed)))
              (forget-app! view-id)
              (expect (= value (get (app-node (app-view sid view-id) "in") "value")))
              (expect (= [view-id] (app-ids sid false))))))))
  (it "skips an app whose record does not replay and lists the others"
      ;; #421: one broken record must not break the app list of its session.
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                kept
                (open-app! sid)

                broken
                (open-app! sid)]

            ;; No app accepts this write: only an input takes a value.
            (spit (sink/view-file sid broken)
                  (str (wire/json-str
                         {"kind" "patch"
                          "patch" {"seq" 99
                                   "ops" [{"op" "set-value" "node_id" "general" "value" "x"}]}})
                       "\n")
                  :append
                  true)
            (forget-app! kept)
            (forget-app! broken)
            (expect (= [kept] (app-ids sid false)))
            (expect (= 404 (:status (app-view sid broken))))))))
  (it "refuses a reply and a receipt step on a closed app"
      ;; #421: a write to a closed app answered the ended picture and wrote nothing.
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)]

            (app-op! {"op" "close" "view_id" view-id})
            (doseq [envelope [{"op" "reply" "view_id" view-id "node_id" "general" "body" "Done"}
                              {"op" "submission"
                               "view_id" view-id
                               "submission_id" "send-1"
                               "status" "answered"}]]
              (expect (re-find #"closed and read-only"
                               (try (app-op! envelope)
                                    "accepted"
                                    (catch clojure.lang.ExceptionInfo e (ex-message e))))))))))
  (it "answers one receipt for a retried Send"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                send
                {"action" "submit" "values" {} "idempotency_key" (str "send-" (random-uuid))}

                receipt-id
                #(get-in (json-body (view-action-response sid view-id send)) ["submission" "id"])

                first-id
                (receipt-id)]

            (expect (string? first-id))
            (expect (= first-id (receipt-id)))
            (expect (= [first-id]
                       (mapv #(get % "id")
                             (get-in (json-body (app-view sid view-id))
                                     ["view" "submissions"]))))))))
  (it "gives the owner one Send event with its receipt id and its comments"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                _
                (view-action-response sid
                                      view-id
                                      {"action" "draft" "node_id" "general" "body" "Ship it?"})

                receipt-id
                (get-in (json-body (view-action-response sid
                                                         view-id
                                                         {"action" "submit"
                                                          "values" {}
                                                          "idempotency_key" "send-event"}))
                        ["submission" "id"])

                events
                (get (app-op! {"op" "events" "view_id" view-id "after" 0 "timeout_ms" 0}) "events")

                sends
                (filterv #(= "submit" (get % "type")) events)]

            (expect (= [receipt-id] (mapv #(get % "submission_id") sends)))
            (expect (= [["general" "Ship it?"]]
                       (mapv (juxt #(get % "node_id") #(get % "body"))
                             (get (first sends) "comments"))))))))
  (it "hands a Send of a sandbox app to its session as one bounded turn"
      ;; #421: nothing told the agent that a person pressed Send in its app.
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)

                turns
                (atom [])]

            (with-redefs [state/submit-turn! (fn [turn-sid opts]
                                               (swap! turns conj [turn-sid opts])
                                               {:turn {:turn_id (str "turn-" (count @turns))}})]
              (view-action-response sid
                                    view-id
                                    {"action" "draft" "node_id" "general" "body" "Ship it?"})
              (let [send {"action" "submit" "values" {} "idempotency_key" "send-to-session"}
                    receipt-id (get-in (json-body (view-action-response sid view-id send))
                                       ["submission" "id"])
                    status #(some (fn [receipt]
                                    (when (= receipt-id (get receipt "id")) (get receipt "status")))
                                  (get-in (json-body (app-view sid view-id))
                                          ["view" "submissions"]))]

                (expect (await-true #(= "delivered" (status))))
                ;; A retried Send answers the first receipt and queues no second turn.
                (view-action-response sid view-id send)
                (await @#'hi/session-sends)
                (expect (= 1 (count @turns)))
                (let [[turn-sid opts] (first @turns)]
                  (expect (= sid turn-sid))
                  (expect (str/includes? (:request opts) receipt-id))
                  (expect (str/includes? (:request opts) view-id))
                  (expect (str/includes? (:request opts) "1 comment, 0 values"))
                  (expect (not (str/includes? (:request opts) "Ship it?")))
                  (expect (< (count (:request opts)) 1000))
                  (expect (= (str "app-send:" view-id ":" receipt-id) (:idempotency-key opts)))
                  (expect (= "Sent from the app \"Review\": 1 comment, 0 values"
                             (:display-request opts))))))))))
  (it "keeps a Send accepted when its session does not take the turn"
      ;; #421: a refused delivery must never show the Send as delivered.
      (gw-hi/install!)
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (open-app! sid)]

            (with-redefs [state/submit-turn! (constantly {:error :session-not-found})]
              (let [receipt-id (get-in (json-body (view-action-response sid
                                                                        view-id
                                                                        {"action" "submit"
                                                                         "values" {}
                                                                         "idempotency_key"
                                                                         "send-refused"}))
                                       ["submission" "id"])]
                (await @#'hi/session-sends)
                (expect (= ["accepted"]
                           (keep #(when (= receipt-id (get % "id")) (get % "status"))
                                 (get-in (json-body (app-view sid view-id))
                                         ["view" "submissions"]))))))))))
  (it
    "refuses a stale base_seq and a draft of an older revision"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              view-id
              (open-app! sid)

              draft
              (fn [body extra]
                (view-action-response sid
                                      view-id
                                      (merge {"action" "draft" "node_id" "general" "body" body}
                                             extra)))

              seen
              (get (json-body (draft "one" {})) "seq")

              _
              (draft "two" {"base_seq" seen})

              stale
              (draft "three" {"base_seq" seen})]

          (expect (= 200 (:status stale)))
          (expect (= "conflict" (get (json-body stale) "reason")))
          (expect (= "two" (get (app-node (app-view sid view-id) "general") "draft")))
          (app-op! {"op" "patch"
                    "view_id" view-id
                    "patch"
                    {"ops"
                     [{"op" "set" "node_id" "change" "patch" app-patch "new_revision" "fff0000"}]}})
          (let [old (view-action-response sid
                                          view-id
                                          {"action" "draft"
                                           "node_id" "change"
                                           "anchor" app-line
                                           "body" "x"
                                           "revision" "def5678"})]
            (expect (= 200 (:status old)))
            (expect (= "stale_revision" (get (json-body old) "reason"))))))))
  (it "hides an app from another session"
      (recorded (fn []
                  (let [sid
                        (str (random-uuid))

                        other
                        (str (random-uuid))

                        view-id
                        (open-app! sid)]

                    (expect (= 404 (:status (app-view other view-id))))
                    (expect (= 404
                               (:status (view-action-response
                                          other
                                          view-id
                                          {"action" "draft" "node_id" "general" "body" "x"}))))
                    (expect (= [] (app-ids other false)))))))
  (it "keeps a closed app readable and read-only, and lists an archived app apart"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                closed
                (open-app! sid)

                archived
                (open-app! sid)]

            (view-action-response sid closed {"action" "draft" "node_id" "general" "body" "kept"})
            (app-op! {"op" "close" "view_id" closed})
            (expect (true? (get (app-op! {"op" "archive" "view_id" archived}) "is_archived")))
            (expect (= [closed] (app-ids sid false)))
            (expect (= [archived] (app-ids sid true)))
            (let [late (view-action-response sid
                                             closed
                                             {"action" "draft" "node_id" "general" "body" "late"})]
              (expect (= 200 (:status late)))
              (expect (= "closed" (get (json-body late) "reason"))))
            (forget-app! closed)
            (expect (true? (get-in (json-body (app-view sid closed)) ["view" "is_closed"])))
            (expect (= "kept" (get (app-node (app-view sid closed) "general") "draft"))))))))

;; Live app surfaces: the TUI and the Companion read where an app shows from these
;; routes, so the person's choice for one app must reach both readers.
(defdescribe
  app-surfaces-route-test
  (it
    "lists a keyed app with the person's choice over its declaration"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              setting
              "app_sandbox_board_session"

              view-id
              (get (app-op! {"op" "open"
                             "view" {"title" "Board"
                                     "session_id" sid
                                     "placement" "attachment"
                                     "key" "board"
                                     "surfaces" {"session" "chat"}
                                     "nodes" [{"id" "go" "type" "button" "label" "Go"}]}})
                   "view_id")

              one
              (fn []
                (get (json-body (app-view sid view-id)) "view"))

              listed
              (fn []
                (mapv #(get % "surfaces")
                      (get (json-body (#'views-api/list-live-views-handler
                                       {:path-params {:sid sid}
                                        :query-params {"placement" "attachment"}}))
                           "views")))]

          (try (expect (= {"inline" true "session" "chat"} (get (one) "surfaces")))
               (expect (= "app_sandbox_board" (get (one) "settings_key")))
               (binding [toggles/*persist-writes* false]
                 (toggles/set-value! setting "sidebar"))
               (expect (= {"inline" true "session" "sidebar"} (get (one) "surfaces")))
               (expect (= [{"inline" true "session" "sidebar"}] (listed)))
               (finally (swap! @#'toggles/state dissoc setting) (hi/close-live! view-id)))))))
  (it
    "gives the apps of one settings name one pair of settings"
    (recorded
      (fn []
        (let [sid
              (str (random-uuid))

              open!
              (fn [view]
                (get (app-op! {"op" "open"
                               "view" (merge {"session_id" sid
                                              "placement" "attachment"
                                              "nodes" [{"id" "go" "type" "button" "label" "Go"}]}
                                             view)})
                     "view_id"))

              named
              (fn [k]
                {"title" "Tally" "key" k "settings_name" "tally"})

              ids
              (mapv (comp open! named) ["tally-a" "tally-b"])

              ;; An app that was open before its owner named its settings.
              unnamed
              (open! {"title" "Count" "key" "tally-c"})

              settings-key
              #(get-in (json-body (app-view sid %)) ["view" "settings_key"])]

          (try (expect (= ["app_sandbox_tally" "app_sandbox_tally"] (mapv settings-key ids)))
               (expect (= ["app_sandbox_tally_inline"]
                          (keep #(when (= "Tally: in the chat" (:label %)) (:id %))
                                (toggles/registered-toggles))))
               (expect (= "app_sandbox_tally_c" (settings-key unnamed)))
               (expect (= unnamed (open! (named "tally-c"))))
               (expect (= "app_sandbox_tally" (settings-key unnamed)))
               (finally (run! hi/close-live! (conj ids unnamed))))))))
  (it "refuses surfaces on a view that is no app"
      (recorded (fn []
                  (expect (str/includes? (try (hi/open-live!
                                                {:title "Build"
                                                 :session-id (str (random-uuid))
                                                 :surfaces {:inline true}
                                                 :nodes
                                                 [{:id "n" :type :stat :label "N" :value 1}]})
                                              ""
                                              (catch clojure.lang.ExceptionInfo e (ex-message e)))
                                         "only an app"))))))

;; Live app surfaces, phase 2: a global app belongs to no session, so both clients
;; read it from /v1/apps and follow it on the fleet stream.
(defdescribe
  global-app-route-test
  (it
    "opens a global app through POST /v1/apps, lists it and streams it on the fleet"
    (gw-hi/install!)
    (recorded
      (fn []
        (let [frames
              (atom [])

              sub
              (str "global-app-" (random-uuid))

              listed
              (fn []
                (mapv #(get % "id")
                      (get (json-body (#'views-api/list-global-apps-handler {:query-params {}}))
                           "views")))]

          (state/subscribe-fleet! sub #(swap! frames conj %))
          (let [opened
                (#'views-api/global-app-door-handler
                 {:body (body-stream {"owner" "demo"
                                      "envelope" {"op" "open"
                                                  "view" {"title" "Clock"
                                                          "placement" "attachment"
                                                          "key" "clock"
                                                          "nodes" [{"id" "go"
                                                                    "type" "button"
                                                                    "label" "Go"}]}}})})

                view-id
                (get (json-body opened) "view_id")]

            (try (expect (= 200 (:status opened)))
                 (expect (= [view-id] (listed)))
                 (expect (document/valid-json? "view"
                                               "live_view_summary"
                                               (first (get (json-body
                                                             (#'views-api/list-global-apps-handler
                                                              {:query-params {"summary" "true"}}))
                                                           "views")))
                         "a list that asks for summaries gets the app without its body")
                 (expect (= "global"
                            (get-in (json-body (#'views-api/global-app-handler
                                                {:path-params {:view-id view-id}}))
                                    ["view" "scope"])))
                 (expect (some #(and (= "view.open" (get % "type"))
                                     (= view-id (get % "view_id"))
                                     (nil? (get % "session_id")))
                               @frames)
                         "the fleet stream carries the open of the global app")
                 (finally (state/unsubscribe-fleet! sub)
                          (hi/close-live! view-id))))))))
  (it "never reads a session app through the global routes"
      (recorded
        (fn []
          (let [sid
                (str (random-uuid))

                view-id
                (get (app-op! {"op" "open"
                               "view" {"title" "Board"
                                       "session_id" sid
                                       "placement" "attachment"
                                       "nodes" [{"id" "go" "type" "button" "label" "Go"}]}})
                     "view_id")]

            (try (expect (= 404
                            (:status (#'views-api/global-app-handler
                                      {:path-params {:view-id view-id}}))))
                 (expect (= 404
                            (:status (#'views-api/global-app-action-handler
                                      {:path-params {:view-id view-id}
                                       :body (body-stream {"action" "activate" "node_id" "go"})}))))
                 (finally (hi/close-live! view-id))))))))

(defdescribe
  package-app-actions-test
  (it
    "validates a submit and reconnects the app to a new package worker"
    (gw-hi/install!)
    (let [store (db/db-create-connection! :memory)]
      (try
        (recorded
          (fn []
            (let [session-id (h/store-session! store {:title "Review form"})
                  sid (str session-id)
                  env {:db-info store :session-id session-id :extensions (atom [])}
                  entry (atom nil)
                  reload (fn [{:keys [extension] :as app}]
                           (extension/run-app-hook env extension app))
                  status #(worker/invoke-object! @entry env "status" {})]

              (with-redefs [hi/connector (atom reload)
                            hi/disconnect-listener (atom nil)]

                (worker-package/with-sdk-view-package
                  env
                  (fn [pool start!]
                    (reset! entry (start!))
                    (reset! (:extensions env) [(:spec @entry)])
                    (expect (reload (first (extension/session-apps env))))
                    (let [id (get (status) "view_id")
                          process (:process @(:worker @entry))
                          submit (fn [note confirm]
                                   (view-action-response sid
                                                         id
                                                         {:action "submit"
                                                          :node_id "send"
                                                          :values {"note" note
                                                                   "confirm" confirm}}))]

                      (try
                        (let [refused (json-body (submit "first" "different"))]
                          (expect (false? (get refused "is_accepted")))
                          (expect (= {"note" "The notes must match."} (get refused "errors")))
                          (expect (nil? (get (status) "last"))))
                        (let [accepted (json-body (submit "first" "first"))
                              receipt (get-in accepted ["submission" "id"])]

                          (expect (true? (get accepted "is_accepted")))
                          (expect (string? receipt))
                          (expect (await-true #(some (fn [send]
                                                       (and (= receipt (:id send))
                                                            (= "answered" (:status send))))
                                                     (:submissions (gw-hi/live-view-of sid id)))))
                          (expect (= "first" (get (status) "last"))))
                        (let [validating (promise)
                              finish (promise)
                              dispatch! services/dispatch!]

                          (with-redefs [services/dispatch! (fn [op payload context]
                                                             (when (and (= "live" op)
                                                                        (= "validated"
                                                                           (get payload "op")))
                                                               (deliver validating true)
                                                               (deref finish 5000 nil))
                                                             (dispatch! op payload context))]
                            (let [pending (future (json-body (submit "old" "old")))]
                              (try (expect (true? (deref validating 4000 nil)))
                                   (worker/stop-scope! pool :sdk-view)
                                   (let [refused (deref pending 1000 nil)]
                                     (expect (false? (get refused "is_accepted")))
                                     (expect (= "disconnected" (get refused "reason"))))
                                   (finally (deliver finish true) (future-cancel pending))))))
                        (expect (not (.isAlive ^Process process)))
                        (expect (true? (:is-stale (gw-hi/live-view-of sid id))))
                        (let [refused (json-body (submit "offline" "offline"))]
                          (expect (false? (get refused "is_accepted")))
                          (expect (= "disconnected" (get refused "reason"))))
                        (reset! entry (start!))
                        (reset! (:extensions env) [(:spec @entry)])
                        (expect (true? (get (json-body
                                              (view-action-response sid id {:action "connect"}))
                                            "is_accepted")))
                        (expect (= {"last" "first" "view_id" id} (status)))
                        (expect (= {"note" "The notes must match."}
                                   (get (json-body (submit "second" "different")) "errors")))
                        (expect (true? (get (json-body (submit "second" "second")) "is_accepted")))
                        (expect (await-true #(= "second" (get (status) "last"))))
                        (finally (hi/close-live! id))))))))))
        (finally (db/db-dispose-connection! store))))))
