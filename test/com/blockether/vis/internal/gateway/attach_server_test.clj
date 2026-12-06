(ns com.blockether.vis.internal.gateway.attach-server-test
  (:require [babashka.http-client :as http]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.contract.attach :as attach]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.event-store :as store]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.server.instance :as instance]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.view :as gw-view]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [lazytest.core :refer [defdescribe expect it]]
            [ring.adapter.jetty9 :as jetty])
  (:import [java.io BufferedReader]
           [org.eclipse.jetty.server Server ServerConnector]))

(def ^:private headers
  {"x-vis-protocol" (str gateway/protocol-version) "content-type" "application/json"})

(def ^:private ensure-fleet-watch! @#'state/ensure-fleet-watch!)

(defn- with-gateway
  "Run a real listener on a free loopback port with an in-memory session store."
  [f]
  (let [db (sqlite/db-open! :memory)
        state (atom {:attach-epoch "test-epoch" :clients {}})]
    (try
      (with-redefs [lp/db-info (constantly db)
                    instance/server-state state
                    journal/publish! (constantly nil)
                    journal/next-seq! (fn [_ n] (inc (long n)))
                    journal/journal-high-water-seq (constantly 0)
                    journal/sync-watching! (constantly nil)
                    state/team-subscribed! (constantly nil)
                    state/fleet-sinks (atom {})
                    state/ensure-fleet-watch! (constantly nil)]
        (let [^Server listener (jetty/run-jetty (#'server/app "" [])
                                                {:port 0 :host "127.0.0.1" :join? false})
              port (.getLocalPort ^ServerConnector (first (.getConnectors listener)))
              new! #(h/store-session! db {:channel :api})
              a (new!) b (new!)]
          (try (f (str "http://127.0.0.1:" port) a b state)
               (finally
                 (doseq [stream (vals (:sse-clients @state))] ((:close! stream)))
                 (.stop listener)
                 (#'state/drop-session! a)
                 (#'state/drop-session! b)))))
      (finally (sqlite/db-close! db)))))

(defn- get-stream
  [base path & [extra-headers]]
  (http/get (str base path) {:headers (merge headers extra-headers) :as :stream :throw false :timeout 5000}))

(defn- control!
  [base stream-id body & [extra-headers]]
  (let [{:keys [status body]} (http/post (str base "/v1/attach/" stream-id)
                                         {:headers (merge headers extra-headers)
                                          :body (if (string? body) body (wire/json-str body))
                                          :throw false :timeout 5000})]
    [status (wire/parse-json body)]))

(defn- read-frame!
  [^BufferedReader reader]
  (let [read! (future (loop []
                       (when-let [line (.readLine reader)]
                         (if (str/starts-with? line "data: ") (wire/parse-json (subs line 6)) (recur)))))
        event (deref read! 5000 ::timeout)]
    (when (= ::timeout event) (future-cancel read!) (throw (ex-info "No SSE frame arrived." {})))
    event))

(defn- read-until!
  [reader wanted]
  (loop [left 20]
    (let [frame (read-frame! reader)]
      (cond (nil? frame) (throw (ex-info "The stream closed." {}))
            (= wanted (get frame "type")) frame
            (pos? left) (recur (dec left))
            :else (throw (ex-info "The stream did not send the expected event." {:type wanted}))))))

(defn- start!
  [sid tid]
  (state/append-event! sid "turn.started" {:turn-id tid :request "Check the file."}))

(defn- progress!
  [sid tid iteration]
  (state/append-event! sid "turn.progress" {:turn-id tid :iteration iteration :progress "provider-call"}
                       {:store? false}))

(defn- attach!
  [base stream-id sid attach-id & [resume]]
  (control! base stream-id {:attach [(merge {:session-id sid :attach-id attach-id} resume)]}))

(defn record-attach!
  "Record one attach exchange and the protocol handshake."
  []
  (with-gateway
    (fn [base sid _ server-state]
      (http/get (str base "/healthz") {:headers headers :timeout 5000})
      (http/get (str base "/openapi.json") {:headers headers :timeout 5000})
      (start! sid "first")
      (progress! sid "first" 1)
      (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
        (try
          (let [id (get (read-frame! reader) "stream_id")]
            (when-not (= 200 (first (attach! base id sid 1)))
              (throw (ex-info "The recorded attach did not succeed." {})))
            (read-until! reader "session.attached")
            (read-until! reader "session.detail"))
          (finally (doseq [stream (vals (:sse-clients @server-state))] ((:close! stream)))))))))

(defn- turn-start-payload [frame]
  (dissoc frame "schema" "seq" "ts" "session_id" "type"))

(defdescribe turn-start-admission
  (it "rejects out-of-bounds inputs and keeps the accepted start and seed valid"
      (with-gateway
        (fn [base sid _ _]
          (let [post! #(http/post (str base "/v1/sessions/" sid "/turns")
                                  {:headers headers :body (wire/canonical-json-str %)
                                   :throw false :timeout 5000})
                long-key (apply str (repeat 1025 "x"))
                text (apply str (repeat 70000 "a"))]
            (with-redefs-fn {#'state/check-session-runtime! (constantly nil)
                             #'state/start-turn-stall-watchdog! (constantly nil)
                             #'state/run-turn! (constantly nil)}
              (fn []
                (doseq [bad [{"request" "Check." "idempotency_key" long-key}
                             {"request" "Check." "attachments" [{"metadata" {long-key "value"}}]}]]
                  (let [{:keys [status body]} (post! bad)]
                    (expect (= 400 status))
                    (expect (= "invalid-request" (get-in (wire/parse-json body) ["error" "type"])))))
                (expect (empty? (:turns (#'state/session-entry sid))))
                (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
                  (let [stream (get (read-frame! reader) "stream_id")]
                    (expect (= 200 (first (attach! base stream sid 1))))
                    (expect (nil? (get (read-until! reader "session.attached") "turn")))
                    (let [{:keys [status body]} (post! {"request" text "idempotency_key" "exact-key"
                                                      "attachments" [{"filename" "memo.txt"
                                                                      "media_type" "text/plain"
                                                                      "base64" "QUJD"}]})
                          frame (read-until! reader "turn.started")
                          payload (turn-start-payload frame)]
                      (expect (= 202 status))
                      (expect (= (get (wire/parse-json body) "turn_id") (get payload "turn_id")))
                      (expect (document/valid-json? "gateway" "turn_started_payload" payload))
                      (expect (= "exact-key" (get payload "idempotency_key")))
                      (expect (= [{"filename" "memo.txt" "media_type" "text/plain"}]
                                 (get payload "attachments")))
                      (expect (= 200 (first (control! base stream {:detach [sid]}))))
                      (expect (= 200 (first (attach! base stream sid 2))))
                      (let [head (read-until! reader "session.attached")
                            seed (first (get-in head ["turn" "frames"]))]
                        (expect (document/valid-json? "gateway" "session_attached" head))
                        (expect (document/valid-json? "gateway" "turn_started_payload" (turn-start-payload seed)))
                        (expect (= "exact-key" (get seed "idempotency_key")))
                        (expect (= true (get-in head ["turn" "is_truncated"])))
                        (expect (<= (alength (.getBytes ^String (wire/canonical-json-str seed) "UTF-8")) 65536)))))))))))))

(defdescribe long-turn-request
  (it "accepts a long request and sends a valid bounded seed for the same turn"
      (with-gateway
        (fn [base sid _ _]
          (let [text (apply str (repeat 1200000 "a"))]
            (with-redefs-fn {#'state/check-session-runtime! (constantly nil)
                             #'state/start-turn-stall-watchdog! (constantly nil)
                             #'state/run-turn! (constantly nil)}
              (fn []
                (let [{:keys [status body]} (http/post (str base "/v1/sessions/" sid "/turns")
                                                     {:headers headers
                                                      :body (wire/json-str {:request text :display-request text})
                                                      :throw false :timeout 5000})
                      tid (get (wire/parse-json body) "turn_id")]
                  (expect (= 202 status))
                  (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
                    (let [stream (get (read-frame! reader) "stream_id")]
                      (expect (= 200 (first (attach! base stream sid 1))))
                      (let [head (read-until! reader "session.attached")
                            turn (get head "turn")
                            seed (first (get turn "frames"))]
                        (expect (document/valid-json? "gateway" "session_attached" head))
                        (expect (document/valid-json? "gateway" "turn_started_payload" (turn-start-payload seed)))
                        (expect (= tid (get turn "turn_id") (get seed "turn_id")))
                        (expect (true? (get turn "is_truncated")))
                        (expect (<= (attach/json-bytes seed) (:max-seed-bytes attach/limits))))))))))))))

(defdescribe attach-on-socket
  (it "sends the open step before detail and keeps live delivery while watches change"
      (with-gateway
        (fn [base a b _]
          (start! a "turn-a")
          (progress! a "turn-a" 3)
          (let [{:keys [status body]} (get-stream base "/v1/attach")]
            (expect (= 200 status))
            (with-open [reader (io/reader body)]
              (let [ready (read-frame! reader)
                    id (get ready "stream_id")]
                (expect (document/valid-json? "gateway" "stream_ready" ready))
                (expect (= [200 {"attached" [{"session_id" (str a) "attach_id" 1}] "detached" [] "missing" []}]
                           (attach! base id a 1)))
                (let [head (read-until! reader "session.attached")
                      passed (get head "seq")]
                  (expect (document/valid-json? "gateway" "session_attached" head))
                  (expect (= 3 (get-in head ["turn" "iteration"])))
                  (expect (= ["turn.started" "turn.progress"] (mapv #(get % "type") (get-in head ["turn" "frames"]))))
                  (expect (document/valid-json? "gateway" "session_detail" (read-until! reader "session.detail")))
                  (expect (= 200 (first (attach! base id b 2))))
                  (expect (= (str b) (get (read-until! reader "session.attached") "session_id")))
                  (let [live (progress! a "turn-a" 4)
                        received (read-until! reader "turn.progress")]
                    (expect (= live received))
                    (expect (< passed (get received "seq"))))
                  (expect (= [200 {"attached" [] "detached" [(str a)] "missing" []}]
                             (control! base id {:detach [a]})))
                  (progress! a "turn-a" 5)
                  (expect (= 200 (first (attach! base id a 3))))
                  (let [head (read-until! reader "session.attached")]
                    (expect (= [(str a) 3 5] [(get head "session_id") (get head "attach_id")
                                               (get-in head ["turn" "iteration"])])))
                  (expect (= 200 (first (attach! base id a 3))))
                  (let [next (progress! a "turn-a" 6)]
                    (loop [event (read-frame! reader)]
                      (expect (not= "session.attached" (get event "type")))
                      (when (and event (not= next event)) (recur (read-frame! reader))))))))))))
  (it "combined event stream keeps both feeds on one connection"
      (with-gateway
        (fn [base a b server-state]
          (let [owner {"x-vis-client-id" "fixture-owner"} other {"x-vis-client-id" "fixture-other"}
                entry {:attach [{:session-id a :attach-id 1}]}
                lease {:last-seen-at (System/currentTimeMillis)}]
            (swap! server-state assoc :clients {"fixture-owner" lease "fixture-other" lease})
            (with-open [reader (io/reader (:body (get-stream base "/v1/attach?fleet=true" owner)))]
              (let [id (get (read-frame! reader) "stream_id")]
                (expect (= 404 (first (control! base id entry other))))
                (expect (= 200 (first (control! base id entry owner))))
                (expect (= (str a) (get (read-until! reader "session.attached") "session_id")))
                (state/publish-fleet-event! "session.title_updated" {:session-id b :title "Next"})
                (expect (= ["fleet" (str b)] (mapv (read-until! reader "session.title_updated") ["scope" "session_id"])))
                 (start! a "turn-a")
                 (expect (= [(str a) "turn-a"] (mapv (read-until! reader "turn.started") ["session_id" "turn_id"])))
                (swap! server-state update :clients dissoc "fixture-owner")
                (expect (= 404 (first (control! base id entry owner))))))))))
  (it "starts live Activity diffs from the receipts in the attachment"
      (with-gateway
        (fn [base a _ _]
          (let [receipt (wire/parse-json (slurp (io/resource "vis-contract/fixtures/activity.json")))
                write! #(state/append-event! a "block.activity"
                                             {:turn-id "turn-a" :iteration 1 :form-index 0 :activity %})]
            (start! a "turn-a")
            (let [baseline (write! receipt)]
              (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! reader) "stream_id")]
                  (expect (= 200 (first (attach! base id a 1))))
                  (expect (= baseline (peek (get-in (read-until! reader "session.attached") ["turn" "frames"]))))
                  (let [changed (write! (assoc-in receipt ["rows" 1 "summary"] "Working"))
                        live (read-until! reader "block.activity")]
                    (expect (= ["call-1" "call-2"] (get live "row_ids")))
                    (expect (= [(get-in changed ["activity" "rows" 1])] (get-in live ["activity" "rows"])))))))))))
  (it "resumes queue and terminal events before the open next turn"
      (with-gateway
        (fn [base a _ _]
          (start! a "first")
          (let [cursor (get (progress! a "first" 1) "seq")
                queue (state/append-event! a "turn.queued" {:turn-id "next" :request "Next." :deliver "turn_end"})
                terminal (state/append-event! a "turn.completed" {:turn-id "first" :status "completed"})
                started (start! a "next")
                progress (progress! a "next" 4)]
            (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
              (let [id (get (read-frame! reader) "stream_id")]
                (expect (= 200 (first (attach! base id a 1 {:after cursor :epoch "test-epoch"}))))
                (let [snapshot (read-frame! reader)]
                  (expect (false? (get snapshot "reset")))
                  (expect (= [queue terminal started] (get snapshot "missed")))
                  (expect (= [started progress] (get-in snapshot ["turn" "frames"]))))
                (doseq [req [{:after cursor :epoch "old-epoch"} {:after 100 :epoch "test-epoch"}]
                        :let [n (+ 2 (if (= "old-epoch" (:epoch req)) 0 1))]]
                  (expect (= 200 (first (attach! base id a n req))))
                  (let [snapshot (read-until! reader "session.attached")]
                    (expect (true? (get snapshot "reset")))
                    (expect (not (contains? snapshot "missed")))))))))))
  (it "rejects malformed, unordered and over-limit controls without changing subscriptions"
      (with-gateway
        (fn [base a b _]
          (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
            (let [id (get (read-frame! reader) "stream_id")]
              (expect (= 404 (first (attach! base "unknown" a 1))))
              (expect (= 400 (first (control! base id "{"))))
              (expect (= 413 (first (control! base id (apply str (repeat (inc (* 64 1024)) " "))))))
              (expect (= 400 (first (control! base id {:attach [{:session-id a :attach-id 1}
                                                               {:session-id a :attach-id 2}]}))))
              (expect (= 400 (first (control! base id {:detach [a] :attach [{:session-id a :attach-id 1}]}))))
              (expect (= 400 (first (attach! base id a 1 {:after -1 :epoch "test-epoch"}))))
              (expect (= 400 (first (attach! base id a 1 {:after 0}))))
              (expect (= 409 (first (control! base id {:attach (mapv (fn [n] {:session-id (random-uuid) :attach-id n})
                                                                       (range 1 (+ 2 (:max-sessions attach/limits))))}))))
              (expect (= 200 (first (attach! base id a 1))))
              (expect (= "session.attached" (get (read-frame! reader) "type")))
              (expect (= 400 (first (control! base id {:detach [a] :attach [{:session-id b :attach-id 1}]}))))
              (let [live (start! a "turn-a")]
                (expect (= live (read-until! reader "turn.started")))))))))
  (it "resets a resume that cannot fit in a single SSE frame"
      (with-gateway
        (fn [base a _ _]
          (start! a "turn-a")
          (dotimes [_ 3]
            (state/append-event! a "turn.queued" {:turn-id "next" :request (apply str (repeat 350000 "x"))
                                                 :deliver "turn_end"}))
          (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
            (let [id (get (read-frame! reader) "stream_id")]
              (expect (= 200 (first (attach! base id a 1 {:after 1 :epoch "test-epoch"}))))
              (let [snapshot (read-frame! reader)]
                (expect (= "session.attached" (get snapshot "type")))
                (expect (true? (get snapshot "reset")))
                (expect (not (contains? snapshot "missed")))
                (expect (= "turn-a" (get-in snapshot ["turn" "turn_id"])))))))))
  (it "drops a queued snapshot from the previous generation"
      (with-gateway
        (fn [base a _ _]
          (let [at-writer (promise) release (promise) outbound @#'server/stream-outbound]
            (with-redefs [server/stream-outbound
                          (fn [transform]
                            (let [encode (outbound transform)]
                              (fn [item]
                                (when (= 1 (get-in item [:capture :request "attach_id"]))
                                  (deliver at-writer true)
                                  (deref release 5000 nil))
                                (encode item))))]
              (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
                (try
                  (let [id (get (read-frame! reader) "stream_id")]
                    (expect (= 200 (first (attach! base id a 1))))
                    (expect (deref at-writer 5000 false))
                    (start! a "new-turn")
                    (expect (= 200 (first (attach! base id a 2))))
                    (deliver release true)
                    (expect (= 2 (get (read-frame! reader) "attach_id"))))
                  (finally (deliver release true)))))))))
  (it "does not install a sink when delete or close wins during capture setup"
      (with-gateway
        (fn [base a b server-state]
          (doseq [[sid close?] [[a false] [b true]]]
            (let [entered (promise) resume (promise)]
              (with-redefs [state/hydrate-foreign-turn! (fn [id]
                                                         (when (= sid id)
                                                           (deliver entered true)
                                                           (deref resume 5000 nil)))]
                (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
                  (let [id (get (read-frame! reader) "stream_id")
                        call (future (attach! base id sid 1))]
                    (try
                      (expect (deref entered 5000 false))
                      (if close?
                        (doseq [stream (vals (:sse-clients @server-state))] ((:close! stream)))
                        (state/close-session! sid))
                      (deliver resume true)
                      (let [[status answer] (deref call 5000 nil)]
                        (expect (= (if close? 404 200) status))
                        (when-not close? (expect (= [(str sid)] (get answer "missing")))))
                      (expect (empty? (:subscribers (#'state/session-entry sid))))
                      (finally (deliver resume true) (future-cancel call))))))))))))

(defdescribe fleet-status-on-socket
  (it "fleet opens one stream whose frames are single session status changes"
      (with-gateway
        (fn [base sid _ _]
          (let [sid (str sid)
                snapshot (atom {})
                baseline (promise)
                watcher (atom nil)]
            (with-redefs-fn {#'state/fleet-watcher watcher
                             #'state/ensure-fleet-watch! ensure-fleet-watch!
                             #'state/FLEET_POLL_MS 10
                             #'state/fleet-snapshot (fn []
                                                      (let [taken @snapshot]
                                                        (deliver baseline true)
                                                        taken))}
              (fn []
                (try
                  (with-open [reader (io/reader (:body (get-stream base "/v1/attach?fleet=true")))]
                    (expect (= "stream.ready" (get (read-frame! reader) "type")))
                    (expect (deref baseline 5000 false))
                    (reset! snapshot {sid {"is_live" true "is_awaiting_input" false
                                           "awaiting_input_count" 0 "current_turn_id" "turn-a"}})
                    (let [busy (read-frame! reader)]
                      (reset! snapshot {})
                      (let [idle (read-frame! reader)
                            fields ["type" "scope" "session_id" "is_live" "current_turn_id"]]
                        (expect (= ["session.status" "fleet" sid true "turn-a"] (mapv busy fields)))
                        (expect (= ["session.status" "fleet" sid false nil] (mapv idle fields)))
                        (expect (< (get busy "seq") (get idle "seq"))))))
                  (finally
                    (when-let [^Thread thread @watcher]
                      (.interrupt thread)
                      (.join thread 5000)))))))))))

(defdescribe raw-log-on-socket
  (it "without sids and without a scope the route still refuses"
      (with-gateway
        (fn [base _ _ _]
          (let [{:keys [status body]} (get-stream base "/v1/events")]
            (with-open [_ body] (expect (= 400 status)))))))
  (it "reports out-of-range cursors at the captured head, then keeps sending live events"
      (with-gateway
        (fn [base a _ _]
          (start! a "turn-a")
          (let [head (get (progress! a "turn-a" 2) "seq")]
            (with-open [reader (io/reader (:body (get-stream base (str "/v1/events?sids=" a ":500"))))]
              (expect (= ["subscription.ready" head "turn-a"]
                         (mapv (read-frame! reader) ["type" "cursor" "current_turn_id"])))
              (expect (= ["event.elided" "replay_unavailable" "replay" head]
                         (mapv (read-frame! reader) ["type" "reason" "event_type" "seq"])))
              (expect (= (progress! a "turn-a" 3) (read-frame! reader))))))))
  (it "uses Last-Event-ID instead of the cursor in the query"
      (with-gateway
        (fn [base a _ _]
          (let [start (start! a "turn-a")
                next (progress! a "turn-a" 2)
                path (str "/v1/events?sids=" a ":500&replay=full")]
            (with-open [reader (io/reader (:body (get-stream base path {"last-event-id" (str (get start "seq"))})))]
              (expect (= (get start "seq") (get (read-frame! reader) "cursor")))
              (expect (= next (read-frame! reader))))))))
  (it "rejects multiple sessions, negative cursors, scope and filtered replay"
      (with-gateway
        (fn [base a b _]
          (doseq [query [(str "sids=" a "," b) (str "sids=" a ":-1")
                         (str "sids=" a "&scope=fleet") (str "sids=" a "&replay=settled")]]
            (let [{:keys [status body]} (get-stream base (str "/v1/events?" query))]
              (with-open [_ body] (expect (= 400 status)))))))))

(defdescribe late-iteration-on-socket
  (it "the current position arrives before live frames, without early turn steps"
      (with-gateway
        (fn [base sid _ _]
          (start! sid "turn-a")
          (let [early (progress! sid "turn-a" 1)
                latest (progress! sid "turn-a" 420)]
            (with-open [reader (io/reader (:body (get-stream base "/v1/attach")))]
              (let [id (get (read-frame! reader) "stream_id")]
                (expect (= 200 (first (attach! base id sid 1))))
                (let [head (read-frame! reader)
                      turn (get head "turn")]
                  (expect (= "session.attached" (get head "type")))
                  (expect (= 420 (get turn "iteration")))
                  (expect (= latest (peek (get turn "frames"))))
                  (expect (not-any? #(= early %) (get turn "frames")))
                  (expect (= (progress! sid "turn-a" 421) (read-until! reader "turn.progress")))))))))))

(defdescribe attachment-review
  (it "keeps the new turn when the old turn ends"
      (with-gateway
        (fn [base sid _ _]
          (start! sid "old")
          (start! sid "new")
          (state/append-event! sid "turn.completed" {:turn-id "old"})
          (progress! sid "new" 2)
          (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
            (let [id (get (read-frame! r) "stream_id")]
              (expect (= 200 (first (attach! base id sid 1))))
              (let [turn (get (read-until! r "session.attached") "turn")]
                (expect (= "new" (get turn "turn_id")))
                (expect (= 2 (get turn "iteration")))))))))
  (it "delivers 100 live events in order after a stalled attachment read"
      (with-gateway
        (fn [base sid _ _]
          (let [event (state/append-event! sid "turn.queued" {:turn-id "queued" :request "Wait."})
                blocked (promise)
                release (promise)
                read! store/read-event]
            (with-redefs [store/read-event (fn [descriptor]
                                            (when (= (get event "seq") (get descriptor "seq"))
                                              (deliver blocked true)
                                              @release)
                                            (read! descriptor))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (try
                  (let [id (get (read-frame! r) "stream_id")]
                    (expect (= 200 (first (attach! base id sid 1 {:after 0 :epoch "test-epoch"}))))
                    (expect (deref blocked 3000 false))
                    (let [producer (future (mapv (fn [i] (state/append-event! sid "turn.queued"
                                                                             {:turn-id (str i) :request "Run."}))
                                                 (range 100)))
                          sent (deref producer 3000 nil)]
                      (expect (= 100 (count sent)))
                      (deliver release true)
                      (let [snapshot (read-frame! r)]
                        (expect (= "session.attached" (get snapshot "type")))
                        (expect (= [event] (get snapshot "missed"))))
                      (expect (= sent (mapv (fn [_] (read-until! r "turn.queued")) (range 100))))))
                  (finally (deliver release true)))))))))
  (it "resets a damaged attachment without losing a healthy raw replay"
      (with-gateway
        (fn [base sid _ _]
          (let [bad (state/append-event! sid "turn.queued" {:turn-id "bad" :request "Bad."})
                good (state/append-event! sid "turn.queued" {:turn-id "good" :request "Good."})
                read! store/read-event]
            (with-redefs [store/read-event (fn [descriptor]
                                            (if (= (get bad "seq") (get descriptor "seq"))
                                              (throw (java.io.IOException. "Damaged body."))
                                              (read! descriptor)))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")]
                  (expect (= 200 (first (attach! base id sid 1 {:after 0 :epoch "test-epoch"}))))
                  (expect (true? (get (read-until! r "session.attached") "reset")))))
              (with-open [r (io/reader (:body (get-stream base (str "/v1/events?sids=" sid ":" (get bad "seq")))))]
                (expect (= "subscription.ready" (get (read-frame! r) "type")))
                (expect (= good (read-frame! r)))))))))
  (it "projects missed app opens and patches before testing the snapshot size"
      (with-gateway
        (fn [base sid _ _]
          (let [large (apply str (repeat (* 380 1024) "x"))]
            (state/append-event! sid "view.open" {:view-id "review" :kind "live"
                                                  :view {:placement "attachment" :nodes [{:text large}]}})
            (doseq [i (range 2)]
              (state/append-event! sid "view.patch" {:view-id "review" :kind "live" :first-seq i
                                                     :patch {:seq (inc i) :ops [{:patch large}]}}))
            (with-redefs [gw-view/view-of (constantly {:view {:placement :attachment}})]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach?app_opens=summary&app_patches=elided")))]
                (let [id (get (read-frame! r) "stream_id")]
                  (expect (= 200 (first (attach! base id sid 1 {:after 0 :epoch "test-epoch"}))))
                  (let [snapshot (read-until! r "session.attached")
                        [opened & patches] (get snapshot "missed")]
                    (expect (false? (get snapshot "reset")))
                    (expect (true? (get-in opened ["view" "is_summary"])))
                    (expect (= [true true] (mapv #(get % "is_elided") patches)))))))))))
  (it "forgets detached Activity rows before encoding for a sibling"
      (with-gateway
        (fn [base a b _]
          (let [activity! (fn [sid]
                            (state/append-event! sid "block.activity"
                                                 {:turn-id "turn" :iteration 1 :form-index 0
                                                  :activity {:rows [{:id "work" :title "Work"}]}}))
                encode! activity/encode-stream-event
                before (promise)
                after (promise)
                check-b? (atom false)]
            (with-redefs [activity/encode-stream-event
                          (fn [forms event terminal-types]
                            (when (and (= "block.activity" (get event "type"))
                                       (= (str b) (get event "session_id")))
                              (deliver (if @check-b? after before) (set (map first (keys forms)))))
                            (encode! forms event terminal-types))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")]
                  (attach! base id a 1)
                  (attach! base id b 2)
                  (activity! a)
                  (activity! b)
                  (expect (contains? (deref before 3000 #{}) (str a)))
                  (reset! check-b? true)
                  (expect (= 200 (first (control! base id {:detach [a]}))))
                  (activity! b)
                  (expect (= #{(str b)} (deref after 3000 #{}))))))))))
  (it "queues a reference and elides a large event after projection"
      (with-gateway
        (fn [base sid _ _]
          (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
            (let [id (get (read-frame! r) "stream_id")]
              (expect (= 200 (first (attach! base id sid 1))))
              (read-until! r "session.attached")
              (let [capture (atom nil)
                    forwarding (get-in (#'state/session-entry sid) [:subscribers])
                    [sub-id sink] (first forwarding)]
                (#'state/update-existing-session! sid #(assoc-in % [:subscribers sub-id]
                                                                 (with-meta (fn [event] (reset! capture event) (sink event)) (meta sink))))
                (state/append-event! sid "turn.queued" {:turn-id "large" :request (apply str (repeat (* 1100 1024) "x"))})
                (expect (= "event.elided" (get-in @capture [::state/live-reference "type"])))
                 (expect (< (count (pr-str @capture)) 1024))
                (expect (= "frame_size" (get (read-until! r "event.elided") "reason")))))))))
  (it "refuses a snapshot query for Task polling"
      (with-gateway
        (fn [base sid _ _]
          (expect (= 400 (:status (http/get (str base "/v1/sessions/" sid "/events-since?tasks=true&snapshot=true")
                                          {:headers headers :throw false}))))))))


(defdescribe attachment-lifecycle
  (it "refuses an attach whose second lookup overlaps a database delete"
      (with-gateway
        (fn [base sid _ _]
          (let [exists? state/session-exists?
                remove! db/delete-session-tree-with-fence!
                lookups (atom 0)
                lookup-held (promise) row-gone (promise)
                release-lookup (promise) release-delete (promise)]
            (with-redefs [state/session-exists? (fn [id]
                                                (let [found? (exists? id)]
                                                  (when (and (= id sid) (= 2 (swap! lookups inc)))
                                                    (deliver lookup-held found?)
                                                    @release-lookup)
                                                  found?))
                          db/delete-session-tree-with-fence! (fn [db id fence!]
                                                       (let [result (remove! db id fence!)]
                                                         (deliver row-gone true)
                                                         @release-delete
                                                         result))
                          state/teardown-session-async! (constantly nil)]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")
                      attach-call (future (attach! base id sid 1))]
                  (try
                    (expect (deref lookup-held 3000 false))
                    (let [delete-call (future (state/close-session! sid))]
                      (expect (deref row-gone 3000 false))
                      (expect (not (exists? sid)))
                      (deliver release-lookup true)
                      (expect (= [200 {"attached" [] "detached" [] "missing" [(str sid)]}]
                                 (deref attach-call 3000 nil)))
                      (expect (nil? (#'state/session-entry sid)))
                      (deliver release-delete true)
                      (expect (not= ::timeout (deref delete-call 3000 ::timeout))))
                    (finally (deliver release-lookup true) (deliver release-delete true))))))))))
  (it "does not make an unrelated attach or retry wait for a tree delete"
      (with-gateway
        (fn [base a b _]
          (let [db (lp/db-info)
                child (h/store-session! db {:channel :api :parent-state-id (db/db-latest-session-state-id db a)})
                fenced (promise) row-gone (promise) allow-delete (promise) finish (promise)
                delete! db/delete-session-tree-with-fence!
                missing (fn [sid] [200 {"attached" [] "detached" [] "missing" [(str sid)]}])]
            (with-redefs [db/delete-session-tree-with-fence!
                          (fn [db sid fence!]
                            (let [result (delete! db sid (fn [ids]
                                                           (fence! ids)
                                                           (deliver fenced true)
                                                           @allow-delete))]
                              (deliver row-gone true)
                              @finish
                              result))
                          state/teardown-session-async! (constantly nil)]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")
                      deletion (future (state/close-session! a))]
                  (try
                    (expect (deref fenced 3000 false))
                    (expect (= (missing child) (attach! base id child 1)))
                    (expect (nil? (#'state/session-entry child)))
                    (deliver allow-delete true)
                    (expect (deref row-gone 3000 false))
                    (let [answer [200 {"attached" [{"session_id" (str b) "attach_id" 2}]
                                       "detached" [] "missing" []}]]
                      (expect (= answer (deref (future (attach! base id b 2)) 3000 nil)))
                      (expect (= answer (deref (future (attach! base id b 2)) 3000 nil))))
                    (expect (= 2 (get (read-until! r "session.attached") "attach_id")))
                    (finally
                      (deliver allow-delete true)
                      (deliver finish true)
                      (deref deletion 5000 nil)
                      (#'state/drop-session! child))))))))))
  (it "clears the delete fence when the database delete fails"
      (with-gateway
        (fn [base sid _ _]
          (let [blocked (promise) release (promise)]
            (with-redefs [db/delete-session-tree-with-fence! (fn [_ _ _]
                                                       (deliver blocked true)
                                                       @release
                                                       (throw (ex-info "Delete failed." {})))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")
                      deletion (future (try (state/close-session! sid) (catch Exception _ :failed)))]
                  (try (expect (deref blocked 3000 false))
                       (expect (= [200 {"attached" [] "detached" [] "missing" [(str sid)]}]
                                  (attach! base id sid 1)))
                       (deliver release true)
                       (expect (= :failed (deref deletion 3000 nil)))
                       (expect (= 200 (first (attach! base id sid 2))))
                       (expect (= 2 (get (read-until! r "session.attached") "attach_id")))
                       (finally (deliver release true))))))))))
  (it "resets a slow read and sends the other session within the read limit"
      (with-gateway
        (fn [base a b _]
          (state/append-event! a "turn.queued" {:turn-id "a"})
          (let [entered (promise) interrupted (promise) release (promise) read! store/read-event]
            (with-redefs [store/read-event (fn [d]
                                            (when (= (str a) (get d "session_id"))
                                              (deliver entered (System/nanoTime))
                                              (try @release
                                                   (catch InterruptedException e
                                                     (deliver interrupted true)
                                                     (throw e))))
                                            (read! d))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (try (let [id (get (read-frame! r) "stream_id")]
                       (expect (= 200 (first (attach! base id b 1))))
                       (read-until! r "session.attached")
                       (expect (= 200 (first (attach! base id a 2 {:after 0 :epoch "test-epoch"}))))
                       (let [since (deref entered 3000 0)]
                         (expect (pos? since))
                         (let [live (start! b "live")
                               reset (read-until! r "session.attached")]
                           (expect (true? (get reset "reset")))
                           (expect (= live (read-until! r "turn.started")))
                           ;; Allow for the loopback transport on a loaded machine.
                           (expect (< (/ (- (System/nanoTime) since) 1000000.0)
                                      (+ 1000 (:materialize-ms attach/limits))))
                           (expect (deref interrupted 1000 false)))))
                     (finally (deliver release true)))))))))
  (it "cancels a held read when its stream closes or watch is replaced"
      (with-gateway
        (fn [base sid _ server-state]
          (state/append-event! sid "turn.queued" {:turn-id "a"})
          (doseq [close? [true false]]
            (let [entered (promise) interrupted (promise) release (promise) read! store/read-event]
              (with-redefs [store/read-event (fn [d]
                                              (deliver entered true)
                                              (try @release
                                                   (catch InterruptedException e
                                                     (deliver interrupted true)
                                                     (throw e)))
                                              (read! d))]
                (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                  (try (let [id (get (read-frame! r) "stream_id")
                             stream (get-in @server-state [:attach-streams id])]
                         (expect (= 200 (first (attach! base id sid 1 {:after 0 :epoch "test-epoch"}))))
                         (expect (deref entered 3000 false))
                         (if close?
                           ((get-in @server-state [:sse-clients (:sub-id stream) :close!]))
                           (expect (= 200 (first (attach! base id sid 2)))))
                         (expect (deref interrupted 1000 false))
                         (if close?
                           (do (expect (nil? @(:reading stream)))
                               (expect (not-any? vector? (vec (:queue stream)))))
                           (expect (= 2 (get (read-until! r "session.attached") "attach_id")))))
                       (finally (deliver release true)))))))))))


(defdescribe attachment-materialization
  (it "bounds reads that ignore interrupts through ten replacement generations"
      (with-gateway
        (fn [base sid _ server-state]
          (start! sid "running")
          (state/append-event! sid "turn.queued" {:turn-id "queued"})
          (let [release (promise) started (atom 0) interrupted (atom 0) ended (atom 0)
                done (promise) read! store/read-event
                cap (:materialize-reads attach/limits)]
            (with-redefs [attach/limits (assoc attach/limits :materialize-ms 130)
                          store/read-event (fn [d]
                                             (swap! started inc)
                                             (try
                                               (loop []
                                                 (when-not (try @release
                                                                (catch InterruptedException _
                                                                  (swap! interrupted inc)
                                                                  false))
                                                   (recur)))
                                               (read! d)
                                               (finally
                                                 (when (= cap (swap! ended inc))
                                                   (deliver done true)))))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")
                      stream (get-in @server-state [:attach-streams id])]
                  (try
                    (doseq [n (range 1 11)]
                      (expect (= 200 (first (attach! base id sid n {:after 0 :epoch "test-epoch"}))))
                      (let [frame (read-until! r "session.attached")]
                        (expect (= n (get frame "attach_id")))
                        (expect (true? (get frame "reset")))
                        (expect (= "running" (get-in frame ["turn" "turn_id"])))))
                    (expect (= cap @started @interrupted))
                    (expect (zero? @ended))
                    ((get-in @server-state [:sse-clients (:sub-id stream) :close!]))
                    (expect (nil? (get-in @server-state [:attach-streams id])))
                    (expect (nil? @(:reading stream)))
                    (expect (not-any? vector? (vec (:queue stream))))
                    (loop [] (when (read-frame! r) (recur)))
                    (expect (zero? @ended))
                    (finally (deliver release true)))
                  (expect (deref done 3000 false)))))))))
  (it "drops a hydrated mirror when the publisher parks"
      (with-gateway
        (fn [base sid _ _]
          (with-redefs [journal/stamp-alive? (constantly true)]
            (let [pending! (fn [parked?]
                             (db/db-store-parked-turn! (lp/db-info) sid
                               {:turn-id "cf6ce978-da5a-45e8-b1aa-f87e83b32f13"
                                :payload {:publisher-parked? parked?}}
                               (journal/process-stamp)))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")]
                  (attach! base id sid 1)
                  (read-until! r "session.attached")
                  (pending! false)
                  (state/ingest-mirrored-event! sid true
                    {"schema" 1 "seq" 1 "ts" 1 "type" "turn.started" "session_id" (str sid)
                     "turn_id" "cf6ce978-da5a-45e8-b1aa-f87e83b32f13" "request" "Work."})
                  (read-until! r "turn.started")
                  (expect (= 200 (first (attach! base id sid 2))))
                  (expect (true? (get (read-until! r "session.attached") "is_live")))
                  (pending! true)
                  (expect (= 200 (first (attach! base id sid 3))))
                  (let [frame (read-until! r "session.attached")]
                    (expect (false? (get frame "is_live")))
                    (expect (nil? (get frame "turn")))
                    (expect (nil? (:open-step (#'state/session-entry sid))))
                    (expect (nil? (:current-turn (#'state/session-entry sid))))))))))))
  (it "projects a 1.1 MB live App open to a summary"
      (with-gateway
        (fn [base sid _ _]
          (with-redefs [gw-view/view-of (constantly {:view {:placement :attachment}})]
            (with-open [r (io/reader (:body (get-stream base "/v1/attach?app_opens=summary")))]
              (let [id (get (read-frame! r) "stream_id")]
                (expect (= 200 (first (attach! base id sid 1))))
                (read-until! r "session.attached")
                (read-until! r "session.detail")
                (state/append-event! sid "view.open" {:view-id "review" :kind "live"
                                                       :view {:placement "attachment"
                                                              :nodes [{:text (apply str (repeat 1100000 "x"))}]}})
                (let [frame (read-frame! r)]
                  (expect (= "view.open" (get frame "type")))
                  (expect (true? (get-in frame ["view" "is_summary"]))))))))))
  (it "replaces queued captures without retaining removed replay rings"
      (with-gateway
        (fn [base a b server-state]
          (let [write! @#'server/write-sse! held (promise) release (promise)
                read! store/read-event reads (atom 0)]
            (with-redefs [server/write-sse! (fn [out bytes]
                                            (when (str/includes? (String. ^bytes bytes java.nio.charset.StandardCharsets/UTF_8)
                                                                 "event: turn.started\n")
                                              (deliver held true)
                                              @release)
                                            (write! out bytes))
                          state/EVENT_RING_MAX (delay 2)
                          store/read-event (fn [d] (swap! reads inc) (read! d))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (try
                  (let [id (get (read-frame! r) "stream_id")
                        queue (get-in @server-state [:attach-streams id :queue])
                        captures (fn [] (keep (fn [[_ _ item]] (:capture item)) (vec queue)))]
                    (attach! base id b 1)
                    (read-until! r "session.attached")
                    (start! b "hold-writer")
                    (expect (deref held 3000 false))
                    (doseq [n (range 2 12)]
                      (state/append-event! a "turn.queued" {:turn-id (str n)})
                      (expect (= 200 (first (attach! base id a n {:after (dec (state/current-seq a)) :epoch "test-epoch"}))))
                      (expect (= 1 (count (captures))))
                      (expect (not (contains? (first (captures)) :descriptors))))
                    (dotimes [_ 4] (state/append-event! a "turn.queued" {:turn-id "rotate"}))
                    (deliver release true)
                    (let [frame (read-until! r "session.attached")]
                      (expect (= 11 (get frame "attach_id")))
                      (expect (true? (get frame "reset"))))
                    (doseq [[n epoch reset?] [[12 "other" true] [13 "test-epoch" false]]]
                      (expect (= 200 (first (attach! base id a n {:after (state/current-seq a) :epoch epoch}))))
                      (expect (= reset? (get (read-until! r "session.attached") "reset"))))
                    (expect (zero? @reads)))
                  (finally (deliver release true)))))))))
  (it "removes a mirrored deletion's sink and Activity rows"
      (with-gateway
        (fn [base a b _]
          (let [encode! activity/encode-stream-event
                forms-at-b (promise)
                activity! (fn [sid] (state/append-event! sid "block.activity"
                                      {:turn-id "turn" :iteration 1 :form-index 0
                                       :activity {:rows [{:id "work" :title "Work"}]}}))]
            (with-redefs [activity/encode-stream-event (fn [forms event terminal-types]
                                                        (when (and (= "block.activity" (get event "type"))
                                                                   (= (str b) (get event "session_id")))
                                                          (deliver forms-at-b (set (map first (keys forms)))))
                                                        (encode! forms event terminal-types))]
              (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
                (let [id (get (read-frame! r) "stream_id")]
                  (attach! base id a 1)
                  (attach! base id b 2)
                  (activity! a)
                  (read-until! r "block.activity")
                  (state/ingest-mirrored-event! a false
                    {"schema" 1 "seq" 100 "ts" 1 "type" "session.deleted" "session_id" (str a)})
                  (expect (= (str a) (get (read-until! r "session.deleted") "session_id")))
                  (expect (nil? (#'state/session-entry a)))
                  (activity! b)
                  (expect (= #{} (deref forms-at-b 3000 nil))))))))))
  (it "uses the schema control body limit and declares status 413"
      (with-gateway
        (fn [base _ _ _]
          (expect (= 65536 (:control-body-bytes attach/limits)))
          (expect (= 2000 (:materialize-ms attach/limits)))
          (let [body (wire/parse-json (:body (http/get (str base "/openapi.json") {:headers headers})))]
            (expect (some? (get-in body ["paths" "/v1/attach/{stream_id}" "post" "responses" "413"]))))
          (with-redefs [attach/limits (assoc attach/limits :control-body-bytes 16)]
            (with-open [r (io/reader (:body (get-stream base "/v1/attach")))]
              (let [id (get (read-frame! r) "stream_id")]
                (expect (= 200 (first (control! base id (str "{}" (apply str (repeat 14 " ")))))))
                (expect (= 413 (first (control! base id (str "{}" (apply str (repeat 15 " "))))))))))))))
