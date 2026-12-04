(ns com.blockether.vis.tui.chat-test
  (:require [clojure.string :as str]
            [clojure.java.io :as io]
            [charred.api :as json]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.content :as content]
            [com.blockether.vis.tui.progress :as progress]
            [lazytest.core :refer [defdescribe expect it]]))

;; `rebuild-history` now reads `vis/gateway-transcript` (which delegates to
;; `persistance/db-list-*` directly, NOT the `vis/db-list-*` re-exports the
;; tests redef). This stub composes the same turn+`:iterations` shape from those
;; existing mocks — each test redefs `vis/gateway-transcript` to it. The rows
;; pass through `wire-canonical` exactly like the REAL facade (`state/transcript`
;; canonicalizes at the source), so every fixture below exercises the ONE
;; canonical transcript shape a channel actually sees — in-process AND over HTTP.
(defn db-info [] nil)

(defn db-list-session-turns [& _] [])

(defn db-list-session-turn-iterations [& _] [])

(defn preflight-error [& _] nil)

(defn wire-canonical
  "Recursively shape test data like the gateway's JSON boundary: string snake_case keys."
  [value]
  (cond (map? value) (into {}
                           (map (fn [[k v]]
                                  [(if (keyword? k) (str/replace (name k) "-" "_") k)
                                   (wire-canonical v)]))
                           value)
        (vector? value) (mapv wire-canonical value)
        (sequential? value) (mapv wire-canonical value)
        (keyword? value) (subs (str value) 1)
        :else value))

(def ^:private activity-fixture
  (json/read-json (slurp (io/resource "vis-contract/fixtures/activity.json"))))

(defn- compose-transcript
  [sid]
  (wire-canonical (mapv (fn [turn]
                          (-> turn
                              (assoc :turn-id (:id turn)
                                     :request (:user-request turn)
                                     :iterations (vec (db-list-session-turn-iterations :db
                                                                                       (:id turn))))
                              (dissoc :id :user-request)))
                        (db-list-session-turns :db sid))))

(defdescribe session-creation-root-test
             (it "pins a new TUI session to the client invocation root"
                 (let [request
                       (atom nil)

                       sid
                       (java.util.UUID/randomUUID)]

                   (with-redefs [vis/gateway-create-session! (fn [opts]
                                                               (reset! request opts)
                                                               {"id" (str sid)})]
                     (expect (= sid (:id (chat/make-session nil))))
                     (expect (= (vis/workspace-normalize-root (System/getProperty "user.dir"))
                                (:root @request)))))))

(defdescribe session-creation-runtime-test
             (it "sends the selected runtime when it creates a session"
                 (let [sid (random-uuid)]
                   (with-redefs [vis/gateway-create-session! (fn [opts]
                                                               (let [body (wire/->wire opts)]
                                                                 (expect (= "babashka" (get body "runtime_id")))
                                                                 (expect (document/valid-json? "gateway" "session_create_request" body)))
                                                               {"id" (str sid) "runtime_id" "babashka"})]
                     (expect (= "babashka" (:runtime-id (chat/make-session nil {:runtime-id "babashka"}))))))))

(defdescribe launch-runtime-transmission-test
  (it "sends the launch runtime with each new session"
      (let [sid (random-uuid)
            requests (atom [])]
        (try
          (with-redefs [vis/gateway-create-session! (fn [opts]
                                                     (let [body (wire/->wire opts)]
                                                       (expect (document/valid-json? "gateway" "session_create_request" body))
                                                       (swap! requests conj (get body "runtime_id")))
                                                     {"id" (str sid)})]
            (chat/set-launch-session-options! {:runtime-id "babashka"})
            (chat/make-session nil)
            (chat/make-session nil)
            (expect (= ["babashka" "babashka"] @requests)))
          (finally (chat/set-launch-session-options! {}))))))

(defdescribe
  rebuild-history-renders-answer-test
  (it "resumed assistant message routes the stored IR answer through render-answer"
      ;; The resume path used to pass the
      ;; persisted answer straight into the bubble without going through
      ;; the channel renderer chokepoint. Both live and resume paths now
      ;; share `chat/render-answer`, which dispatches via the
      ;; `:channel/messages-renderer-fn` registered by `channel-tui.core`.
      ;;
      ;; Normal persisted answers are stored as canonical IR; the
      ;; legacy/string terminal-answer fallback is covered below.
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-1
                        :user-request "siema"
                        :content [{"id" "b1"
                                   "type" "prose"
                                   "markdown" "Siema! 👋 What can I do for you?"}]}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              assistant
              (second history)

              blocks
              (:content assistant)

              text
              (:text assistant)]

          (expect (= "prose" (get-in blocks [0 "type"])))
          (expect (str/includes? text "Siema!")))))
  (it "rebuild-history preserves canonical content blocks"
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-cancelled
                        :user-request "siema"
                        :content [{"id" "b1"
                                   "type" "notice"
                                   "code" "turn_cancelled"
                                   "message" "Cancelled by user."}]}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              assistant
              (second history)

              blocks
              (:content assistant)]

          (expect (= 2 (count history)))
          (expect (= "notice" (get-in blocks [0 "type"])))
          (expect (str/includes? (:text assistant) "Cancelled by user")))))
  (it "rebuild-history shows cancelled status text when persisted answer is blank"
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-cancelled
                        :user-request "no live"
                        :prior-outcome :cancelled
                        :content []}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              assistant
              (second history)

              blocks
              (:content assistant)]

          (expect (= :cancelled (:status assistant)))
          (expect (= "notice" (get-in blocks [0 "type"])))
          (expect (str/includes? (:text assistant) "Cancelled by user")))))
  ;; Regression, user report in this Vis session: a fork of a running turn said
  ;; "Cancelled by user." The engine stores a fork notice, which the history shows instead.
  (it "rebuild-history shows the fork notice of a turn that a fork settled"
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-forked
                        :user-request "still running"
                        :prior-outcome :cancelled
                        :content [{"id" "n1"
                                   "type" "notice"
                                   "code" "turn_forked"
                                   "message" "Forked from this point."}]}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [])]

        (let [assistant (second ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history))
                                  "c1"))]
          (expect (= :cancelled (:status assistant)))
          (expect (= "Forked from this point." (:text assistant)))
          (expect (not (str/includes? (:text assistant) "Cancelled by user"))))))
  (it "rebuild-history honors an explicitly silent persisted form"
      ;; Visibility is data on the form; no return-value sentinel participates.
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-1 :user-request "siema" :answer-markdown "Siema!"}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [{:id :iter-1
                        :forms [{:src "set_session_title(\"Greeting\")" :silent true}]}])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              trace
              (-> history
                  second
                  :traces
                  first)

              form
              (-> trace
                  :forms
                  first)]

          (expect (= 1 (count (:forms trace))))
          (expect (true? (:silent? form)))
          (expect (str/includes? (str (:code form)) "set_session_title")))))
  (it "rebuild-history elides synthetic preflight blocks so they don't render as success"
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-1 :user-request "preflight loop" :answer-markdown ""}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [{:id :iter-1 :code "(vis/preflight-error :raw-markdown-fence-leak)"}])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              trace
              (-> history
                  second
                  :traces
                  first)]

          (expect (= [] (:forms trace))))))
  (it "rebuild-history preserves mixed-block render segments instead of eliding the answer block"
      ;; Each iteration row carries per-form envelopes; every envelope owns only
      ;; source, stdout/error and explicit metadata.
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-1 :user-request "mixed" :answer-markdown "Done"}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [{:id :iter-1
                        :code (str "(def x 1)\n"
                                   "(set-session-title! \"Mixed\")\n"
                                   "(done [:ast [:p \"Done\"]])")
                        :forms
                        [{:scope "t1/i1/f1" :tag :host :src "(def x 1)"}
                         {:scope "t1/i1/f2"
                          :tag :host
                          :src "(set-session-title! \"Mixed\")"
                          :silent true}
                         {:scope "t1/i1/f3" :tag :host :src "(done [:ast [:p \"Done\"]])"}]}])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              trace
              (-> history
                  second
                  :traces
                  first)]

          ;; Resume keeps one restored block per persisted form envelope; the
          ;; structural title segment still survives for render.clj to paint.
          (expect (= 3 (count (:forms trace))))
          (expect (some (fn [f]
                          (some #(re-find #"Mixed" (str %)) (:render-segments f)))
                        (:forms trace))))))
  (it
    "rebuild-history recovers single visible form duration from old iteration rows"
    ;; Historical envelopes lacked per-form :duration-ms. The row-level
    ;; eval duration is still available; if only one form remains after
    ;; answer elision, preserve it on the form for transcript/debug use.
    (with-redefs [db-info
                  (fn []
                    :db)

                  vis/gateway-transcript
                  compose-transcript

                  db-list-session-turns
                  (fn [_db _cid]
                    [{:id :turn-1 :user-request "patch" :answer-markdown ""}])

                  db-list-session-turn-iterations
                  (fn [_db _turn-id]
                    [{:id :iter-1
                      :duration_ms 12
                      :code "(patch [])"
                      :forms
                      [{:scope "t24/i1/f1"
                        :tag :mutation
                        :src "(patch [])"
                        :channel
                        [{:position 0 :form "(patch [])" :success? true :result "PATCH ok"}]}]}])]

      (let [history
            ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

            form
            (-> history
                second
                :traces
                first
                :forms
                first)]

        (expect (= "t24/i1/f1" (:scope form)))
        (expect (= 12 (:duration-ms form))))))
  (it "rebuild-history keeps per-form envelopes and preserves errors"
      ;; Persisted `:forms` are proof-granularity envelopes. Resume keeps
      ;; one restored block PER envelope (parity with the live tracker's
      ;; one chunk per top-level form); `iteration/canonicalize` derives
      ;; the block-level `:error`/`:status` from the errored form so the
      ;; iteration does not render as success.
      (with-redefs [db-info
                    (fn []
                      :db)

                    vis/gateway-transcript
                    compose-transcript

                    db-list-session-turns
                    (fn [_db _cid]
                      [{:id :turn-1 :user-request "two forms" :answer-markdown ""}])

                    db-list-session-turn-iterations
                    (fn [_db _turn-id]
                      [{:id :iter-1
                        :code "(cat \"src/foo.clj\")\n(cat \"ghost.clj\")"
                        :forms [{:scope "t1/i1/f1"
                                 :tag :observation
                                 :src "(cat \"src/foo.clj\")"
                                 :channel [{:position 0
                                            :form "(cat \"src/foo.clj\")"
                                            :success? true
                                            :result "CAT src/foo.clj"}]}
                                {:scope "t1/i1/f2"
                                 :tag :observation
                                 :src "(cat \"ghost.clj\")"
                                 :error {:message "file not found: ghost.clj"}}]}])]

        (let [history
              ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")

              trace
              (-> history
                  second
                  :traces
                  first)

              forms
              (:forms trace)

              [ok-form err-form]
              forms]

          (expect (= 2 (count forms)))
          (expect (str/includes? (:code ok-form) "src/foo.clj"))
          (expect (true? (:success? ok-form)))
          (expect (str/includes? (:code err-form) "ghost.clj"))
          (expect (false? (:success? err-form)))
          (expect (= :error (:result-kind err-form)))
          (expect (some? (:error err-form)))
          ;; block-level projection: the errored form drives the
          ;; iteration's canonical status + error
          (expect (= :error (:status trace)))
          (expect (some? (:error trace)))))))

(defdescribe
  turn-options-test
  (it "submits through the gateway sync facade without changing content shape"
      (let [seen (atom nil)]
        (with-redefs [vis/gateway-submit-turn-sync! (fn [sid opts]
                                                      (reset! seen [sid opts])
                                                      {"content"
                                                       [{"id" "b1" "type" "prose" "markdown" "ok"}]
                                                       "iteration_count" 1})]
          (let [result (chat/turn! {:id "c1"}
                                   "hello"
                                   {:reasoning-default :deep
                                    :extra-body {:text {:verbosity "high"}}})]
            (expect (= "prose" (get-in result ["content" 0 "type"])))
            (expect (= "ok" (get-in result ["content" 0 "markdown"])))
            (expect (= 1 (get result "iteration_count")))
            (expect (= "c1" (first @seen)))
            (expect (= "hello" (:request (second @seen))))
            (expect (= :deep (:reasoning-default (second @seen))))
            (expect (= {:text {:verbosity "high"}} (:extra-body (second @seen))))))))
  (it "forwards the collapsed display copy as :display-request"
      ;; Regression: `turn!` DROPPED `:display-text`, so the gateway only ever saw the
      ;; expanded agent text. A pasted image expands to a bare temp path, which every
      ;; channel then painted verbatim instead of the `vis-image` fence the user wrote.
      (let [seen (atom nil)]
        (with-redefs [vis/gateway-submit-turn-sync! (fn [_ opts]
                                                      (reset! seen opts)
                                                      {"content" []})]
          (chat/turn! {:id "c1"}
                      "look \n/tmp/shot.png\n"
                      {:display-text
                       "\n````vis-image\n[Image #1: shot.png]\n/tmp/shot.png\n````\n"})
          (expect (= "look \n/tmp/shot.png\n" (:request @seen)))
          (expect (str/includes? (:display-request @seen) "````vis-image")))))
  (it "omits :display-request when there is no separate display copy"
      (let [seen (atom nil)]
        (with-redefs [vis/gateway-submit-turn-sync! (fn [_ opts]
                                                      (reset! seen opts)
                                                      {"content" []})]
          (chat/turn! {:id "c1"} "plain")
          (expect (not (contains? @seen :display-request))))))
  (it "returns canonical notice content when cancellation is raised"
      (with-redefs [vis/gateway-submit-turn-sync!
                    (fn [& _]
                      (throw (InterruptedException. "cancel")))

                    vis/cancellation?
                    (fn [_]
                      true)]

        (let [result (chat/turn! {:id "c1"} "hello")]
          (expect (= "cancelled" (get result "status")))
          (expect (= "notice" (get-in result ["content" 0 "type"]))))))
  (it "preserves gateway cancellation content"
      (with-redefs [vis/gateway-submit-turn-sync! (fn [& _]
                                                    {"content" [{"id" "b1"
                                                                 "type" "notice"
                                                                 "code" "turn_cancelled"
                                                                 "message" "Cancelled by user."}]
                                                     "status" "cancelled"})]
        (let [result (chat/turn! {:id "c1"} "hello")]
          (expect (= "cancelled" (get result "status")))
          (expect (= "notice" (get-in result ["content" 0 "type"])))
          (expect (str/includes? (get-in result ["content" 0 "message"]) "Cancelled by user"))))))

;; A NOTICE is prose, not a machine code: the TUI used to lead every notice with
;; `**turn_cancelled** Cancelled by user.` while the companion (`ChatContent.tsx`)
;; printed the sentence alone, so the terminal shouted an internal token at a
;; human who had just pressed Esc. The ERROR card keeps its code — that is what a
;; bug report quotes.
(defdescribe
  notice-markdown-test
  (it "prints a notice's sentence alone, without its machine code"
      (expect (= "Cancelled by user."
                 (chat/content->markdown [{"id" "b1"
                                           "type" "notice"
                                           "code" "turn_cancelled"
                                           "message" "Cancelled by user."}]))))
  ;; Regression: the code was glued to the front of the message, so a provider
  ;; card opened `**provider_generic** Provider unavailable` — the machine token
  ;; ran into the headline and the card's first line read as one sentence nobody
  ;; wrote. The code keeps its line; the message starts the next paragraph.
  (it "still leads an error with its bold machine code, on its own line"
      (expect (= "**turn_failed**\n\nTurn failed."
                 (chat/content->markdown
                   [{"id" "b1" "type" "error" "code" "turn_failed" "message" "Turn failed."}])))))

;; Regression, issue #167: typed provider blocks carried an upstream HTTP status,
;; request id and attempts, but the TUI's disposable Markdown retained only the
;; machine code and flattened message.
(defdescribe provider-error-markdown-test
             (it "projects the structured diagnosis before its compact diagnostics"
                 (let [rendered (chat/content->markdown
                                  [{"id" "provider-error-1"
                                    "type" "error"
                                    "code" "provider_rate_limit"
                                    "message" "Flattened fallback that must not be painted."
                                    "title" "Provider rate limit reached"
                                    "explanation" "the provider is throttling new requests."
                                    "next_step" "wait and retry, or switch provider/model."
                                    "status" 429
                                    "provider" "anthropic"
                                    "request_id" "req_167"
                                    "log_id" "q-403"
                                    "attempts" [{"provider" "anthropic"
                                                 "model" "claude-opus-4"
                                                 "status" 429
                                                 "reason" "rate-limit"}]}])]
                   (expect (str/starts-with? rendered "Provider rate limit reached"))
                   (expect (str/includes? rendered "the provider is throttling"))
                   (expect (str/includes? rendered "wait and retry"))
                   (expect (not (str/includes? rendered "WHAT HAPPENED")))
                   (expect (not (str/includes? rendered "NEXT STEP")))
                   (expect (str/includes? rendered "HTTP 429"))
                   (expect (str/includes? rendered "anthropic/claude-opus-4"))
                   (expect (str/includes? rendered "req_167"))
                   (expect (str/includes? rendered "Log q-403"))
                   (expect (< (str/index-of rendered "Provider rate limit reached")
                              (str/index-of rendered "provider_rate_limit")))
                   (expect (not (str/includes? rendered "Flattened fallback"))))))

(defdescribe
  gateway-event-chunk-test
  ;; The gateway wire event ships the raw `:code`; the TUI renders it directly
  ;; (the canonical web `block-code` contract), so the projection just carries
  ;; `:code` straight through — no `:render-segments` reconstruction.
  (let [g->c @#'chat/gateway-event->chunk]
    (it "block.started carries the raw code straight through"
        (let [chunk (g->c {"type" "block.started"
                           "iteration" 1
                           "form_index" 0
                           "code" "git_status()\nprint(42)"})]
          (expect (= :form-start (:phase chunk)))
          (expect (= "git_status()\nprint(42)" (:code chunk)))))
    (it "block.output carries the raw code + stdout straight through"
        (let [chunk (g->c {"type" "block.output"
                           "iteration" 1
                           "form_index" 0
                           "code" "git_status()"
                           "stdout" "ok"})]
          (expect (= :form-result (:phase chunk)))
          (expect (= "git_status()" (:code chunk)))
          (expect (= "ok" (:stdout chunk)))))
    (it "block.activity projects the form-owned replacement into the progress reducer"
        (let [chunk
              (g->c
                {"type" "block.activity" "iteration" 1 "form_index" 0 "activity" activity-fixture})]
          (expect (= :form-activity (:phase chunk)))
          (expect (= 0 (:position chunk)))
          (expect (= (activity/from-wire activity-fixture) (:activity chunk)))
          (doseq [invalid [(assoc activity-fixture "schema_version" 1)
                           {"state" "succeeded" "rows" []}]]
            (expect (nil? (g->c {"type" "block.activity"
                                 "iteration" 1
                                 "form_index" 0
                                 "activity" invalid}))))))
    (it "reads the canonical SDK input/live View lifecycle without an Activity detour"
        (let [samples (json/read-json (slurp (io/resource "vis-contract/fixtures/view.json")))
              input (get samples "input")
              live (get samples "live")
              patch (get samples "patch")
              answer (get samples "input_result")
              result (get samples "result")]

          (expect (= {:phase :human-input-open :request input}
                     (g->c {"type" "view.open" "kind" "input" "view_id" "input-one" "view" input})))
          (expect (= {:phase :live-view-open :view live}
                     (g->c {"type" "view.open" "kind" "live" "view_id" "live-one" "view" live})))
          (expect (= {:phase :live-view-patch :patch patch :first-seq 1}
                     (g->c {"type" "view.patch"
                            "kind" "live"
                            "view_id" "live-one"
                            "first_seq" 1
                            "patch" patch})))
          ;; The gateway left out a large patch of an app (view.json `patch_event`).
          (expect (= {:phase :app-view-behind :view-id "live-one" :last-seq 7}
                     (g->c {"type" "view.patch"
                            "kind" "live"
                            "view_id" "live-one"
                            "first_seq" 7
                            "is_elided" true
                            "last_seq" 7})))
          (expect (= {:phase :human-input-close :request-id "input-one" :reason "submitted"}
                     (g->c
                       {"type" "view.close" "kind" "input" "view_id" "input-one" "result" answer})))
          (expect (= {:phase :live-view-close :view-id "live-one" :result result :record-turn-id "turn-one"}
                     (g->c
                       {"type" "view.close" "kind" "live" "view_id" "live-one" "result" result
                        "record_turn_id" "turn-one"})))))
    (it "typed reasoning block delta projects the block's full live text onto :thinking"
        (let [frame (fn [offset text]
                      {"type" "content.block.delta"
                       "iteration" 2
                       "block_id" "t-delta:reasoning:2"
                       "field" "text"
                       "text" text
                       "offset" offset})
              chunk (do (g->c (frame 0 "pon")) (g->c (frame 3 "dering")))]

          (expect (= :reasoning (:phase chunk)))
          (expect (= 2 (:iteration chunk)))
          (expect (= "pondering" (:thinking chunk)))
          ;; A frame that a second subscription repeats changes nothing.
          (expect (= "pondering" (:thinking (g->c (frame 3 "dering")))))
          (expect (nil? (g->c {"type" "content.block.completed" "block_id" "t-delta:reasoning:2"})))
          ;; After a gap only the newest text shows, and a replay from 0 rebuilds the block.
          (expect (= "dering" (:thinking (g->c (frame 3 "dering")))))
          (expect (= "pon" (:thinking (g->c (frame 0 "pon")))))
          (expect (= "pondering" (:thinking (g->c (frame 3 "dering")))))
          (g->c {"type" "content.block.completed" "block_id" "t-delta:reasoning:2"})))
    (it "block.preview remains a block preview rather than reasoning/content"
        (let [chunk (g->c {"type" "block.preview"
                           "iteration" 1
                           "form_index" 0
                           "code" "print(4"
                           "op" "grep"
                           "tool_call_id" "call_1"})]
          (expect (= :tool-preview (:phase chunk)))
          (expect (= "print(4" (:code chunk)))
          (expect (= "grep" (:op chunk)))
          (expect (= "call_1" (:svar/tool-call-id chunk)))))))

(defdescribe
  turn-progress-event-chunk-test
  ;; A coarse `turn.progress` wire event (provider wait, response parse, nested
  ;; Bash call) projects back to the phase the live spinner reads, so an
  ;; ATTACHED tab shows "Vis is running: …" like a locally-run turn.
  (let [g->c @#'chat/gateway-event->chunk]
    (it "a nested tool progress event keeps the precise live label"
        (expect
          (= {:phase :tool-start :iteration 2 :tool-event {:op "bash" :label "clojure -M:test"}}
             (g->c {"type" "turn.progress"
                    "progress" "tool"
                    "op" "bash"
                    "label" "clojure -M:test"
                    "iteration" 2}))))
    ;; A private tool names its wait in `phrase`. Without it the spinner read
    ;; "running: tool sleep-70", and a long command wait looked stuck.
    (it "a nested tool progress event keeps the tool's own phrase"
        (expect (= {:phase :tool-start
                    :iteration 72
                    :tool-event
                    {:op nil :label "sleep-70" :phrase "waiting up to 320s for: sleep 280"}}
                   (g->c {"type" "turn.progress"
                          "progress" "tool"
                          "label" "sleep-70"
                          "phrase" "waiting up to 320s for: sleep 280"
                          "iteration" 72}))))
    (it "Bash progress events keep the phase and command"
        (doseq [phase [:bash-run :bash-bg]]
          (expect (= {:phase phase :iteration 1 :cmd "clojure -M:test"}
                     (g->c {"type" "turn.progress"
                            "progress" (name phase)
                            "cmd" "clojure -M:test"
                            "iteration" 1})))))
    (it "a recording transcription event projects to the live transcription phase"
        (expect
          (= {:phase :attachment-transcription :iteration 1}
             (g->c {"type" "turn.progress" "progress" "attachment-transcription" "iteration" 1}))))
    (it "a recording transcription event keeps which recording it waits on and its percent"
        (expect
          (= {:phase :attachment-transcription
              :iteration 1
              :transcription {:recording 2 :recordings 3 :percent 42}}
             (g->c {"type" "turn.progress"
                    "progress" "attachment-transcription"
                    "iteration" 1
                    "transcription" {"recording" 2 "recordings" 3 "percent" 42}}))))
    (it "a provider-call progress event projects to :provider-call"
        (expect (= {:phase :provider-call :iteration 1}
                   (g->c {"type" "turn.progress" "progress" "provider-call" "iteration" 1}))))
    ;; Regression, reported as "I send and nothing happens": this marker is the only
    ;; thing on the wire during the longest silence of a turn, so the spinner can
    ;; name WHO it is waiting on only if the model rides along with it.
    (it "a provider-call progress event carries the model it is calling"
        (expect (= {:phase :provider-call :iteration 1 :model "claude-opus-5"}
                   (g->c {"type" "turn.progress"
                          "progress" "provider-call"
                          "iteration" 1
                          "model" "claude-opus-5"}))))
    ;; Regression, issue #120: the reason a provider request exists never reached an
    ;; attached tab, so a tool-result continuation read like a fresh user submit.
    (it "a provider-call progress event carries its continuation reason"
        (expect (= {:phase :provider-call :iteration 3 :reason :tool-result}
                   (g->c {"type" "turn.progress"
                          "progress" "provider-call"
                          "iteration" 3
                          "reason" "tool-result"}))))
    ;; The model can stay silent for minutes. The notice says for how long, and
    ;; the spinner moves its clocks from the moment it arrived.
    (it "a provider-wait progress event projects to :provider-wait with its clocks"
        (let [chunk (g->c {"type" "turn.progress"
                           "progress" "provider-wait"
                           "iteration" 3
                           "model" "claude-x"
                           "silent_ms" 25000
                           "connection" "alive"
                           "awaiting_output" true
                           "deadline_in_ms" 215000
                           "deadline_action" "retry"})]
          (expect (= {:phase :provider-wait
                      :iteration 3
                      :model "claude-x"
                      :silent-ms 25000
                      :connection :alive
                      :awaiting-output? true
                      :deadline-in-ms 215000
                      :deadline-action :retry}
                     (dissoc chunk :received-ms)))
          (expect (int? (:received-ms chunk)))))
    ;; A long Python block with no tool call looked like a hung session.
    (it "a legacy progress event projects to a running block with its busy clocks"
        (let [chunk (g->c {"type" "turn.progress"
                           "progress" "python"
                           "iteration" 4
                           "busy_ms" 72000
                           "deadline_in_ms" 228000
                           "cpu_percent" 99})]
          (expect
            (= {:phase :running-block :iteration 4 :display-language "Python"
                :busy-ms 72000 :deadline-in-ms 228000 :cpu-percent 99}
               (dissoc chunk :received-ms)))
          (expect (int? (:received-ms chunk)))))
    (it "a running block event without busy_ms ends the notice"
        (expect (= {:phase :running-block :iteration 4 :display-language "Echo"}
                   (g->c {"type" "turn.progress" "progress" "running-block"
                          "display_language" "Echo" "iteration" 4}))))))

(defdescribe extension-readiness-event-test
  (it "projects readiness and its clear without inventing an iteration (#498)"
      (let [frame {"type" "turn.progress" "turn_id" "t1"}]
        (expect (= {:phase :extension-readiness
                    :extension-wait {:stage :preparing :since-ms 1000 :package "vis-spel"}}
                   (#'chat/gateway-event->chunk
                    (assoc frame "progress" "extension-readiness"
                           "extension_wait" {"stage" "preparing" "since_ms" 1000 "package" "vis-spel"}))))
        (expect (= {:phase :extension-readiness}
                   (#'chat/gateway-event->chunk (assoc frame "progress" "starting")))))))

(defdescribe provider-retry-event-chunk-test
             (let [g->c @#'chat/gateway-event->chunk]
               (it "rehydrates structured retry metadata from the canonical wire event"
                   (let [event (wire-canonical {:type "provider.retry"
                                                :iteration 2
                                                :attempt 1
                                                :max-retries 3
                                                :delay-ms 1000
                                                :error {:type :svar.llm/provider-unavailable
                                                        :message "Provider unavailable"}
                                                :event {:event/type :llm.routing/provider-retry
                                                        :reason :provider-unavailable
                                                        :provider "openai"
                                                        :model "gpt-x"}})
                         chunk (g->c event)]

                     (expect (= :provider-retry-reset (:phase chunk)))
                     (expect (= 2 (:iteration chunk)))
                     (expect (= {:type :svar.llm/provider-unavailable
                                 :message "Provider unavailable"
                                 :attempt 1
                                 :max-retries 3
                                 :delay-ms 1000}
                                (:error chunk)))
                     (expect (= :provider-unavailable (get-in chunk [:event :reason])))
                     (expect (= "openai" (get-in chunk [:event :provider])))))))

(defdescribe
  restore-block-record-test
  ;; The restore chain — persisted envelope → `envelope->block` → `block->form-record`
  ;; — used to be TWO hand-listed projections, so a display field either forgot
  ;; silently vanished on RESUME while the live stream kept it (exactly how
  ;; the card's own `:op` identity was dropped). Both
  ;; builders now project through `vis/form->display` (the ONE display-key
  ;; projection). This guard drives a PERSISTED-SHAPED envelope through the REAL
  ;; restore entry (`it->iteration-entry`) so a drop anywhere in the chain fails.
  (let [it->ie
        @#'chat/it->iteration-entry

        restore
        (fn [env]
          (-> (it->ie {:produced-answer? false :last-iteration-id :iter-1}
                      (wire-canonical {:id :iter-1 :code (:src env) :forms [env]}))
              :forms
              first))]

    ;; Regression: a settled envelope carried the step's Activity and the
    ;; restore chain dropped it, so a REOPENED session showed each step's
    ;; program and its result with no record of what the step CALLED.
    (it "a restored envelope keeps the Activity the step recorded"
        (let [rec
              (restore {:scope "t1/i1" :src "print(1)" :stdout "1\n" :activity activity-fixture})

              activity
              (:activity rec)]

          (expect (some? activity))
          (expect (= (com.blockether.vis.contract.activity/from-wire activity-fixture) activity))))
    (it "a restored stdout envelope keeps its card identity"
        (let [rec
              (restore {:scope "t1/i1"
                        :tag :host
                        :src "print(await grep(query='defn', paths=['src']))"
                        :op "grep"
                        :stdout "a.clj:1: x\n"})

              card
              (vis/result-card rec)]

          (expect (= "grep" (:op card)))
          (expect (str/includes? (:body card) "a.clj:1: x"))))))

;; Regression: the resume projection never read the row's `assistant_prose`, so the
;; commentary the model wrote beside its code — painted live between THINKING and
;; the code band — vanished the moment the turn settled (the terminal refresh swaps
;; in the persisted rows) and after every restart. The answer band owns prose the
;; settled answer repeats (issue #145, the `done(...)` carrier), so the restore path
;; drops that copy exactly like the live settle path does.
(defdescribe
  restore-assistant-prose-test
  (let [it->ie
        @#'chat/it->iteration-entry

        answer
        "The change is in state.clj and the suite is green."

        restored-trace
        (fn [iterations content]
          (with-redefs [db-info
                        (fn []
                          :db)

                        vis/gateway-transcript
                        compose-transcript

                        db-list-session-turns
                        (fn [_db _cid]
                          [{:id :turn-1 :user-request "summarize the fix" :content content}])

                        db-list-session-turn-iterations
                        (fn [_db _turn-id]
                          iterations)]

            (-> ((var-get (resolve 'com.blockether.vis.tui.chat/rebuild-history)) "c1")
                second
                :traces)))]

    (it "a blank persisted prose column restores as no prose at all"
        (let [entry (it->ie {:produced-answer? false :last-iteration-id :other}
                            {"id" "it-1" "position" 1 "assistant_prose" "   " "forms" []})]
          (expect (nil? (:assistant-prose entry)))))
    (it "drops the trace copy of prose the settled answer already carries"
        (let [[entry :as trace] (restored-trace [{:id :iter-1
                                                  :thinking "weighing it up"
                                                  :assistant-prose answer
                                                  :forms [{:scope "t1/i1" :src "done(\"...\")"}]}]
                                                [{"id" "b2" "type" "prose" "markdown" answer}])]
          (expect (= 1 (count trace)))
          (expect (nil? (:assistant-prose entry)))))
    (it "keeps commentary that only resembles the answer"
        (let [commentary
              "The change is in state.clj, and the suite is green."

              [entry]
              (restored-trace [{:id :iter-1
                                :assistant-prose commentary
                                :forms [{:scope "t1/i1" :src "done(\"...\")"}]}]
                              [{"id" "b2" "type" "prose" "markdown" answer}])]

          (expect (= commentary (:assistant-prose entry)))))))

;; Regression: a FAILED provider turn's styled card must survive the
;; `turn!`/`attach!` fold. Those fold the engine's provider-error IR onto
;; canonical error blocks are preserved end-to-end.
;; flatten `:error` into plain text on a fresh conversation.
(defdescribe error-content-test
             (it "preserves canonical provider error blocks"
                 (let [blocks [{"id" "e1"
                                "type" "error"
                                "code" "provider_unavailable"
                                "message" "Provider unavailable"
                                "retryable" true}]]
                   (expect (= blocks (chat/error-content {"content" blocks "error" "boom"})))))
             (it "creates a canonical error block when content is absent"
                 (let [out (chat/error-content {"error" "boom"})]
                   (expect (= "error" (get-in out [0 "type"])))
                   (expect (str/includes? (get-in out [0 "message"]) "boom"))
                   ;; The `"code"` IS the bold label both the error card and the
                   ;; companion paint ABOVE the sentence, so the sentence must
                   ;; not repeat it: `turn_failed ERROR: turn failed` said the
                   ;; same word twice.
                   (expect (= "turn_failed" (get-in out [0 "code"])))
                   (expect (not (str/includes? (get-in out [0 "message"]) "ERROR:"))))))

(defdescribe completion-content-test
             (it "settles a sent queued turn with one notice that names the step"
                 ;; `→ Send now`: the running turn took the message, so the queued
                 ;; turn has no answer of its own. An empty bubble would say nothing.
                 (let [out (chat/completion-content
                             {"status" "sent" "content" [] "into_turn_id" "r0" "iteration" 3})]
                   (expect (= 1 (count out)))
                   (expect (= "notice" (get-in out [0 "type"])))
                   (expect (= "turn_sent" (get-in out [0 "code"]))))))

(defdescribe
  gateway-disconnect-propagation-test
  (let [disconnect (ex-info "SSE disconnected" {:gateway-disconnected true :turn-id "turn-1"})]
    (it "preserves submit disconnect metadata for the TUI reattach path"
        (with-redefs [vis/gateway-submit-turn-sync! (fn [& _]
                                                      (throw disconnect))]
          (try (chat/turn! {:id "session-1"} "hello")
               (expect false)
               (catch clojure.lang.ExceptionInfo e (expect (identical? disconnect e))))))
    (it "preserves attach disconnect metadata for the TUI reattach path"
        (with-redefs [vis/gateway-attach-turn-sync! (fn [& _]
                                                      (throw disconnect))]
          (try (chat/attach! {:id "session-1"} "turn-1")
               (expect false)
               (catch clojure.lang.ExceptionInfo e (expect (identical? disconnect e))))))))

(defdescribe resume-queue-order-test
  (it "reads one resume projection and one bounded transcript before it subscribes"
      (let [sid (str (random-uuid))
            base (str "/v1/sessions/" sid)
            calls (atom [])]
        (with-redefs-fn
          {#'vis/send-json! (fn [method path]
                             (swap! calls conj [method path])
                             (cond (= path (str base "?include=resume"))
                                   {"id" sid "title" "Saved" "status" "idle"
                                    "resume" {"cursor" 15 "workspace" {"root" "/test"}
                                              "queued_turns" [{"turn_id" "q2" "queued_at" 2}
                                                              {"turn_id" "q1" "queued_at" 1}]}}
                                   (= path (str base "/transcript?limit=10&attachments=descriptors"))
                                   {"turns" [] "total" 247 "offset" 237 "has_more" true}
                                   :else (throw (ex-info "Unexpected exchange" {:path path}))))
           #'vis/gateway-mux-subscribe! (fn [session _ cursor]
                                         (swap! calls conj [:subscribe session cursor])
                                         (fn []))}
          (fn []
            (let [session (chat/resume-session sid)]
              ((chat/subscribe-session-events! sid identity (:event-cursor session)))
              (expect (= [["GET" (str base "?include=resume")]
                          ["GET" (str base "/transcript?limit=10&attachments=descriptors")]
                          [:subscribe sid 15]] @calls))
              (expect (= "Saved" (:title session)))
              (expect (= {"root" "/test"} (:workspace session)))
              (expect (= {:total 247 :offset 237 :has-more true} (:history-cursor session)))
              (expect (= ["q2" "q1"] (mapv :turn-id (:queued-turns session)))))))))
  (it "samples the legacy cursor before reading the queue"
      (let [sid (str (random-uuid))
            base (str "/v1/sessions/" sid)
            row {"id" sid "status" "idle"}
            calls (atom [])
            seq-no (atom 11)
            drained {"turn_id" "q1" "status" "completed" "request" "look"}]
        (with-redefs-fn
          {#'vis/send-json! (fn [_ path]
                             (swap! calls conj path)
                             (cond (= path (str base "?include=resume")) row
                                   (= path (str base "/seq")) {"seq" @seq-no}
                                   (= path (str base "?include=queued"))
                                   (do (reset! seq-no 14)
                                       (assoc row "queued_turns" [{"turn_id" "q1"}]))
                                   (= path (str base "/transcript?limit=10&attachments=descriptors"))
                                   {"turns" [drained]}
                                   :else (throw (ex-info "Unexpected exchange" {:path path}))))
           #'vis/gateway-mux-subscribe! (fn [_ _ cursor]
                                         (swap! calls conj cursor)
                                         (fn []))}
          (fn []
            (let [session (chat/resume-session sid)]
              ((chat/subscribe-session-events! sid identity (:event-cursor session)))
              (expect (= ["q1" "q1"] (mapv :session-turn-id (:history session))))
              (expect (empty? (:queued-turns session)))
              (expect (= [(str base "?include=resume") (str base "/seq")
                          (str base "?include=queued")
                          (str base "/transcript?limit=10&attachments=descriptors") 11]
                         @calls)))))))
  (it "does not attach a running snapshot that completed before the transcript read"
      (let [sid (str (random-uuid))]
        (with-redefs [vis/gateway-soul (fn [_ _] {"id" sid "status" "running" "current_turn_id" "t1"
                                                  "resume" {"cursor" 10 "queued_turns" [{"turn_id" "t2"}]}})
                      vis/gateway-transcript-page
                      (fn [_ _] {"turns" [{"turn_id" "t1" "status" "completed"}
                                         {"turn_id" "t2" "status" "completed"}]})]
          (let [session (chat/resume-session sid)]
            (expect (= "idle" (:status session)))
            (expect (nil? (:current-turn-id session)))
            (expect (empty? (:queued-turns session)))
            (expect (= 10 (:event-cursor session))))))))

(defdescribe
  queue-sync-event-chunk-test
  ;; Queue lifecycle events (from ANY sibling channel) project to :queue-sync
  ;; chunks so every attached TUI mirrors the gateway's queued backlog live.
  (let [g->c @#'chat/gateway-event->chunk]
    (it "turn.queued projects to :add with the prompt text"
        (expect (= {:phase :queue-sync :op :add :turn-id "q1" :text "hi"}
                   (g->c {"type" "turn.queued" "turn_id" "q1" "request" "hi"}))))
    ;; The submitter's correlation id (the idempotency key it sent) rides along so
    ;; the channel that queued the turn binds its optimistic row by ID, not text.
    (it "turn.queued carries the submitter's correlation id when the gateway has one"
        (expect
          (= {:phase :queue-sync :op :add :turn-id "q1" :text "hi" :client-id "cid-1"}
             (g->c
               {"type" "turn.queued" "turn_id" "q1" "request" "hi" "idempotency_key" "cid-1"}))))
    (it "turn.queued.moved carries the new order"
        (let [payload {"turn_id" "q2" "queue" ["q2" "q1"]}]
          (expect (document/valid-json? "gateway" "turn_queued_moved_payload" payload))
          (expect (= {:phase :queue-sync :op :move :turn-id "q2" :queue ["q2" "q1"]}
                     (g->c (assoc payload "type" "turn.queued.moved"))))))
    (it "turn.queued.updated projects to :update"
        (expect (= {:phase :queue-sync :op :update :turn-id "q1" :text "hi2"}
                   (g->c {"type" "turn.queued.updated" "turn_id" "q1" "request" "hi2"}))))
    ;; "Send now": the gateway mirrors the whole row, `deliver` included, so a row
    ;; marked from ANY channel paints as `→ · next iter` here too; an unmarked
    ;; row comes back as `turn_end`.
    (it "turn.queued and turn.queued.updated carry the row's delivery mode"
        (expect
          (= {:phase :queue-sync :op :add :turn-id "q1" :text "hi" :deliver "next_iteration"}
             (g->c
               {"type" "turn.queued" "turn_id" "q1" "request" "hi" "deliver" "next_iteration"})))
        (expect
          (= {:phase :queue-sync :op :update :turn-id "q1" :text "hi" :deliver "turn_end"}
             (g->c
               {"type" "turn.queued.updated" "turn_id" "q1" "request" "hi" "deliver" "turn_end"}))))
    (it "turn.queued.sent (delivered into the running turn) projects to :delete"
        (expect
          (= {:phase :queue-sync :op :delete :turn-id "q1"}
             (g->c {"type" "turn.queued.sent" "turn_id" "q1" "into_turn_id" "t1" "iteration" 3}))))
    ;; An image queued as a path: the gateway ships the chip preview beside the
    ;; raw request, and the chunk carries BOTH - `:text` still re-attaches on
    ;; edit, `:preview-text` is what the queue strip paints.
    (it "turn.queued carries the gateway's path-free preview when there is one"
        (expect (= {:phase :queue-sync
                    :op :add
                    :turn-id "q1"
                    :text "/tmp/shot.png\nlook"
                    :preview-text "\ud83d\uddbc shot.png look"}
                   (g->c {"type" "turn.queued"
                          "turn_id" "q1"
                          "request" "/tmp/shot.png\nlook"
                          "request_preview" "\ud83d\uddbc shot.png look"}))))
    (it "turn.queued.deleted projects to :delete"
        (expect (= {:phase :queue-sync :op :delete :turn-id "q1"}
                   (g->c {"type" "turn.queued.deleted" "turn_id" "q1"}))))
    (it "a cancelled delete carries the reason and the dropped text back"
        ;; The words are how the editor restores them; the reason is how the
        ;; editor tells a user cancel from a plain row delete.
        (expect
          (= {:phase :queue-sync :op :delete :turn-id "q1" :reason "cancelled" :text "queued words"}
             (g->c {"type" "turn.queued.deleted"
                    "turn_id" "q1"
                    "reason" "cancelled"
                    "request" "queued words"}))))
    (it "turn.queued.drained (gateway auto-start) projects to :delete"
        (expect (= {:phase :queue-sync :op :delete :turn-id "q1"}
                   (g->c {"type" "turn.queued.drained" "turn_id" "q1"}))))
    (it "refreshes recording words, not measures the terminal does not show"
        (let [frame {"type" "turn.attachment_updated" "turn_id" "t1" "attachment_id" "a1" "seq" 7}]
          (expect (= {:phase :turn-attachment-words :turn-id "t1" :seq 7}
                     (g->c (assoc frame "change" "words"))))
          (expect (nil? (g->c (assoc frame "change" "measures"))))))
    (it "turn.started projects its submit correlation id with the canonical run-start clock"
        (expect (= {:phase :turn-start
                    :turn-id "t1"
                    :client-id "cid-1"
                    :request "hi"
                    :request-kind :user
                    :council nil
                    :started-at-ms 1234
                    :server-at-ms nil}
                   (g->c {"type" "turn.started"
                          "turn_id" "t1"
                          "idempotency_key" "cid-1"
                          "request" "hi"
                          "request_kind" "user"
                          "started_at" 1234}))))))

(defdescribe
  title-sync-event-chunk-test
  ;; `session.title_updated` (auto-title or rename — possibly produced in a
  ;; SIBLING process: another TUI, the web, the serve daemon) must project to a
  ;; :title-sync chunk. Before this projection existed the TUI dropped the
  ;; event entirely, so a foreign-generated title only appeared after closing
  ;; and reopening the tab (which re-reads the DB title).
  (let [g->c @#'chat/gateway-event->chunk]
    (it "projects the titled session's id and the new title"
        (expect (= {:phase :title-sync :session-id "aaa" :title "Tab Sync Fix"}
                   (g->c
                     {"type" "session.title_updated" "session_id" "aaa" "title" "Tab Sync Fix"}))))
    (it "reads string-keyed wire events too (SSE JSON)"
        (expect (= {:phase :title-sync :session-id "bbb" :title "T"}
                   (g->c {"type" "session.title_updated" "session_id" "bbb" "title" "T"}))))
    (it "a foreign copy keeps the TITLED session's id from the payload"
        ;; gateway state/broadcast-title-event! stores a copy on every OTHER
        ;; registered session; `session_id` names the ring that copy rode in on,
        ;; and `titled_session_id` names its subject — the chunk must carry THAT.
        (expect (= "other-session"
                   (:session-id (g->c {"type" "session.title_updated"
                                       "session_id" "subscribed-session"
                                       "titled_session_id" "other-session"
                                       "title" "X"})))))))

(defdescribe model-sync-event-chunk-test
             ;; `session.model_updated` — this session was repointed at another model
             ;; SOMEWHERE ELSE (the companion app, a sibling TUI process/tab, an embedded
             ;; caller). Dropping the event left the footer chip naming this process's last
             ;; local pick until the tab was reopened, while the turns already ran on the
             ;; provider/model the gateway had stored.
             (let [g->c @#'chat/gateway-event->chunk]
               (it "projects the newly pinned provider/model pair"
                   (expect (= {:phase :model-sync :provider "zai-coding-plan" :model "glm-4.7"}
                              (g->c {"type" "session.model_updated"
                                     "provider" "zai-coding-plan"
                                     "model" "glm-4.7"}))))
               (it "a cleared override still projects — blank pair, not a dropped event"
                   (expect (= {:phase :model-sync :provider nil :model nil}
                              (g->c {"type" "session.model_updated"}))))))

(defdescribe
  terminal-event-chunk-test
  ;; The persistent mux must carry terminal lifecycle events independently of
  ;; the blocking submit transport, otherwise a completed backend turn can
  ;; leave an optimistic TUI spinner alive forever.
  (let [g->c @#'chat/gateway-event->chunk]
    (it
      "projects all canonical terminal event variants"
      (expect
        (= [{:phase :turn-terminal
             :turn-id "t1"
             :client-id "c1"
             :status "completed"
             :request-kind :council
             :subagent true
             :content [{"id" "b1" "type" "prose" "markdown" "done"}]}
            {:phase :turn-terminal
             :turn-id "t2"
             :client-id nil
             :status "failed"
             :request-kind :user
             :subagent false}
            {:phase :turn-terminal
             :turn-id "t3"
             :client-id nil
             :status "cancelled"
             :request-kind :user
             :subagent false}]
           (mapv
             g->c
             [{"type" "turn.completed"
               "turn_id" "t1"
               "idempotency_key" "c1"
               "request_kind" "council"
               "subagent" true
               "status" "completed"
               "content" [{"id" "b1" "type" "prose" "markdown" "done"}]}
              {"type" "turn.failed" "turn_id" "t2" "request_kind" "user" "subagent" false}
              {"type" "turn.cancelled" "turn_id" "t3" "request_kind" "user" "subagent" false}]))))))

(it "rehydrates a structured iteration error for the transient retry row"
    (let [g->c
          @#'chat/gateway-event->chunk

          chunk
          (g->c (wire-canonical
                  {:type "iteration.error"
                   :iteration 3
                   :error "upstream reset"
                   :error-data {:type :svar.core/http-error :message "upstream reset" :status 503}
                   :provider-error-data {:kind :gateway-unavailable
                                         :title "Provider unavailable"
                                         :explanation "WHAT HAPPENED: the provider is unavailable."
                                         :next-step "NEXT STEP: retry."
                                         :facts [["HTTP" "503"]]}}))]

      (expect (= :iteration-error (:phase chunk)))
      (expect (= {:type :svar.core/http-error
                  :message "upstream reset"
                  :status 503
                  :provider-error-info {:kind :gateway-unavailable
                                        :title "Provider unavailable"
                                        :explanation "WHAT HAPPENED: the provider is unavailable."
                                        :next-step "NEXT STEP: retry."
                                        :facts [["HTTP" "503"]]}}
                 (:error chunk)))))

(defdescribe user-recording-transcript-fence-test
             ;; A persisted RECORDING has no picture to re-render, so the turn used to carry
             ;; nothing but a `memo.m4a` chip — the terminal cannot play it, and what it SAID
             ;; was unreachable. The gateway transcribed it once on the way in; history now
             ;; appends the words as a collapsed `vis-transcript` fence.
             (let [render @#'chat/user-request-with-images]
               (it "appends what a user's recording says, once, as its own fence"
                   (let [out (render "listen to /tmp/memo.m4a"
                                     (wire-canonical [{:filename "memo.m4a"
                                                       :media-type "audio/mp4"
                                                       :source "user"
                                                       :transcription "buy milk and call back"}]))]
                     (expect (str/includes? out "````vis-transcript"))
                     (expect (str/includes? out "[Transcription #1: memo.m4a]"))
                     (expect (str/includes? out "buy milk and call back"))))
               (it "leaves a turn alone when nothing could read the recording"
                   ;; No engine, or audio it could not decode: the chip is what it always was.
                   (let [out (render "listen to /tmp/memo.m4a"
                                     (wire-canonical [{:filename "memo.m4a"
                                                       :media-type "audio/mp4"
                                                       :source "user"}]))]
                     (expect (not (str/includes? out "vis-transcript")))))
               (it "never speaks for the MODEL's own audio artifact"
                   ;; Only what the human attached belongs in the human's own bubble.
                   (let [out (render "make me a sound"
                                     (wire-canonical [{:filename "reply.m4a"
                                                       :media-type "audio/mp4"
                                                       :source "tool"
                                                       :transcription "spoken answer"}]))]
                     (expect (not (str/includes? out "vis-transcript")))))))

;; Regression coverage: log-only turns must survive the draft-to-history boundary.
(defdescribe shared-log-history-test
             (it "keeps both exported log containers in optimistic and resumed messages"
                 (doseq [[filename media] [["vis-diagnostics.jsonl.gz" "application/gzip"]
                                           ["vis-diagnostics.jsonl" "application/x-ndjson"]]]
                   (let [attachment {:filename filename :media-type media :source "user"}
                         staged (chat/user-request-with-staged-attachments "" [attachment])
                         messages (@#'chat/turns->messages
                                   [{"turn_id" "logs"
                                     "status" "completed"
                                     "request" ""
                                     "attachments" (wire-canonical [attachment])}])
                         user (first (filter #(= :user (:role %)) messages))]

                     (expect (str/includes? staged filename))
                     (expect (str/includes? (:text user) filename))
                     (expect (not (str/includes? (:text user) "vis-image")))))))

(defdescribe explicit-turn-attachment-test
             (it "passes explicit inline attachments to the canonical gateway request"
                 (let [sent
                       (atom nil)

                       attachments
                       [{:filename "screen.png" :media-type "image/png" :base64 "aW1hZ2U="}]]

                   (with-redefs [vis/gateway-submit-turn-sync! (fn [_sid opts]
                                                                 (reset! sent opts)
                                                                 {"content" []})]
                     (chat/turn! {:id "s1"} "describe this" {:attachments attachments})
                     (expect (= {:request "describe this" :attachments attachments}
                                (select-keys @sent [:request :attachments])))
                     (expect (not (str/includes? (:request @sent) "screen.png")))))))

;; Issue #278 (second cause of the repeated scroll bounce): a session opens on its
;; NEWEST turns, so the oldest loaded turn is rarely turn 0 — and with the gateway's
;; byte cap that cursor can sit closer to the start than one older page is wide.
;; Asking for a whole page from there reached back PAST the cursor and re-sent turns
;; the transcript already had. The duplicates gave two rows the same semantic scroll
;; anchor, and input-free frames flipped between the copies.
(defn- transcript-window
  "`state/transcript-page`'s window arithmetic over a session of `total` turns."
  [total {:keys [limit offset]}]
  (let [total
        (long total)

        lim
        (if limit (max 0 (min (long limit) total)) total)

        start
        (if offset (max 0 (min (long offset) total)) (max 0 (- total lim)))

        end
        (min total (+ start lim))]

    {"turns" (mapv (fn [i]
                     {"turn_id" (str "t" i) "status" "completed" "request" (str "turn " i)})
                   (range start end))
     "total" total
     "offset" start
     "has_more" (pos? start)}))

(defn- page-turn-ids
  "Gateway turn ids of the user rows one history page projected."
  [page]
  (into [] (comp (filter #(= :user (:role %))) (map :session-turn-id)) (:messages page)))

(defdescribe older-history-test
             (it "asks only for the turns above the oldest loaded cursor"
                 (let [asked (atom [])]
                   (with-redefs [vis/gateway-transcript-page (fn [_ opts]
                                                               (swap! asked conj opts)
                                                               (transcript-window 11 opts))]
                     (let [opened (chat/history-page "sid" {:limit chat/resume-tail-turns})
                           older (chat/older-history "sid" (:offset opened))]

                       (expect (= 1 (:offset opened)))
                       (expect (= {:limit 1 :offset 0 :descriptors-only? true} (peek @asked)))
                       (expect (= ["t0"] (page-turn-ids older)))
                       (expect (= 0 (:offset older)))
                       (expect (false? (:has-more older)))))))
             (it "pages a whole window when a whole window is older"
                 (let [asked (atom [])]
                   (with-redefs [vis/gateway-transcript-page (fn [_ opts]
                                                               (swap! asked conj opts)
                                                               (transcript-window 40 opts))]
                     (let [older (chat/older-history "sid" 30)]
                       (expect (= {:limit chat/older-page-turns :offset 20 :descriptors-only? true} (peek @asked)))
                       (expect (= (mapv #(str "t" %) (range 20 30)) (page-turn-ids older)))))))
             (it "asks for nothing once the oldest turn is loaded"
                 (let [asked (atom [])]
                   (with-redefs [vis/gateway-transcript-page (fn [_ opts]
                                                               (swap! asked conj opts)
                                                               (transcript-window 40 opts))]
                     (expect (nil? (chat/older-history "sid" 0)))
                     (expect (empty? @asked))))))

;; Issue #212: the Activity band used to DROP operations at its row cap. The record
;; keeps them all, so the TUI reads windows of it — and a broken read has to look
;; different from an empty one, or a retry would look like nothing left to show.

(def ^:private retained-window
  {"state" "succeeded"
   "counts" {"running" 0 "succeeded" 1 "failed" 0 "cancelled" 0}
   "rows" [{"id" "r1"
            "sequence" 0
            "operation" "search_files"
            "presenter" "generic"
            "signal" "observation"
            "state" "succeeded"
            "summary" "Search files"
            "resources" []
            "evidence" []}]
   "history" {"id" "6f1c9c9e-6f6b-4a3a-9b3e-3f9a0a1b2c3d"
              "revision" 4
              "total" 274
              "after" 32
              "next_after" 64}})

(defdescribe
  activity-record-window-test
  (it "reads one window of the retained record in engine spelling"
      (let [asked (atom nil)]
        (with-redefs [vis/activity-page (fn [session-id activity-id opts]
                                          (reset! asked [session-id activity-id opts])
                                          retained-window)]
          (let [page (chat/activity-page "sid" "a1" {:after 32 :revision 4})]
            (expect (= ["sid" "a1"
                        {:after 32 :limit (long activity/page-row-limit) :query nil :revision 4}]
                       @asked))
            (expect (= 274 (get-in page [:history :total])))
            (expect (= 64 (get-in page [:history :next-after])))
            (expect (= ["r1"] (mapv :id (:rows page))))))))
  (it "asks for one page worth of rows when the caller names no limit"
      (let [asked (atom nil)]
        (with-redefs [vis/activity-page (fn [_ _ opts]
                                          (reset! asked opts)
                                          retained-window)]
          (chat/activity-page "sid" "a1" {})
          (expect (= (long activity/page-row-limit) (:limit @asked))))))
  (it "carries a search to the record, not to the window in hand"
      (let [asked (atom nil)]
        (with-redefs [vis/activity-page (fn [_ _ opts]
                                          (reset! asked opts)
                                          retained-window)]
          (chat/activity-page "sid" "a1" {:after 0 :query "patch"})
          (expect (= "patch" (:query @asked))))))
  (it "reports a broken read instead of an empty record"
      (with-redefs [vis/activity-page (fn [& _]
                                        (throw (ex-info "gateway down" {})))]
        (expect (= {:rows [] :failed true} (chat/activity-page "sid" "a1" {:after 0}))))
      (with-redefs [vis/activity-page (fn [& _]
                                        nil)]
        (expect (= {:rows [] :failed true} (chat/activity-page "sid" "a1" {:after 0})))))
  (it "marks a record that moved on as stale, never as an ordinary failure"
      (with-redefs [vis/activity-page (fn [& _]
                                        :activity-changed)]
        (expect (= {:rows [] :failed true :stale true}
                   (chat/activity-page "sid" "a1" {:after 32 :revision 4})))))
  (it "exports the whole history as text, pinned to the revision on screen"
      (let [asked (atom nil)]
        (with-redefs [vis/activity-export (fn [session-id activity-id revision]
                                            (reset! asked [session-id activity-id revision])
                                            "1. Search files\n2. Run tests")]
          (expect (= {:text "1. Search files\n2. Run tests"} (chat/activity-export "sid" "a1" 4)))
          (expect (= ["sid" "a1" 4] @asked)))))
  (it "refuses to hand back half a history"
      (with-redefs [vis/activity-export (fn [& _]
                                          (throw (ex-info "gateway down" {})))]
        (expect (= {:failed true} (chat/activity-export "sid" "a1" nil))))
      (with-redefs [vis/activity-export (fn [& _]
                                          nil)]
        (expect (= {:failed true} (chat/activity-export "sid" "a1" nil))))
      (with-redefs [vis/activity-export (fn [& _]
                                          :activity-changed)]
        (expect (= {:failed true :stale true} (chat/activity-export "sid" "a1" 4))))))

(defdescribe
  delivered-user-input-chunk-test
  ;; `→ Send now`: the step that read the queued messages shows them as a "You"
  ;; block, live (the `turn.input` event) and on replay (the iteration row's
  ;; `user_input`), through the ONE trace-entry key `:user-input`.
  (let [g->c
        @#'chat/gateway-event->chunk

        wire-rows
        [{"queued_turn_id" "q1" "request" "ship it"}
         {"queued_turn_id" "q2"
          "request" "/tmp/shot.png\nlook"
          "display_request" "\ud83d\uddbc shot.png look"
          "attachment_previews" [{"name" "shot.png"}]} {"queued_turn_id" "q3" "request" ""}]

        rows
        [{:request "ship it" :queued-turn-id "q1"}
         {:request "/tmp/shot.png\nlook"
          :queued-turn-id "q2"
          :display-request "\ud83d\uddbc shot.png look"
          :attachment-previews [{"name" "shot.png"}]}]]

    (it "turn.input projects to :user-input on its step, dropping blank requests"
        (expect (= {:phase :user-input :iteration 3 :messages rows}
                   (g->c {"type" "turn.input" "turn_id" "t1" "iteration" 3 "messages" wire-rows}))))
    (it "a replayed iteration row carries the same messages on its trace entry"
        (let [[entry] (chat/iteration-rows->trace
                        [{"id" "it-3" "position" 3 "forms" [] "user_input" wire-rows}]
                        false)]
          (expect (= rows (:user-input entry)))))
    (it "a replayed iteration row without delivered messages has no :user-input"
        (let [[entry] (chat/iteration-rows->trace [{"id" "it-1" "position" 1 "forms" []}] false)]
          (expect (nil? (:user-input entry)))))
    (it "a slash turn's synthetic iteration projects to no trace"
        ;; Vis #363: the live refresh painted the `user-slash` form as RAW EXECUTION.
        (let [slash
              [{"id" "it-1" "position" 1 "forms" [{"tag" "user-slash" "src" "/reload"}]}]

              bang
              [{"id" "it-1" "position" 1 "forms" [{"tag" "user-bash" "src" "ls"}]}]]

          (expect (chat/slash-turn-rows? slash))
          (expect (= [] (chat/iteration-rows->trace slash false)))
          (expect (not (chat/slash-turn-rows? bang)))
          (expect (= 1 (count (chat/iteration-rows->trace bang false))))))
    (it "a failed model call projects to a step without forms"
        ;; User report: a provider 401 showed an empty RAW EXECUTION step above its error.
        (let [[failed thought kept timed-out]
              (chat/iteration-rows->trace
                [{"id" "it-1" "position" 1 "status" "error" "code" ""}
                 {"id" "it-2" "position" 2 "status" "error" "code" "" "thinking" "Plan."}
                 {"id" "it-3" "position" 3 "code" "x = 1"}
                 {"id" "it-4" "position" 4 "code" "" "error" "eval timeout"}]
                false)]
          (expect (= [] (:forms failed)))
          (expect (= [] (:forms thought)))
          (expect (= "Plan." (:thinking thought)))
          (expect (= ["x = 1"] (mapv :code (:forms kept))))
          (expect (= ["eval timeout"] (mapv :error (:forms timed-out))))))
    (it "the live tracker keeps the messages on the step the chunk names"
        (let [{:keys [on-chunk get-timeline]} (progress/make-progress-tracker)]
          (on-chunk {:phase :user-input :iteration 2 :messages rows})
          (let [[entry] (get-timeline)]
            (expect (= 1 (count (get-timeline))))
            (expect (= 2 (:iteration entry)))
            (expect (= rows (:user-input entry))))))))

(defdescribe
  open-tools-test
  (it "replaces the tools of the first opened session once, then never again"
      (let [calls (atom [])]
        (with-redefs [vis/gateway-set-session-tools! (fn [sid tools]
                                                       (swap! calls conj [sid tools])
                                                       {"id" sid})]
          (chat/set-launch-session-options! {:tools ["-py.repl_stop"]
                                             :open-tools ["-py.repl_stop"]})
          (#'chat/apply-open-tools! "first")
          (#'chat/apply-open-tools! "second")
          (expect (= [["first" ["-py.repl_stop"]]] @calls)))
        (chat/set-launch-session-options! {})))
  (it "turns a refused list into a user error"
      (with-redefs [vis/gateway-set-session-tools! (fn [& _]
                                                     (throw (ex-info "Unknown tool: py.lnt."
                                                                     {:http-status 400})))]
        (chat/set-launch-session-options! {:open-tools ["py.lnt"]})
        (let [e (try (#'chat/apply-open-tools! "sid") nil (catch clojure.lang.ExceptionInfo e e))]
          (expect (:vis/user-error (ex-data e)))))))

(defdescribe
  handsfree-presentation-test
  (let [progress-block
        {"id" "p" "type" "conversation" "phase" "progress" "text" "Checking now"}

        answer
        {"id" "a" "type" "conversation" "phase" "answer" "text" "The work is ready"}

        visual
        {"id" "v" "type" "visual" "markdown" "```mermaid\ngraph TD; A-->B\n```"}

        silence
        {"id" "s" "type" "silence" "reason" "user_requested"}

        g->c
        @#'chat/gateway-event->chunk]

    (it "keeps conversation and visual content on screen and hides silence and old speech"
        (expect (= "The work is ready\n\n```mermaid\ngraph TD; A-->B\n```"
                   (chat/content->markdown [answer visual silence
                                            (content/speech "Spoken only")]))))
    (it "keeps literal conversation punctuation and the exact clipboard text"
        (let [block (assoc answer "text" "Use snake_case and a-b.")]
          (expect (= "Use snake\\_case and a\\-b\\." (chat/content->markdown [block])))
          (expect (= "Use snake_case and a-b." (content/text-projection [block silence])))))
    (it "accepts canonical typed answers and leaves their identities unchanged"
        (expect (= [answer visual] (content/answer-content [answer visual]))))
    (it "deduplicates streamed records and moves final blocks out of the trace"
        (let [{:keys [on-chunk get-timeline]}
              (progress/make-progress-tracker)

              feed
              (fn [block]
                (on-chunk (g->c {"type" "content.block.started"
                                 "iteration" 1
                                 "block_id" (get block "id")
                                 "block" block}))
                (g->c {"type" "content.block.completed" "block_id" (get block "id")}))]

          (doseq [block [progress-block answer visual silence answer]]
            (feed block))
          (let [timeline
                (get-timeline)

                settled
                (chat/drop-answered-trace-prose timeline [answer visual silence])]

            (expect (= 4 (count (:presentation-content (first timeline)))))
            (expect (= "Checking now\n\nThe work is ready\n\n```mermaid\ngraph TD; A-->B\n```"
                       (:assistant-prose (first timeline))))
            (expect (nil? (:thinking (first timeline))))
            (expect (= [progress-block] (:presentation-content (first settled))))
            (expect (= "Checking now" (:assistant-prose (first settled)))))))
    (it "keeps earlier typed records with different identities and equal text"
        (let [earlier
              (assoc answer
                "id" "earlier"
                "phase" "progress")

              entry
              {:presentation-content [earlier answer]
               :assistant-prose (content/presentation-markdown [earlier answer])}

              [settled]
              (chat/drop-answered-trace-prose [entry] [answer])]

          (expect (= [earlier] (:presentation-content settled)))
          (expect (= (content/presentation-markdown [earlier]) (:assistant-prose settled)))))
    (it "restores typed progress and visuals without raw provider records"
        (let [blocks
              [progress-block visual]

              [entry]
              (chat/iteration-rows->trace [{"id" "typed-iteration"
                                            "position" 1
                                            "forms" []
                                            "presentation_content" blocks
                                            "assistant_prose" "raw provider JSON"}]
                                          false)]

          (expect (= blocks (:presentation-content entry)))
          (expect (= (content/presentation-markdown blocks) (:assistant-prose entry)))
          (expect (nil? (:assistant-prose (first (chat/drop-answered-trace-prose [entry]
                                                                                 blocks)))))))
    (it "recovers missed stream frames from the completed iteration"
        (let [{:keys [on-chunk get-timeline]}
              (progress/make-progress-tracker)

              blocks
              [answer visual]]

          (on-chunk (g->c {"type" "iteration.completed"
                           "iteration" 1
                           "presentation_content" blocks
                           "assistant_prose" "raw provider JSON"}))
          (expect (= blocks (:presentation-content (first (get-timeline)))))
          (expect (= (content/presentation-markdown blocks)
                     (:assistant-prose (first (get-timeline)))))
          (on-chunk (g->c {"type" "iteration.completed"
                           "iteration" 1
                           "presentation_content" []
                           "assistant_prose" "raw provider JSON"}))
          (expect (nil? (:assistant-prose (first (get-timeline)))))))
    (it "does not show silence as prose"
        (let [{:keys [on-chunk get-timeline]} (progress/make-progress-tracker)]
          (on-chunk (g->c {"type" "content.block.started" "iteration" 2 "block" silence}))
          (expect (nil? (:assistant-prose (first (get-timeline)))))))))
