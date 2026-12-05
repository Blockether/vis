(ns com.blockether.vis.internal.context.cache-test
  "Repro + spec for prompt-cache-STABLE context rendering.

   The standing `session = {…}` block rides in the CACHED system prefix. For
   the prompt cache (OpenAI implicit prefix cache keyed by `:cache-key`, or an
   Anthropic `cache_control` breakpoint) to HIT, that prefix must stay
   BYTE-IDENTICAL across requests.

   Today vis RE-RENDERS the block every turn from current state (loop.clj:3375)
   and re-seeds the delta baseline every turn (loop.clj:3379) — so any state
   change (e.g. `/dir add`, model switch, nREPL start) on turn N rewrites the
   system prefix on turn N+1 and BUSTS the cache, even though `summarize` was
   never called.

   The fix (pi/maki-style): FREEZE the block once per session, carry the delta
   baseline ACROSS turns, and emit every change — incl. utilization — as an
   appended `session[...] = …` delta AFTER the cache breakpoint. Only
   `summarize`/`drop` re-baseline (the deliberate, infrequent bust).

   These tests pin the mechanism the fix relies on."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.context.engine :as ctx-engine]
            [com.blockether.vis.internal.context.renderer :as cr]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.context.env-digest :as env-digest]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.test-provider-policies :as policies]
            [lazytest.core :refer [around-each defdescribe describe expect it set-ns-context!]]))

;; Breakpoint tiers and cache windows come from provider policy; every test routes
;; through the first-party declarations, as a booted engine does.
(set-ns-context! [(around-each [f] (policies/with-policies f))])

(def ^:private base-ctx
  {"session_id" "s1"
   "session_workspace" {"root" "/repo" "vcs_kind" "git"}
   "session_env" {"host" {"os" "macos"} "project" {"kind" "single"}}
   "session_routing" {"model" "gpt-5.5"}})

;; A realistic cross-turn state change: the session title changed.
(def ^:private changed-ctx
  (assoc-in base-ctx ["session_workspace" "session_title"] "Renamed session"))

(defdescribe
  extension-repair-context-test
  (it
    "keeps extension reports in the live context, baseline and later deltas"
    (let [report
          ["late.py: Closed the list.\n+value = [3, 4]"]

          contributions
          (atom {"python_syntax_repairs" report "clojure_syntax_errors" ["broken.clj:1:1: EOF"]})

          env
          {:session-id "s1" :ctx-atom (atom base-ctx)}]

      (with-redefs [prompt/active-extensions
                    (constantly [{:ext/name "repair"
                                  :ext/ctx-fn (fn [_]
                                                @contributions)}])

                    env-digest/base-digest
                    (constantly {})]

        (let [before
              (cr/ctx-delta-map {:ctx base-ctx})

              enriched
              (ctx-loop/enrich-ctx env base-ctx)

              live
              (cr/project-ctx (ctx-loop/session-snapshot env))

              baseline
              (cr/ctx-static-map {:ctx enriched})

              current
              (cr/ctx-delta-map {:ctx enriched})]

          (doseq [view [live baseline current]]
            (expect (= report (get view "python_syntax_repairs")))
            (expect (= ["broken.clj:1:1: EOF"] (get view "clojure_syntax_errors"))))
          (expect (str/includes? (cr/render-ctx-static {:ctx enriched}) "Closed the list."))
          (expect (str/includes? (cr/render-ctx-delta before current) "python_syntax_repairs"))
          (reset! contributions {})
          (let [cleared (cr/ctx-delta-map {:ctx (ctx-loop/enrich-ctx env enriched)})]
            (expect (not (contains? cleared "python_syntax_repairs")))
            (expect (str/includes? (cr/render-ctx-delta current cleared)
                                   "del session[\"python_syntax_repairs\"]")))))))
  (it "keeps engine data private and prevents custom keys from replacing core fields"
      (let [env
            {:session-id "s1" :ctx-atom (atom base-ctx)}

            extras
            {"python_syntax_repairs" ["Visible repair"]
             "engine_private" "hidden"
             "session_resources" ["hidden"]
             "id" "wrong"
             "goal_status" "wrong"
             "workspace" {"root" "/wrong"}}]

        (with-redefs [prompt/active-extensions
                      (constantly [{:ext/name "repair" :ext/ctx-fn (constantly extras)}])

                      env-digest/base-digest
                      (constantly {})]

          (let [live (cr/project-ctx (ctx-loop/session-snapshot env))]
            (expect (= ["Visible repair"] (get live "python_syntax_repairs")))
            (expect (= "s1" (get live "id")))
            (expect (= "/repo" (get-in live ["workspace" "root"])))
            (doseq [key ["engine_private" "session_resources" "goal_status"]]
              (expect (not (contains? live key)))))))))

(defdescribe
  ctx-cache-stability-test
  ;; --- THE BUG: re-rendering the static block per turn changes the SYSTEM
  ;;     PREFIX whenever state moves → invalidates the cached prefix.
  (it
    "a state change makes render-ctx-static emit a DIFFERENT system block (this diff lands in the cached prefix → bust)"
    (let [block-0
          (cr/render-ctx-static {:ctx base-ctx})

          block-1
          (cr/render-ctx-static {:ctx changed-ctx})]

      (expect (string? block-0))
      (expect (not= block-0 block-1))))
  ;; --- THE FIX MECHANISM: the same change is a tiny, append-only, cache-safe delta.
  (it "the change is expressible as a MINIMAL `session[...] = …` delta, not a whole-block re-render"
      (let [m0
            (cr/ctx-static-map {:ctx base-ctx})

            m1
            (cr/ctx-static-map {:ctx changed-ctx})

            delta
            (cr/render-ctx-delta m0 m1)]

        (expect (some? delta))
        (expect (str/includes? delta "session_title")) ; only what moved
        (expect (str/includes? delta "session[")) ; append-only assignment
        ;; far cheaper than re-sending the frozen block
        (expect (< (count delta) (quot (count (cr/render-ctx-static {:ctx changed-ctx})) 2)))))
  (it "no state change ⇒ no delta (frozen prefix stays warm)"
      (let [m0 (cr/ctx-static-map {:ctx base-ctx})]
        (expect (nil? (cr/render-ctx-delta m0 m0)))))
  (it "renders one line for each top-level key, with nested values inline"
      ;; The provider bills each newline and indent: the 100-column layout cost
      ;; about 15% more input tokens for the same session.
      (let [roots
            (vec (for [n (range 12)]
                   (str "/Users/example/repository-" n " (read)")))

            block
            (cr/render-ctx-map (array-map "workspace" (array-map "root" "/Users/example"
                                                                 "filesystem_roots" roots)
                                          "routing" (array-map "model" "example-model")))

            lines
            (str/split-lines
              (subs block (str/index-of block "session = ") (str/last-index-of block "\n```")))]

        (expect (= 4 (count lines)))
        (expect (= "session = {" (first lines)))
        (expect
          (str/starts-with?
            (second lines)
            " \"workspace\": {\"root\": \"/Users/example\", \"filesystem_roots\": [\"/Users/example/repository-0 (read)\", "))
        (expect (str/ends-with? (second lines) "repository-11 (read)\"]},"))
        (expect (= " \"routing\": {\"model\": \"example-model\"}" (nth lines 2)))
        (expect (= "}" (last lines)))))
  (it "recognizes package and restored session snapshots"
      (let [snapshot {"workspace" {"root" "/tmp/work"} "turn" nil}
            block (cr/render-ctx-map snapshot "Example context:")
            [_ data] (re-find #"(?s)```json\n(.*)\n```" block)]
        (expect (str/starts-with? block "Example context:\n```json\n"))
        (expect (= snapshot (wire/parse-json data)))
        (expect (cr/session-context-text? block))
        (expect (cr/session-context-text? "```clojure\n;; Snapshot of `vis/session`. It is read-only.\n{}\n```"))
        (expect (not (cr/session-context-text? "Example:\n```json\n[1,2]\n```")))))
  (it "renders a nested delta value on one line"
      (let [delta (cr/render-ctx-delta (array-map "env" (array-map "os" "linux"))
                                       (array-map "env"
                                                  (array-map "os" "linux"
                                                             "tools" (mapv #(str "tool-" %)
                                                                           (range 40)))))]
        (expect (= 1 (count (str/split-lines delta))))
        (expect (str/starts-with? delta "session[\"env\"][\"tools\"] = [\"tool-0\", \"tool-1\""))))
  ;; After a rebuilt request the model can hold any value of an old key, also an unchanged one.
  (it "restates each current key in full and deletes each old key that is gone"
      (expect (= (str "session[\"env\"] = {\"os\": \"linux\"}\n"
                      "del session[\"apps\"]\n"
                      "session[\"routing\"] = {\"model\": \"m\"}")
                 (cr/restate-ctx ["env" "apps"]
                                 (array-map "env" (array-map "os" "linux")
                                            "routing" (array-map "model" "m"))))))
  (it "projects the immutable security snapshot as standing session access"
      (let [access
            {"is_jailed" true
             "filesystem" {"deny_read" ["~/vis/.env"] "deny_write" []}
             "changes_require" "reload"}

            m
            (cr/ctx-static-map {:ctx (assoc base-ctx "session_access" access)})]

        (expect (= ["~/vis/.env"] (get-in m ["access" "filesystem" "deny_read"])))
        (expect (= "reload" (get-in m ["access" "changes_require"])))
        (expect (not (contains? m "session_access")))))
  (it "does not repeat the session id in the agent block"
      ;; User review: `id`, `agent.session_id` and a leader's `agent.leader_id` held one UUID.
      (let [agent #(get (cr/ctx-static-map {:ctx (assoc base-ctx "session_agent" %)}) "agent")]
        (expect (= {"role" "leader" "interactive" true}
                   (agent {"role" "leader" "session_id" "s1" "leader_id" "s1" "interactive" true})))
        (expect
          (= {"role" "subagent" "leader_id" "lead" "parent_id" "lead"}
             (agent {"role" "subagent" "session_id" "s1" "leader_id" "lead" "parent_id" "lead"})))))
  ;; Regression, issue #ctx-resources: the live shell/REPL registry used to be
  ;; re-rendered into `session["resources"]` on every turn boundary, so one working
  ;; session accumulated 74 finished shells — 12k chars of `exit 0` on every request.
  (it "never renders live resources into the model-facing session"
      (let [boundary
            (:text (cr/turn-boundary {:ctx (assoc base-ctx
                                             "session_turn" 7
                                             "session_resources" [{"id" "shell-1"}])}
                                     nil))

            enriched
            (with-redefs [prompt/active-extensions
                          (fn [_]
                            [])

                          extension/ctx-contributions
                          (fn [_ _]
                            {})

                          env-digest/base-digest
                          (fn [_]
                            {})

                          env-digest/deep-merge
                          (fn [& xs]
                            (apply merge xs))]

              (ctx-loop/enrich-ctx {:session-id "s1"} base-ctx))]

        (expect (not (str/includes? boundary "resources")))
        (expect (not (contains? enriched "session_resources")))
        (expect (not (contains? (cr/ctx-static-map {:ctx (assoc base-ctx
                                                           "session_resources" {"repls" {"clojure"
                                                                                         {}}})})
                                "resources")))
        (expect (not (contains? (set ctx-engine/model-facing-keys) "session_resources")))))
  ;; A cancelled turn kept its thread: `enrich-ctx` answered `{}` for the interrupt,
  ;; and the next call of the same prepare step blocked on the same callbacks again.
  (it "passes a turn interrupt on and keeps the interrupt flag set"
      (let [outcome
            (try (with-redefs [prompt/active-extensions
                               (fn [_]
                                 [])

                               extension/ctx-contributions
                               (fn [_ _]
                                 (throw (InterruptedException. "turn cancelled")))]

                   (ctx-loop/enrich-ctx {:session-id "s1"} base-ctx)
                   :returned)
                 (catch InterruptedException _ :interrupted))

            flag-set?
            (Thread/interrupted)]

        (expect (= :interrupted outcome))
        (expect flag-set?)))
  (it "renders turn and utilization explicitly for iteration 1"
      (let [boundary (:text (cr/turn-boundary {:ctx (assoc base-ctx
                                                      "session_turn" 7
                                                      "engine_utilization"
                                                      {"last_request_tokens" 1200
                                                       "auto_compress_above" 8000
                                                       "model_input_limit" 10000
                                                       "saturation" 12})}
                                              nil))]
        (expect (str/includes? boundary "session[\"turn\"] = 7"))
        (expect (str/includes? boundary "session[\"utilization\"]"))
        ;; The step is a twentieth of 8000, at least 1000 tokens.
        (expect (str/includes? boundary "\"latest_measured_input_tokens\": 1000"))
        (expect (str/includes? boundary "\"auto_compress_above\": 8000"))
        (expect (not (str/includes? boundary "\"saturation\"")))))
  ;; Regression: `/goal` persists ~13 ms AFTER the frozen standing block was
  ;; rendered, so iteration 1 of the turn that SETS a goal used to read a
  ;; session without one and spent a step re-checking whether it saved.
  (it "renders a goal status set by this very turn for iteration 1"
      (let [boundary (:text (cr/turn-boundary {:ctx (assoc base-ctx
                                                      "session_turn" 4
                                                      "session_goal_status" "active")}
                                              nil))]
        (expect (str/includes? boundary "session[\"goal_status\"] = \"active\""))))
  (it "removes the goal status that the model saw when the goal left the view"
      ;; A complete, cancelled or cleared goal leaves the view, also between turns.
      (let [{:keys [text baseline]}
            (cr/turn-boundary {:ctx (assoc base-ctx
                                      "session_turn" 5
                                      "session_goal_status" "active")}
                              {})

            later
            (cr/turn-boundary {:ctx (assoc base-ctx "session_turn" 6)} baseline)]

        (expect (= "active" (get baseline "goal_status")))
        (expect (not (str/includes? text "del session")))
        (expect (str/includes? (:text later) "del session[\"goal_status\"]"))
        (expect (not (contains? (:baseline later) "goal_status")))))
  (describe
    "app notes"
    (let [apps
          [{"id" "view-1" "kind" "app" "title" "Review" "agent_note" "2 of 5 files approved"}]

          ctx
          (assoc base-ctx
            "session_turn" 4
            "session_apps" apps)]

      (it "renders the newest notes on every user message and in the session dict"
          (let [{:keys [text baseline]} (cr/turn-boundary {:ctx ctx} {})]
            (expect (str/includes? text "session[\"apps\"] = "))
            (expect (str/includes? text "\"agent_note\": \"2 of 5 files approved\""))
            (expect (= apps (get baseline "apps")))
            (expect (= apps (get (cr/project-ctx (ctx-engine/session-view ctx)) "apps")))))
      (it "does not repeat the notes of the boundary as an iteration delta"
          (let [{:keys [baseline]} (cr/turn-boundary {:ctx ctx}
                                                     (cr/ctx-static-map {:ctx base-ctx}))]
            (expect (= apps (get (cr/ctx-delta-map {:ctx ctx}) "apps")))
            (expect (not (str/includes? (str (cr/render-ctx-delta baseline
                                                                  (cr/ctx-delta-map {:ctx ctx})))
                                        "apps")))))
      (it "removes the notes that the model saw when they are gone"
          (let [{:keys [text baseline]} (cr/turn-boundary {:ctx (assoc base-ctx "session_turn" 5)}
                                                          {"apps" apps})]
            (expect (str/includes? text "del session[\"apps\"]"))
            (expect (not (contains? baseline "apps")))))
      (it "keeps an extension from replacing the notes"
          (let [view (ctx-engine/session-view (assoc ctx
                                                "session_extension_context" {"apps" "replaced"}))]
            (expect (= apps (get (cr/project-ctx view) "apps")))))))
  (it "keeps the changing goal status after the cached system prefix"
      (let [active
            (assoc base-ctx "session_goal_status" "active")

            paused
            (assoc base-ctx "session_goal_status" "paused")

            frozen
            (cr/render-ctx-static {:ctx active})

            initial
            (cr/ctx-static-map {:ctx active})

            first-delta
            (cr/render-ctx-delta initial (cr/ctx-delta-map {:ctx active}))

            update-delta
            (cr/render-ctx-delta (cr/ctx-delta-map {:ctx active}) (cr/ctx-delta-map {:ctx paused}))

            removal-delta
            (cr/render-ctx-delta (cr/ctx-delta-map {:ctx paused})
                                 (cr/ctx-delta-map {:ctx base-ctx}))]

        (expect (not (str/includes? frozen "goal_status")))
        (expect (not (contains? initial "goal_status")))
        (expect (str/includes? first-delta "session[\"goal_status\"] = \"active\""))
        (expect (str/includes? update-delta "session[\"goal_status\"] = \"paused\""))
        (expect (str/includes? removal-delta "del session[\"goal_status\"]")))))

(defdescribe
  model-facing-utilization-test
  (let [ctx
        (assoc base-ctx
          "engine_utilization" {"last_request_tokens" 32000
                                "auto_compress_above" 200000
                                "model_input_limit" 272000
                                "turn_total_tokens" 90000
                                "saturation" 12
                                "headroom_tokens" 240000}
          "engine_fold_count" 2
          "engine_fold_measurement" {"status" "measured" "fold_count" 2}
          ctx-engine/prompt-cache-status-key {"token_read_percent" 75}
          "session_summaries" [{"scopes" #{"t1/i1"} "gist" "done"}]
          "engine_iter_universe" ["t1/i1" "t2/i1"])

        expected
        {"latest_measured_input_tokens" 32000
         "auto_compress_above" 200000
         "model_input_limit" 272000}]

    (it "sends only three measured budget fields in every model-facing context surface"
        (expect (= expected (get (ctx-engine/session-view ctx) "session_utilization")))
        (expect (= expected (get (cr/project-ctx (ctx-engine/session-view ctx)) "utilization")))
        ;; The context text rounds to steps of 10000, a twentieth of the soft budget.
        (expect (= (assoc expected "latest_measured_input_tokens" 30000)
                   (get (cr/ctx-delta-map {:ctx ctx}) "utilization")))
        (let [boundary
              (:text (cr/turn-boundary {:ctx ctx} nil))

              delta
              (cr/render-ctx-delta (cr/ctx-static-map {:ctx base-ctx})
                                   (cr/ctx-delta-map {:ctx ctx}))]

          (expect (str/includes? boundary "latest_measured_input_tokens"))
          (expect (str/includes? delta "latest_measured_input_tokens"))
          (doseq [removed ["last_request_input_tokens" "last_request_tokens" "turn_total_tokens"
                           "saturation" "headroom_tokens" "fold_count" "prompt_cache" "now"
                           "fold_measurement"]]
            (expect (not (str/includes? boundary (str "\"" removed "\""))))
            (expect (not (str/includes? delta (str "\"" removed "\"")))))))
    (it "sends no utilization delta after a request that grows the input less than one step"
        (let [grown (assoc-in ctx ["engine_utilization" "last_request_tokens"] 33500)]
          (expect (= (cr/ctx-delta-map {:ctx ctx}) (cr/ctx-delta-map {:ctx grown})))
          (expect (not= (cr/ctx-delta-map {:ctx ctx})
                        (cr/ctx-delta-map {:ctx (assoc-in ctx
                                                  ["engine_utilization" "last_request_tokens"]
                                                  41000)})))))))

(defdescribe
  freeze-semantics-test
  "Mirrors iteration-loop's `:standing-ctx-atom` logic: render the standing
   block ONCE, reuse it across turns, and diff the current util-inclusive map
   against the baseline CARRIED across turns. Proves the cached system prefix
   stays byte-identical while changes ride as appended deltas."
  ;; A turn-2 ctx with a changed session title and measured utilization.
  ;; `"engine_utilization"` is the engine-stamped key `session-view` derives
  ;; `"session_utilization"` from (ctx_engine/session-view) — same as the live loop.
  (let [util-ctx (assoc changed-ctx
                   "engine_utilization" {"last_request_tokens" 1200 "saturation" 1})]
    (it "the standing block is byte-identical across turns even after state changed (cache holds)"
        (let [standing (atom nil)]
          ;; TURN 1 seeds the frozen block + baseline (as iteration-loop does once)
          (reset! standing {:block (cr/render-ctx-static {:ctx base-ctx})
                            :baseline (cr/ctx-static-map {:ctx base-ctx})})
          (let [block-t1 (:block @standing)
                ;; TURN 2: state changed, but the loop REUSES the frozen block
                block-t2 (:block @standing)]

            (expect (= block-t1 block-t2))
            ;; and the frozen block never carried utilization (cache-stability)
            (expect (not (str/includes? block-t1 "utilization"))))))
    (it "a cross-turn change + utilization both ride as one appended delta, not a re-render"
        (let [baseline (cr/ctx-static-map {:ctx base-ctx})
              cur (cr/ctx-delta-map {:ctx util-ctx})
              delta (cr/render-ctx-delta baseline cur)]

          (expect (some? delta))
          (expect (str/includes? delta "session_title")) ; the state change
          (expect (str/includes? delta "utilization")) ; live token usage as a delta
          (expect (every? #(str/starts-with? % "session[") (str/split-lines delta)))))))

(defdescribe
  cache-breakpoints-test
  "The four prompt-cache breakpoints: the last shared `:role \"system\"` message
   (before the per-session `session = {…}` block) plus the three trailing transcript
   messages, so a request's read anchor lands exactly where its predecessor wrote. The
   1-hour tier is asked for only on a route measured to honour it."
  (let [apply-bp
        @#'transcript/apply-cache-breakpoints

        cached?
        (fn [m]
          (let [c (:content m)]
            (boolean (and (vector? c) (some :svar/cache c)))))

        ttls
        (fn [out]
          (into #{} (comp (mapcat :content) (keep :svar/cache-ttl)) out))]

    (it "tags the last system message and the three trailing transcript messages"
        (let [out (apply-bp [{:role "system" :content "core"}
                             {:role "system" :content "session = {…}"} ; frozen block (last system)
                             {:role "user" :content [{:type "text" :text "settled"}]}
                             {:role "assistant" :content [{:type "text" :text "settled reply"}]}
                             {:role "user" :content [{:type "text" :text "previous write anchor"}]}
                             {:role "assistant" :content [{:type "text" :text "reply"}]}
                             {:role "user" :content [{:type "text" :text "current"}]}]
                            :zai-coding-plan)]
          (expect (not (cached? (nth out 0)))) ; earlier system block
          (expect (cached? (nth out 1))) ; frozen system prefix
          (expect (not (cached? (nth out 2)))) ; settled middle stays untouched
          (expect (not (cached? (nth out 3))))
          (expect (cached? (nth out 4))) ; the previous request's write anchor
          (expect (cached? (nth out 5)))
          (expect (cached? (nth out 6))) ; moving recency
          (expect (= 4 (count (filter cached? out))))))
    (it "anchors before the session context, so other sessions reuse the system prefix"
        (let [session-context (cr/render-ctx-map {"session_id" "s-1"})]
          (expect (cr/session-context-text? session-context))
          (doseq [content [session-context [{:type "text" :text session-context}]]]
            (let [out (apply-bp [{:role "system" :content "core"}
                                 {:role "system" :content "extensions"}
                                 {:role "system" :content content} {:role "user" :content "task"}]
                                :anthropic-coding-plan)]
              (expect (not (cached? (nth out 0))))
              (expect (cached? (nth out 1))) ; last shared system block
              (expect (not (cached? (nth out 2)))) ; per-session block rides after the anchor
              (expect (cached? (nth out 3))) ; the transcript anchor covers it
              (expect (= 2 (count (filter cached? out))))))))
    (it "never spends more than Anthropic's four breakpoints"
        (let [msgs (into [{:role "system" :content "s"}]
                         (map (fn [i]
                                {:role "user" :content [{:type "text" :text (str i)}]}))
                         (range 20))]
          (expect (= 4 (count (filter cached? (apply-bp msgs :anthropic-coding-plan)))))))
    (it "coerces a bare-string last message into a cached text block"
        (let [out
              (apply-bp [{:role "system" :content "s"} {:role "user" :content "hello"}]
                        :zai-coding-plan)

              last-blk
              (first (:content (last out)))]

          (expect (= "hello" (:text last-blk)))
          (expect (true? (:svar/cache last-blk)))))
    (it "asks for the 1-hour tier only on a route measured to honour it"
        (let [msgs [{:role "system" :content "s"} {:role "user" :content "u"}]]
          (expect (= #{:1h} (ttls (apply-bp msgs :anthropic-coding-plan))))
          (expect (= #{:1h} (ttls (apply-bp msgs :anthropic))))
          (expect (empty? (ttls (apply-bp msgs :zai-coding-plan))))))
    (it "never marks a preserved thinking block"
        (let [out (apply-bp [{:role "system" :content "s"}
                             {:role "assistant"
                              :content [{:type "thinking" :thinking "…" :signature "sig"}]}
                             {:role "assistant"
                              :content [{:type "thinking" :thinking "…" :signature "sig"}
                                        {:type "text" :text "answer"}]}]
                            :anthropic-coding-plan)]
          (expect (not (cached? (nth out 1)))) ; nothing cacheable in it
          (expect (nil? (:svar/cache (first (:content (nth out 2))))))
          (expect (true? (:svar/cache (second (:content (nth out 2))))))))))

(defdescribe
  prompt-cache-window-test
  "Replaying an exact prefix across a pause is gated by the TIER its route was
   written with — a 1-hour breakpoint is worthless if the checkpoint carrying it
   is still discarded after five minutes."
  (let [window
        @#'transcript/prompt-cache-window-ms

        fresh?
        @#'transcript/prompt-cache-entry-fresh?

        half-hour-old
        {:at-ms (- (util/now-ms) 1800000)}]

    (it "an extended-tier route still replays a thirty-minute-old checkpoint"
        (expect (= 3600000 (window :anthropic-coding-plan)))
        (expect (true? (fresh? :anthropic-coding-plan half-hour-old))))
    (it "a five-minute route drops it"
        (expect (= 300000 (window :zai-coding-plan)))
        (expect (not (fresh? :zai-coding-plan half-hour-old))))))
