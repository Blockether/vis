(ns com.blockether.vis.internal.loop.transcript
  "Prompt and transcript assembly for provider requests.

   Replays prior turns as conversation, freezes iteration results into append-only
   messages, replays images and preserved reasoning, exposes the single
   `py3` tool, places prompt-cache breakpoints, tracks cache reuse,
   and sends an assembled request through the session's LLM client."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.content :as content-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as attachment-storage]
            [com.blockether.vis.internal.attachment.vision-describe :as vision-describe]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.internal.context.engine :as ctx-engine]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.context.renderer :as ctx-renderer]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.loop.errors :as loop-errors]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.provider.catalog :as catalog]
            [com.blockether.vis.internal.provider.error :as perr]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel]))

(defn needs-input-answer?
  "True for explicit clarification/needs-input answer payloads.

   Foundation exposes this through `(needs-input ...)`; the loop
   keeps the predicate data-shaped instead of depending on foundation
   namespaces so the core runtime has no extension cycle."
  [v]
  (and (map? v)
       (= :needs-input (:vis/answer-mode v))
       (string? (:answer/text v))
       (not (str/blank? (:answer/text v)))))

(defn markdown-answer?
  "True for the canonical final-answer VALUE: `{:answer string}`.
   The answer is the plain prose the model replies with; `answer-fn` wraps that
   string into this `{:answer string}` shape. The only other accepted value is
   the `needs-input-answer?` map."
  [v]
  (and (map? v) (string? (:answer v))))

(defn answer-markdown
  "Disposable model-facing text projection of a final typed answer. Canonical
   content remains structured and this projection is never transported as a
   second answer shape."
  [answer]
  (let [v (:result answer answer)]
    (cond (needs-input-answer? v) (:answer/text v)
          (markdown-answer? v) (:answer v)
          (and (vector? v) (every? content-contract/block-valid? v))
          (not-empty (str/trim (content/text-projection v)))
          :else nil)))

(defn turn-error-data
  "First canonical error block from a final answer, or nil."
  [answer]
  (let [v (:result answer answer)]
    (when (vector? v) (some #(when (= "error" (get % "type")) %) v))))

(defn failed-turn-content
  "Content blocks for a turn that ended in FAILURE - never a throw.

   `content/answer-content` VALIDATES, and the fallback answer a failed turn
   carries is frequently not answer-shaped: a provider-exhaustion turn hands back
   a raw error value. Unguarded, that validation throw escapes `send!` BEFORE
   [[persist-turn-outcome!]] runs, so the turn keeps no status, no error and no
   counters, the UI shows an empty turn, and \"Final answer must be canonical
   content or Markdown prose\" replaces the provider failure that actually killed
   it in the log. Measured: an upstream stream timeout turned into a turn with no
   answer and no error card at all, and the human had to type 'Continue'.

   On a throw the content is rebuilt from the last iteration error in `trace` -
   the same provider failure the gateway card names."
  [answer trace]
  (try (content/answer-content answer)
       (catch Throwable _
         (or (try (some-> (some :error (reverse trace))
                          perr/provider-error-content
                          seq
                          vec)
                  (catch Throwable _ nil))
             [(content/error "turn_failed" "Turn failed" false)]))))

(defn persist-turn-outcome!
  "Persist a claimed terminal outcome. If its snapshot fails, retry without CTX
   before degrading to bounded error content. Preserve status and counters even
   when neither the answer nor context can be stored. Log every failed write;
   never include a potentially unbounded or private payload in the fallback.
   Returns false if another terminal owns the turn or all writes fail."
  ([db-info session-turn-id opts] (persist-turn-outcome! db-info session-turn-id opts nil))
  ([db-info session-turn-id opts claim!]
   (if (and claim! (not (claim!)))
     false
     (letfn
       [(store! [payload stage]
          (try (persistance/db-update-session-turn! db-info session-turn-id payload)
               true
               (catch Throwable t
                 (tel/log! {:level (if (= stage :minimal) :error :warn)
                            :id (case stage
                                  :full
                                  ::turn-outcome-persist-failed

                                  :without-context
                                  ::turn-outcome-without-context-failed

                                  :minimal
                                  ::turn-outcome-lost)
                            :data {:session-turn-id (str session-turn-id)
                                   :status (:status opts)
                                   :stage stage
                                   :error-class (.getName (class t))
                                   :cause-class (some-> (ex-cause t)
                                                        class
                                                        .getName)}})
                 false)))]
       (or
         (store! opts :full)
         (and (contains? opts :ctx) (store! (dissoc opts :ctx) :without-context))
         (let
           [block
            (content/error
              "turn_outcome_persist_failed"
              "The turn finished, but its answer could not be stored. The outcome is recorded without its answer or context."
              true)]
           (store! (assoc (select-keys opts
                                       [:iteration-count :duration-ms :tokens :cost :prior-outcome])
                     :status (or (:status opts) :error)
                     :content [block]
                     :error block)
                   :minimal)))))))

(defn session-turn-position
  [environment session-turn-id]
  (or (try (when-let [session-id (:session-id environment)]
             (some (fn [turn]
                     (when (= (str (:id turn)) (str session-turn-id)) (:position turn)))
                   (persistance/db-list-session-turns-meta (:db-info environment) session-id)))
           (catch Throwable t
             (tel/log! {:level :warn
                        :id ::session-turn-position-failed
                        :data {:session-id (:session-id environment)
                               :session-turn-id session-turn-id
                               :error (ex-message t)}}
                       "Could not resolve session turn position for iteration hooks")
             nil))
      1))

;; The selector RESOLVER (`scope-key` / `turn-key` / `expand-through` /
;; `supersede-summaries`) lives in `ctx-engine` so the wire (`apply-summaries`)
;; and the render-time ledger (`ctx-engine/folds-view`) share ONE resolver.
(defn- iter-of-scope
  "Form scope `\"t1/i2/f3\"` → its iteration scope `\"t1/i2\"` (drops the `/fN`).
   nil for non-form scopes (e.g. the synthetic `:summary` keyword)."
  [scope]
  (when (string? scope)
    (let [parts (str/split scope #"/")]
      (when (>= (count parts) 2) (str (nth parts 0) "/" (nth parts 1))))))

(defn user-slash-iteration?
  "True for a synthetic slash-command iteration. Ordinary slash turns stay local;
   failed extension reload reports can enter later provider requests as prose."
  [iteration]
  (boolean (some #(= "user-slash"
                     (some-> (:tag %)
                             name))
                 (:forms iteration))))

(def ^:private terminal-incomplete-turn-statuses #{:interrupted :error :cancelled})

(def ^:private interrupted-turn-statuses #{:interrupted :error})

(defn terminal-incomplete-turn-status?
  [status]
  (contains? terminal-incomplete-turn-statuses status))

(defn- settled-turn-status? [status]
  (or (= :done status) (terminal-incomplete-turn-status? status)))

(defn- interrupted-turn-status? [status] (contains? interrupted-turn-statuses status))

(def ^:private live-record-media-type "application/vnd.vis.live+ndjson")

(defn- model-live-record?
  "True for a semantic extension-owned live-view record."
  [attachment]
  (= live-record-media-type (:media-type attachment)))

(defn- live-record-context-line
  "Tell a later model where one settled live-view record can be reopened."
  [att]
  (str "Live-view record filed: "
       (:filename att)
       " (attachment id "
       (:id att)
       "; read_attachment(\""
       (:id att)
       "\") opens it)."))

(def ^:private provider-history-read-opts
  "Provider replay uses form source, output and inputs, not Activity pages or request health."
  {:activity? false :request-health? false})

(defn provider-history-metadata
  "Read byte-free history, validating only explicitly identified local-command candidates."
  [db turn-ids]
  (let [iterations
        (persistance/db-list-session-turns-iterations-meta db turn-ids)

        candidates
        (filter :local-command-candidate? (mapcat val iterations))

        candidate-rows
        (persistance/db-list-iterations db (map :id candidates) provider-history-read-opts)

        local-ids
        (into #{}
              (keep (fn [[id row]]
                      (when (and (user-slash-iteration? row)
                                 (not-any? :extension-load-failure? (:forms row)))
                        id)))
              candidate-rows)]

    {:iterations iterations
     :local-turn-ids (into #{}
                           (keep (fn [[id rows]]
                                   (when (some #(contains? local-ids (str (:id %))) rows) id)))
                           iterations)}))

(defn previous-request-usage
  "Return the latest persisted provider request before `current-turn-id`.

   `:session/utilization` is rendered before the next provider call, so iteration 1
   cannot use current-turn API usage yet. Seed only the last request size used for
   context pressure. Provider-cache telemetry is Svar-owned, process-local, and
   intentionally never reconstructed from historical database rows."
  [environment current-turn-id]
  (try
    (when-let [session-id (:session-id environment)]
      (persistance/db-previous-session-request-usage (:db-info environment) session-id current-turn-id))
    (catch Throwable t
      (tel/log! {:level :warn
                 :id ::previous-request-usage-failed
                 :data {:session-id (:session-id environment)
                        :session-turn-id current-turn-id
                        :error (ex-message t)}}
                "Could not load previous request usage; first iteration will omit utilization")
      nil)))

(defn stamp-utilization!
  "Monotonic update of `\"engine_utilization\"` on the ctx-atom. UPGRADES when a
   real measurement (`util`) exists; NEVER removes an existing value. A
   transient nil — iter-1 seed miss, or an errored iteration that returned no
   usage — must not BLANK an already-shown utilization; that flicker is the
   `sometimes works / sometimes doesn't` bug. The last value carries on the
   per-session live atom (`:engine/*` is stripped only at persist time) until
   a fresh request refreshes it; a brand-new session starts blank because
   nothing was ever stamped."
  [ctx-atom util]
  (when (and ctx-atom util)
    (swap! ctx-atom (fn [ctx]
                      ;; Arm at 75% of the operating budget. Pressure guidance escalates
                      ;; before overflow and remains armed until a measured request falls
                      ;; below that threshold; ignored warnings never silently expire.
                      (let [turn
                            (long (or (get ctx "session_turn") 1))

                            req
                            (long (or (get util "last_request_tokens") 0))

                            cap
                            (long (or (get util "auto_compress_above") 0))

                            pressured?
                            (and (pos? cap) (>= (* req 4) (* cap 3)))

                            since
                            (get ctx "engine_overbudget_hint_turn")]

                        (cond-> (assoc ctx "engine_utilization" util)
                          (and pressured? (nil? since))
                          (assoc "engine_overbudget_hint_turn" turn)

                          (not pressured?)
                          (dissoc "engine_overbudget_hint_turn")))))))

(defn record-provider-input
  "Stamp this response's input, even when missing, and settle a pending fold batch.
   The signed reduction is net request shrinkage, not isolated fold savings or cost."
  [ctx response]
  (let [input
        (get-in response [:api-usage :input-tokens])

        sample
        {"turn" (get ctx "session_turn")
         "provider" (some-> (:llm-provider response)
                            name
                            str/trim
                            not-empty)
         "model" (some-> (:llm-model response)
                         str
                         str/trim
                         not-empty)
         "input_tokens" (when (and (integer? input) (pos? (long input))) (long input))}

        pending
        (get ctx "engine_fold_measurement")

        before
        (get pending "before_input_tokens")

        after
        (get sample "input_tokens")

        reason
        (cond (nil? before) "missing_before_usage"
              (nil? after) "missing_after_usage"
              (not (every? some?
                           [(get pending "provider") (get pending "model") (get sample "provider")
                            (get sample "model")]))
              "unknown_route"
              (not= (get pending "turn") (get sample "turn")) "turn_changed"
              (not= (select-keys pending ["provider" "model"])
                    (select-keys sample ["provider" "model"]))
              "route_changed")]

    (cond-> (assoc ctx "engine_provider_input" sample)
      (= "pending" (get pending "status"))
      (assoc "engine_fold_measurement"
        (cond-> (assoc pending
                  "status" (if reason "unavailable" "measured")
                  "source" "provider_usage"
                  "after_input_tokens" after)
          reason
          (assoc "reason" reason)

          (nil? reason)
          (assoc "net_reduction_tokens" (- (long before) (long after))))))))

(defn stamp-prompt-cache-status!
  "Store Svar's opaque current-turn prompt-cache status for diagnostics."
  [ctx-atom status]
  (when (and ctx-atom (map? status))
    (swap! ctx-atom assoc ctx-engine/prompt-cache-status-key (wire/->wire status))))

(defn stamp-served-route!
  "Record the provider/model that actually answered this iteration."
  [env iteration-result]
  (when-let [ctx-atom (:ctx-atom env)]
    (swap! ctx-atom ctx-engine/stamp-served-route
      (:llm-provider iteration-result)
      (:llm-model iteration-result))))

(defn estimator-undercount
  "How far the local estimate undercounts a rejection's reported size.

   The rejection may be preflight or provider-side; this is a conservative budget
   factor, not provider-usage telemetry. nil when either side is missing, never below 1.0."
  [reported-tokens local-tokens]
  (when (and (number? reported-tokens)
             (number? local-tokens)
             (pos? (long reported-tokens))
             (pos? (long local-tokens)))
    (max 1.0 (/ (double reported-tokens) (double local-tokens)))))

(def ^:private cached-messages-wire-tokens
  ;; Each request prices every visible iteration again, and earlier groups do not
  ;; change. Without this, a long session tokenized its whole history on every step.
  (util/bounded-memoize (fn [model messages]
                          ;; Runs only on a miss, so the stage count is the number of misses.
                          ;; Per-message counts are shared with the request count, so a new message is
                          ;; tokenized once for its group price and its request.
                          (perf/timed :context/iter-universe-miss
                                      (max 0
                                           (- (long
                                                (prompt/count-request-messages model messages {}))
                                              (long (svar/count-messages model []))))))
                        4096
                        (* 32 1024 1024)
                        (fn [[_ messages] _]
                          (+ 256 (* 2 (util/string-chars messages))))))

(defn- messages-wire-tokens
  "Svar's tokenized marginal cost for a group of canonical messages inside a larger
   request. `count-messages` includes the array's one reply-priming charge, so remove
   the empty-array baseline before per-iteration groups are summed. Equal groups reuse
   their count."
  ^long [model messages]
  (long (cached-messages-wire-tokens model messages)))

(defn runtime-turn-prefix
  [environment]
  (let [id-s
        (str (or (:session-turn-id (ctx-loop/read-turn-state environment))
                 (:environment-id environment)
                 "00000000"))

        prefix
        (subs id-s 0 (min 8 (count id-s)))]

    (if (re-matches #"(?i)[0-9a-f]{8}" prefix) prefix "00000000")))

(defn runtime-block-display
  "Display fields for a new code block. Read the label from the pinned runtime."
  [{:keys [language]}]
  (cond-> {:block-kind "code"}
    (not (str/blank? language)) (assoc :display-language language)))

(defn eval-block-role
  "Block role for the outer lifecycle event — one of the four values
   in the iteration-block role enum:
     :answer    the model's final answer to the user
     :tool      any runtime evaluation (tool call OR raw user code)
     :nudge     system-emitted reminders / diagnostics
     :thinking  model reasoning blocks
   The previous `:vis/error` role is gone — errors are derived from
   `:success?` on the envelope (or block-level `:error` slot for
   non-tool evals). Replaces the prior `eval-rendering-kind` fn."
  [result]
  (cond (= :answer (:role result)) :answer
        (= :tool (:role result)) :tool
        (= :nudge (:role result)) :nudge
        (= :thinking (:role result)) :thinking
        (keyword? (:role result)) (:role result)
        :else :tool))

(defn eval-envelope
  "Generic canonical envelope for every executed block that passes
   through the Vis eval pipeline. Tool calls can add nested metadata
   in their returned envelope; this records the outer block
   evaluation so plain calls and tool calls share a common block-level
   trace."
  [turn-prefix iteration form-idx form-count result rendering-kind]
  (let [finished
        (long (or (:execution-finished-at-ms result) (util/now-ms)))

        duration
        (long (or (:duration-ms result) 0))

        started
        (long (or (:execution-started-at-ms result) (max 0 (- finished duration))))

        form-position
        (inc (long form-idx))]

    {:op (or (:op result)
             (case rendering-kind
               :nudge
               :vis/system

               :answer
               :vis/answer

               :runtime/eval))
     :started-at-ms started
     :finished-at-ms finished
     :status (cond (:timeout? result) :timeout
                   (:error result) :error
                   :else :done)
     :iteration iteration
     :form-position form-position
     :form-count form-count
     :ref (str "turn/" turn-prefix "/iteration/" iteration "/block/" form-position)
     :timeout? (boolean (:timeout? result))
     :repaired? (boolean (:repaired? result))}))

(defn- envelope-timestamps-ordered?
  [envelope]
  (<= (long (:started-at-ms envelope)) (long (:finished-at-ms envelope))))

(defn- envelope-form-position-valid?
  [envelope]
  (<= (long (:form-position envelope)) (long (:form-count envelope))))

(defn- envelope-ref-consistent?
  [envelope]
  (let [[_ iteration block] (re-matches
                              #"(?i)^turn/[0-9a-f]{8}/iteration/([1-9][0-9]*)/block/([1-9][0-9]*)$"
                              (:ref envelope))]
    (and iteration
         block
         (= (Long/parseLong iteration) (long (:iteration envelope)))
         (= (Long/parseLong block) (long (:form-position envelope))))))

(defn- envelope-has-no-derived-duration? [envelope] (not (contains? envelope :duration-ms)))

(defn block-duration-ms [block] (or (form/envelope-duration-ms (:envelope block)) 0))

(defn- nil-or-boolean? [x] (or (nil? x) (boolean? x)))

(defn- iteration-envelope?
  [envelope]
  (and (map? envelope)
       (#{:runtime/eval :python/eval :vis/guard :vis/system :vis/answer} (:op envelope))
       (#{:done :error :timeout} (:status envelope))
       (pos-int? (:iteration envelope))
       (pos-int? (:form-position envelope))
       (pos-int? (:form-count envelope))
       (nat-int? (:started-at-ms envelope))
       (nat-int? (:finished-at-ms envelope))
       (string? (:ref envelope))
       (re-matches #"(?i)^turn/[0-9a-f]{8}/iteration/[1-9][0-9]*/block/[1-9][0-9]*$"
                   (:ref envelope))
       (or (not (contains? envelope :timeout?)) (nil-or-boolean? (:timeout? envelope)))
       (or (not (contains? envelope :repaired?)) (nil-or-boolean? (:repaired? envelope)))
       (envelope-timestamps-ordered? envelope)
       (envelope-form-position-valid? envelope)
       (envelope-ref-consistent? envelope)
       (envelope-has-no-derived-duration? envelope)))

(defn- iteration-block?
  [block]
  (and (map? block)
       (nat-int? (:id block))
       (string? (:code block))
       (or (nil? (:error block)) (map? (:error block)))
       (iteration-envelope? (:envelope block))
       (or (not (contains? block :timeout?)) (nil-or-boolean? (:timeout? block)))
       (or (not (contains? block :repaired?)) (nil-or-boolean? (:repaired? block)))
       (or (not (contains? block :comment)) (string? (:comment block)))))

(defn validate-iteration-blocks!
  "Fail fast if a stored block lost its execution envelope."
  [blocks]
  (let [blocks (mapv (fn [block]
                       (cond-> block
                         (contains? block :error)
                         (update :error
                                 loop-errors/op-error
                                 {:code (:code block) :phase (get-in block [:envelope :op])})))
                     (or blocks []))]
    (doseq [block blocks]
      (when-not (iteration-block? block)
        (throw (ex-info "Invalid iteration block"
                        {:type :vis/invalid-iteration-block :block block}))))
    blocks))

(defn reasoning-effort-configurable?
  "True when a model accepts a CALLER-selected reasoning effort.

   svar decides this, not Vis: `:reasoning-effort?` is stamped on every model
   the router normalizes, from the WIRE that model rides. `:reasoning?` only
   says the model thinks — GitHub Copilot's Gemini/Grok tiers think but are
   `:server-managed` on the OpenAI-compatible wire, and Z.ai GLM thinking is
   binary, so neither accepts a depth and neither may show a depth control.
   Copilot's Claude tier rides the native Anthropic wire and DOES take one."
  [resolved-model]
  (boolean (:reasoning-effort? resolved-model)))

(defn verbosity-configurable?
  "True when a model accepts a caller-selected answer verbosity.

   Also svar's call: `:verbosity-style` is stamped from the wire, so every
   provider on the OpenAI Responses endpoint (Codex AND GitHub Copilot's GPT
   tier) gets the knob and nothing else does. Never test a provider id here."
  [resolved-model]
  (some? (:verbosity-style resolved-model)))

(defn thinking-display-configurable?
  "True when a model lets the caller show or omit its thinking summary.

   svar stamps `:thinking-display-style` only on adaptive Claude thinking on the
   Anthropic wire, Copilot's Claude tier included. Z.ai GLM and other models
   have no display field, so they get no control."
  [resolved-model]
  (some? (:thinking-display-style resolved-model)))

(defn- ^:private replay-reasoning-chars
  "Total `:thinking-signature` (or `:thinking` fallback) char count for
   the canonical thinking blocks on `assistant-message`. 0 when nil.
   The signature field is what svar's wire serializer hoists into
   `reasoning_content` — that is what counts against the budget."
  [assistant-message]
  (->> (get assistant-message :content)
       (filter (fn [b]
                 (= "thinking" (:type b))))
       (map (fn [b]
              (count (or (:thinking-signature b) (:thinking b) ""))))
       (reduce + 0)))

(defn- preserved-thinking-replay-messages
  "Provider-agnostic preserved-thinking replay. Returns every compatible
   `:assistant-message` from `trailer-iters` in arrival order.

   Why every message, not just the last:
     - Z.ai / GLM-5.x preserved thinking (`clear_thinking: false`) keeps
       reasoning_content across assistant turns only when each prior
       assistant message echoes the model's full reasoning back. Drop a
       step and GLM either re-derives the same scratch state at every
       iteration (re-reading the same file with `cached_tokens` pinned
       across many iterations) or starts to
       hallucinate that an earlier conclusion is still live.
     - Anthropic extended thinking signs each block with an HMAC and
       refuses replay if the chain is broken; sending only the last
       block fails signature validation as soon as the model produced
       more than one block since the user message.
     - OpenAI Responses encrypted reasoning items must replay in order
       — the next call rejects a single isolated item with
       'reasoning without following item'.

   The earlier conservative 'last-only' policy was tuned for
   pre-`clear_thinking`
   GLM-4.6 where any replay contaminated the next step. The modern
   GLM-5.1 + Anthropic 4.x + OpenAI Responses contract all want full
   chains; pi-ai's `transform-messages.js` follows the same approach
   (every prior assistant `thinking` block preserved when same model).

   `compatible-preserved-thinking-trailer-iters` upstream has already
   filtered iterations to (a) same provider+model as the target call,
   (b) opted in via `:preserved-thinking/replay?` (live-turn freshly
   produced iterations), (c) carrying a valid `:assistant-message`,
   (d) signature-compatible with the replay target. Anything that
   reaches this fn is safe to replay verbatim.

   The wire serializer for the active model translates each canonical
   message to its native shape; iteration-loop never branches on
   provider."
  [trailer-iters]
  (let [msgs (vec (keep #(some-> %
                                 second
                                 :assistant-message)
                        trailer-iters))]
    (when (seq msgs)
      ;; Keep this call so oversized reasoning chains are observable to
      ;; future budget instrumentation. Sum across the full chain instead
      ;; of just the latest step — budget watchers care about cumulative
      ;; replay size, not single-step size.
      (doseq [m msgs]
        (replay-reasoning-chars m)))
    msgs))

(defn replay-context
  "Small identity map for the model the next provider call will run against:
   provider, model name, and the `:capabilities` its config entry declared.

   Thinking replay reads the first two. Provider-native thinking signatures are
   not portable: z.ai stores reasoning text under `:thinking-signature`,
   Anthropic expects an HMAC signature, and OpenAI Responses stores a JSON
   reasoning item. Replaying across a provider/model switch corrupts the next
   request (Anthropic 400: invalid signature in thinking block).

   The image gate reads all three — see `target-supports-vision?`."
  [resolved-model]
  {:provider (:provider resolved-model)
   :model (some-> (:name resolved-model)
                  str)
   :capabilities (:capabilities resolved-model)})

(defn- anthropic-replay-context?
  [{:keys [provider model]}]
  (or (boolean (re-find #"(?i)anthropic" (str provider)))
      (boolean (re-find #"(?i)^claude" (str model)))))

(defn- thinking-blocks
  [assistant-message]
  (filterv #(= "thinking" (:type %)) (:content assistant-message)))

(defn- anthropic-invalid-thinking-replay-block?
  "True for poisoned Anthropic replay state. In bad historical rows,
   Vis recorded a fallback z.ai response as Anthropic; z.ai stores raw
   reasoning text as `:thinking-signature`, so signature == thinking.
   Anthropic signatures are opaque HMACs and must not equal prose."
  [block]
  (let [thinking
        (:thinking block)

        signature
        (:thinking-signature block)]

    (and (util/non-blank-string? thinking) (string? signature) (= thinking signature))))

(defn- assistant-message-compatible-with-replay-target?
  [target assistant-message]
  (not (and (anthropic-replay-context? target)
            (some anthropic-invalid-thinking-replay-block? (thinking-blocks assistant-message)))))

(defn actual-llm-provider
  "Provider that actually served an ask-result. svar may route/fallback
   inside ask-code!, so prefer routed metadata over Vis' pre-call guess."
  [resolved-model ask-result]
  (or (:routed/provider-id ask-result) (:provider resolved-model)))

(defn actual-llm-model
  "Model that actually served an ask-result. See `actual-llm-provider`."
  [resolved-model ask-result]
  (or (:routed/model ask-result)
      (some-> (:name resolved-model)
              str)))

(defn llm-id
  [provider model]
  (cond-> {}
    provider
    (assoc :provider (name (keyword provider)))

    model
    (assoc :model (str model))))

(defn llm-routing-summary
  [selected-model iteration-result]
  (let [routing-trace
        (vec (or (:llm-routing-trace iteration-result) []))

        fallback-ev
        ;; A `:session-pick` event records that the SESSION was repointed, not how THIS
        ;; turn was routed; anchoring on it would relabel the turn's own route.
        (first (filter #(and (contains? #{:llm.routing/provider-fallback :llm.routing/model-fallback
                                          :llm.routing/format-fallback}
                                        (:event/type %))
                             (not= :session-pick (:scope %)))
                       routing-trace))

        ;; The authoritative anchors are the fallback event's from/to when a
        ;; real fallback was traced: the router may pre-resolve so the iteration
        ;; result's provider/model already reflect the FALLBACK, which would
        ;; otherwise collapse selected==actual and drop the '↳ from …' note.
        selected
        (llm-id (or (:from-provider fallback-ev) (:provider selected-model))
                (or (:from-model fallback-ev)
                    (some-> (:name selected-model)
                            str)))

        actual
        (llm-id (or (:to-provider fallback-ev)
                    (:llm-provider iteration-result)
                    (:provider selected-model))
                (or (:to-model fallback-ev)
                    (:llm-model iteration-result)
                    (some-> (:name selected-model)
                            str)))]

    (cond-> {:selected selected
             :actual actual
             :fallback? (boolean (or (not= selected actual)
                                     (some #(not= :llm.routing/provider-retry (:event/type %))
                                           routing-trace)))}
      (seq routing-trace)
      (assoc :trace routing-trace))))

(defn attach-llm-routing-summary
  [result selected-model iteration-result]
  (let [routing
        (llm-routing-summary selected-model iteration-result)

        actual
        (:actual routing)

        selected
        (:selected routing)]

    (cond-> (assoc result
              :provider (:provider actual)
              :model (:model actual)
              :llm-selected selected
              :llm-actual actual
              :llm-fallback? (:fallback? routing))
      (seq (:trace routing))
      (assoc :llm-routing-trace (:trace routing))

      (:cost result)
      (update :cost merge (update-keys (select-keys actual [:provider :model]) name)))))

(defn reasoning-effort-iteration-evidence
  [iteration requested selected-model iteration-result]
  (let [routing
        (llm-routing-summary selected-model iteration-result)

        resolution
        (:reasoning-effort-resolution iteration-result)

        actual
        (:actual routing)]

    {:iteration (inc (long iteration))
     :provider (:provider actual)
     :model (:model actual)
     :effective (:effective resolution)
     :wire-style (:wire-style resolution)
     :wire-fragment (:extra-body resolution)
     :fallback? (:fallback? routing)
     :selected (:selected routing)
     :requested requested}))

(defn turn-eval-evidence
  [requested trace]
  (when requested
    (let [iterations
          (vec (keep :reasoning-effort trace))

          missing-count
          (- (count trace) (count iterations))

          fallback-reasons
          (for [{:keys [iteration fallback? selected provider model]}
                iterations

                :when fallback?]

            {:type :provider-model-fallback
             :iteration iteration
             :selected selected
             :actual {:provider provider :model model}})

          mismatch-reasons
          (for [{:keys [iteration effective provider model]}
                iterations

                :when (not= requested effective)]

            {:type :reasoning-effort-mismatch
             :iteration iteration
             :requested requested
             :effective effective
             :provider provider
             :model model})

          reasons
          (vec (concat (when (or (empty? trace) (pos? missing-count))
                         [{:type :missing-reasoning-effort-evidence :iterations missing-count}])
                       fallback-reasons
                       mismatch-reasons))]

      {:valid? (boolean (and (seq iterations) (empty? reasons)))
       :invalid-reasons reasons
       :reasoning-effort {:requested requested :iterations iterations}})))

(defn- compatible-preserved-thinking-trailer-iters
  "Keep only explicitly replayable iterations whose provider-native thinking is
   compatible with the next provider call. Prior-turn steps opt out; fresh
   live-turn iterations opt in. Missing ownership is never replay consent."
  [trailer-iters target]
  (let [{target-provider :provider target-model :model} target]
    (filterv (fn [[_
                   {:keys [assistant-message llm-provider llm-model]
                    replay? :preserved-thinking/replay?}]]
               (and (true? replay?)
                    assistant-message
                    (= target-provider llm-provider)
                    (= target-model llm-model)
                    (assistant-message-compatible-with-replay-target? target assistant-message)))
      (or trailer-iters []))))

(defn iteration-record-scope
  "Use an input-only iteration's scope without inventing a tool form."
  [rec]
  (or (:iteration-scope rec) (some iter-of-scope (keep :scope (:forms-vec rec)))))

(def ^:private collapsed-provenance-keys
  "What a collapsed trailer entry keeps: where it came from, never what it said.
   Re-compaction needs the turn keys, and an exact prior-request prefix needs the
   replay flag to keep hiding the entry."
  [:preserved-thinking/replay? :turn/boundary :turn/position :turn/current? :turn/id ::turn-id :iteration-position])

(defn- summary-gist-form
  "The synthetic form that carries the gist of one resolved summary, or its drop marker."
  [s]
  (let [gist (get s "gist")]
    {:scope :summary
     :summary? true
     :summary-gist gist
     :summary-drop? (nil? gist)
     :summary-iters (vec (sort (set (get s "scopes"))))
     :summary-turns (vec (sort (set (get s "turns"))))}))

(defn summary-applier
  "Return [[apply-summaries]] for one `trailer-iters`, as a function of `summaries`.
   Index the trailer once, and resolve each summary once over all calls. A fold
   search applies about ten summary sets to one trailer, and each set differs only
   in its last intent."
  [trailer-iters]
  (let [trailer
        (vec trailer-iters)

        iter-scope-of
        iteration-record-scope

        boundary-turn
        (fn [rec]
          (when (:turn/boundary rec) (:turn/position rec)))

        index
        (delay (ctx-engine/expansion-index (keep (comp iter-scope-of second) trailer)
                                           (distinct (keep (comp boundary-turn second) trailer))))

        ;; The position of the running turn. A gateway can resume an old parked turn
        ;; after later turns folded the session. Their intents never fold this turn.
        current-turn
        (some (fn [[_ rec]]
                (when (:turn/current? rec) (:turn/position rec)))
              trailer)

        ;; Resolve ranges against this trailer, then keep only what the intent's
        ;; canonical at_turn owns. A turn may fold its own settled work and every
        ;; prior turn, never a future turn; unstamped intents own nothing. Whole
        ;; turns are owned strictly before at_turn. An intent of a turn after the
        ;; running turn applies to nothing.
        scope-turn
        (fn [scope]
          (or (first (ctx-engine/scope-key scope)) (ctx-engine/turn-key scope)))

        resolve
        (fn [summary]
          (let [summary
                (ctx-engine/expand-summary index summary)

                owner
                (get summary "at_turn")

                scopes
                (when (integer? owner)
                  (into #{}
                        (filter (fn [scope]
                                  (when-let [turn (scope-turn scope)]
                                    (<= (long turn) (long owner)))))
                        (get summary "scopes")))

                turns
                (when (integer? owner)
                  (into #{} (filter #(< (long %) (long owner))) (get summary "turns")))]

            (when (and (or (seq scopes) (seq turns))
                       (not (and (integer? current-turn) (> (long owner) (long current-turn)))))
              (assoc summary
                "scopes" scopes
                "turns" turns))))

        ;; Summary value -> its resolution, nil included.
        resolved
        (atom {})

        resolve-once
        (fn [summary]
          (let [hit (get @resolved summary ::none)]
            (if (identical? ::none hit)
              (let [r (resolve summary)]
                (swap! resolved assoc summary r)
                r)
              hit)))

        ;; The boundary turn or the iteration scope of each entry, read once.
        entry-keys
        (mapv (fn [[_ rec]]
                (if-let [turn (boundary-turn rec)]
                  [turn nil]
                  [nil (iter-scope-of rec)]))
              trailer)

        covered?
        (fn [scopes turns i]
          (let [[turn scope] (nth entry-keys i)]
            (if turn (contains? turns turn) (contains? scopes scope))))

        ;; Earliest trailer index of each scope and boundary turn, found in one pass.
        [first-scope-index first-turn-index]
        (reduce (fn [[by-scope by-turn] [i [turn scope]]]
                  (if turn
                    [by-scope
                     (cond-> by-turn
                       (not (contains? by-turn turn))
                       (assoc turn i))]
                    [(cond-> by-scope
                       (not (contains? by-scope scope))
                       (assoc scope i)) by-turn]))
                [{} {}]
                (map-indexed vector entry-keys))]

    (fn [summaries]
      (if (empty? summaries)
        trailer
        (let [summaries
              (ctx-engine/supersede-summaries (keep resolve-once summaries))

              summarized
              (into #{} (mapcat #(get % "scopes")) summaries)

              folded-turns
              (into #{} (mapcat #(get % "turns")) summaries)

              ;; summary → earliest trailer index it covers
              anchors
              (reduce (fn [m s]
                        (if-let [idx (reduce (fn [found i]
                                               (if found (min (long found) (long i)) i))
                                             nil
                                             (concat (keep first-scope-index (get s "scopes"))
                                                     (keep first-turn-index (get s "turns"))))]
                          (update m idx (fnil conj []) (summary-gist-form s))
                          m))
                      {}
                      summaries)]

          (vec
            (map-indexed (fn [i [pos rec]]
                           (let [collapsed?
                                 (covered? summarized folded-turns i)

                                 gist-forms
                                 (get anchors i)]

                             [pos
                              (cond-> (if collapsed?
                                        (cond-> (assoc (select-keys rec collapsed-provenance-keys)
                                                  :collapsed? true
                                                  :forms-vec [])
                                          (iter-scope-of rec)
                                          (assoc :iteration-scope (iter-scope-of rec)))
                                        rec)
                                gist-forms
                                (assoc :forms-vec gist-forms))]))
                         trailer)))))))

(defn apply-summaries
  "Compact `trailer-iters` using `fold_session` intents, releasing covered payloads at
   iteration granularity. A summary carries concrete `scopes`, an optional
   `gist`, and its owning `at_turn`; a gist-less intent is a drop. Range intents
   are resolved by `expand-through` against the trailer's iteration scopes and
   the turns its boundary entries name.

   Every covered iteration collapses: its output and assistant/tool-result pair
   leave memory as well as the wire. Explicit whole-turn intent (`turns`) also
   collapses that turn's request and closing entries, but only for turns before
   the intent's owner: a turn's own request and answer survive a fold issued
   during it. The earliest covered entry receives one synthetic form containing
   the gist or a dropped marker. Pure and deterministic; persisted iteration
   records are untouched. Real compaction, not presentation."
  [trailer-iters summaries]
  (if (empty? summaries) (vec trailer-iters) ((summary-applier trailer-iters) summaries)))

(defn- turn-boundary-messages
  "Request and closing messages of prior turns, keyed by turn id. `turns` is a
   seq of `[turn-id position]` pairs.

   The request names every file the human attached to that turn by attachment
   id, so a later turn can open it directly instead of listing the session's
   attachments. A recording also carries its transcript. An unfinished turn
   closes with what the model had said by then and an explicit notice."
  [db session-id turns]
  (when (seq turns)
    (let [attached
          (group-by (comp str :turn-soul-id)
                    ;; A message sent into the turn names its files on its own step.
                    (filter #(and (nil? (:iteration-id %)) (nil? (:queued-turn-id %)))
                            (persistance/db-list-session-attachments-meta db session-id)))

          rows
          (persistance/db-read-session-turns db session-id (map first turns))]

      (into
        {}
        (map
          (fn [[turn-id position]]
            (let [turn
                  (get rows (str turn-id))

                  status
                  (:status turn)

                  unfinished?
                  (terminal-incomplete-turn-status? status)

                  ;; A fork notice ends the copy of a turn that still ran in the source,
                  ;; and a leader notice ends a turn that the leader stopped. Neither is
                  ;; prose the model said, so it never counts as an answer.
                  {notices true blocks false}
                  (group-by #(or (content/fork-notice? %) (content/leader-cancel-notice? %))
                            (:content turn))

                  answer
                  (answer-markdown (vec blocks))

                  {recordings true files false}
                  (group-by #(boolean (attachments/audio-media-type? (:media-type %)))
                            (get attached (str turn-id)))]

              [(str turn-id)
               (prompt/prior-turn-messages
                 {:turn position
                  :request (str (:user-request turn)
                                (apply str
                                  (for [recording
                                        recordings

                                        :when (not (str/blank? (:transcription recording)))]

                                    (str "\n\nAttached recording: " (:filename recording)
                                         " (attachment id: " (:id recording)
                                         ")" (prompt/recording-transcript (:transcription recording)
                                                                          nil))))
                                (apply str
                                  (for [file files]
                                    (str "\n\nAttached file: "
                                         (:filename file)
                                         " (attachment id: "
                                         (:id file)
                                         ")"))))
                  :answer (when-not unfinished? answer)
                  ;; An ERROR turn files the failure itself as its content. That is
                  ;; not prose the model offered the user, so it never counts as a
                  ;; partial answer.
                  :partial-answer (when (and unfinished?
                                             (not-any? #(= "error" (get % "type")) (:content turn)))
                                    answer)
                  :interrupted? (interrupted-turn-status? status)
                  :forked? (boolean (some content/fork-notice? notices))
                  :leader-cancelled? (boolean (some content/leader-cancel-notice? notices))
                  :cancelled? (and unfinished? (or (= :cancelled status)
                                                    (= :cancelled (:prior-outcome turn))))})])))
        turns))))

(defn- replay-tool-call-id
  "Wire-safe tool-call id for call `k` of the stored iteration `scope`. A stored id
   belongs to the provider that served the call; a replay may go to another one."
  [scope k]
  (str "vis_" (str/replace (str scope) "/" "_") "_" k))

(defn- settled-step-options [environment]
  (let [{:keys [name source-param]} (runtime/session-provider-tool environment)]
    [name (or source-param "code")
     (when (maintenance/invoke-if-installed! :legacy-runtime? (runtime/session-runtime-id environment))
       (maintenance/invoke-if-installed! :replay-tool-aliases))]))

(defn- rekey-call [ids item k]
  (if-let [id (get ids (get item k))]
    (assoc item k id)
    (dissoc item k)))

(defn- settled-step
  "One stored iteration of a prior turn as a trailer entry. Its runtime calls are
   restated as one assistant message: the model's prose, then one `tool_use` per
   call. Forms and live-view records are re-keyed to the same calls, so each
   `tool_result` answers its `tool_use`. A form of another tool keeps its output
   without a call. A slash iteration or an unread body replays nothing."
  [[tool-name source-param aliases] rec body]
  (let [forms
        (if (or (nil? body) (user-slash-iteration? body)) [] (vec (:forms body)))

        accepted (into #{tool-name} aliases)
        call-ids
        (into []
              (comp (filter #(contains? accepted
                                        (some-> (:vis/tool-name %)
                                                name)))
                    (keep :svar/tool-call-id)
                    (distinct))
              forms)

        id-of
        (zipmap call-ids (map #(replay-tool-call-id (:iteration-scope rec) %) (range)))

        calls
        (mapv (fn [id]
                {:id (id-of id)
                 :name tool-name
                 :input {source-param (str/join "\n\n"
                                          (keep #(when (= id (:svar/tool-call-id %))
                                                   (not-empty
                                                     (str (or (:src %) (:source %) (:code %)))))
                                                forms))}})
              call-ids)

        prose
        (some-> (:assistant-prose body)
                str
                str/trim
                not-empty)]

    [(cond-> (assoc rec
               :forms-vec (mapv #(rekey-call id-of % :svar/tool-call-id) forms)
               :attachments [])
       (seq calls)
       (assoc :tool-calls
         calls :assistant-message
         {:role "assistant"
          :content
          (into (if prose [{:type "text" :text prose}] []) (map #(assoc % :type "tool_use")) calls)})

       (:council-input body)
       (assoc :council-input (:council-input body))

       (seq (:user-input body))
       (assoc :user-input (:user-input body)))
     id-of]))

(defn- add-step-attachments [[rec ids] db attachments]
  (if (seq attachments)
    (assoc rec :attachments (mapv #(rekey-call ids (assoc % ::attachment-db db) :tool-call-id) attachments))
    rec))

(defn- replay-weight ^long [value]
  (+ (if-let [m (meta value)] (replay-weight m) 0)
     (cond (string? value) (* 2 (count value))
           (bytes? value) (+ 16 (alength ^bytes value))
           (map? value) (reduce-kv (fn [^long n k v]
                                   (+ n 32 (replay-weight k) (replay-weight v)))
                                 32 value)
           (coll? value) (reduce (fn [^long n v] (+ n 16 (replay-weight v))) 32 value)
           (symbol? value) (+ 32 (replay-weight (name value)) (replay-weight (namespace value)))
           (or (nil? value) (keyword? value)) 0
           (or (boolean? value) (char? value) (int? value) (float? value)
               (uuid? value) (inst? value)) 32
           ;; Do not keep values of unknown size (for example, Java objects in error data).
           :else (* 64 1024 1024))))

(defn- settled-turn-cache [max-entries max-weight max-turn-weight]
  (util/bounded-memoize (fn [_ load] (when load (load)))
                        max-entries max-weight
                        (fn [[[_store & key]] steps]
                          (let [weight (+ (replay-weight [key steps])
                                          (* 512 (count steps)))]
                            (if (and steps (<= weight max-turn-weight)) weight Long/MAX_VALUE)))
                        first))

(def ^:private cached-settled-turn-steps
  ;; Do not let a single large turn evict the cache for every other turn.
  (settled-turn-cache 1024 (* 64 1024 1024) (* 2 1024 1024)))

(defn- load-settled-turn-steps
  "Replay the visible steps of prior turns. Read all misses together.
   Iteration IDs and the store revision identify the saved bodies. The key uses
   only visible records, so a change to fold coverage changes the key, but
   an edit to a fold's gist does not. Boundaries and attachments are not cached."
  [environment store session-id steps]
  (when (seq steps)
    (let [db (:db-info environment)
          options (settled-step-options environment)
          turns (mapv (fn [recs]
                        (let [turn-id (::turn-id (first recs))
                              revision (::replay-revision (first recs))
                              recs (mapv #(dissoc % ::turn-id ::replay-revision) recs)
                              k (when (and store (some? revision)) [store session-id turn-id revision options recs])]
                          {:key k
                           :records recs
                           :hit (when k (cached-settled-turn-steps k nil))}))
                      (partition-by ::turn-id steps))
          misses (remove :hit turns)
          bodies (persistance/db-list-iterations db
                                                  (mapcat #(map :iteration-id (:records %)) misses)
                                                  provider-history-read-opts)]
      (into {}
            (mapcat (fn [{:keys [key records hit]}]
                      (or hit
                          (let [load #(mapv (fn [rec]
                                             (let [id (str (:iteration-id rec))]
                                               [id (settled-step options rec (get bodies id))]))
                                           records)]
                            (if (and key (every? #(contains? bodies (str (:iteration-id %))) records))
                              (cached-settled-turn-steps key load)
                              (load))))))
            turns))))

(defn- read-settled-steps
  [environment store session-id read-turns summaries select-entry?]
  (let [db (:db-info environment)
        turns (filter #(settled-turn-status? (:status %)) (read-turns db))
        history (provider-history-metadata db (map :id turns))
        turns (remove #(contains? (:local-turn-ids history) (str (:id %))) turns)
        boundary (fn [turn edge]
                   [(str "t" (:position turn) "/" (name edge))
                    {:turn/boundary edge
                     :turn/position (:position turn)
                     :turn/id (:id turn)
                     :preserved-thinking/replay? false}])
        step (fn [turn iteration]
               [(str (:id iteration))
                {::turn-id (:id turn)
                 ::replay-revision (:replay-revision iteration)
                 :iteration-position (:position iteration)
                 :iteration-id (:id iteration)
                 :iteration-scope (str "t" (:position turn) "/i" (:position iteration))
                 :llm-provider (:provider iteration)
                 :llm-model (:model iteration)
                 :preserved-thinking/replay? false}])
        compacted (apply-summaries (into []
                                         (mapcat (fn [turn]
                                                   (concat
                                                     [(boundary turn :request)]
                                                     (for [iteration (get (:iterations history)
                                                                          (str (:id turn)))
                                                           :when (= :done (:status iteration))]

                                                       (step turn iteration))
                                                     [(boundary turn :closing)])))
                                         turns)
                                   summaries)
        compacted (cond->> compacted select-entry? (filterv select-entry?))
        visible (into [] (comp (map second) (remove :collapsed?)) compacted)
        steps (filter :iteration-id visible)
        replay (perf/timed :context/settled-turn-steps
                           (load-settled-turn-steps environment store (str session-id) steps))]
    {:entries compacted :visible visible :steps steps :replay replay}))

(defn- settled-turn-trailer
  [environment read-turns summaries select-entry?]
  (when-let [session-id (:session-id environment)]
    (let [db (:db-info environment)
          {:keys [entries visible steps replay]}
          (persistance/db-with-read-snapshot
            db
            #(read-settled-steps (assoc environment :db-info %)
                                (or (:dispose-once db) (:datasource db))
                                session-id read-turns summaries select-entry?))
          step-ids (map :iteration-id steps)
          artifacts (persistance/db-list-iterations-attachments-meta db step-ids)
          messages (turn-boundary-messages db
                                           session-id
                                           (distinct (keep #(when (:turn/boundary %)
                                                              [(:turn/id %) (:turn/position %)])
                                                           visible)))]

      (mapv (fn [[pos rec :as entry]]
              (cond (:collapsed? rec) entry
                    (:turn/boundary rec)
                    [pos
                     (assoc rec
                       :turn/messages
                       (get-in messages [(str (:turn/id rec)) (:turn/boundary rec)] []))]
                    :else (let [id (str (:iteration-id rec))]
                             [pos (add-step-attachments (get replay id) db (get artifacts id))])))
            entries))))

(defn prior-turn-trailer
  "The conversation before the current turn as trailer entries, oldest first:
   for each prior turn its request, its settled steps and its closing answer.

   Fold summaries apply before any iteration body, artifact or turn row is read,
   so a collapsed entry costs no read. Synthetic slash turns stay local-only;
   the current turn, running turns and later turns are excluded. Nothing here
   replays provider-native reasoning (`:preserved-thinking/replay? false`).
   Turn status, step revisions and step bodies share a read snapshot. Turn
   boundary messages and attachment metadata still use separate reads."
  [environment current-turn-id turn-position summaries]
  (settled-turn-trailer
    environment
    (fn [db]
      (filter #(and (not= (str (:id %)) (str current-turn-id))
                    (or (nil? turn-position) (< (long (:position %)) (long turn-position))))
              (persistance/db-list-session-turns-meta db (:session-id environment))))
    summaries
    nil))

(defn- resume-note
  "The note that a park leaves for the model of the resumed turn. A forced park
   (`clean?` false) cut a step, so the note also warns about partial tool calls."
  [clean?]
  (if clean?
    (str
      "The gateway restarted between two of your steps and continued this turn in a new process. "
      "Your earlier steps are above. Continue the task from where it stopped.")
    (str "The gateway stopped during your last step and continued this turn in a new process. "
         "Tool calls of that step can have run in part, and their results are not here. "
         "Check the current state before you repeat a call that changes something. "
         "Then continue the task from where it stopped.")))

(defn resumed-turn-steps
  "The stored steps of turn `turn-id` that an earlier gateway process ran before it
   parked the turn. Answers `{:steps [trailer-entry ...] :iteration n}`: the done
   steps oldest first, then a note that the turn continues after a restart (it also
   warns about partial tool calls when `clean?` is false), and `n`, the highest
   stored step position, where the resumed loop goes on.
   The entries keep `:turn/resumed? true`, so a carried request prefix never hides
   them."
  [environment turn-id turn-position clean?]
  (let [db
        (:db-info environment)

        position
        (or turn-position 1)

        stored
        (sort-by :position
                 (get (:iterations (provider-history-metadata db [turn-id])) (str turn-id)))

        recs
        (into []
              (comp (filter #(= :done (:status %)))
                    (map (fn [iteration]
                           [(str (:id iteration))
                            {:iteration-id (:id iteration)
                             :iteration-scope (str "t" position "/i" (:position iteration))
                             :llm-provider (:provider iteration)
                             :llm-model (:model iteration)
                             :preserved-thinking/replay? false
                             :turn/resumed? true}])))
              stored)

        ids
        (map (comp :iteration-id second) recs)

        bodies
        (persistance/db-list-iterations db ids provider-history-read-opts)

        options
        (settled-step-options environment)

        artifacts
        (persistance/db-list-iterations-attachments-meta db ids)]

    {:iteration (reduce max 0 (keep :position stored))
     :steps (conj (mapv (fn [[k rec]]
                          [k (add-step-attachments (settled-step options rec (get bodies k))
                                                    db
                                                    (get artifacts k))])
                        recs)
                  [(str "t" position "/resume")
                   {:turn/boundary :resume
                    :turn/position position
                    :turn/current? true
                    :turn/resumed? true
                    :turn/messages [{:role "user" :content (resume-note clean?)}]}])}))

(defn error->display
  "LLM-legible rendering of a form `:error` for the model wire. The human
   `:message` (which may already carry a multi-line babashka-style source
   excerpt with a caret) is shown with REAL newlines — NEVER an escaped
   one-line Python/JSON literal, which turns a caret excerpt into an
   unreadable `\n`-wall the model can't parse. The failure phase rides in the
   header (`✗ runtime error:` / `syntax` / `host`); the precise line/col are
   already visible under the caret, so no redundant `:data` blob is emitted. A
   `:hint` not already folded into the message is appended on its own line.
   Falls back to the plain value for a non-map error."
  [error]
  (if-not (map? error)
    (str "✗ error: " error)
    (let [msg
          (or (:message error)
              (some-> (:type error)
                      name)
              "error")

          phase
          (some-> (get-in error [:data :phase])
                  (#(if (keyword? %) (name %) (str %))))

          hint
          (:hint error)]

      (cond-> (str "✗ " (when phase (str phase " ")) "error: " msg)
        (and hint (not (str/includes? (str msg) (str hint))))
        (str "\nhint: " hint)))))

(defn- elide-table-fences
  "Drop the ROWS out of every ````vis-table` fence in model-facing output.

   A CSV/TSV `attach` is DATA for the HUMAN: the fence rides the transcript
   verbatim (see `form/stdout-display`) and both surfaces paint it as a live
   grid — sortable, pageable, openable as a full-screen sheet. The model needs
   none of that. Sending the payload would re-upload the whole sheet on EVERY
   later request, because tool results replay: one 500-row export then costs
   more context than the rest of the turn, forever, and teaches nothing the
   `[Table: …]` headline does not already say.

   So the wire keeps the headline (name, rows × cols, size, caption) and loses
   the rows; the bytes stay in the DB as a durable attachment, one
   `read_attachment` away. Everything outside a table fence — including a
   `vis-image` fence, which carries only a path — passes through untouched."
  [s]
  (let [text
        (str s)

        fence
        "````"

        marker
        (str fence "vis-table")]

    (if-not (str/includes? text marker)
      text
      (str/join "\n"
                (loop [lines
                       (str/split-lines text)

                       out
                       []]

                  (if (empty? lines)
                    out
                    (let [[line & more] lines]
                      (if (= (str/trim line) marker)
                        (let [summary (str/trim (str (first more)))
                              after (drop-while #(not= (str/trim %) fence) (rest more))]

                          (recur (rest after)
                                 (conj out
                                       (str (if (str/blank? summary) "[Table]" summary)
                                            " — rows are NOT in this context: the grid is rendered"
                                            " in the transcript and the bytes are a stored"
                                            " attachment (list_attachments() lists it,"
                                            " read_attachment(id) opens it)."))))
                        (recur more (conj out line))))))))))

(defn block-text
  "The text that the agent sees for one executed block `f`: its printed stdout,
   then its error, or nil when both are empty. Printed stdout is the only output
   of a successful block. The same bounded projection goes to model replay, live
   gateway events and human cards. `f` also gives the serving model, the scope
   and the tool call id that `form/clip-to-wire` reads."
  [f]
  (let [out
        (when-not (str/blank? (str (:stdout f)))
          (form/clip-to-wire (elide-table-fences (:stdout f)) f))

        err
        (some-> (:error f)
                error->display)]

    (cond (and out err) (str out "\n" err)
          :else (or err out))))

(def ^:private FAILED_SOURCE_LINES
  "Leading lines of a failed form's source that replay beside its error."
  6)

(def ^:private FAILED_SOURCE_WIDTH "Characters of each failed-source line that replays." 160)

(defn- failed-source-preview
  "Bounded source of a failed form for the model replay. Without it, the model sees
   an error but not the call that caused it, and it can run the same call again. The
   preview keeps the first lines and the failing `line`, cuts each line at
   `FAILED_SOURCE_WIDTH` characters and names each omitted run in a Python comment,
   so a long failed patch does not return whole on every later request."
  [src line]
  (let [lines
        (str/split-lines (str/trimr (str src)))

        n
        (count lines)

        failing
        (when (and (integer? line) (<= 1 (long line) n)) (dec (long line)))

        shown
        (into (sorted-set)
              (cond-> (range (min n (long FAILED_SOURCE_LINES)))
                failing
                (concat [failing])))

        clip
        (fn [s]
          (if (> (count s) (long FAILED_SOURCE_WIDTH)) (str (subs s 0 FAILED_SOURCE_WIDTH) "…") s))

        omitted
        (fn [k]
          (str "# … " k (if (= 1 k) " line" " lines") " not shown"))]

    (loop [[i & more]
           (seq shown)

           next-line
           0

           out
           []]

      (if (nil? i)
        (str/join "\n"
                  (cond-> out
                    (< next-line n)
                    (conj (omitted (- n next-line)))))
        (recur more
               (inc (long i))
               (cond-> out
                 (< next-line (long i))
                 (conj (omitted (- (long i) next-line)))

                 true
                 (conj (clip (nth lines i)))))))))

(defn- iteration-results-message
  "Render ONE prior tool-call iteration as the `tool_result` user message that
   answers its `tool_use`(s): the canonical stdout projection, plus errors and
   any `summarize`/`drop` fold lines.
   One `tool_result` block per `tool_use`, each carrying ITS OWN forms' output (forms are grouped
   by `:svar/tool-call-id`), because one reply may carry several
   `py3` calls.
   Falls back to a plain text user message when no tool calls are recorded.
   `:echo-source?` on the record also prefixes each form's output with the source
   that produced it, for the degraded replays where the assistant message
   carrying that source never reaches the wire. A failed form shows a bounded
   preview of its source."
  [iter-record]
  (let [;; ONE scope source: the `forms-vec` (each carrying stdout/error facts).
        ;; Falls back to scoped `:blocks` forms.
        forms
        (or (:forms-vec iter-record)
            (mapcat (fn [b]
                      (or (seq (:forms b)) [b]))
                    (:blocks iter-record)))

        ;; Synthetic forms injected by apply-summaries render first as one Python
        ;; comment naming the replaced scopes; whole folded turns read `tN/*`. A
        ;; gist-less fold uses the dropped label; a fold with a gist carries its
        ;; takeaway:
        ;;   # ⋯ folded t1/i1-i2 · <gist>
        ;;   # ⋯ dropped t1/*
        summary-lines
        (keep (fn [f]
                (when (:summary? f)
                  (let [at
                        (or (ctx-engine/pretty-scopes (:summary-iters f) nil (:summary-turns f))
                            (str/join "," (:summary-iters f)))

                        g
                        (:summary-gist f)]

                    (str "# ⋯ "
                         (if (:summary-drop? f) "dropped " "folded ")
                         at
                         (when g (str " · " g))))))
              forms)

        ;; A restored iteration provides its serving model even for older forms
        ;; without the key.
        form-output
        (fn [f]
          (when-not (:summary? f)
            (block-text (assoc f :llm-model (or (:llm-model f) (:llm-model iter-record))))))

        ;; Output alone is unattributable once the assistant message that carried
        ;; the code is gone (a step that errored before that message landed, a
        ;; dropped thinking replay). `:echo-source?` puts each form's own source back in
        ;; front of its output, so the next request continues the work instead of
        ;; re-running it to find out what it already did.
        form-line
        (fn [f]
          (let [out (form-output f)]
            (if-let [src (and (:echo-source? iter-record)
                              (not (:summary? f))
                              (not-empty (str/trim (str (:src f)))))]
              (str "```" (or (:block-lang f) (:language (runtime/session-descriptor nil))) "\n"
                    (if (:error f)
                     (failed-source-preview (:src f) (get-in f [:error :data :line]))
                     src)
                   "\n```" (when out (str "\n" out)))
              out)))

        ;; ctx structural delta (executable `ctx["a"]["b"] = …` / `del ctx[…]`),
        ;; emitted only when ctx changed — rides the SAME message, append-only.
        ctx-diff
        (not-empty (some-> (:ctx-diff iter-record)
                           str
                           str/trim))

        ;; A semantic live view may close on a gateway thread AFTER its block returned.
        ;; Its record is then appended to the iteration, not to the already-frozen form
        ;; output. Reintroduce that durable descriptor into later model context so the
        ;; next request knows the interrupted picture exists and can open it.
        live-records
        (filter model-live-record? (:attachments iter-record))

        tool-calls
        (seq (:tool-calls iter-record))

        ;; Forms grouped by the tool_use they answer. Ownerless summarize/drop fold
        ;; forms belong to the iteration and ride on its first call.
        forms-by-id
        (group-by :svar/tool-call-id forms)

        orphan-forms
        (get forms-by-id nil)

        ;; Build the wire body for ONE tool-call from ITS OWN forms, plus the
        ;; iteration-level lines (folds / form-budget / ctx delta) carried on the
        ;; first call only (they describe the whole reply, not a single call).
        call-content
        (fn [idx tc]
          (let [own
                (cond-> (vec (get forms-by-id (:id tc)))
                  (zero? (long idx))
                  (into (or orphan-forms [])))

                records
                (filter (fn [att]
                          (let [owner (:tool-call-id att)]
                            (if owner (= (str owner) (str (:id tc))) (zero? (long idx)))))
                        live-records)

                lines
                (concat (keep form-line own) (map live-record-context-line records))

                iscope
                (some #(iter-of-scope (:scope %)) own)

                header
                (when (and iscope (seq lines)) (str "# " iscope))

                body-ls
                (concat (when (zero? (long idx)) summary-lines) (when header [header]) lines)

                body
                (when (seq body-ls) (str/join "\n" body-ls))]

            (str/join "\n\n" (remove str/blank? [body (when (zero? (long idx)) ctx-diff)]))))

        ;; Text-only iteration with no tool calls: join its forms.
        fallback-content
        (when-not (or (:collapsed? iter-record) tool-calls)
          (let [lines
                (concat (keep form-line forms) (map live-record-context-line live-records))

                iscope
                (some #(iter-of-scope (:scope %)) forms)

                header
                (when (and iscope (seq lines)) (str "# " iscope))

                body-ls
                (concat summary-lines (when header [header]) lines)

                body
                (when (seq body-ls) (str/join "\n" body-ls))]

            (str/join "\n\n"
                      (remove str/blank? [body (:goal-continuation iter-record) ctx-diff]))))]

    (cond
      ;; Collapsed by summarize/drop: the whole iteration is gone — emit ONLY the
      ;; gist line as plain text (conversation-suffix drops its assistant +
      ;; tool_result pair, so there is no tool_use to answer here).
      (:collapsed? iter-record) (when-let [body (not-empty (str/join "\n" summary-lines))]
                                  (with-meta {:role "user" :content body} {:vis.handoff/kind :gist}))
      ;; Native/tool-call iteration: emit ONE `tool_result` per `tool_use` (the
      ;; API requires every call be answered), each carrying ITS OWN forms'
      ;; output. One of the calls may be py3, the rest direct
      ;; file tools, and each owns its result.
      tool-calls
      {:role "user"
       :content
       (vec
         (map-indexed
           (fn [idx tc]
             (let [own
                   (cond-> (vec (get forms-by-id (:id tc)))
                     (zero? (long idx))
                     (into (or orphan-forms [])))

                   ;; A tool call FAILED when any of its forms errored.
                   ;; Flag the tool_result `:is_error true` so the model
                   ;; treats it as a failure, not an empty success.
                   ;; svar passes it to Anthropic as `is_error: true`;
                   ;; on OpenAI/Gemini (no structured flag) the error TEXT
                   ;; in :content carries the signal.
                   missing-execution?
                   (not-any? (complement :summary?) own)

                   errored?
                   (or missing-execution? (boolean (some :error own)))

                   c
                   (call-content idx tc)]

               (cond->
                 {:type "tool_result"
                  :tool_use_id (:id tc)
                  :content
                  (cond
                    missing-execution? (str
                                         "Tool call was not executed or its result is unavailable."
                                         (when-not (str/blank? c) (str "\n" c)))
                    (str/blank? c)
                    "(no return — py3 returns what it print()s; this call printed nothing. print() what you want to see.)"
                    :else c)}
                 errored?
                 (assoc :is_error true))))
           tool-calls))}
      ;; Text-only iteration with no tool calls.
      (not (str/blank? fallback-content)) {:role "user" :content fallback-content})))

(defn- strip-assistant-thinking
  "Cross-provider/model-SAFE version of a canonical assistant replay: drop
   the `thinking` / `redacted_thinking` blocks (opaque provider-native state
   — z.ai raw text, Anthropic HMAC, Responses encrypted items — none of
   which survive a provider/model switch) but KEEP the text and `tool_use`
   blocks, so the paired `<results>` tool_result message still answers a
   tool_use on the wire. Returns nil when nothing but thinking remains (an
   empty assistant message is a 400 on every wire)."
  [assistant-message]
  (when assistant-message
    (let [content (vec (remove #(contains? #{"thinking" "redacted_thinking"} (:type %))
                         (:content assistant-message)))]
      (when (seq content) (assoc assistant-message :content content)))))

(defn- attachment->image-block
  "Canonical multimodal image block for one stored iteration attachment. The
   `image_url` data-URI shape is svar's cross-wire canonical form — it
   translates to Anthropic `image` / OpenAI `image_url` / Gemini inline data
   per provider, and svar auto-flags the Copilot vision header when present."
  [{:keys [media-type base64]}]
  {:type "image_url"
   :image_url {:url (str "data:" (or (not-empty (str media-type)) "image/png") ";base64," base64)}})

(defn target-supports-vision?
  "True when THIS PROVIDER's serving of the replay `target` takes image input.

   Provider-scoped on purpose. The model NAME is not the answer: Copilot proxies
   vision-capable Claude/GPT under names svar's static table never learned, every
   OpenRouter model is a namespaced slug, and `gpt-4o-search-preview` matches the
   `gpt-4o` vision pattern while serving text only — an image block sent there is a
   400 that repeats on every later turn, because attachments replay. So the question
   goes to `provider-model-metadata`, which reads models.dev's per-provider input
   modalities and lets a `:capabilities` set written in config override them.

   A provider that already ANSWERED the question outranks every table, at the scope
   its answer proves: an endpoint whose WIRE refused an image content part outright
   is blind for everything it serves (`vision-describe/image-blind-provider?`), while
   a model that answered it cannot read pixels is blind by NAME wherever it is served
   from (`vision-describe/image-blind-model?`) and leaves its provider's other models
   seeing."
  [target]
  (and (not (vision-describe/image-blind-provider? (:provider target)))
       (not (vision-describe/image-blind-model? (:model target)))
       (contains? (:capabilities (catalog/model-metadata (:provider target)
                                                         (cond-> {:name (str (:model target))}
                                                           (seq (:capabilities target))
                                                           (assoc :capabilities
                                                             (:capabilities target)))))
                  :vision)))

(defn user-input-messages
  "The user messages one step received from the queue (`→ Send now`), in queue
   order, or `[]`. Each entry becomes one `user` message: its request text, then
   one image block for each attachment that carries bytes when `vision?` is true.
   A file that cannot go on the wire is named in the text, so the model can open
   it itself: by its attachment id when the step stored it, as a prior turn's
   request names its files, and otherwise by its name."
  [user-input vision?]
  (into []
        (keep
          (fn [{:keys [request attachments skipped]}]
            (let [images
                  (when vision? (filter #(not-empty (str (:base64 %))) attachments))

                  unsent
                  (remove (set images) attachments)

                  stored
                  (filter #(not-empty (str (:id %))) unsent)

                  named
                  (distinct (keep #(or (not-empty (str (:path %))) (not-empty (str (:filename %))))
                                  (concat (remove (set stored) unsent) skipped)))

                  text
                  (cond-> (str request)
                    (seq stored)
                    (str (apply str
                           (for [file stored]
                             (str "\n\nAttached file: "
                                  (or (not-empty (str (:filename file)))
                                      (not-empty (str (:path file)))
                                      "image")
                                  " (attachment id: "
                                  (:id file)
                                  ")"))))

                    (seq named)
                    (str "\n\n[Attached files not sent as images: " (str/join ", " named) "]"))]

              (some-> (cond (seq images) {:role "user"
                                          :content (into [{:type "text" :text text}]
                                                         (map attachment->image-block images))}
                            (not (str/blank? text)) {:role "user" :content text})
                      (with-meta {:vis.handoff/kind :request})))))
        user-input))

(defn persisted-user-input
  "`user-input` as the step record stores it, without image bytes. When the step
   stored its files on the turn, `:attachments` keeps their row metadata, so a
   replay names each one by attachment id and a channel can fetch its pixels; a
   file the wire refused is then named once, by that id."
  [user-input]
  (when (seq user-input)
    (mapv (fn [{:keys [stored skipped] :as entry}]
            (if (seq stored)
              (let [labels (set (map attachments/image-label stored))]
                (-> (dissoc entry :stored)
                    (assoc :attachments (vec stored)
                           :skipped (into [] (remove #(contains? labels (:path %))) skipped))))
              (update entry
                      :attachments
                      #(mapv (fn [row]
                               (dissoc row :base64))
                             %))))
          user-input)))

(defn- wire-image-attachment
  "One stored iteration attachment as the wire will carry it, or nil.

   The whole verdict lives in `attachments/wire-image` (the ONE send-time image
   gate): a generic `attach` artifact (csv/json/pdf/wav/…) is DB- and
   display-only, an `image/svg+xml` figure or a BMP is re-containered to PNG,
   and a payload the decoder cannot turn into pixels — a corrupt raster whose
   header sniffs perfectly — is DROPPED. Dropping matters more here than
   anywhere: handing such a row over as an `image_url` block is a hard 400 that
   repeats on EVERY later turn, because attachments replay, so one bad row
   otherwise kills the whole session for good. Judged on the way out, it costs
   that one figure and the session lives.

   A row whose audience is the HUMAN alone never even reaches the decoder: it
   was recorded for the human, and its bytes are not this model's business."
  [attachment]
  (when-not (attachments/hidden-from-model? attachment)
    (let [stored
          (if-let [db (::attachment-db attachment)]
            (persistance/db-read-attachment db (:id attachment))
            attachment)

          wired
          (some-> stored
                  attachment-storage/hydrate
                  attachments/wire-image)]

      (when (:base64 wired) wired))))

(def ^:private max-replay-image-bytes
  "Base64 budget for ALL produced images replayed in ONE request.

   Multimodal history is not a reference: every prior figure is re-uploaded, in
   full, on every single request for the rest of the session. Unbudgeted that
   grows without bound until the provider rejects the request outright — and
   then EVERY later turn fails too, including plain text ones, because the same
   oversized history is rebuilt each time. A session must not be able to brick
   itself by plotting one figure too many, so the newest images ride and the
   older ones step off (and are NAMED, see `dropped-images-note`)."
  (* 8 1024 1024))

(def ^:private max-replay-images
  "Hard count ceiling for replayed images, independent of bytes: many small
   figures still cost real vision tokens on every request."
  16)

(defn- replay-image-plan
  "Decide, for ONE request, which produced images still ride and which step off.

   Newest-first greedy fill of [[max-replay-image-bytes]] / [[max-replay-images]]:
   the freshest figure is the one the model is actually reasoning about, and the
   oldest are the ones a summary already covers. The single newest image is
   ALWAYS kept, even alone over budget — a request that shows the model nothing
   is worse than a large one. `:collapsed?` iterations are skipped outright:
   `fold_session` already removed their whole pair.

   Read only budget-selected image payloads. Returns `{pos {:images [...] :dropped [...]}}` keyed by trailer
   position, so each iteration's verdict lands in ITS place in the transcript."
  [entries]
  (first
    (reduce
      (fn [[plan used-bytes used-count] [pos iter-rec]]
        (let [imgs (when-not (:collapsed? iter-rec)
                     (filter #(and (not (attachments/hidden-from-model? %))
                                   (str/starts-with? (str (:media-type %)) "image/"))
                             (concat (:attachments iter-rec) (:reinspect-attachments iter-rec))))]
          (if (empty? imgs)
            [plan used-bytes used-count]
            (let [[kept dropped b c]
                  (reduce
                    (fn [[kept dropped b c] img]
                      (let [estimate (if (:base64 img)
                                       (count (:base64 img))
                                       (* 4 (quot (+ (long (or (:size img) 0)) 2) 3)))
                            fits? (or (zero? (long c))
                                      (and (<= (+ (long b) estimate) (long max-replay-image-bytes))
                                           (< (long c) (long max-replay-images))))]

                        (if-not fits?
                          [kept (conj dropped (dissoc img :base64 ::attachment-db)) b c]
                          (if-let [wired (wire-image-attachment img)]
                            (let [sz (count (:base64 wired))]
                              (if (or (zero? (long c))
                                      (<= (+ (long b) sz) (long max-replay-image-bytes)))
                                [(conj kept wired) dropped (+ (long b) sz) (inc (long c))]
                                [kept (conj dropped (dissoc img :base64 ::attachment-db)) b c]))
                            [kept dropped b c]))))
                    [[] [] used-bytes used-count]
                    imgs)]
              [(assoc plan pos {:images kept :dropped dropped}) b c]))))
      [{} 0 0]
      ;; newest first: recency wins the budget, distance pays for it
      (reverse (vec entries)))))

(defn- attachment-recovery-label
  "How the model names a dropped image when asking for it back — its stored
   attachment id when there is one, otherwise the filename it was given."
  [attachment]
  (or (not-empty (str (:id attachment))) (not-empty (str (:filename attachment))) "image"))

(defn- dropped-images-note
  "Plain-text stand-in for images this request could not afford, or nil.

   An image that silently disappears from the history is a model hallucinating
   about pixels it can no longer see. Naming the rows — with the id that brings
   one BACK — turns a byte-budget decision into an ordinary tool call."
  [dropped]
  (when (seq dropped)
    {:role "user"
     :content (str "["
                   (count dropped)
                   " image(s) from this step are stored but NOT in this request"
                   " (image replay budget): " (str/join ", "
                                                        (map attachment-recovery-label dropped))
                   ". Call show_attachment(\"<id>\") to put one back on the next request,"
                   " or read_attachment(\"<id>\") to open its bytes in Python.]")}))

(defn- iteration-image-messages
  "The messages one prior iteration contributes AFTER its `<results>`: a
   `{:role \"user\"}` message of canonical `image_url` blocks for the images that
   fit this request's budget, then a note naming any that did not. Possibly
   empty; always a VECTOR, so callers splice rather than branch.

   Emitted as its OWN message right AFTER the iteration's `<results>` so an
   image never sits between an assistant `tool_use` and its answering
   `tool_result` (which would break tool-call adjacency on the OpenAI chat
   wire)."
  [{:keys [images dropped]}]
  (cond-> []
    (seq images)
    (conj {:role "user" :content (mapv attachment->image-block images)})

    (seq dropped)
    (conj (dropped-images-note dropped))))

(defn- iteration-description-messages
  "What one prior iteration contributes when the target CANNOT see: the images the
   budget kept, replaced by what a sighted model reported about each, then the usual
   note for the ones the budget pushed out. Possibly empty; always a VECTOR, so
   callers splice rather than branch.

   `descriptions` is the request-wide `{image description}` lookup built by
   `conversation-suffix` — a LOOKUP, not a describer, so no iteration can start a
   round trip of its own while the transcript is being rendered."
  [descriptions {:keys [images dropped]}]
  (let [described (into []
                        (keep (fn [image]
                                (when-let [description (get descriptions image)]
                                  (assoc description :label (attachment-recovery-label image)))))
                        images)]
    (cond-> []
      (seq described)
      (conj (vision-describe/descriptions-message described))

      (seq dropped)
      (conj (dropped-images-note dropped)))))

(defn replay-image-describer
  "Describer for replayed figures, or nil when the vision fallback is off or nothing
   in the fleet can see. Resolved per request (a provider switch mid-session takes
   effect immediately) but it costs only router arithmetic: the calls happen lazily,
   per image actually in play, and each image is described once, then recalled."
  [environment context preferred-provider]
  (let [router (:router environment)]
    (when (vision-describe/available? router)
      (fn [images]
        (vision-describe/describe-images router context images preferred-provider)))))

(defn recall-options
  "`options` for a render that RE-PRICES the trailer — each fold-search candidate, an
   overflow rescue, a fold estimate — with the describer swapped for a cache-only
   recall. What the request's own render described survives the fold, and no
   candidate starts a round trip of its own."
  [{:keys [describe-images] :as options}]
  (cond-> options
    describe-images
    (assoc :describe-images vision-describe/recall-descriptions)))

;; Every request renders the whole trailer again, and the fold search and the price
;; render it more times. A settled record renders the same messages each time.
(def ^:private rendered-group
  "The messages that `render` returns for `iter-rec` with the other inputs `k`, kept
   by record value and `k`. Use only for a render that reads nothing beside the record
   and `k`."
  (util/bounded-memoize (fn [_ _ render]
                          (render))
                        4096
                        (* 16 1024 1024)
                        (fn [[iter-rec] messages]
                          (+ 256
                             (* 2 (+ (util/string-chars iter-rec) (util/string-chars messages)))))
                        (fn [[iter-rec k]]
                          [iter-rec k])))

(defn- conversation-suffix-groups
  "Append-only conversation suffix for the current turn, kept as `[pos messages]`
   GROUPS so a caller can price ONE iteration: each prior iteration
   as an `[assistant-replay, <results> user message]` PAIR, in iteration
   order — the tool-call/tool-result shape (see the wire shape documented
   above). The assistant replay carries provider-native thinking payloads
   (signed Anthropic thinking / z.ai reasoning / Responses items) so the model
   keeps its reasoning session; the results message carries what running that
   iteration's code actually returned.

   A provider/model MISMATCH (mid-turn fallback, health-gate demotion making
   selected≠actual, model-name aliasing) must NOT blind the model: the old
   behaviour dropped the whole pair, so the model never saw its own tool
   results and re-issued the identical call every iteration. Now only the
   opaque THINKING is dropped (`strip-assistant-thinking`) — the tool_use +
   results still replay. When an entry has no assistant message at all
   (or nothing but thinking), its results degrade to a PLAIN TEXT user
   message (a tool_result with no answering tool_use is a wire error).

   Prior turns ride in the same trailer. Each turn's request and closing
   boundaries carry its user and answer messages, and its settled steps
   (`:preserved-thinking/replay? false`) replay their runtime calls and results
   without provider-native thinking. An exact prior-request prefix hides them
   one layer earlier, because that prefix already carries them.

   Compatible entries route through `preserved-thinking-replay-messages`
   so the oversized-chain telemetry stays.

   Produced IMAGES replay under a per-request budget (`replay-image-plan`):
   images are re-uploaded in full on every request, so an unbounded history
   eventually exceeds the provider's request limit and breaks every later
   turn. Newest wins; older ones are named instead of sent. A target with no
   vision takes the same plan through `:describe-images` instead: the figures
   become one sighted model's report, so a blind model still knows what it drew."
  ;; 2-arity: no side-channel at all, so a blind target gets no descriptions. Renders
  ;; that re-price a trailer pass `recall-options`: descriptions on record, no calls.
  ([trailer-iters target] (conversation-suffix-groups trailer-iters target nil))
  ([trailer-iters target {:keys [describe-images]}]
   (let [iters
         (vec (or trailer-iters []))

         compatible
         (into #{} (map first) (compatible-preserved-thinking-trailer-iters iters target))

         ;; Generated figures replay only to a vision-capable target; a
         ;; text-only model gets the fence's summary/ASCII already carried in
         ;; the results text, never image blocks it can't consume.
         vision?
         (target-supports-vision? target)

         ;; A blind target still gets the figures — as TEXT. The same newest-first plan
         ;; decides which ones are in play, then each rides as another model's report
         ;; instead of pixels this one cannot read.
         describer
         (when-not vision? describe-images)

         ;; ONE newest-first pass over the whole trailer, so the byte budget is
         ;; decided for the request as a whole rather than per iteration.
         image-plan
         (when (or vision? describer) (replay-image-plan iters))

         ;; ONE describe pass for the WHOLE trailer. The deadline and the burst cap
         ;; belong to the REQUEST: called per iteration, eight figures from eight
         ;; steps cost eight serial round trips and eight deadlines, all of it inside
         ;; request assembly with the user waiting.
         replay-descriptions
         (when describer
           (let [planned (into [] (mapcat :images) (vals image-plan))]
             (when (seq planned) (zipmap planned (or (describer planned) (repeat nil))))))

         group-of
         (fn [[pos iter-rec :as entry]]
           (let [;; Replaying a failed call's tool_use would resend its full source,
                 ;; including long failed patches, on every later request. Plain text
                 ;; keeps successful forms' source and output and a bounded preview
                 ;; of failed source, without signed thinking; no orphaned
                 ;; tool_result reaches the provider.
                 failed?
                 (some :error
                       (or (:forms-vec iter-rec)
                           (mapcat (fn [b]
                                     (or (seq (:forms b)) [b]))
                                   (:blocks iter-rec))))

                 results
                 (iteration-results-message (if failed?
                                              (-> iter-rec
                                                  (dissoc :tool-calls)
                                                  (assoc :echo-source? true))
                                              iter-rec))

                 ;; Image artifacts this iteration produced, as their OWN
                 ;; message(s) appended AFTER the results (keeps tool_use/tool_result
                 ;; adjacency intact). Empty for text targets, image-less iters, and
                 ;; iterations the budget pushed out (which contribute a note).
                 img
                 (cond vision? (iteration-image-messages (get image-plan pos))
                       describer (iteration-description-messages replay-descriptions
                                                                 (get image-plan pos))
                       :else nil)

                 +img
                 (fn [msgs]
                   (into (vec msgs) img))]

             (cond
               ;; Collapse wins over provenance: a `fold_session` that covered
               ;; this entry removes its whole assistant + tool_result pair, its
               ;; generated image, or its request and answer messages. The
               ;; figure's vision visibility TRACKS its iteration's textual
               ;; visibility (one invariant), so a folded step keeps only its
               ;; one-line gist (plain text) — real compaction, bytes and all.
               (:collapsed? iter-rec) (if results [results] [])
               ;; A turn boundary is the conversation itself: the user message
               ;; that opened a prior turn, or the answer that closed it.
               (:turn/boundary iter-rec) (vec (:turn/messages iter-rec))
               ;; A failed tool replays its message with a bounded preview of its
               ;; code; retain any successful output as text.
               failed? (if results (+img [results]) (vec img))
               ;; Same provider+model, valid signature → verbatim replay
               ;; with the full thinking chain.
               (contains? compatible pos)
               (+img (let [replay (first (preserved-thinking-replay-messages [entry]))]
                       (cond-> [replay]
                         results
                         (conj results))))
               ;; Mismatched provider/model or poisoned signature: replay
               ;; SANS thinking so the tool_use ids stay answerable, then
               ;; the results.
               :else (if-let [stripped (strip-assistant-thinking (:assistant-message iter-rec))]
                       (+img (cond-> [stripped]
                               results
                               (conj results)))
                       ;; No assistant message (errored before one landed) or
                       ;; nothing but thinking: no tool_use to answer — degrade
                       ;; the results to plain text.
                       (if-let [textual (iteration-results-message (-> iter-rec
                                                                       (dissoc :tool-calls)
                                                                       (assoc :echo-source? true)))]
                         (+img [textual])
                         [])))))]

     (mapv (fn [[pos iter-rec :as entry]]
             (let [render #(vec (concat (when-not (:collapsed? iter-rec)
                                          (when-let [message (council/input-message
                                                               (:council-input iter-rec)
                                                               (not (false?
                                                                      (:preserved-thinking/replay?
                                                                        iter-rec))))]
                                            [message]))
                                        (when-not (:collapsed? iter-rec)
                                          (user-input-messages (:user-input iter-rec) vision?))
                                        (group-of entry)))]
               [pos
                (if (and (map? iter-rec) (not (contains? image-plan pos)))
                  (rendered-group iter-rec [(contains? compatible pos) vision?] render)
                  (render))]))
           iters))))

(defn conversation-suffix
  "The append-only conversation suffix itself: `conversation-suffix-groups`
   concatenated in iteration order. Callers that need to know WHICH iteration a
   message came from (the fold estimator, which prices what one fold removes) take
   the groups; everyone building a request takes this."
  ([trailer-iters target] (conversation-suffix trailer-iters target nil))
  ([trailer-iters target opts]
   (into [] (mapcat second) (conversation-suffix-groups trailer-iters target opts))))

(defn- form-wire-text
  "The visible source, bounded stdout and error removed when this form is folded."
  [f]
  (when-not (:summary? f)
    (str (:code f)
         "\n" (form/clip-to-wire (elide-table-fences (:stdout f)) f)
         "\n" (when (:error f) (error->display (:error f))))))

(def ^:private MESSAGE_FRAME_TOKENS
  "What ONE iteration costs BESIDE its text, for the same fallback: the assistant
   message and the `tool_result` user message answering it — role envelopes, the
   `tool_use` id and name, the per-call result header, and the assistant PROSE that
   rides with the call. A fold removes that pair whole, so pricing text alone made a
   sweep of many small steps look nearly free. 250 is the conservative side of the
   ~277 the measured folds imply."
  250)

(def ^:private cached-fallback-tokens
  (util/bounded-memoize (fn [text]
                          (svar/count-tokens "unknown" text))
                        256
                        (* 4 1024 1024)
                        (fn [[text] _]
                          (+ 1024 (* 2 (count text))))))

(defn- estimated-iteration-tokens
  "Price the canonical bounded stdout before its model is resolved. Reuse text counts
   within 256 entries and a 4 MiB weight limit."
  ^long [wire-rec]
  (+ (long MESSAGE_FRAME_TOKENS)
     (long (cached-fallback-tokens (str (:thinking wire-rec)
                                        "\n"
                                        (str/join "\n"
                                                  (keep form-wire-text (:forms-vec wire-rec))))))))

(defn- measured-iteration-tokens
  "Price exactly the rendered messages attributed to each iteration, including envelopes and images."
  [model groups]
  (into {}
        (map (fn [[pos msgs]] [pos (messages-wire-tokens model msgs)]))
        groups))

(defn- estimated-boundary-tokens
  "Tokenizer-backed fallback for a turn boundary before its model is resolved."
  ^long [rec]
  (long (svar/count-tokens "unknown"
                           (str/join "\n" (map (comp str :content) (:turn/messages rec))))))

(defn stamp-iter-universe!
  "Record the raw iteration universe while pricing only `wire-iters` — the current
   provider-visible projection. A resolved model tokenizes each entry's rendered
   messages; without one, weights degrade to tokenizer estimates. A prior turn's
   request and closing messages price as its `engine_turn_weights` entry, so a
   whole-turn fold knows what it removes beyond the turn's steps."
  ([ctx-atom trailer-iters] (stamp-iter-universe! ctx-atom trailer-iters nil nil))
  ([ctx-atom trailer-iters wire-iters] (stamp-iter-universe! ctx-atom trailer-iters wire-iters nil))
  ([ctx-atom trailer-iters wire-iters pricing]
   (when ctx-atom
     (let [scopes
           (mapv (comp iteration-record-scope second) trailer-iters)

           uni
           (into [] (comp (keep identity) (distinct)) scopes)

           visible
           (or wire-iters trailer-iters)

           model
           (when (util/non-blank-string? (:model pricing)) (:model pricing))

           measured
           (when model
              (measured-iteration-tokens
                model
                (or (:groups pricing)
                    (perf/timed :context/iter-universe-render
                                (conversation-suffix-groups visible (:replay-target pricing))))))

           ;; What a fold of this entry REMOVES from the wire. An already-collapsed
           ;; record has nothing left to remove — the render would still price its gist
           ;; line — so it prices ZERO rather than recharging what an earlier fold freed.
           weigh
           (fn [pos wire-rec estimate]
             (cond (:collapsed? wire-rec) 0
                   measured (long (get measured pos 0))
                   :else (long (estimate wire-rec))))

           [weights turn-weights]
           (reduce (fn [[weights turn-weights] [sc [_ raw-rec] [pos wire-rec]]]
                     (let [turn (when (and (:turn/boundary raw-rec) (not (:turn/current? raw-rec)))
                                  (:turn/position raw-rec))]
                       (cond sc [(assoc! weights
                                         sc
                                         (+ (long (get weights sc 0))
                                            (long (weigh pos wire-rec estimated-iteration-tokens))))
                                 turn-weights]
                             turn [weights
                                   (assoc! turn-weights
                                           turn
                                           (+ (long (get turn-weights turn 0))
                                              (long
                                                (weigh pos wire-rec estimated-boundary-tokens))))]
                             :else [weights turn-weights])))
                   [(transient {}) (transient {})]
                   (map vector scopes trailer-iters visible))]

       (swap! ctx-atom assoc
         "engine_iter_universe" uni
         "engine_iter_weights" (persistent! weights)
         "engine_turn_weights" (persistent! turn-weights))))))

;; ── The model-facing surface: ONE tool ───────────────────────────────────────
;; `py3` is the only call the provider ever sees. Every capability is
;; a plain Python name bound into CPython inside it, so confinement, rendering and
;; docs have exactly one home and the model never routes between surfaces.
;; Replying with plain text and NO tool call ends the turn.

(defn model-facing-tools
  "The ONE provider-visible tool. `py3` IS the model-facing surface:
   every other capability is already a bare Python name inside that sandbox, so a
   second JSON schema advertises a door the model can open anyway — and charges
   for it on every request. Discovery of the rest is pulled, not pushed:
   `apropos(pattern)` filters names and `doc(name)` retrieves, both from inside a block.

   The raw-result contract is folded into the description here, so the one tool
   cannot reach a provider without saying what it hands back. Nothing is
   advertised `strict`: a per-wire grammar opt-in has no place on a surface that
   must reach every provider."
  ([] (model-facing-tools nil))
  ([environment]
   (let [{:keys [description result] :as tool} (runtime/session-provider-tool environment)]
     [(cond-> (dissoc tool :result :source-param)
        result (assoc :description (str description "\n\nRaw result: " result)))])))

(def ^:private tool-protocol-leak-re
  "A LONE closing tool-call tag. `invoke`/`parameter` are the provider's own
   tool-call encoding, never data, and a mangled close tag (`</antmlutparameter>`
   instead of the real one) makes the API hand the tag itself over as the
   parameter's VALUE. The tag name is matched loosely on both sides so the
   mangling — the whole reason this arrives at all — is still recognized."
  #"\s*</[A-Za-z0-9_:.-]*(?:invoke|parameter|function_calls|function_results)>\s*")

(defn- tool-protocol-leak?
  "True when `v` is a string that is NOTHING BUT a tool-call closing tag, so it
   is transport wreckage rather than an argument. A value that merely MENTIONS
   the tag (a grep query, a paragraph about the protocol) is left alone."
  [v]
  (and (string? v) (some? (re-matches tool-protocol-leak-re v))))

(defn- report-tool-protocol-leak!
  "Record the wreckage `normalize-tool-input` is about to drop; always nil.

   Dropping it is the right repair, but the drop is also what ERASES the fault:
   the second instance of it was found solely because the mangled tag had been
   persisted in `session_turn_iteration.tool_calls`. Nothing corrupt reaches
   engine data any more, so this warning is the only trace left of a provider
   that mangled its own tool-call encoding."
  [id data]
  (tel/log! {:level :warn :id id :data data} "Dropped provider tool-call transport wreckage")
  nil)

(defn- normalize-tool-input
  "MODEL-DRIFT + EXTENSION-EDN adapter for ONE tool call's arguments.

   NOT a svar workaround: svar decodes tool arguments strings-only at the wire
   edge — it parses a provider body with the tool-argument subtrees left
   UNINTERNED (`RAW_TOOL_ARG_KEYS` / `keywordize-response`) — so nothing that
   arrives from a provider is ever a keyword. What this pass owns is the three
   things svar rightly refuses to touch:

     1. MODEL DRIFT — a model that literally writes `\":path\"` as a JSON key.
        `util/normalize-argument-key` strips that leading colon so positional
        extraction still finds the key and the call just works.
     2. EXTENSION-AUTHORED EDN — `:call` shapes are Clojure data written by
        humans, so they legitimately carry keywords.
     3. TRANSPORT WRECKAGE — the model's tool-call close tag arrives mangled
        and the provider hands the TAG over as an argument value
        (`apropos(\"</antmlutparameter>\\n\")`, `grep` with `\"\\n</invoke>\\n\"`
        under an entity-escaped key). Such an entry is DROPPED
        (`tool-protocol-leak?`), which is what the model meant: an optional
        argument disappears and `apropos()` runs, a required one is missing and
        the tool says so, instead of the call silently answering a question
        nobody asked. The same wreckage can miss the object shape entirely:
        svar's decode is strict and FAITHFUL, so an `arguments` payload that
        parsed to a JSON string/array/number comes back as a String, a vector,
        a number. Engine data is a string-keyed MAP, so a non-map lands as `{}`
        rather than travelling on to call synthesis, receipts and persistence.

   DEEP: keys are normalized at EVERY depth, not just the top level. Tools like
   `patch` carries NESTED dicts (`edits [{\":from\" …}]`); a shallow pass
   left the drift colon on those nested keys, so the synthesized Python call
   leaked `patch(\"f.clj\", [{\":from\": …}])`.

   VALUES TOO, at every depth: a keyword/symbol VALUE (`{\"op\" :delete}` out of
   extension EDN) is stringified HERE — `:delete` -> `\"delete\"`, `:a/b` ->
   `\"a/b\"` — because the sandbox boundary refuses a keyword value and
   throws `boundary-violation!`, which killed the whole tool call instead of
   running it. Everything else (edit `code` text, paths, numbers, booleans)
   passes through verbatim."
  [input]
  (letfn [(nk [k] (util/normalize-argument-key (if (keyword? k) (subs (str k) 1) (str k))))
          (nv [x] (if (keyword? x) (subs (str x) 1) (str x)))
          (walk [x]
            (cond (map? x) (into {}
                                 (keep (fn [[k v]]
                                         (if (tool-protocol-leak? v)
                                           (report-tool-protocol-leak! ::tool-protocol-leak
                                                                       {:argument (str k) :value v})
                                           [(nk k) (walk v)])))
                                 x)
                  (or (vector? x) (seq? x) (set? x)) (mapv walk x)
                  (or (keyword? x) (symbol? x)) (nv x)
                  :else x))]
    (let [normalized (walk (or input {}))]
      (if (map? normalized)
        normalized
        (do (report-tool-protocol-leak! ::tool-input-not-an-object
                                        {:type (str (type normalized)) :value (wire/json-str normalized)})
            {})))))

(defn normalize-tool-calls
  "THE DOOR: every tool call svar returns enters the engine HERE.

   svar hands model-authored arguments over strings-only — its response parse
   leaves tool-argument subtrees UNINTERNED, so a provider can no longer deliver
   `:path` — which makes this pass exactly one thing: the single place MODEL
   DRIFT is repaired (a literal `\":path\"` key, a stray keyword value out of an
   extension's EDN), at the point where `ask-code!`'s result becomes engine
   data.

   Vis is strings-only end to end — the sandbox, the synthesized Python,
   persistence and the wire all speak snake_case strings — so the whole
   tool-call vector is normalized ONCE. Everything downstream — call synthesis,
   replay elision, receipts and iteration records — reads plain
   string keys and must NOT re-check a keyword variant.

   A repeated call id is a provider defect: report it and pass every call
   through. Nothing here merges or drops calls."
  [tool-calls]
  (let [calls
        (vec tool-calls)

        repeated
        (->> calls
             (keep :id)
             frequencies
             (keep (fn [[id n]]
                     (when (> (long n) 1) id)))
             vec)]

    (when (seq repeated)
      (tel/log! {:level :warn :id ::duplicate-tool-call-ids :data {:ids repeated}}
                "Provider repeated tool-call ids in one response; every call still runs"))
    (mapv #(update % :input normalize-tool-input) calls)))

(defn- session-context-message?
  "True for a message that carries the rendered `session = {…}` block. That block
   names this session and workspace, so no other session can reuse a prefix through it."
  [message]
  (let [content (:content message)]
    (ctx-renderer/session-context-text? (cond (string? content) content
                                              (and (sequential? content) (map? (first content)))
                                              (:text (first content))))))

(defn- cache-breakpoint-indexes
  "Message indexes that [[apply-cache-breakpoints]] marks. Svar owns the placement;
   Vis only names its session-scoped system message."
  [messages]
  (svar/prompt-cache-breakpoint-indexes messages {:session-scoped? session-context-message?}))

(defn- apply-cache-breakpoints
  "Place Svar's rolling prompt-cache breakpoints on `messages` for `provider`. The
   system message with the session context is never the shared system anchor."
  [messages provider]
  (svar/place-prompt-cache-breakpoints messages
                                       provider
                                       {:session-scoped? session-context-message?}))

(defn model-accounting-routing
  "Inspect this resolved route, even when inference is allowed to fall back elsewhere."
  [routing {:keys [provider name model]}]
  (cond-> (or routing {})
    (and provider (or name model))
    (assoc :provider
      provider :model
      (or name model))))

(defn resolved-prompt-cache-context
  "Ask Svar for the opaque fixed-prefix/cache-namespace identity of one pinned route."
  [environment resolved-model routing extra-body]
  (svar/prompt-cache-context (:router environment)
                             (cond-> {:routing (model-accounting-routing routing resolved-model)
                                      ;; There is exactly ONE model-facing tool. Sandbox capabilities alter
                                      ;; this Python schema, so they alter the context id rather than being
                                      ;; mistaken for an append-only provider prefix.
                                      :tools (model-facing-tools environment)
                                      :tool-choice :auto
                                      :prompt-cache-policy (svar/prompt-cache-placement
                                                             (:provider resolved-model))}
                               (:session-id environment)
                               (assoc :cache-key (agents/prompt-cache-key environment))

                               extra-body
                               (assoc :extra-body extra-body))))

(defn prose-beyond-code
  "The assistant `prose` (a model `:content` string streamed ALONGSIDE a tool
   call) is worth showing ONLY when it carries commentary BEYOND the code it's
   about to run. Models frequently restate the exact `py3` code in their
   message — as a ```fenced``` block or verbatim — which then renders as a dim
   DUPLICATE of the real code block. So strip any fenced code from the prose and
   compare what's left (and the whole prose, de-whitespaced) against the
   concatenated tool-call code; return the prose when it still says something,
   else nil. `tool-calls` are the model's `py3` calls; their `:input` carries
   `code`."
  [prose tool-calls]
  (when-let [p (some-> prose
                       str
                       str/trim
                       not-empty)]
    (let [code (->> tool-calls
                    (map (fn [tc]
                           (get (:input tc) "code" "")))
                    (str/join "\n"))
          squash #(str/replace (str %) #"\s+" "")
          fenced-stripped (-> p
                              (str/replace #"(?s)```.*?```" "")
                              str/trim)]

      (when-not (or (str/blank? fenced-stripped)  ;; prose was ONLY fenced code
                    (= (squash p) (squash code))) ;; prose IS the code verbatim
        p))))

(defn- provider-call-reason
  "WHY this provider request exists. The FIRST call of a turn answers the human's
   own submit; every later one is the agent loop continuing by itself on the tool
   results it just produced. A retry is never a `:provider-call` — it carries its
   own `:provider-retry-reset` marker — so those are the only two reasons."
  [^long iteration-position]
  (if (<= iteration-position 1) :user-submit :tool-result))

(defn provider-call-chunk
  "The lifecycle marker that opens ONE provider call.

   It names the provider and the model the request is dispatched to: when the
   stream then goes silent, that marker is the only thing the gateway watchdog
   has left to attribute the stall to, and a failure card that cannot say WHICH
   provider went quiet tells the human nothing.

   It also names WHY the request is being made (`:reason`): a tool-result
   continuation that the loop decided on its own must not look like the human
   pressing enter again."
  ([iteration-position resolved-model started-at-ms]
   (provider-call-chunk iteration-position resolved-model started-at-ms nil))
  ([iteration-position resolved-model started-at-ms watchdog-timeouts]
   (merge {:phase :provider-call
           :iteration iteration-position
           :reason (provider-call-reason iteration-position)
           :started-at-ms started-at-ms
           :provider (some-> (:provider resolved-model)
                             name)
           :model (some-> (:name resolved-model)
                          str)}
          (into {} (remove (comp nil? val)) watchdog-timeouts))))

(defn close-llm-session!
  "Close and forget an environment-owned stateful provider session."
  [session-atom]
  (when-let [session (:session @session-atom)]
    (try (svar/close-session! session)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::llm-session-close-failed
                      :data {:error (ex-message t)}
                      :msg "Could not close the stateful provider session"}))))
  (reset! session-atom nil))

(defn- prompt-cache-window-ms
  "How long `provider`'s prefix is assumed to outlive the request that wrote it: the
   TTL of the tier that Svar's prompt-cache policy asks THAT provider for."
  ^long [provider]
  (long (:ttl-ms (svar/provider-prompt-cache provider))))

(defn- valid-prompt-cache-context?
  "True for Svar's persisted opaque cache-context contract."
  [context]
  (and (map? context)
       (util/non-blank-string? (:id context))
       (integer? (:fixed-prefix-weight context))
       (<= 0 (long (:fixed-prefix-weight context)))))

(defn same-prompt-cache-context?
  [left right]
  (and (valid-prompt-cache-context? left)
       (valid-prompt-cache-context? right)
       (= (:id left) (:id right))
       (= (:fixed-prefix-weight left) (:fixed-prefix-weight right))))

(defn- shared-cache-breakpoint-prefix-count
  "Message count through the last prior breakpoint contained in `shared-count`."
  [indexes shared-count]
  (last (keep (fn [i]
                (when (< (long i) (long shared-count)) (inc (long i))))
              indexes)))

(def ^:private PROMPT_CACHE_ROUTE_LIMIT 8)

(def ^:private PROMPT_CACHE_MESSAGE_LIMIT 4096)

(def ^:private message-fingerprint
  ;; Each estimate renders the whole conversation as new but equal messages, so weak
  ;; identity hints miss. A value lookup walks a message once and allocates nothing.
  (util/bounded-memoize (fn [message]
                          (let [rendered (util/canonical-json (prompt/cache-neutral message))]
                            [(util/sha256-hex rendered) (count rendered)]))
                        8192
                        (* 32 1024 1024)
                        (fn [[message] _]
                          (+ 256 (* 2 (util/string-chars message))))))

(defn message-cache-data
  "Fingerprint messages without retaining their payloads. Weak identity hints avoid
   serializing unchanged live messages again; collection only costs a rehash.
   Prompt-cache marks do not change a fingerprint. Reuse up to 8192 equal messages."
  [prior messages]
  (let [{:keys [fingerprints weights message-refs]} prior]
    (loop [left (seq messages)
           i 0
           hashes (transient [])
           sizes (transient [])
           refs (transient [])]
      (if left
        (let [message (first left)
              reference (get message-refs i)]
          (if (and reference (identical? message (.get ^java.lang.ref.WeakReference reference)))
            (recur (next left) (inc i)
                   (conj! hashes (nth fingerprints i))
                   (conj! sizes (nth weights i))
                   (conj! refs reference))
            (let [[hash size] (message-fingerprint message)]
              (recur (next left) (inc i)
                     (conj! hashes hash)
                     (conj! sizes size)
                     (conj! refs (java.lang.ref.WeakReference. message))))))
        {:fingerprints (persistent! hashes)
         :weights (persistent! sizes)
         :message-refs (persistent! refs)}))))

(defn same-message-prefix?
  "True when `messages` start with the messages that `prior` fingerprinted.
   Stop at the first different message."
  [prior messages]
  (let [messages
        (vec messages)

        fingerprints
        (:fingerprints prior)

        n
        (count fingerprints)]

    (and (<= n (count messages))
         (loop [i 0]
           (or (= i n)
               (let [message (nth messages i)
                     reference (get (:message-refs prior) i)]

                 (and (or (and reference
                               (identical? message (.get ^java.lang.ref.WeakReference reference)))
                          (= (nth fingerprints i) (first (message-fingerprint message))))
                      (recur (inc i)))))))))

(defn compact-prompt-cache-entry
  "Restore telemetry from a disk checkpoint without retaining request or answer text."
  [entry]
  (cond-> (select-keys entry [:input-tokens :at-ms :prompt-cache-context])
    (<= (count (:messages entry)) (long PROMPT_CACHE_MESSAGE_LIMIT))
    (merge (message-cache-data nil (:messages entry))
           {:breakpoints (cache-breakpoint-indexes (:messages entry))})))

(defn- bounded-prompt-cache-routes
  "Bound compact samples while retaining stale denominators for expiry telemetry."
  [routes]
  (into {} (take-last (long PROMPT_CACHE_ROUTE_LIMIT) (sort-by (comp :at-ms val) routes))))

(defn- common-prefix-count
  "How many leading messages two request vectors still share."
  ^long [left right]
  (let [n (min (count left) (count right))]
    (loop [i 0]
      (if (and (< i n) (= (nth left i) (nth right i))) (recur (inc i)) i))))

(defn note-prompt-cache-request!
  "Replace one route's request baseline and answer `{:reusable-tokens n
   :continuity kw :reuse-kind :exact|:estimated|nil}`.

   Exact append-only requests use the prior provider-counted input. Rewrites use a
   serialized-size estimate in provider cache order: Svar's fixed Python tool/preamble,
   then Vis messages, but only through the last breakpoint the shared prefix reached.
   Bytes after that anchor were never independently cacheable. A provider cache-read is
   hard evidence and floors an estimate; the current input always caps it.

   A changed Svar context id means tools, account namespace, adapter preamble, route
   or cache policy changed. Its baseline rotates under `:cache-context-changed` and
   cannot authorize replay of the old large request."
  [history-atom provider model prompt-cache-context messages input-tokens cache-read-tokens
   request-start-ms]
  (when (and history-atom provider model)
    (let [route
          [provider (str model)]

          messages
          (vec messages)

          input
          (long (or input-tokens 0))

          cached
          (long (or cache-read-tokens 0))

          at-ms
          (long request-start-ms)

          sample
          (volatile! nil)]

      (swap! history-atom
        (fn [routes]
          (let [prior
                (get routes route)

                prior-input
                (long (or (:input-tokens prior) 0))

                prior-messages
                (:fingerprints prior)

                prior-weights
                (:weights prior)

                same-context?
                (same-prompt-cache-context? (:prompt-cache-context prior) prompt-cache-context)

                data
                (message-cache-data (when same-context? prior) messages)

                prefix
                (if same-context? (common-prefix-count prior-messages (:fingerprints data)) 0)

                exact?
                (and same-context? (pos? prefix) (= prefix (count prior-messages)))

                estimated
                (if (or exact? (zero? prior-input) (zero? prefix))
                  0
                  (if-let [prefix-count (shared-cache-breakpoint-prefix-count (:breakpoints prior) prefix)]
                    (let [fixed (double (long (:fixed-prefix-weight prompt-cache-context)))
                          total (+ fixed (double (reduce + 0 prior-weights)))
                          shared (+ fixed (double (reduce + 0 (subvec prior-weights 0 prefix-count))))]
                      (if (pos? total) (long (Math/floor (* prior-input (/ shared total)))) 0))
                    0))

                measured-floor
                (min input cached)

                reusable
                ;; A long: `pos?` on a boxed cond result is boxed math the lint gate names.
                (long (cond (nil? prior) 0
                            exact? (min input prior-input)
                            :else (min input (max measured-floor estimated))))

                age-ms
                (- at-ms (long (or (:at-ms prior) at-ms)))

                expired?
                (and exact?
                     (pos? reusable)
                     (zero? cached)
                     (> age-ms (prompt-cache-window-ms provider)))

                continuity
                (cond (nil? prior) :initial
                      (not same-context?) :cache-context-changed
                      expired? :expired
                      exact? :append-only
                      :else :rewrite)

                reuse-kind
                (when (pos? reusable) (if exact? :exact :estimated))]

            (vreset! sample
                     {:reusable-tokens reusable :continuity continuity :reuse-kind reuse-kind})
            (bounded-prompt-cache-routes
              (assoc routes
                route (cond-> {:input-tokens input
                               :at-ms at-ms
                               :prompt-cache-context prompt-cache-context}
                        (<= (count messages) (long PROMPT_CACHE_MESSAGE_LIMIT))
                        (merge data {:breakpoints (cache-breakpoint-indexes messages)})))))))
      @sample)))

(defn current-session-summaries
  "Immutable fold-ledger value used to decide whether a provider prefix is still semantic."
  [environment]
  (some-> (:ctx-atom environment)
          deref
          (get "session_summaries")))

(defn- prompt-cache-entry-fresh?
  "True while ENTRY's last request is inside PROVIDER's conservative cache window."
  [provider entry]
  (when (integer? (:at-ms entry))
    (let [age-ms (- (long (util/now-ms)) (long (:at-ms entry)))]
      (<= 0 age-ms (prompt-cache-window-ms provider)))))

(defn- completed-turn-tail
  "The saved suffix, or the one assistant message of a normal answer checkpoint."
  [completed]
  (if (contains? completed :canonical-tail)
    (let [tail (:canonical-tail completed)]
      (when (and (vector? tail) (every? map? tail)) tail))
    (when (map? (:assistant-message completed)) [(:assistant-message completed)])))

(defn- prompt-cache-state-shape?
  "True when a persisted checkpoint has every field of the exact-prefix contract."
  [{:keys [route entry standing-ctx]}]
  (let [[provider model]
        (when (vector? route) route)

        messages
        (:messages entry)

        completed
        (:completed-turn entry)]

    (and (vector? route)
         (= 2 (count route))
         (some? provider)
         (string? model)
         (map? entry)
         (valid-prompt-cache-context? (:prompt-cache-context entry))
         (vector? messages)
         (seq messages)
         (every? map? messages)
         (vector? (:weights entry))
         (= (count messages) (count (:weights entry)))
         (integer? (:input-tokens entry))
         (map? completed)
         (integer? (:turn-position completed))
         (integer? (:stable-message-count completed))
         (some? (completed-turn-tail completed))
         (map? standing-ctx)
         (string? (:block standing-ctx))
         (map? (:baseline standing-ctx)))))

(defn- valid-prompt-cache-state?
  "Validate the single exact-prefix checkpoint accepted from persistence."
  [{:keys [route entry] :as state}]
  (and (prompt-cache-state-shape? state)
       (prompt-cache-entry-fresh? (first route) entry)))

(defn log-prompt-cache-checkpoint-miss!
  "Log why a later turn has no checkpoint to resume: absent, expired or invalid."
  [db-info session-state-id turn-position]
  (when (and db-info session-state-id (integer? turn-position) (< 1 (long turn-position)))
    (let [state (try (persistance/db-get-session-prompt-cache-state db-info session-state-id)
                     (catch Throwable _ nil))
          {:keys [route entry]} state
          reason (cond (nil? state) :absent
                       (not (prompt-cache-state-shape? state)) :invalid
                       :else :expired)]
      (tel/log! {:level :info
                 :id ::prompt-cache-resume-miss
                 :data {:failed [reason]
                        :route (when (vector? route) [(first route) (str (second route))])
                        :turn turn-position
                        :age-ms (when (integer? (:at-ms entry)) (- (util/now-ms) (long (:at-ms entry))))
                        :window-ms (when (and (= :expired reason) (first route))
                                     (prompt-cache-window-ms (first route)))}
                 :msg "No checkpoint to resume: the turn starts from the canonical conversation"}))))

(defn load-prompt-cache-state
  "Load one fresh exact-prefix checkpoint; malformed or stale state is a safe miss."
  [db-info session-state-id]
  (when (and db-info session-state-id)
    (try (let [state (persistance/db-get-session-prompt-cache-state db-info session-state-id)]
           (when (valid-prompt-cache-state? state) state))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::prompt-cache-state-load-failed
                      :data {:session-state-id (str session-state-id) :error (ex-message t)}
                      :msg "could not restore the provider prefix checkpoint"})
           nil))))

(defn- completed-prompt-cache-entry
  "Build an exact checkpoint after the terminal outcome is accepted. `ending`
   is the accepted assistant message, or the remaining canonical messages."
  [entry messages turn-position summaries stable-message-count ending]
  (let [canonical? (vector? ending)]
    (when (and entry (seq messages) (integer? turn-position) (integer? stable-message-count)
               (or (map? ending)
                   ;; The live cache sample must still describe the saved request.
                   (and canonical?
                        (= (count messages) (count (:fingerprints entry)))
                        (same-message-prefix? entry messages))))
      (assoc (select-keys entry [:weights :input-tokens :at-ms :prompt-cache-context])
        :messages (vec messages)
        :weights (if (= (count messages) (count (:weights entry)))
                   (:weights entry)
                   (mapv #(count (util/canonical-json %)) messages))
        :completed-turn (assoc {:turn-position (long turn-position)
                                :summaries summaries
                                :stable-message-count (long stable-message-count)}
                               (if canonical? :canonical-tail :assistant-message)
                               ending)))))

(defn persist-prompt-cache-state!
  "Best-effort overwrite of the one restart-safe exact-prefix checkpoint."
  [environment provider model completion]
  (when (and (:db-info environment)
             (:session/state-id environment)
             (:prompt-cache-history-atom environment)
             provider
             (some? model))
    (let [route
          [provider (str model)]

          entry
          (completed-prompt-cache-entry (get @(:prompt-cache-history-atom environment) route)
                                         (:messages completion)
                                         (:turn-position completion)
                                         (:summaries completion)
                                         (:stable-message-count completion)
                                         (or (:canonical-tail completion) (:assistant-message completion)))

          standing-ctx
          (or (:standing-ctx completion) (some-> (:standing-ctx-atom environment) deref))]

      (when (and (:completed-turn entry) (map? standing-ctx))
        (try (persistance/db-set-session-prompt-cache-state!
               (:db-info environment)
               (:session/state-id environment)
               {:route route :entry entry :standing-ctx standing-ctx})
             (catch Throwable t
               (tel/log! {:level :warn
                          :id ::prompt-cache-state-store-failed
                          :data {:session-state-id (str (:session/state-id environment))
                                 :error (ex-message t)}
                          :msg "could not store the provider prefix checkpoint"})))))))

(defn interrupted-prompt-cache-completion
  "Extend a confirmed request with its remaining settled steps and canonical ending."
  [environment turn-id {:keys [replay-target iteration-position summaries turn-position]
                        :as request}]
  (when (and request (= summaries (current-session-summaries environment)))
    (try
      (let [sid (:session-id environment)
            id (str turn-id)
            entries (settled-turn-trailer
                      environment
                      (fn [db]
                        (filter #(<= (long (:position %)) (long turn-position))
                                (persistance/db-list-session-turns-meta db sid)))
                      summaries
                      (fn [[_ rec]]
                        (and (= id (str (or (:turn/id rec) (::turn-id rec))))
                             (or (= :closing (:turn/boundary rec))
                                 (when-let [position (:iteration-position rec)]
                                   (<= (long iteration-position) (long position)))))))
            trailer (mapv (fn [[pos rec :as entry]]
                            ;; The confirmed request already delivered these messages.
                            (if (= iteration-position (:iteration-position rec))
                              [pos (dissoc rec :user-input :council-input)]
                              entry))
                          entries)]
        (when (and (some #(= :closing (:turn/boundary (second %))) trailer)
                   ;; Do not give a new description job to a terminal or drop a figure.
                   (not-any? (comp seq :attachments second) trailer))
          (assoc request :canonical-tail (conversation-suffix trailer replay-target))))
      (catch Throwable t
        (tel/log! {:level :warn :id ::prompt-cache-tail-failed
                   :data {:session-turn-id (str turn-id) :error (ex-message t)}
                   :msg "Could not add the settled turn to the provider prefix checkpoint"})
        nil))))

(defn resumable-prompt-message-base
  "Return an exact cross-turn provider prefix, or nil when any safety key changed.

   A hit preserves the complete final request byte-for-byte, then appends the
   settled turn ending and this turn's user message. Same route, adjacent
   turn, fresh cache residency, unchanged fold ledger, and an identical stable
   system prefix are all required; the canonical conversation owns every miss."
  [state provider model prompt-cache-context turn-position summaries stable-messages turn-messages]
  (when (and state provider (some? model) (integer? turn-position))
    (let [entry
          (when (= [provider (str model)] (:route state)) (:entry state))

          completed
          (:completed-turn entry)

          request
          (vec (:messages entry))

          stable
          (vec stable-messages)

          stable-count
          (count stable)

          ;; Each safety key on its own, so a miss names the keys that failed.
          checks
          (when completed
            [[:context (same-prompt-cache-context? (:prompt-cache-context entry) prompt-cache-context)]
             [:fresh (prompt-cache-entry-fresh? provider entry)]
             [:stable (boolean (seq stable))]
             [:turn (= (long turn-position) (inc (long (:turn-position completed))))]
             [:summaries (= summaries (:summaries completed))]
             [:stable-count (= stable-count (:stable-message-count completed))]
             [:assistant (some? (completed-turn-tail completed))]
             [:stable-prefix (and (<= stable-count (count request))
                                  (= stable (subvec request 0 stable-count)))]])

          failed
          (if completed
            (into [] (comp (remove second) (map first)) checks)
            [(if entry :not-completed :route)])]

      (if (empty? failed)
        ;; The stable maps of this turn replace their equal copies in the old request. The
        ;; bytes are the same. The metadata is of this turn: a handoff to a child reads it.
        {:messages (-> stable
                       (into (subvec request stable-count))
                       (into (completed-turn-tail completed))
                       (into turn-messages))
         :summaries summaries
         :resumed? true}
        (do
          (tel/log! {:level :info
                     :id ::prompt-cache-resume-miss
                     :data {:failed failed
                            :route [provider (str model)]
                            :turn turn-position
                            :completed-turn (:turn-position completed)
                            :age-ms (some->> (:at-ms entry) (- (util/now-ms)))
                            :context-id-same? (= (:id (:prompt-cache-context entry)) (:id prompt-cache-context))
                            :stable-diff-index (first (keep-indexed (fn [i m] (when (not= m (get request i)) i))
                                                                    stable))}
                     :msg "The previous request is not a provider prefix: the turn starts from the canonical conversation"})
          nil)))))

(defn fork-prompt-cache-state
  "The checkpoint of a fork through turn TURN-POSITION, or nil.

   The source's last request holds each earlier turn as it was sent, with its
   answer before the next turn opens. A fork through an earlier turn keeps that
   request up to its last answer, so the fork's next request reuses the cached
   prefix. The context baseline of that turn is unknown, so it starts empty."
  [state turn-position]
  (let [{:keys [messages weights input-tokens completed-turn]}
        (:entry state)

        last-turn
        (:turn-position completed-turn)]

    (when (and (integer? turn-position) (integer? last-turn))
      (cond (= turn-position last-turn) state
            (< 0 turn-position last-turn)
            (let [messages
                  (vec messages)

                  opening
                  (first (keep-indexed (fn [i m]
                                         (when (prompt/opens-turn? m (inc turn-position)) i))
                                       messages))

                  kept
                  (some-> opening
                          dec)

                  answer
                  (when (and kept (<= 0 kept)) (nth messages kept))

                  weights
                  (vec weights)]

              (when (and (= "assistant" (:role answer))
                         (integer? (:stable-message-count completed-turn))
                         (<= (:stable-message-count completed-turn) kept)
                         (= (count weights) (count messages)))
                (let [kept-weights
                      (subvec weights 0 kept)

                      total
                      (double (reduce + 0 weights))]

                  (-> state
                      (assoc-in [:entry :messages] (subvec messages 0 kept))
                      (assoc-in [:entry :weights] kept-weights)
                      (assoc-in [:entry :input-tokens]
                                (if (pos? total)
                                  (Math/round (/ (* (double input-tokens)
                                                    (double (reduce + 0 kept-weights)))
                                                 total))
                                  input-tokens))
                      (update-in [:entry :completed-turn]
                                 assoc
                                 :turn-position (long turn-position)
                                 :assistant-message answer)
                      (update-in [:entry :completed-turn] dissoc :canonical-tail)
                      (assoc-in [:standing-ctx :baseline] {})))))))))

(defn- prompt-message-base
  "Project a fold-ledger change using the same canonical base as the next request."
  [base summaries canonical-messages-fn]
  (if (= summaries (:summaries base))
    base
    {:messages (vec (canonical-messages-fn)) :summaries summaries :resumed? false}))

(defn prompt-message-base!
  "Keep BASE while its fold ledger is unchanged; otherwise canonicalize exactly once."
  [base-atom summaries canonical-messages-fn]
  (reset! base-atom (prompt-message-base @base-atom summaries canonical-messages-fn)))

(defn conversation-trailer-for-base
  "Hide what an exact carried request prefix already holds: every prior turn's
   request, steps and answer, and the current turn's own request. The steps of a
   parked turn that an earlier process ran stay, because no carried prefix holds them."
  [trailer-iters resumed?]
  (if resumed?
    (filterv (fn [[_ iter-rec]]
               (or (:turn/resumed? iter-rec)
                   (not (or (false? (:preserved-thinking/replay? iter-rec))
                            (:turn/boundary iter-rec)))))
      (or trailer-iters []))
    (vec (or trailer-iters []))))

(defn conversation-messages
  "Combine the selected base and folded trailer exactly as sent to the provider."
  [base trailer-iters replay-target options]
  (into (vec (:messages base))
        (conversation-suffix (conversation-trailer-for-base trailer-iters (:resumed? base))
                             replay-target
                             options)))

(defn priced-conversation
  "Stamp fold weights and build the provider request. Share groups when both use the same history and images."
  [ctx-atom raw-trailer trailer base target options]
  (let [visible (perf/timed :context/trailer-for-base
                            (conversation-trailer-for-base trailer (:resumed? base)))
        model (:model target)
        ;; A blind target can receive descriptions that offline prices do not see.
        share? (and ctx-atom
                    (util/non-blank-string? model)
                    (identical? visible trailer)
                    (or (not (:describe-images options))
                        (not-any? (fn [[_ rec]]
                                    (or (seq (:attachments rec)) (seq (:reinspect-attachments rec))))
                                  visible)))
        groups (perf/timed :context/iter-universe
                           (let [groups (when share?
                                          (perf/timed :context/iter-universe-render
                                                      (conversation-suffix-groups visible target)))]
                             (stamp-iter-universe! ctx-atom raw-trailer trailer
                                                   {:model model :replay-target target :groups groups})
                             groups))]
    {:trailer visible
     :messages (perf/timed :context/conversation
                           (into (vec (:messages base))
                                 (mapcat second)
                                 (or groups (conversation-suffix-groups visible target options))))}))

(defn request-fold-estimator
  "Price the before/after request projections, including carried prefixes and replacement gists.
   Neither the live base nor its fold ledger is changed by this local-tokenizer estimate."
  [{:keys [message-base-atom canonical-messages-fn trailer-iters emergency-summaries-atom
           replay-target conversation-options count-messages-fn]}]
  (fn [before after]
    (let [project (fn [ctx]
                    (let [summaries (get ctx "session_summaries")
                          base
                          (prompt-message-base @message-base-atom summaries canonical-messages-fn)]

                      (conversation-messages
                        base
                        (apply-summaries trailer-iters (into @emergency-summaries-atom summaries))
                        replay-target
                        conversation-options)))]
      (- (long (count-messages-fn (:model replay-target) (project before)))
         (long (count-messages-fn (:model replay-target) (project after)))))))

(defn- same-effective-router?
  "True when two hydrated routers carry the same values and reload generation."
  [left right]
  (and (= left right) (= (meta left) (meta right))))

(defn- pin-session-route
  "Pin a session turn to the model Vis already resolved."
  [opts provider model]
  (assoc opts
    :routing (assoc (:routing opts)
               :provider provider
               :model model)))

(defn ask-code-with-session!
  "Keep one opaque Svar session when the effective route enables it.
   Anthropic threads open by default unless explicitly disabled. Cache stays separate."
  [environment resolved-model ask-opts]
  (let [provider
        (:provider resolved-model)

        model
        (:name resolved-model)

        router
        (:router environment)

        session-atom
        (:llm-session-atom environment)]

    (if (and session-atom
             (:auto-open? (svar/session-capability router
                                                   (pin-session-route ask-opts provider model))))
      (locking session-atom
        (let [entry
              @session-atom

              current
              (when (and (= provider (:provider entry))
                         (same-effective-router? router (:router entry)))
                entry)

              _
              (when (and entry (nil? current)) (close-llm-session! session-atom))

              session
              (or (:session current)
                  (svar/open-session router
                                     (-> ask-opts
                                         (dissoc :messages)
                                         (pin-session-route provider model))))

              _
              (when-not current
                (reset! session-atom {:provider provider :router router :session session}))

              ;; Svar sends only the unsent suffix. Compaction resets the logical chain.
              result
              (svar/ask! session
                         (-> ask-opts
                             (dissoc :messages)
                             (assoc :conversation (vec (:messages ask-opts))
                                    :prompt-cache-options {:session-scoped?
                                                           session-context-message?})
                             (pin-session-route provider model)))]

          (when (= :refusal (:stop-reason result))
            (throw (ex-info (or (get-in result [:stop-details "explanation"])
                                "The model declined this request.")
                            (assoc result
                              :type :svar.llm/refusal
                              :model model
                              :provider-id provider))))
          result))
      (do (when (and session-atom @session-atom)
            (locking session-atom (close-llm-session! session-atom)))
          (svar/ask-code! (:router environment)
                          (update ask-opts :messages apply-cache-breakpoints provider))))))

(defn prompt-cache-warm-ttl-ms
  "Returns the prompt-cache TTL of `provider` in milliseconds when a warm request
   can extend it, or nil. Only explicit cache breakpoints have a TTL that a cache
   read refreshes; a server continuation keeps its own state."
  [provider]
  (let [{:keys [strategy ttl-ms]} (svar/provider-prompt-cache provider)]
    (when (= :explicit-breakpoints strategy) ttl-ms)))

(defn warm-prompt-cache!
  "Sends the last request again with a minimal output budget, so that the prompt
   cache of the route that served it stays warm. Pass the `ask-opts` of that
   request, so that the prefix and the cache breakpoints match. `served-provider`
   and `served-model` pin the warm to that route."
  [environment resolved-model served-provider served-model ask-opts]
  (svar/warm-prompt-cache! (:router environment)
                           (-> ask-opts
                               (update :messages apply-cache-breakpoints (:provider resolved-model))
                               (pin-session-route served-provider served-model))))

(defn context-overflow-token-data
  "Keep rejection counts separate from response usage. Preflight may count remotely;
   the tokens error type alone identifies neither a provider refusal nor a local count."
  [overflow]
  (let [source (cond (= :svar.core/context-overflow (:type overflow)) :preflight
                     (#{:preflight :provider} (:source overflow)) (:source overflow)
                     :else :unknown)]
    {:rejection-source source
     :reported-count-source (if (= :provider source) :provider-error :unspecified)
     :error-type (:type overflow)
     :reported-input-tokens (when (number? (:input-tokens overflow)) (:input-tokens overflow))
     :reported-input-limit (when (number? (:max-input-tokens overflow))
                             (:max-input-tokens overflow))}))

(defn request-log-context
  "Content-free identity shared by Svar dispatch, token comparison and rescue logs."
  [environment iteration context]
  (let [turn-state (ctx-loop/read-turn-state environment)]
    (merge (select-keys context
                        [:context-recovery-attempt :prompt-base :base-message-count
                         :trailer-iteration-count])
           {:request-id (or (:request-id context) (random-uuid))
            :session-id (:session-id environment)
            :session-turn-id (or (:session-turn-id turn-state) (:environment-id environment))
            :turn (or (:turn-position turn-state) 1)
            :iteration (inc (long (or iteration 0)))})))

(defn log-context-token-counts!
  "Compare the persisted request estimate with its own response usage, not a prior
   request or retry. The health record names the prepared or logical projection.
   Reasoning contributes only logical aggregate sizes; counting failure is non-fatal."
  [messages health provider model request-context observation]
  (let [local-tokens
        (:estimated-input-tokens health)

        provider-tokens
        (:provider-input-tokens observation)

        thinking
        (for [{:keys [content]}
              messages

              :when (sequential? content)
              block
              content

              :when (= "thinking" (:type block))]

          block)

        data
        (merge
          request-context
          {:provider provider
           :model model
           :counted-projection (:counted-projection health)
           :local-estimate-model model
           :local-count-source (:token-count-source health)
           :local-input-tokens local-tokens
           :provider-count-source (if (number? provider-tokens) :provider-usage :unavailable)
           :message-count (count messages)
           :thinking-block-count (count thinking)
           :thinking-text-chars (reduce + 0 (map #(count (:thinking %)) thinking))
           :thinking-signature-chars (reduce + 0 (map #(count (:thinking-signature %)) thinking))}
          observation
          (when (and (number? local-tokens) (number? provider-tokens))
            (cond-> {:local-minus-provider-tokens (- (long local-tokens) (long provider-tokens))}
              (pos? (long provider-tokens))
              (assoc :local-to-provider-ratio
                (/ (double local-tokens) (double provider-tokens))))))]

    (tel/log! {:level (if (= :succeeded (:outcome observation)) :info :warn)
               :id ::context-token-counts
               :data data
               :msg "Context counts: local estimate, provider usage and rejection evidence"})))
