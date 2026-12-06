(ns com.blockether.vis.internal.loop.iteration
  "The iteration engine of a turn.

   `run-iteration` sends one provider request and runs the code blocks it
   returns. `iteration-loop` repeats that until the model answers, recovering
   from empty replies, stream failures, exhausted output budgets, rejected
   credentials and context overflow within their retry budgets."
  (:require [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.activity.event :as activity-event]
            [com.blockether.vis.internal.attachment.audio-transcribe :as audio-transcribe]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.linked-reports :as linked-reports]
            [com.blockether.vis.internal.attachment.storage :as attachment-storage]
            [com.blockether.vis.internal.attachment.vision-describe :as vision-describe]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.channel.render :as render]
            [com.blockether.vis.internal.config.runtime-settings :as rt]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.internal.context.engine :as ctx-engine]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.context.renderer :as ctx-renderer]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.loop.accounting :as accounting]
            [com.blockether.vis.internal.loop.cache-warmer :as cache-warmer]
            [com.blockether.vis.internal.loop.compaction :as compaction]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.errors :as loop-errors]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.provider.error :as perr]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.goals :as goals]
            [com.blockether.vis.internal.session.model :as session-model]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.storage-codec :as storage-codec]
            [taoensso.telemere :as tel]))

(def ^:private CONSECUTIVE_EMPTY_REPLY_LIMIT
  "Maximum consecutive clean-stop replies with no text or tool call. Svar treats
   those as legitimate completions, so Vis may continue a thinking-only blip, but
   caps the sequence to avoid consuming the full iteration budget without output."
  3)

(defn- stream-recovery-outcome
  "What Svar did about stream failure `e` before it reached Vis, for the failure
   card: how many same-provider re-sends its routing trace announced, or that
   answer output had already streamed, which Svar never re-sends. Nil otherwise.

   `replay-evidence` is the `next-replay-evidence` value of the failed attempt:
   the first output phase and the chunk count that made a replay unsafe.
   `replays` counts the re-sends of Vis after streamed output (`stream-replay-delay-ms`)."
  ([^Throwable e replay-evidence] (stream-recovery-outcome e replay-evidence 0))
  ([^Throwable e replay-evidence replays]
   (let [chain (loop-errors/bounded-cause-chain e)]
     (when (some #(or (perr/stream-truncated-error? %)
                      (perr/stream-connection-error? %)
                      (perr/pre-output-stream-abort? %))
                 chain)
       (let [attempts (+ (long replays)
                         (count (filter #(= :llm.routing/provider-retry (:event/type %))
                                        (some #(:routed/trace (ex-data %)) chain))))]
         (cond (pos? (long replays)) {:attempts attempts :declined :retry-budget-exhausted}
               replay-evidence (merge {:attempts attempts :declined :output-started} replay-evidence)
               (pos? attempts) {:attempts attempts :declined :retry-budget-exhausted}))))))

(def ^:private STREAM_REPLAY_DELAYS_MS
  "Waits before each re-send of an iteration request whose stream broke after answer
   text or tool input had streamed. Svar does not re-send it, because Svar cannot
   know what its caller did with that output. Vis runs a block only after the whole
   reply arrived, so nothing ran, and the `:provider-retry-reset` chunk tells each
   channel to drop the partial reply. The pi coding agent uses the same schedule."
  [2000 4000 8000])

(defn- incomplete-stream?
  "True when the provider marked the response incomplete for a reason that a re-send
   can clear. A content filter stops it again; an output limit has its own type."
  [^Throwable e]
  (let [data (ex-data e)]
    (and (= :svar.core/stream-incomplete (:type data))
         (not (str/includes? (str/lower-case (str (or (:reason data)
                                                      (:incomplete-reason (:stream-finalization data)))))
                             "content")))))

(defn- stream-failure
  "The dropped, truncated, incomplete or stalled stream in the cause chain of `e`, or nil."
  [^Throwable e]
  (some #(when (or (perr/stream-truncated-error? %)
                   (perr/stream-connection-error? %)
                   (perr/pre-output-stream-abort? %)
                   (incomplete-stream? %))
           %)
        (loop-errors/bounded-cause-chain e)))

(defn- stream-replay-delay-ms
  "The wait before Vis re-sends the request after stream failure `e`, or nil. Only a
   stream that broke after answer text or tool input qualifies: `replay-evidence`
   (see `next-replay-evidence`) or the counts of Svar on the error show it. Svar
   already spent its own recovery on a stream with reasoning only. Nil after the
   whole reply arrived (blocks run only after it), after a cancel, or when `replays`
   used all of `STREAM_REPLAY_DELAYS_MS`."
  [^Throwable e {:keys [replays replay-evidence reply-received? cancelled?]}]
  (when-let [failure (stream-failure e)]
    (when (and (or replay-evidence
                   (some #(pos? (long (or (get (ex-data failure) %) 0)))
                         [:content-acc-len :tool-args-acc-len :tool-call-count]))
               (not reply-received?)
               (not cancelled?)
               (< (long replays) (count STREAM_REPLAY_DELAYS_MS)))
      (nth STREAM_REPLAY_DELAYS_MS replays))))

(defn- stream-replay-chunk
  "The `:provider-retry-reset` chunk that announces re-send `attempt` after stream
   failure `e`, so each channel drops the partial reply as for a Svar re-send."
  [iteration-position ^Throwable e attempt delay-ms]
  (let [limit (count STREAM_REPLAY_DELAYS_MS)
        ;; The reasons of Svar's own stream recovery.
        reason (case (:type (ex-data (stream-failure e)))
                 (:svar.core/stream-truncated :svar.core/stream-incomplete) :stream-truncated
                 :svar.core/stream-idle-timeout :stream-idle
                 :svar.core/stream-semantic-timeout :stream-stalled
                 :svar.core/stream-ttft-timeout :no-response
                 :stream-dropped)]
    {:phase :provider-retry-reset
     :iteration iteration-position
     :attempt attempt
     :max-retries limit
     :delay-ms delay-ms
     :error {:type :llm.routing/provider-retry :message (ex-message e)}
     :event {:event/type :llm.routing/provider-retry
             :reason reason
             :attempt attempt
             :delay-ms delay-ms
             :error (ex-message e)}}))

(defn- failed-iteration-routing
  "The routing summary of a failed iteration. After a fallback, svar names the
   route that failed on the error (#402). Without that route, the selected model
   is also the actual one."
  [resolved-model err-data]
  (let [selected
        (transcript/llm-id (:provider resolved-model)
                           (some-> (:name resolved-model)
                                   str))

        actual
        (if (:routed/provider-id err-data)
          (transcript/llm-id (:routed/provider-id err-data) (:routed/model err-data))
          selected)

        trace
        (:routed/trace err-data)]

    (cond-> {:selected selected
             :actual actual
             :fallback? (boolean (or (not= selected actual)
                                     (some #(not= :llm.routing/provider-retry (:event/type %))
                                           trace)))}
      (seq trace)
      (assoc :trace (vec trace)))))

(defn- request-with-retries
  "Sends request attempts until one answers a real result, and returns that result.
   `send!` takes an attempt `{:extra-body … :env …}` and answers `{:result r :env e}`,
   where `e` is the env the attempt ran with. A `::retry-context-overflow` result
   re-sends with the projection its recovery installed; that recovery owns its bound.
   A `::retry-stream-interrupted` result re-sends a reply whose stream broke after
   output; `stream-replay-delay-ms` owns that bound. Svar owns every other provider
   retry: transport, stream and auth recovery."
  [send! attempt]
  (loop [attempt attempt]
    (let [{:keys [result env]} (send! attempt)]
      (if (contains? #{::retry-context-overflow ::retry-stream-interrupted} result)
        (recur (assoc attempt :env env))
        result))))

(defn- empty-reply-resend-chunk
  "Live-progress chunk for ONE of svar's same-model empty-reply re-sends.

   The ladder runs INSIDE a single `ask-code!` call, so collecting it and only
   prepending it to the routing trace afterwards leaves the UI with nothing to
   paint for the whole heal — minutes of a frozen bubble that reads as a hang,
   and nothing at all when the human gives up and cancels. Same shape as a
   transport rewind (`:provider-retry-reset`), so every channel already knows how
   to draw it and the gateway persists it the moment it happens."
  [iteration-position resolved-model {:keys [attempt max-resends delay-ms]}]
  (let [event
        (cond-> {:event/type :llm.routing/provider-retry
                 :reason :empty-content
                 :attempt attempt
                 :max-resends max-resends
                 :delay-ms delay-ms}
          (:provider resolved-model)
          (assoc :from-provider (name (:provider resolved-model)))

          (:name resolved-model)
          (assoc :from-model (str (:name resolved-model))))

        error
        (cond-> {:type :svar.llm/empty-content
                 :message "Empty reply (no text, no tool call) — re-sending the same request"}
          (some? attempt)
          (assoc :attempt attempt)

          (some? max-resends)
          (assoc :max-retries max-resends)

          (some? delay-ms)
          (assoc :delay-ms delay-ms))]

    {:phase :provider-retry-reset
     :iteration iteration-position
     :attempt attempt
     :max-retries max-resends
     :delay-ms delay-ms
     :error error
     :event event}))

(defn- server-refusal-fallback-event
  "The routing-trace event for a reply that the provider served from its fallback
   model after a refusal, or nil. The argument is the `:refusal-recovered` note of svar.

   The event is a `:llm.routing/model-fallback`, never a provider retry: the
   credential, the provider and the wire all worked. The prompt cache of the requested
   model does not serve the fallback model, which the model-scoped type tells the turn
   note. The reply stream needs no reset: the text before the handoff stays valid."
  [{:keys [from to category]}]
  (when to
    (cond-> {:event/type :llm.routing/model-fallback :reason :refusal :to-model (str to)}
      from
      (assoc :from-model (str from))

      category
      (assoc :category (str category)))))

(defn- prepend-routing-trace
  [result retry-events]
  (if (seq retry-events)
    (update result :routed/trace #(vec (concat retry-events (or % []))))
    result))

(defn- log-stage-level
  "Severity for loop-stage telemetry.

   Routine stage breadcrumbs are debug-only to keep the process log cheap. Actual
   failed turns and tool timeouts must survive the default :info file handler,
   otherwise the first post-mortem clue disappears exactly when the user needs it.
   User cancellation is an intentional stop, not an error."
  [stage data]
  (cond (and (= stage :error) (= :cancelled (:reason data))) :info
        (= stage :error) :error
        (and (= stage :code-result) (:timeout? data)) :error
        (and (= stage :turn/complete) (= :error (:status data))) :error
        (and (= stage :turn/complete) (= :cancelled (:status data))) :info
        :else :debug))

(defn log-stage!
  "Log one loop stage. A stage with `:duration-ms` also adds to the `perf` ledger."
  [stage iteration data]
  (perf/record-stage! stage (:duration-ms data))
  (tel/log! {:level (log-stage-level stage data)
             :id ::loop-stage
             :data (merge {:stage stage :iteration iteration} data)}))

(defn- elapsed-ms [started-ns] (/ (double (- (System/nanoTime) (long started-ns))) 1000000.0))

;; Parsed form helpers

;; Replay-dedup keys hash via `util/sha256-hex` — the ONE
;; string-digest helper.

(defn- ask-code-block-observation
  "Block count for logs/chunks — only the count is informative."
  [ask-result]
  {:form-count (count (or (:blocks ask-result) []))})

;; `normalized-code-source` removed: `code-entries-preflight` now computes
;; the same join inline on the surviving block sources (was only ever called
;; from the splitter's old preflight path).

;; `bare-symbol-entry?` removed with `plain-prose-code-error` — the
;; per-block-eval cut routes prose into the Python engine as a parse /
;; name error instead of detecting "every entry is a bare symbol" upfront.

(defn- code-entries-preflight
  "Per-block-eval preflight. One code block becomes one code-entry; the
   block's `:source` is the entry's `:expr` verbatim. The Python engine runs
   each entry as one whole-block coroutine during execution.

   Every provider call becomes one entry, including blank calls (preflight errors).
   Identical programs under distinct calls are distinct calls; none are merged."
  [_iteration-position blocks]
  (let
    [blocks
     (vec (or blocks []))

     source-blocks
     (vec (remove #(and (str/blank? (:source %)) (not (:svar/tool-call-id %))) blocks))

     ;; Each block becomes one code-entry. The entry carries:
     ;;   :expr             — verbatim block source (fed to the engine as-is)
     ;;   :block-lang       — svar's stamped engine lang ("python")
     ;;   :render-segments  — structural split for channel rendering (see
     ;;                       `render/parse-block-display`)
     raw-entries
     (mapv (fn [b]
             (let [src
                   (:source b)

                   segments
                   (when src (render/parse-block-display src))]

               (cond-> {:expr src :block-lang (:lang b) :render-segments segments}
                 (or (:vis/preflight-error b) (str/blank? src))
                 (assoc :vis/preflight-error
                   (or (:vis/preflight-error b)
                       (str (or (:vis/tool-name b) "py3") " requires non-blank code.")))

                 ;; Carry the originating tool-call identity onto the
                 ;; entry so it survives into the executed form / envelope
                 ;; and `iteration-results-message` can pair EACH tool_use
                 ;; with its OWN tool_result.
                 (:svar/tool-call-id b)
                 (assoc :svar/tool-call-id (:svar/tool-call-id b))

                 (:vis/tool-name b)
                 (assoc :vis/tool-name (:vis/tool-name b)))))
           source-blocks)

     raw-fence-error
     (some :vis/preflight-error raw-entries)

     parsed-total-blocks
     (count raw-entries)

     empty-code-error
     (when (zero? parsed-total-blocks)
       "Your reply was empty — no tool call and no answer. To ACT, make a tool call (e.g. py3); to FINISH, reply with plain prose (your answer).")

     ;; Normalized concat of all surviving block sources — also the
     ;; identity used for iteration-hash dedup in the trailer.
     normalized-code
     (->> raw-entries
          (remove :vis/preflight-error)
          (keep :expr) ;; code-less handler entries don't contribute
          (map str/trim)
          (remove str/blank?)
          (str/join "\n\n"))

     code-hash
     (when-not (str/blank? normalized-code) (util/sha256-hex normalized-code))

     any-entry-error?
     (boolean (some :vis/preflight-error raw-entries))

     ;; NATIVE model: each tool_use → one block → one entry carrying its
     ;; `:svar/tool-call-id`. Merging would conflate distinct tool-calls into
     ;; one entry, so one tool_use would silently lose its result. Only the
     ;; no-tool-call path (a provider splitting ONE program into several
     ;; blocks) merges the survivors into a SINGLE code-entry =
     ;; `normalized-code` — gate the merge on every entry lacking a call id.
     merged-entries
     (if (and (> (count raw-entries) 1)
              (not any-entry-error?)
              (not (str/blank? normalized-code))
              (every? (complement :svar/tool-call-id) raw-entries))
       (let [segs (render/parse-block-display normalized-code)]
         [{:expr normalized-code
           :block-lang (:block-lang (first raw-entries))
           :render-segments segs}])
       raw-entries)]

    {:code-entries
     (if empty-code-error [{:expr "" :vis/preflight-error empty-code-error}] merged-entries)
     :empty-code-preflight-error empty-code-error
     :raw-fence-preflight-error raw-fence-error
     :normalized-code normalized-code
     :code-hash code-hash
     :original-total-blocks parsed-total-blocks}))

(defn- answer-validation-rejection-message
  [{:keys [id]} hit]
  (let [message
        (some-> (:message hit)
                str
                str/trim
                not-empty)

        hint
        (some-> (:hint hit)
                str
                str/trim
                not-empty)]

    (str "Answer validation hook "
         id
         " rejected the final answer."
         (when message (str " " message))
         (when hint (str " Recovery: " hint)))))

(defn- answer-validation-hook-error-message
  [ext id ^Throwable t]
  (tel/log! {:level :warn
             :id ::answer-validation-hook-threw
             :data
             {:ext (:ext/name ext) :hook id :phase :turn.answer/validate :error (ex-message t)}})
  nil)

(defn- answer-validation-invalid-return-message
  [ext id hit]
  (tel/log! {:level :warn
             :id ::answer-validation-hook-invalid-return
             :data {:ext (:ext/name ext) :hook id :phase :turn.answer/validate :returned hit}})
  nil)

(defn- answer-validation-extensions
  [environment active-extensions]
  (or (seq active-extensions)
      (some-> (:extensions environment)
              deref
              seq)))

(defn final-answer-gate-error
  "Dispatch `:turn.answer/validate` extension hooks against the
   candidate answer. Returns nil when every hook accepts,
   otherwise a single string surfaced as the rejected answer's
   validation error.

   A final answer is plain prose with no tool calls, so it inherently
   never shares an iteration with extension/tool calls: the model uses
   one iteration to observe tool output, then a later iteration replies
   with the answer. Extensions that need an additional veto (e.g.
   user-facing safety / format gates) still get their
   `:turn.answer/validate` hook fired here.

   `active-extensions` is passed by the turn loop so activation is
   computed once per turn; direct callers may omit it and provide
   `:extensions` on the environment."
  ([environment iteration blocks] (final-answer-gate-error environment iteration blocks nil nil))
  ([environment iteration blocks answer-value]
   (final-answer-gate-error environment iteration blocks answer-value nil))
  ([environment iteration blocks answer-value active-extensions]
   (final-answer-gate-error environment iteration blocks answer-value active-extensions nil))
  ([environment iteration blocks answer-value active-extensions extra-ctx]
   (let [ctx (merge {:environment environment
                     :phase :turn.answer/validate
                     :iteration iteration
                     :blocks blocks
                     :answer answer-value}
                    extra-ctx)]
     (or (council/reply-error environment)
         ;; A turn that leaves a child question to the person ends suspended, with its children.
         (when-let [running (agents/running-children-error environment)]
           (when-not (council/awaits-person? environment) running))
         (agents/verifier-outcome-error environment)
         (some (fn [ext]
                 (some (fn [{:keys [id phase] hook-fn :fn :as hook}]
                         (when (= :turn.answer/validate phase)
                           (extension/with-context
                             {:ext ext :env environment}
                             (try (let [hit (hook-fn ctx)]
                                    (cond (extension/answer-validation-reject? hit)
                                          (answer-validation-rejection-message hook hit)
                                          (and (map? hit) (:reject hit))
                                          (answer-validation-invalid-return-message ext id hit)))
                                  (catch Throwable t
                                    (answer-validation-hook-error-message ext id t))))))
                       (or (:ext/hooks ext) [])))
               (answer-validation-extensions environment active-extensions))))))

(defn- handsfree?
  [environment]
  (and (true? (get (:turn/features environment) "voice_projection"))
       (true? (get (:turn/features environment) "voice_segments"))))

(defn- sum-presentation-usage
  "Add numeric usage fields without adding provider labels."
  [a b]
  (merge-with (fn [x y]
                (cond (and (map? x) (map? y)) (sum-presentation-usage x y)
                      (and (number? x) (number? y)) (+ (long x) (long y))
                      :else y))
              a
              b))

(defn- final-presentation
  "Validate hands-free output. Repair formatting once without tools or live output."
  [environment resolved-model ask-opts result]
  (if-not (handsfree? environment)
    result
    (if-not (and (= :end (:stop-reason result)) (empty? (:tool-calls result)))
      (assoc result
        :presentation-content (mapv :block
                                    (content/presentation-prefix (str (:content result) "\n"))))
      (let [raw
            (str (:content result))

            accepted
            (content/recoverable-presentation raw)]

        (if-let [blocks (:content accepted)]
          (assoc result :presentation-content blocks)
          (let
            [prefix
             (:prefix accepted)

             committed
             (:blocks accepted)

             failure
             (conj
               committed
               (content/notice
                 "presentation_unavailable"
                 "The final reply could not be presented. Completed actions were not repeated."))

             provider
             (transcript/actual-llm-provider resolved-model result)

             model
             (transcript/actual-llm-model resolved-model result)

             repair-opts
             (->
               ask-opts
               (dissoc :on-chunk
                       :on-empty-reply-resend
                       :on-refusal-fallback
                       :refusal-fallbacks
                       :reasoning-effort)
               ;; Keep the request options of the caller. Only cap the output.
               (update :extra-body assoc "max_tokens" 4096)
               (assoc
                 :tools []
                 :tool-choice :none
                 :preferred-reasoning-effort "low"
                 :routing {:provider provider :model model}
                 :messages
                 (conj
                   (vec (:messages ask-opts))
                   {:role "assistant" :content [{:type "text" :text raw}]}
                   {:role "user"
                    :content
                    [{:type "text"
                      :text
                      (str
                        "Repair only the final presentation. Do not execute or repeat any task. "
                        "Use the existing facts. Return only JSON lines, without fences. "
                        "Each line must be a conversation with type, text and phase answer, "
                        "or a visual with type and markdown. Use plain speech of at most 400 characters per conversation. "
                        "Include a final outcome or question. Do not invent success. "
                        "Use silence with reason user_requested only if the user explicitly requested silence. "
                        "Do not repeat these immutable records; they will be kept:\n" prefix)}]})))

             repair
             (try (transcript/ask-code-with-session! (dissoc environment :llm-session-atom)
                                                     (assoc resolved-model
                                                       :provider provider
                                                       :name model)
                                                     repair-opts)
                  (catch Exception e
                    (if (or (cancellation/cancellation? e)
                            (some-> (:cancel-atom environment)
                                    deref))
                      (throw e)
                      {:presentation-exception true :api-usage (:api-usage (ex-data e))})))

             repaired
             (when (and (= :end (:stop-reason repair)) (empty? (:tool-calls repair)))
               (try
                 (content/repaired-presentation prefix committed (:content repair))
                 (catch clojure.lang.ExceptionInfo _ nil)))]

            (-> result
                (assoc :presentation-content (or repaired failure)
                       :presentation-status (if repaired :repaired :failed)
                       :presentation-original-usage (:api-usage result)
                       :presentation-repair
                       (select-keys repair [:api-usage :duration-ms :assistant-message])
                       :api-usage (sum-presentation-usage (:api-usage result) (:api-usage repair))
                       :duration-ms (+ (long (or (:duration-ms result) 0))
                                       (long (or (:duration-ms repair) 0)))))))))))

(defn- finalize-answer!
  "Finalize the turn from an accepted terminal ANSWER reply (`s` = the markdown). Classifies
   the value, runs `ctx-loop/finalize-turn!` (the real turn/context finalization),
   and sets turn-state `:answer` so run-iteration's FINAL path stores + renders it.
   Reads the per-turn atoms off `environment` — the answer is the answer; we
   just record it and finalize."
  [environment s]
  (let [turn-state-atom
        (:turn-state-atom environment)

        value
        (cond (transcript/needs-input-answer? s) s
              (transcript/markdown-answer? s) s
              (vector? s) (content/answer-content s)
              (string? s) {:answer s}
              (nil? s) {:answer ""}
              :else {:answer (wire/json-str s) :vis/coerced? true})

        answer-text
        (cond (and (map? value) (string? (:answer value))) (:answer value)
              (and (map? value) (string? (:answer/text value))) (:answer/text value)
              (string? value) value
              (vector? value) (content/text-projection value)
              :else nil)

        turn-summary
        (when (map? value) (:turn-summary value))

        user-request
        (some-> turn-state-atom
                deref
                :user-request)

        current-title
        (some-> (:session-title-atom environment)
                deref
                str
                str/trim
                not-empty)]

    (ctx-loop/finalize-turn! {:ctx-atom (:ctx-atom environment) :turn-state-atom turn-state-atom}
                             {:answer answer-text
                              :turn-summary turn-summary
                              :user-request user-request
                              :session-title current-title})
    ;; :position nil — an answer reply has no python form to attach to.
    (swap! turn-state-atom assoc :answer {:value value :position nil})
    (when-not (str/blank? (str answer-text))
      (swap! turn-state-atom assoc :best-answer {:value value :answer-markdown answer-text}))
    value))

(def ^:private TOOL_INPUT_TICK_MS
  "Shortest gap between two `:tool-input` chunks while the model writes a native
   tool call. The gateway needs only a sign of life, not every argument token."
  1000)

(defn- tool-ticker
  "A tool event handler for one block. It calls `show!` with the start event that the ticker
   names. A visible start names its own tool. When the named tool ends and another tool of the
   block still runs, the ticker names the newest running tool, so a finished call does not stay
   on the ticker while `gather` waits for a slower one. When the last named tool ends, it calls
   `show!` with nil: the block runs again without a tool. A start with a known id replaces that
   event and calls `show!` only when the event changes and the ticker names it."
  [show!]
  (let [running (volatile! [])]
    (fn [tool-event]
      (locking running
        (let [id (:invocation-id tool-event)]
          (case (:phase tool-event)
            :start
            (when (activity-event/visible-event? tool-event)
              (let [events @running
                    at (when (some? id) (first (keep-indexed #(when (= id (:invocation-id %2)) %1) events)))]
                (cond (nil? at) (do (vswap! running conj tool-event) (show! tool-event))
                      (= tool-event (nth events at)) nil
                      :else (do (vswap! running assoc at tool-event)
                                (when (= at (dec (count events))) (show! tool-event))))))

            :terminal
            (let [shown (peek @running)
                  left (vswap! running
                               (fn [events]
                                 (filterv #(not= id (:invocation-id %)) events)))]

              (when (and (some? id) (= id (:invocation-id shown))) (show! (peek left))))

            nil))))))

(defn run-iteration
  "Runs a single RLM iteration: ask! -> check final -> execute code.
   Returns map with :thinking :blocks :final-result :api-usage etc."
  [environment messages &
   [{:keys [routing iteration reasoning-level reasoning-effort resolved-model on-chunk extra-body
            llm-headers active-extensions answer-validation-context request-context on-response
            message-token-counter input-token-estimator preferred-reasoning-effort turn-pricing on-cache-request]}]]
  (binding [rt/*rlm-context* (merge rt/*rlm-context* {:rlm-phase :run-iteration})]
    (let [iteration-position (inc (long (or iteration 0)))
          turn-prefix (transcript/runtime-turn-prefix environment)
          turn-position (or (:turn-position (ctx-loop/read-turn-state environment)) 1)
          request-context (transcript/request-log-context environment iteration request-context)
          form-scope (fn [idx]
                       (str "t" turn-position "/i" iteration-position "/f" (inc (long idx))))
          effective-reasoning (when (and (nil? reasoning-effort)
                                         (some? reasoning-level)
                                         (transcript/reasoning-effort-configurable? resolved-model))
                                (or (loop-router/normalize-reasoning-level reasoning-level)
                                    (throw (ex-info "Invalid :reasoning-level."
                                                    {:type :vis/invalid-reasoning-level
                                                     :got reasoning-level}))))
          turn-state-atom (or (:turn-state-atom environment)
                              (throw (ex-info "environment missing :turn-state-atom"
                                              {:type :vis/missing-turn-state-atom})))
          ;; Reset this iteration's answer + form-index pointer on the single
          ;; turn-state-atom. finalize-answer! sets :answer during eval (an
          ;; answer reply); the FINAL path reads it back after all forms run.
          _ (swap! turn-state-atom assoc :answer nil :form-idx nil)
          ;; Stream chunks by phase. Reasoning carries both the corrected cumulative text
          ;; and an append-only delta; if a provider rewrites its cumulative text, emit no delta.
          reasoning-prev-volatile (volatile! "")
          content-prev-volatile (volatile! "")
          tool-input-volatile (volatile! {:chars 0 :ms 0})
          reset-stream-state! (fn []
                                (vreset! reasoning-prev-volatile "")
                                (vreset! content-prev-volatile "")
                                (vreset! tool-input-volatile {:chars 0 :ms 0}))
          cumulative-delta! (fn [prev-volatile s]
                              (let [prev (str @prev-volatile)]
                                (vreset! prev-volatile (or s ""))
                                (cond (nil? s) nil
                                      (= prev s) ""
                                      (str/starts-with? s prev) (subs s (count prev))
                                      :else "")))
          streaming-fn
          (when on-chunk
            (fn [{:keys [reasoning content tool-input done?] :as chunk}]
              ;; svar speaks two kinds of notice on this stream. Routing events ARE
              ;; the provider swap `:provider-fallback` names. Session events are the
              ;; Codex socket's own lifecycle: a restart replays the turn on a fresh
              ;; socket, so text already painted arrives again - rewind the live
              ;; attempt exactly like a provider stream retry and restart the delta
              ;; bookkeeping, or an append-only consumer prints the replayed stream
              ;; twice. A rate-limit snapshot is telemetry no phase draws; forwarding
              ;; it as a fallback wrote swaps that never happened into the recap.
              (cond (= :llm.session/stream-restarted (:event/type chunk))
                    (do (reset-stream-state!)
                        (on-chunk {:phase :provider-retry-reset
                                   :iteration iteration-position
                                   :attempt (:attempt chunk)
                                   :max-retries (:max-retries chunk)
                                   :error {:type :llm.session/stream-restarted
                                           :message (str "Session stream restarted"
                                                         (when-let [reason (:reason chunk)]
                                                           (str " (" (name reason) ")")))}
                                   :event chunk}))
                    (some-> (:event/type chunk)
                            namespace
                            (= "llm.session"))
                    nil
                    (= :llm.routing/provider-retry (:event/type chunk))
                    (do (reset-stream-state!)
                        (on-chunk {:phase :provider-retry-reset
                                   :iteration iteration-position
                                   :attempt (:attempt chunk)
                                   :max-retries (:max-retries chunk)
                                   :delay-ms (:delay-ms chunk)
                                   :error {:type :llm.routing/provider-retry
                                           :message (:error chunk)}
                                   :event chunk}))
                    (:event/type chunk) (do (reset-stream-state!)
                                            (on-chunk {:phase :provider-fallback
                                                       :iteration iteration-position
                                                       :event chunk}))
                    ;; Hidden thinking sends no text. Svar forwards each provider keepalive
                    ;; inside the thinking block: a sign of life for the gateway watchdog,
                    ;; never text to draw.
                    (:thinking-alive? chunk) (on-chunk {:phase :provider-thinking
                                                        :iteration iteration-position})
                    :else (do (when (or (some? reasoning) done?)
                                (let [;; The provider's trailing `…` is the summary-elision
                                      ;; MARKER, not text the model wrote; strip it at the
                                      ;; producer so the live stream, the CLI trace rail and
                                      ;; every gateway consumer agree on one clean string.
                                      thinking (some-> reasoning
                                                       str
                                                       util/strip-elision-marker)
                                      delta (cumulative-delta! reasoning-prev-volatile thinking)]

                                  (on-chunk {:phase :reasoning
                                             :iteration iteration-position
                                             :thinking thinking
                                             :delta delta
                                             :done? (boolean done?)})))
                              (when (some? content)
                                ;; Stream provider content (the answer
                                ;; markdown) so the bubble surfaces live
                                ;; progress between reasoning and parsed
                                ;; forms. Same delta math as
                                ;; reasoning; consumers redraw or append.
                                (let [content-s (some-> content
                                                        str)
                                      delta (cumulative-delta! content-prev-volatile content-s)]

                                  (on-chunk {:phase :content
                                             :iteration iteration-position
                                             :content content-s
                                             :delta delta
                                             :done? (boolean done?)})))
                              ;; A native tool call streams as arguments, often with no
                              ;; text at all. Say at most once a second that the model is
                              ;; writing, so a long call does not look like a silent provider.
                              (let [chars (count (str tool-input))
                                    {seen :chars at :ms} @tool-input-volatile
                                    now (util/now-ms)]

                                (when (and (pos? chars)
                                           (not= chars (long seen))
                                           (>= (- now (long at)) (long TOOL_INPUT_TICK_MS)))
                                  (vreset! tool-input-volatile {:chars chars :ms now})
                                  (on-chunk {:phase :tool-input
                                             :iteration iteration-position
                                             :chars chars})))
                              ;; Provider transport bookkeeping has no channel projection.
                              nil))))
          initiator (loop-router/iteration-initiator iteration)
          effective-llm-headers (not-empty (merge (loop-router/initiator-llm-headers resolved-model
                                                                                     initiator)
                                                  llm-headers))
          provider-network (loop-router/provider-network-policy (:router environment)
                                                                resolved-model)
          ;; Svar owns this call's deadlines; the gateway backstop waits past them.
          provider-watchdog-timeouts (loop-router/provider-watchdog-timeouts provider-network)
          goal-at-request-start (let [goal (goals/check-goal environment)]
                                  (when (= "active" (get goal "status")) goal))
          provider-started-at-ms (util/now-ms)
          _ (when on-chunk
              (on-chunk (transcript/provider-call-chunk
                          iteration-position
                          resolved-model
                          provider-started-at-ms
                          (assoc provider-watchdog-timeouts
                            :resend-limits (loop-router/provider-resend-limits provider-network)))))
          provider-start-ns (System/nanoTime)
          ;; One cache key for each workspace: a new session and a subagent start from the
          ;; same core and project prefix, so their first request reaches the warm OpenAI
          ;; cache of earlier sessions. Anthropic ignores the field, so setting it
          ;; unconditionally is harmless.
          prompt-cache-key (agents/prompt-cache-key environment)
          ;; Prepared turns opt into the cross-provider fleet. Direct callers that
          ;; omit a policy stay on a warm provider; disabling `provider_fallback`
          ;; pins the resolved model below.
          pinned-routing (loop-router/pin-routing-to-model routing resolved-model)
          sticky-routing (cond-> pinned-routing
                           (not (contains? pinned-routing :on-transient-error))
                           (assoc :on-transient-error :fallback-model-in-the-same-provider))
          ;; The safety classifier of a model declines with HTTP 200 (`stop_reason: refusal`).
          ;; The provider then serves the request again on its default fallback model, in the
          ;; same call. svar sends the option only where the provider supports it.
          server-fallbacks (loop-router/server-refusal-fallbacks)
          ;; svar's empty-reply resend ladder (same model, same request) is
          ;; invisible mid-call — collect each re-send here and surface it as
          ;; a typed routing-trace event so the UI shows what the heal cost
          ;; instead of silence.
          empty-reply-resend-events (atom [])
          _ (when-not (runtime/direct-block? environment)
              (when-not (and (runtime/enterable? environment)
                             (do (runtime/context environment)
                                 (runtime/enterable? environment)))
                (throw (ex-info "This session runtime stopped. Start a new turn to open it again."
                                 {:type :vis/runtime-not-enterable
                                  :runtime-id (:runtime-id environment)}))))
          provider-tools (transcript/model-facing-tools environment)
          ask-opts
          (rt/with-default-ask-code-idle-timeout
            (cond-> {;; ONE tool on the wire: the model takes every action
                     ;; by calling `py3` with a Python
                     ;; program; a reply with NO tool call is the
                     ;; final answer (its text). svar returns
                     ;; {:stop-reason :tool-calls|:end :tool-calls :content
                     ;; :assistant-message}.
                     :tools provider-tools
                     :tool-choice :auto
                     ;; four prompt-cache breakpoints: the frozen system prefix
                     ;; plus the trailing transcript. See svar/place-prompt-cache-breakpoints.
                     :messages (vec messages)
                     :prompt-cache-policy (svar/prompt-cache-placement (:provider resolved-model))
                     :routing (assoc sticky-routing
                                :refresh-credentials (loop-router/credential-refresher environment))
                     :check-context? true
                     :input-token-estimator input-token-estimator
                     ;; Without a measured anchor, preflight reuses each message's count.
                     :message-token-counter prompt/count-request-messages
                     :preserved-thinking? true
                     ;; svar sets `thinking.display` only on adaptive Claude
                     ;; thinking, so a fallback to such a model also keeps the
                     ;; session's choice. Every other model ignores the opt.
                     :thinking-display
                     (if (toggles/enabled? "thinking_summary") "summarized" "omitted")
                     :on-empty-reply-resend
                     (fn [{:keys [attempt max-resends delay-ms]}]
                       ;; LIVE, not post-hoc: emit the retry chunk the
                       ;; instant svar re-sends, so the channel paints
                       ;; "resend 1/3" instead of silence and the gateway
                       ;; persists the recap even if the human cancels
                       ;; mid-ladder. The same event still rides the
                       ;; routing trace the finished call returns.
                       (let [chunk (empty-reply-resend-chunk iteration-position
                                                             resolved-model
                                                             {:attempt attempt
                                                              :max-resends max-resends
                                                              :delay-ms delay-ms})]
                         (swap! empty-reply-resend-events conj (:event chunk))
                         (reset-stream-state!)
                         (when on-chunk (on-chunk chunk))))}
              prompt-cache-key
              (assoc :cache-key prompt-cache-key)

              server-fallbacks
              (assoc :server-fallbacks server-fallbacks)

              effective-reasoning
              (assoc :reasoning effective-reasoning)

              reasoning-effort
              (assoc :reasoning-effort reasoning-effort)

              ;; svar sends the nearest rung of each attempted model; a model
              ;; without rungs keeps the abstract `:reasoning` level above.
              preferred-reasoning-effort
              (assoc :preferred-reasoning-effort preferred-reasoning-effort)

              streaming-fn
              (assoc :on-chunk streaming-fn)

              effective-llm-headers
              (assoc :llm-headers effective-llm-headers)

              extra-body
              (assoc :extra-body extra-body)

              ;; Caller-driven cancellation (svar 0.7.19+): a no-arg
              ;; predicate svar polls on a watchdog so a user Stop
              ;; aborts the in-flight SSE read in ~50ms (close the
              ;; body stream + interrupt) instead of waiting for the
              ;; whole response or a 30s/120s timeout. Reads the same
              ;; cancel-atom `vis/cancel!` flips.
              (:cancel-atom environment)
              (assoc :cancel-fn
                (let [ca (:cancel-atom environment)]
                  (fn []
                    (boolean (deref ca))))))
            provider-network)
          _ (cache-warmer/request-started! (:prompt-cache-warmer environment))
          ask-result-raw
          ;; Svar forwards query-id; its request-id belongs to the upstream HTTP request.
          (svar/with-log-context
            {:query-id (:request-id request-context) :iteration iteration-position}
            ;; Svar remains the owner of provider classification and retries.
            (try (transcript/ask-code-with-session! environment resolved-model ask-opts)
                 (catch Exception e
                   (let [chain (loop-errors/bounded-cause-chain e)]
                     (loop-router/note-auth-rejections! (some #(:routed/trace (ex-data %)) chain)
                                                        (into (set (some #(:auth-failed (ex-data %))
                                                                         chain))
                                                              (perr/auth-failed-provider-ids e))))
                   (when (perr/context-overflow-error? e)
                     (let [model (or (get-in (ex-data e) [:request-accounting :model])
                                     (:model (ex-data e))
                                     (:name resolved-model)
                                     (:model resolved-model))]
                       (transcript/log-context-token-counts!
                         messages
                         (prompt/request-health environment
                                                messages
                                                provider-tools
                                                model
                                                (:request-accounting (ex-data e))
                                                message-token-counter)
                         (:provider resolved-model)
                         model
                         request-context
                         (merge {:outcome :context-overflow :route-source :resolved}
                                (transcript/context-overflow-token-data (ex-data e))))))
                   (throw e))))
          refusal-fallback-event (server-refusal-fallback-event (:refusal-recovered ask-result-raw))
          presentation-result
          (final-presentation environment resolved-model ask-opts ask-result-raw)
          ask-result (prepend-routing-trace presentation-result
                                            (cond-> (vec @empty-reply-resend-events)
                                              refusal-fallback-event
                                              (conj refusal-fallback-event)))
          code-observation (ask-code-block-observation ask-result)
          provider-duration-ms (elapsed-ms provider-start-ns)
          _ (log-stage! :provider-call/stop
                        iteration
                        (merge {:duration-ms provider-duration-ms
                                :raw-length (count (or (:raw ask-result-raw) ""))
                                :tokens (:tokens ask-result-raw)
                                :fallback? (boolean (some #(not= :llm.routing/provider-retry
                                                                 (:event/type %))
                                                          (:routed/trace ask-result-raw)))}
                               code-observation))
          parse-started-at-ms (util/now-ms)
          _ (when on-chunk
              (on-chunk {:phase :response-parse
                         :status :start
                         :iteration iteration-position
                         :started-at-ms parse-started-at-ms
                         :provider-duration-ms provider-duration-ms
                         :raw-length (count (or (:raw ask-result-raw) ""))
                         :form-count (:form-count code-observation)
                         :code-observation code-observation}))
          model-reasoning (:reasoning ask-result)
          thinking model-reasoning
          _ (log-stage! :llm-response
                        iteration
                        (merge {:has-reasoning (some? model-reasoning)
                                :raw-length (count (or (:raw ask-result) ""))
                                :duration-ms (:duration-ms ask-result)
                                :provider-duration-ms provider-duration-ms
                                :tokens (:tokens ask-result)
                                :thinking thinking}
                               code-observation))
          api-usage (cond-> (:api-usage ask-result)
                      (and (:api-usage ask-result) (:response-model ask-result))
                      (assoc :llm-model (:response-model ask-result)))
          request-api-usage (or (:presentation-original-usage ask-result) api-usage)
          _ (goals/account! environment goal-at-request-start api-usage)
          actual-provider (transcript/actual-llm-provider resolved-model ask-result)
          actual-model (transcript/actual-llm-model resolved-model ask-result)
          ;; Blockether/vis#174: publish measured input before Python can fold this request.
          _ (when on-response
              (on-response {:api-usage request-api-usage
                            :llm-provider actual-provider
                            :llm-model actual-model}))
          ;; The warm replays this request on the route that served it, so the cache
          ;; of a long tool run survives; `request-started!` above cancels a stale warm.
          ;; Warms always run while a turn runs; no setting controls them.
          _ (when (= actual-provider (:provider resolved-model))
              (cache-warmer/request-finished!
                (:prompt-cache-warmer environment)
                {:mode (constantly "running")
                 :ttl-ms (transcript/prompt-cache-warm-ttl-ms actual-provider)
                 :prompt-tokens (:input-tokens request-api-usage)
                 :pricing turn-pricing
                 :provider actual-provider
                 :model actual-model
                 :warm! (fn [cancel?]
                          (transcript/warm-prompt-cache! environment
                                                         resolved-model
                                                         actual-provider
                                                         actual-model
                                                         (assoc ask-opts :cancel-fn cancel?)))}))
          fold-measurement (get (some-> (:ctx-atom environment)
                                        deref)
                                "engine_fold_measurement")
          request-health (cond-> (prompt/request-health environment
                                                        messages
                                                        provider-tools
                                                        actual-model
                                                        (:request-accounting ask-result)
                                                        message-token-counter)
                           fold-measurement
                           (assoc :fold-measurement fold-measurement))
          _ (transcript/log-context-token-counts! messages
                                                  request-health
                                                  actual-provider
                                                  actual-model
                                                  request-context
                                                  {:outcome :succeeded
                                                   :route-source :response
                                                   :provider-input-tokens (:input-tokens
                                                                            request-api-usage)})
          _agent-checkpoint (agents/checkpoint! environment messages)
          prompt-cache-sample (transcript/note-prompt-cache-request!
                                (:prompt-cache-history-atom environment)
                                actual-provider
                                actual-model
                                (:prompt-cache-context ask-result)
                                messages
                                (:input-tokens request-api-usage)
                                (get-in request-api-usage [:input-tokens-details :cache-read])
                                provider-started-at-ms)
           _ (when (and on-cache-request prompt-cache-sample)
               (on-cache-request actual-provider actual-model messages))
          prompt-cache-reusable-tokens (:reusable-tokens prompt-cache-sample)
          prompt-cache-continuity (:continuity prompt-cache-sample)
          prompt-cache-reuse-kind (:reuse-kind prompt-cache-sample)
          reasoning-effort-resolution (:routed/reasoning-effort ask-result)
          ;; The model either CALLS `py3`
          ;; (`:stop-reason :tool-calls`) or, with NO tool call
          ;; (`:stop-reason :end`), returns its final answer as `:content`.
          ;; An answer reply finalizes the turn directly (finalize-answer!
          ;; records it; the FINAL path below stores/renders it) and runs no
          ;; code. A tool-call reply becomes the executable blocks: one
          ;; `py3` call → one block, carrying the tool_use `:id` so the
          ;; driver can pair its result into a `tool_result` message.
          presentation-content (:presentation-content ask-result)
          tool-calls (transcript/normalize-tool-calls (:tool-calls ask-result))
          ;; The model can return PROSE (`:content`) ALONGSIDE a tool call — its
          ;; commentary while it acts. Capture it ALWAYS: with no tool calls it IS
          ;; the final answer; WITH tool calls it's assistant prose shown above the
          ;; code (previously dropped — only the code rendered, the markdown lost).
          prose-md (some-> (:content ask-result)
                           str
                           str/trim
                           not-empty)
          answer-md (when (and (empty? tool-calls) (= :end (:stop-reason ask-result)))
                      (or prose-md (when (:presentation-content ask-result) "")))
          ;; Show the prose ONLY when it adds something the code doesn't already
          ;; say — otherwise it's a dim duplicate of the py3 block.
          ;; #216: persist and stream why a reasoning-only/empty response did no work.
          ;; This is engine feedback, not fabricated provider prose or a Python error.
          assistant-prose
          (if (seq tool-calls)
            (transcript/prose-beyond-code prose-md tool-calls)
            (when-not prose-md
              "Provider returned no executable tool call or answer text; nothing was executed."))
          ;; Keep useful prose for a later stop without finalizing the turn before validation
          ;; or while an explicit goal still has work to do.
          _ (when answer-md
              (swap! turn-state-atom assoc
                :best-answer
                {:value (or (:presentation-content ask-result) {:answer answer-md})
                 :answer-markdown (if-let [presentation (:presentation-content ask-result)]
                                    (content/text-projection presentation)
                                    answer-md)}))
          _ (when (and assistant-prose on-chunk)
              (on-chunk
                {:phase :assistant-prose :iteration iteration-position :text assistant-prose}))
          runtime-tool (runtime/session-provider-tool environment)
          source-param (or (:source-param runtime-tool) "code")
          block-display (transcript/runtime-block-display (runtime/session-descriptor environment))
          block-language (:display-language block-display)
          blocks (if answer-md
                   []
                   (mapv (fn [tc]
                           (cond-> {:lang block-language
                                    :source (or (get (:input tc) source-param) "")
                                    :svar/tool-call-id (:id tc)
                                    :vis/tool-name (:name tc)}
                             (not= (:name runtime-tool) (:name tc))
                             (assoc :vis/preflight-error (str "Use the session tool " (:name runtime-tool) "."))))
                         tool-calls))
          preflight-start-ns (System/nanoTime)
          ;; No tool call is not malformed Python: let the bounded empty-reply path handle it.
          preflight-result (if (empty? blocks)
                             {:code-entries [] :normalized-code "" :raw-fence-preflight-error nil}
                             (code-entries-preflight iteration-position blocks))
          preflight-duration-ms (elapsed-ms preflight-start-ns)
          {:keys [code-entries normalized-code]} preflight-result
          _ (log-stage! :response-preflight/stop
                        iteration
                        (merge {:duration-ms preflight-duration-ms
                                :code-length (count normalized-code)
                                :forms (count code-entries)
                                :raw-fence-preflight? (boolean (:raw-fence-preflight-error
                                                                 preflight-result))}
                               code-observation))
          _ (when on-chunk
              (on-chunk {:phase :response-parse
                         :status :done
                         :iteration iteration-position
                         :duration-ms preflight-duration-ms
                         :code-length (count normalized-code)
                         :forms (count code-entries)
                         :code-observation code-observation}))
          ;; No structural answer-gate: a tool-call reply is always real work to
          ;; run; the answer arrives as plain text (`:stop-reason :end`) and is
          ;; finalized before any forms are built, so this path only ever runs
          ;; executable tool code.
          suppress-form-start? (some :vis/preflight-error code-entries)
          total-blocks (count code-entries)
          executed
          (mapv
            (fn [idx
                 {:keys [expr render-segments]
                  :vis/keys [preflight-error]
                  form-repaired? :repaired?
                  :as entry}]
              (let [scope (form-scope idx)
                    formatted-source (when-not preflight-error
                                       (runtime/display-source environment expr))
                    started-display (cond-> block-display
                                      (and (not (str/blank? formatted-source))
                                           (not= expr formatted-source))
                                      (assoc :display-code formatted-source))
                    _ (log-stage! :code-exec
                                  iteration
                                  {:idx (inc (long idx)) :total total-blocks :code expr})
                    _ (when (and on-chunk (not suppress-form-start?))
                        (perf/timed :exec/form-start-chunk
                                    (on-chunk (assoc started-display
                                                :phase :form-start
                                                :iteration iteration-position
                                                :position idx
                                                :count total-blocks
                                                :vis/tool-name (:vis/tool-name entry)
                                                :scope scope
                                                :code expr
                                                :render-segments render-segments
                                                :started-at-ms (util/now-ms))))
                        (on-chunk {:phase :running-block :iteration iteration-position
                                   :display-language block-language}))
                    ;; Record the block position before executing its source.
                    _ (swap! turn-state-atom assoc :form-idx idx)
                    emit-activity! (when (and on-chunk (not suppress-form-start?))
                                     (fn [snapshot settled?]
                                       (on-chunk (cond-> {:phase :form-activity
                                                          :iteration iteration-position
                                                          :position idx
                                                          :count total-blocks
                                                          :scope scope
                                                          :activity snapshot}
                                                   settled?
                                                   (assoc :settled? true)))))
                    activity-publication (atom {:published? false})
                    late-activity! (when emit-activity!
                                     (fn [snapshot]
                                       (locking activity-publication
                                         (if (:published? @activity-publication)
                                           (emit-activity! snapshot true)
                                           (swap! activity-publication assoc :pending snapshot)))))
                    goal-halt (goals/halt-result environment goal-at-request-start)
                    raw-execution
                    (try
                      (cond goal-halt {:error (loop-errors/op-error (:answer goal-halt)
                                                                    {:code expr :phase :vis/goal})
                                       :duration-ms 0
                                       :op :vis/guard}
                            preflight-error {:error (loop-errors/op-error preflight-error
                                                                          {:code expr
                                                                           :phase :vis/preflight})
                                             :duration-ms 0
                                             :op :vis/guard}
                            :else
                            (if-let [err (perf/timed :exec/literal-guard
                                                     (runtime/check-source (runtime/adapter environment) environment expr))]
                              {:error (loop-errors/op-error err {:code expr :phase :vis/guard})
                               :duration-ms 0
                               :op :vis/guard}
                              (let [block-done? (atom false)
                                    tool-event-fn (when (and on-chunk (not suppress-form-start?))
                                                    ;; Turn progress gets a start for each tool that the
                                                    ;; ticker names. Activity gets the terminal truth.
                                                    ;; No tool runs -> the ticker names the block again.
                                                    ;; A late event after the block names nothing.
                                                    (tool-ticker
                                                      (fn [tool-event]
                                                        (when-not @block-done?
                                                          (on-chunk (if tool-event
                                                                      {:phase :tool-start
                                                                       :iteration iteration-position
                                                                       :position idx
                                                                       :count total-blocks
                                                                       :scope scope
                                                                       :code expr
                                                                       :render-segments render-segments
                                                                       :tool-event tool-event}
                                                                      {:phase :running-block
                                                                       :iteration iteration-position
                                                                       :display-language block-language}))))))
                                    r (let [activity-env (assoc environment
                                                           ;; #507: the provider that sent this tool call, for
                                                           ;; `vis.ctx.provider()`. Only the served route
                                                           ;; counts: no fallback to the selected model.
                                                           :tool-call/provider
                                                           (when-some [id (:routed/provider-id ask-result)]
                                                             ;; The full ID: `:external/prod` is not `:prod`.
                                                             (if (keyword? id) (subs (str id) 1) (str id)))
                                                           ;; Activity belongs to the form and routes on the
                                                           ;; position shared by all of that form's frames.
                                                           :activity/on-snapshot
                                                           (when emit-activity!
                                                             (fn [snapshot]
                                                               (emit-activity! snapshot false)))
                                                            :activity/on-late-snapshot late-activity!
                                                           ;; A block that waits for Tasks says so. The host
                                                           ;; calls it with a phrase, then with nil at the end.
                                                           :runtime/on-task-wait
                                                           (when tool-event-fn
                                                             (fn [phrase]
                                                               (tool-event-fn (if phrase
                                                                                {:phase :start
                                                                                 :invocation-id ::task-wait
                                                                                 :phrase phrase}
                                                                                {:phase :terminal
                                                                                 :invocation-id ::task-wait}))))
                                                           ;; A block that computes without a tool call
                                                           ;; names its busy time and its wall.
                                                           :runtime/on-busy
                                                           (when tool-event-fn
                                                             (fn [notice]
                                                               (on-chunk (merge {:phase :running-block
                                                                                 :iteration iteration-position
                                                                                 :display-language block-language}
                                                                                notice)))))]
                                        (try (guest/run-block! activity-env expr (when tool-event-fn {:tool-event-fn tool-event-fn}))
                                             (finally (reset! block-done? true))))]

                                (log-stage! :code-result
                                            iteration
                                            {:idx (inc (long idx))
                                             :total total-blocks
                                             :duration-ms (:duration-ms r)
                                             :error (:error r)
                                             :timeout? (:timeout? r)})
                                r)))
                      (catch clojure.lang.ExceptionInfo e
                        ;; Issue #180: keep the attempted source and error in the
                        ;; normal form/persistence path even when entry is refused.
                        (if (loop-errors/retired-runtime-error? (ex-data e))
                          {:error (assoc (ex-data e) :message (ex-message e)) :duration-ms 0}
                          (throw e))))
                    ;; Carry parinfer's whole-source rebalance flag into the execution
                    ;; record. `execute-code` may also set `:repaired?` through the
                    ;; extension rescue hook; both paths converge on the same channel flag.
                    execution (cond-> (update raw-execution :error loop-errors/op-error)
                                form-repaired?
                                (assoc :repaired? true)

                                (:auto-repaired raw-execution)
                                (assoc :repaired? true))
                    block-role (transcript/eval-block-role execution)
                    envelope (transcript/eval-envelope turn-prefix
                                                       iteration-position
                                                       idx
                                                       total-blocks
                                                       execution
                                                       block-role)
                    execution* (assoc execution
                                 :envelope envelope
                                 :role block-role)
                    formatted (:display-code execution)
                    display (cond-> started-display
                              (and (not (str/blank? formatted)) (not= expr formatted))
                              (assoc :display-code formatted))
                    _ (when emit-activity!
                        (locking activity-publication
                          (when (map? (:activity execution*))
                            (emit-activity! (:activity execution*) true))
                          (let [{:keys [pending]} @activity-publication]
                            (reset! activity-publication {:published? true})
                            (when pending (emit-activity! pending true)))))]

                ;; Stream each block result immediately, except model-facing preflight rejections.
                (when (and on-chunk (not preflight-error))
                  (on-chunk
                    (assoc display
                      :phase :form-result
                      :iteration iteration-position
                      :position idx
                      :count total-blocks
                      :scope scope
                      :code expr
                      :render-segments render-segments
                      ;; The live card and replay use the same serving model and call.
                      :vis/tool-name (:vis/tool-name entry)
                      :svar/tool-call-id (:svar/tool-call-id entry)
                      :llm-model (transcript/actual-llm-model resolved-model ask-result)
                      :stdout (:stdout execution*)
                      :error (:error execution*)
                      :envelope (:envelope execution*)
                      :role (:role execution*)
                      :timeout? (boolean (:timeout? execution*))
                      :repaired? (boolean (:repaired? execution*)))))
                {:block expr
                 :display display
                 :execution execution*
                 :render-segments render-segments
                 :svar/tool-call-id (:svar/tool-call-id entry)
                 :vis/tool-name (:vis/tool-name entry)}))
            (range)
            code-entries)
          form-sources (mapv :block executed)
          form-executions (mapv :execution executed)
          form-display (mapv :display executed)
          form-segments (mapv :render-segments executed)
          form-tool-ids (mapv :svar/tool-call-id executed)
          form-tool-names (mapv :vis/tool-name executed)
          ;; Preflight gate → synthetic block carries `:vis/preflight? true`
          ;; so channels can suppress the model-facing-only error box. Keep
          ;; the block in the persisted/trailer stream so the model still
          ;; reads the failure on its next iteration.
          preflight-by-idx (zipmap (range)
                                   (map (fn [{:vis/keys [preflight-error]}]
                                          (boolean preflight-error))
                                        code-entries))
          blocks
          (transcript/validate-iteration-blocks!
            (mapv (fn [idx code execution display segments tool-call-id tool-name]
                    (cond-> (assoc display
                             :id idx
                             :code code
                             ;; What the block PRINTED — Python's one success channel.
                             ;; One block = one tool call, so this is the call's whole
                             ;; stdout (no per-form split).
                             :stdout (:stdout execution)
                             :llm-model (transcript/actual-llm-model resolved-model ask-result)
                             ;; Artifacts the block PRODUCED (an `attach` call),
                             ;; captured at the SOURCE into the sandbox sink —
                             ;; carried down so the DB attachment OWNS the bytes.
                             :attachments (:attachments execution)
                             ;; Reinspection is ephemeral: it reaches the next request but
                             ;; is never written as a duplicate iteration artifact.
                             :reinspect-attachments (:reinspect-attachments execution)
                             :error (loop-errors/op-error
                                      (:error execution)
                                      {:code code :phase (get-in execution [:envelope :op])})
                             :envelope (:envelope execution)
                             :role (:role execution)
                             :timeout? (:timeout? execution)
                             :repaired? (:repaired? execution)
                             ;; Per-block resolve-symbol* LRU stamps:
                             ;; symbol-name -> current-turn-pos for every
                             ;; symbol the engine hook saw resolve during
                             ;; this block's eval. Iteration writer
                             ;; merges into the long-lived per-env LRU.
                             :lru (or (:lru execution) {})
                             ;; If the engine auto-repaired delimiter
                             ;; mistakes (delimiter repair) before eval, the
                             ;; repaired source flows here so the trailer
                             ;; can disclose the diff and the model can
                             ;; correct itself if the repair was wrong.
                              :repaired-source (:repaired-source execution))

                      ;; Render metadata is optional; `:code` remains the canonical source.
                      (seq segments)
                      (assoc :render-segments segments)

                      ;; Persist the settler's one frozen snapshot on the block;
                      ;; its own durable wire event carried the same value above.
                      (some? (:activity execution))
                      (assoc :activity (:activity execution))

                      (some? (:vis/fold-count execution))
                      (assoc :vis/fold-count (:vis/fold-count execution))

                      ;; Provider-call identity rides onto the block so
                      ;; `blocks->forms` stamps each form envelope with the
                      ;; tool_use call its Python execution answers.
                      tool-call-id
                      (assoc :svar/tool-call-id tool-call-id)

                      tool-name
                      (assoc :vis/tool-name tool-name)

                      (get preflight-by-idx idx)
                      (assoc :vis/preflight? true)))
                  (range)
                  form-sources
                  form-executions
                  form-display
                  form-segments
                  form-tool-ids
                  form-tool-names))]

      (if answer-md
        ;; Answer validation and goal continuation are separate: accepted progress is not
        ;; an error and must not finalize the turn/context while the goal remains active.
        (let [value (or (:presentation-content ask-result) {:answer answer-md})
              validation-error (final-answer-gate-error environment
                                                        iteration-position
                                                        blocks
                                                        value
                                                        active-extensions
                                                        (assoc answer-validation-context
                                                          :code-entries code-entries))
              goal-continuation (when-not validation-error (goals/continuation-prompt environment))
              model-name (transcript/actual-llm-model resolved-model ask-result)
              provider (transcript/actual-llm-provider resolved-model ask-result)]

          (if validation-error
            {:thinking thinking
             :blocks (or (seq blocks)
                         [{:id 0
                           :code "(final-answer-validation)"
                           :error (loop-errors/op-error validation-error
                                                        {:code "(final-answer-validation)"
                                                         :phase :vis/final-answer-validation})}])
             :final-result nil
             :request-health request-health
             :api-usage api-usage
             :prompt-cache (:prompt-cache ask-result)
             :prompt-cache-reusable-tokens prompt-cache-reusable-tokens
             :prompt-cache-continuity prompt-cache-continuity
             :prompt-cache-reuse-kind prompt-cache-reuse-kind
             :duration-ms (or (:duration-ms ask-result) 0)
             :llm-messages messages
             :llm-provider provider
             :llm-model model-name
             :llm-selected-provider (:provider resolved-model)
             :llm-selected-model (some-> (:name resolved-model)
                                         str)
             :llm-actual-provider provider
             :llm-actual-model model-name
             :llm-routing-trace (:routed/trace ask-result)
             :reasoning-effort-resolution reasoning-effort-resolution
             :llm-returned-empty-code? (empty? blocks)
             :assistant-message (:assistant-message ask-result)}
            {:thinking thinking
             :assistant-prose (when goal-continuation answer-md)
             :presentation-content presentation-content
             :goal-continuation goal-continuation
             :presentation-status (:presentation-status ask-result)
             :presentation-repair (:presentation-repair ask-result)
             :blocks blocks
             :final-result (when-not goal-continuation
                             {:final? true
                              :answer (finalize-answer!
                                        environment
                                        ;; A subagent question waits for the person: the turn ends suspended.
                                        (if (and (not (str/blank? answer-md))
                                                 (council/awaits-person? environment))
                                          {:vis/answer-mode :needs-input :answer/text answer-md}
                                          value))})
             :request-health request-health
             :api-usage api-usage
             :prompt-cache (:prompt-cache ask-result)
             :prompt-cache-reusable-tokens prompt-cache-reusable-tokens
             :prompt-cache-continuity prompt-cache-continuity
             :prompt-cache-reuse-kind prompt-cache-reuse-kind
             :duration-ms (or (:duration-ms ask-result) 0)
             :llm-messages messages
             :llm-provider provider
             :llm-model model-name
             :llm-selected-provider (:provider resolved-model)
             :llm-selected-model (some-> (:name resolved-model)
                                         str)
             :llm-actual-provider provider
             :llm-actual-model model-name
             :llm-routing-trace (:routed/trace ask-result)
             :reasoning-effort-resolution reasoning-effort-resolution
             :llm-returned-empty-code? (empty? blocks)
             :assistant-message (or (:assistant-message ask-result)
                                    (when goal-continuation
                                      {:role "assistant"
                                       :content [{:type "text" :text answer-md}]}))}))
        ;; Normal path (tool-call iteration)
        {:thinking thinking
         :assistant-prose assistant-prose
         :presentation-content presentation-content
         :blocks blocks
         :tool-calls tool-calls
         :final-result nil
         :request-health request-health
         :api-usage api-usage
         :prompt-cache (:prompt-cache ask-result)
         :prompt-cache-reusable-tokens prompt-cache-reusable-tokens
         :prompt-cache-continuity prompt-cache-continuity
         :prompt-cache-reuse-kind prompt-cache-reuse-kind
         :duration-ms (or (:duration-ms ask-result) 0)
         :llm-messages messages
         :llm-provider (transcript/actual-llm-provider resolved-model ask-result)
         :llm-model (transcript/actual-llm-model resolved-model ask-result)
         :llm-selected-provider (:provider resolved-model)
         :llm-selected-model (some-> (:name resolved-model)
                                     str)
         :llm-actual-provider (transcript/actual-llm-provider resolved-model ask-result)
         :llm-actual-model (transcript/actual-llm-model resolved-model ask-result)
         :llm-routing-trace (:routed/trace ask-result)
         :reasoning-effort-resolution reasoning-effort-resolution
         :llm-returned-empty-code? (empty? blocks)
         :assistant-message (:assistant-message ask-result)}))))

;; Multi-iteration turn engine helpers

(defn- output-budget-exhausted?
  "True when the iteration failed on Svar's canonical output-budget signal. Svar
   raises it after its own larger-budget re-send, so a smaller next iteration
   recovers, with the larger budget that Svar names when one exists."
  [iteration-error-data]
  (loop-errors/output-budget-exhausted-data? (:data iteration-error-data)))

(defn- llm-provider-error-context
  [iteration iteration-error-data]
  (let
    [output-budget?
     (output-budget-exhausted? iteration-error-data)

     data
     (:data iteration-error-data)

     output-tokens
     (get-in data [:api-usage :output-tokens])

     reasoning-tokens
     (get-in data [:api-usage :output-tokens-details :reasoning])

     message
     (if output-budget?
       (str "Provider stopped the response at its output budget ("
            (or output-tokens "?")
            " output tokens, "
            (or reasoning-tokens "?")
            " of them hidden reasoning)."
            (when (pos? (long (or (:output-budget-resends data) 0)))
              " Svar already re-sent the request once with a larger budget.")
            (when-let [budget (:next-output-budget data)]
              (str " The next request asks for " budget " output tokens.")))
       (str "LLM call failed: " (:message iteration-error-data)))

     hint
     (if output-budget?
       "Do not continue the broad strategy. Use a compact path now: one small probe if essential, otherwise stop, report the exact impediment, and ask for confirmation before more changes. Avoid dumping large maps, file contents, diffs, or repeated diagnostics."
       "Adjust your approach or finish with a plain-prose answer using only observed evidence.")]

    (cond-> {:phase :llm-provider/generate
             :type
             (if output-budget? :llm-provider/output-budget-exhausted :llm-provider/call-failed)
             :iteration (inc (long iteration))
             :message message
             :hint hint}
      output-budget?
      (assoc :output-tokens
        output-tokens :reasoning-tokens
        reasoning-tokens)

      (and output-budget? (:next-output-budget data))
      (assoc :next-output-budget (:next-output-budget data))

      (and (not output-budget?) (:type iteration-error-data))
      (assoc :source-type (:type iteration-error-data)))))

(defn- output-budget-evidence
  "Names the output tokens of the failed reply and the budget its request sent, so
   a person can tell a gateway cap from the model's limit (#464). Nil when the
   provider billed no output tokens."
  [data]
  (let [used
        (get-in data [:api-usage :output-tokens])

        sent
        (:max-output-tokens data)]

    (when (pos-int? used)
      (str " The reply stopped at "
           used
           " output tokens; the request "
           (if (pos-int? sent)
             (str "budget was " sent)
             "sent no budget, so a provider or gateway default applied")
           "."))))

(defn- iteration-error-feedback
  [iteration iteration-error-data user-request]
  (let [llm-provider-error (llm-provider-error-context iteration iteration-error-data)]
    (str "[Iteration "
         (:iteration llm-provider-error)
         "]\n"
         ";; llm-provider-error =\n" (wire/json-str llm-provider-error)
         "\n" (when (output-budget-exhausted? iteration-error-data)
                (str "Original request: " user-request)))))

;; Iteration loop

(def ^:private FRESH_ITER_CARRY
  ;; `:trailer-iters` is a vec of `[key record]` pairs, oldest first: the earlier
  ;; turns' requests, settled steps and answers, this turn's request, then its live
  ;; iterations. NOTHING trims this by token budget: neither `prior-turn-trailer` nor
  ;; the renderer. `max-context-tokens` only feeds the advisory context-pressure
  ;; hint. The sole token-driven reduction is reactive — `context-overflow-recovery`
  ;; after the provider refuses the request.
  {:trailer-iters []})

(def ^:private balanced-reasoning :balanced)

(def ^:private REPEATED_REQUEST_LIMIT
  "How many times one request can go to the model after steps that ran tools. A step
   adds its results to the next request, so a repeated request means that the model
   cannot see its own steps, and it will do the same step again without end (#514)."
  3)

(def ^:private repeated-request-text
  (str "The turn stopped: the model got the same request " REPEATED_REQUEST_LIMIT
       " times after steps that ran tools, so it could not see their results. "
       "The steps ran; the conversation view is not correct. Start a new turn."))

(def ^:private empty-replies-give-up-text
  "Fallback shown only when the provider repeatedly returns an empty reply."
  "The model returned empty replies repeatedly, so the turn was stopped.")

(defn- next-replay-evidence
  "Count the provider output of one attempt that makes a replay unsafe. Reasoning
   is safe to replay; answer text and tool execution are not. Answers nil until
   the first unsafe chunk, then `{:output-phase first-phase :output-chunks n}`.
   #401: the failure card shows this, so a declined replay can be checked."
  [evidence chunk]
  (cond (not= :reasoning (:phase chunk)) (if evidence
                                           (update evidence :output-chunks inc)
                                           {:output-phase (:phase chunk) :output-chunks 1})
        :else evidence))

(defn- next-provider-stream
  "The text that the current provider attempt streamed, after `chunk`. A stopped call
   has no final response, so a cancel keeps only this. A re-send or a fallback starts
   the text again, like the live stream."
  [stream chunk]
  (case (:phase chunk)
    (:provider-retry-reset :provider-fallback)
    {}

    :reasoning
    (cond-> stream
      (some? (:thinking chunk))
      (assoc :reasoning (:thinking chunk)))

    :content
    (cond-> stream
      (some? (:content chunk))
      (assoc :content (:content chunk)))

    stream))

(defn- provider-output-chunk?
  "True after visible assistant output or a tool execution entered the stream.
   Engine lifecycle/progress chunks are safe to replay after a pre-output failure."
  [chunk]
  (case (:phase chunk)
    (:reasoning :content :assistant-prose)
    (boolean (some seq ((juxt :delta :thinking :content :text) chunk)))

    :tool-input
    (pos? (long (or (:chars chunk) 0)))

    (:form-start :tool-start :form-result)
    true

    false))

(defn- emergency-fold-activity
  "Mechanical activity count for the omitted iterations, derived only from the
   tool calls they recorded. `py3` is the only call there is, so the
   COUNT is the whole shape — no tool family is left to name."
  [call-counts scopes]
  (let [n (long (reduce + 0 (keep call-counts scopes)))]
    (when (pos? n) (str n " tool call" (when (not= n 1) "s")))))

(defn- scope-call-counts
  "Named tool calls of each iteration scope in `trailer-iters`, for
   `emergency-fold-activity`. A fold search reads it for every probe."
  [trailer-iters]
  (reduce (fn [counts [_ rec]]
            (let [scope
                  (transcript/iteration-record-scope rec)

                  n
                  (count (keep :name (:tool-calls rec)))]

              (if (and scope (pos? n)) (update counts scope (fnil + 0) n) counts)))
          {}
          trailer-iters))

(def ^:private CONTEXT_OVERFLOW_MARGINS
  "Headroom each rescue leaves under the reported input limit after translating
   rejection counts into local estimator units (`estimator-undercount`). Preflight
   counts are not necessarily provider measurements. The folded message mix differs
   from the original projection; successive margins leave progressively more room."
  [0.9 0.7 0.5])

(def ^:private CONTEXT_OVERFLOW_BLIND_CUTS
  "Fallback targets for an overflow that carries no usable `:input-tokens` or
   `:max-input-tokens` (some providers refuse without measuring).

   With nothing to calibrate against, a rescue can only bisect its OWN estimate, so
   each attempt targets this fraction of the refused request's local size. Still no
   invented factor: the target is purely relative and escalation does the searching."
  [0.5 0.25 0.1])

(defn- overflow-fold-budget
  "Local-estimator budget for the next rescue of a refused request.

   Reported path: `reported-limit` / budget undercount * `margin`, expressed in the
   same units the projection counts. Blind path (no usable rejection counts): `cut`
   of the request's local size. nil means only strict shrinkage can be required."
  [{:keys [reported-tokens reported-limit margin cut]} local-tokens]
  (let [factor (transcript/estimator-undercount reported-tokens local-tokens)]
    (cond (and factor (number? reported-limit) (pos? (long reported-limit)))
          (long (* (/ (double reported-limit) (double factor)) (double (or margin 1.0))))
          (and (number? cut) (number? local-tokens) (pos? (long local-tokens)))
          (long (* (double local-tokens) (double cut)))
          :else nil)))

(defn- smallest-fitting-prefix
  "Return `(project n)` for the smallest `n` in 1..`unit-count` that `fits?`.
   Return `(project unit-count)` when no prefix fits. Folding more only shrinks the
   projection, so double `n` until it fits and binary search the last step. A budget
   fold usually needs one or two units: this costs O(log k) projections, not O(log n)."
  [project fits? unit-count]
  (let [unit-count (long unit-count)]
    (loop [prev 0
           n 1]

      (let [n (min n unit-count)
            candidate (project n)]

        (cond (fits? candidate) (loop [lo (inc prev)
                                       hi (dec n)
                                       best candidate]

                                  (if (> lo hi)
                                    best
                                    (let [mid (quot (+ lo hi) 2)
                                          candidate (project mid)]

                                      (if (fits? candidate)
                                        (recur lo (dec mid) candidate)
                                        (recur (inc mid) hi best)))))
              (= n unit-count) candidate
              :else (recur n (* 2 n)))))))

(defn- emergency-fold-projection
  "Build a provider projection with settled trailer iterations collapsed through the
   same `apply-summaries` path as `fold_session`.

   Folding is GRADUATED: the foldable universe is walked OLDEST first and the search
   keeps the SMALLEST prefix whose projection fits the budget `budget-fn` derives from
   the pending request. A fold spends the least recent context it can; recent
   settled work survives verbatim. After an overflow, each earlier turn is one unit
   with its request and answer, so a chat without tool calls can also shrink. Canonical history and persisted semantic gists
   remain authoritative. Every actual send still repeats Svar's provider-aware
   preflight; a local or usage-anchored estimate is not an exact provider count.

   Every candidate renders with `conversation-options` — `transcript/recall-options`,
   so a blind target keeps the image descriptions on record and no candidate calls
   out for new ones."
  ([base-messages trailer-iters summaries replay-target model budget-fn]
   (emergency-fold-projection base-messages
                              trailer-iters
                              summaries
                              replay-target
                              model
                              budget-fn
                              {}))
  ([base-messages trailer-iters summaries replay-target model budget-fn
    {:keys [count-messages-fn conversation-options reason]}]
   (let [count-messages-fn
         (or count-messages-fn #(svar/count-messages model %))

         universe
         (into []
               (keep (fn [[_ rec]]
                       (transcript/iteration-record-scope rec)))
               trailer-iters)

         boundary-turn
         (fn [rec]
           (when (:turn/boundary rec) (:turn/position rec)))

         scope-turn
         (comp first ctx-engine/scope-key)

         expanded
         (ctx-engine/expand-through summaries
                                    universe
                                    (distinct (keep (comp boundary-turn second) trailer-iters)))

         already-folded
         (into #{} (mapcat #(get % "scopes")) expanded)

         folded-turns
         (into #{} (mapcat #(get % "turns")) expanded)

         live-turn
         (some->> (concat (keep scope-turn universe)
                          (keep (comp boundary-turn second) trailer-iters))
                  seq
                  (apply max))

         ;; Only an overflow rescue folds whole earlier turns, user messages included.
         ;; A chat without tool calls holds almost all of its tokens there, so an
         ;; iteration-only fold cannot shrink it. The budget fold keeps them for the model.
         whole-turns?
         (and (not= :budget reason) (some? live-turn))

         earlier-turn?
         (fn [turn]
           (and whole-turns? turn (< (long turn) (long live-turn))))

         ;; Chronological (the trailer is ordered), so a prefix is always the OLDEST work.
         foldable
         (into []
               (comp (keep (fn [[_ rec]]
                             (if-let [turn (boundary-turn rec)]
                               (when (and (earlier-turn? turn) (not (contains? folded-turns turn)))
                                 {:turn turn})
                               (when-let [scope (transcript/iteration-record-scope rec)]
                                 (when-not (or (contains? already-folded scope)
                                               (earlier-turn? (scope-turn scope)))
                                   {:scope scope})))))
                     (distinct))
               trailer-iters)]

     (when (seq foldable)
       (let [before-messages
             (into
               (vec base-messages)
               (transcript/conversation-suffix trailer-iters replay-target conversation-options))

             before-tokens
             (count-messages-fn before-messages)

             ;; Budget is derived from what the provider actually charged for THIS set,
             ;; so the gate below compares local estimate against local estimate.
             budget
             (budget-fn before-tokens)

             ;; Every probe folds the same trailer with the same summaries and one new
             ;; intent. Index the trailer and resolve the summaries once for the search.
             apply-fold
             (transcript/summary-applier trailer-iters)

             call-counts
             (scope-call-counts trailer-iters)

             project
             (fn [n]
               (let [units
                     (take n foldable)

                     turns
                     (into #{} (keep :turn) units)

                     scopes
                     (into (into #{} (keep :scope) units)
                           (filter #(contains? turns (scope-turn %)))
                           universe)

                     activity
                     (emergency-fold-activity call-counts scopes)

                     intent
                     (cond-> {"scopes" scopes
                              "gist" (str (if (= :budget reason)
                                            "Proactive transport fold omitted "
                                            "Emergency transport fold omitted ")
                                          (when (seq turns)
                                            (str (count turns)
                                                 " earlier turn(s) with their messages and "))
                                          (count scopes)
                                          " settled iteration(s)"
                                          (when (seq activity) (str " (" activity ")"))
                                          (if (= :budget reason)
                                            " at the operating context budget"
                                            " after context overflow")
                                          "; canonical session history remains intact.")}
                       (seq turns)
                       (assoc "turns" turns)

                       live-turn
                       (assoc "at_turn" live-turn))

                     folded-trailer
                     (apply-fold (conj (vec summaries) intent))

                     messages
                     (into (vec base-messages)
                           (transcript/conversation-suffix folded-trailer
                                                           replay-target
                                                           conversation-options))]

                 {:messages messages
                  :scopes scopes
                  :turns turns
                  :summary intent
                  :after-tokens (count-messages-fn messages)}))

             fits?
             (fn [{:keys [after-tokens]}]
               (and (< (long after-tokens) (long before-tokens))
                    (or (nil? budget) (<= (long after-tokens) (long budget)))))

             chosen
             (smallest-fitting-prefix project fits? (count foldable))]

         (when (fits? chosen)
           {:messages (:messages chosen)
            :before-tokens before-tokens
            :after-tokens (:after-tokens chosen)
            :saved-tokens (- (long before-tokens) (long (:after-tokens chosen)))
            :budget-tokens budget
            :folded-scopes (count (:scopes chosen))
            :folded-turns (count (:turns chosen))
            :foldable-scopes (count foldable)
            :scopes (:scopes chosen)
            :summary (:summary chosen)}))))))

(defn- measured-request-estimator
  "Return a measured-prefix estimate, or nil when this route/prefix has no valid anchor."
  [history provider model prompt-cache-context count-messages]
  (let [entry
        (get history [provider (str model)])

        prior
        (:fingerprints entry)

        input
        (:input-tokens entry)

        anchored?
        (and (seq prior)
             (integer? input)
             (pos? (long input))
             (transcript/same-prompt-cache-context? (:prompt-cache-context entry)
                                                    prompt-cache-context))

        priming
        (long (count-messages model []))]

    (fn [messages]
      (when-some [tail (when (and anchored? (transcript/same-message-prefix? entry messages))
                         (subvec (vec messages) (count prior)))]
        (+ (long input) (- (long (count-messages model tail)) priming))))))

(defn- request-context-estimator
  "Estimate pending input from an exact accepted prefix plus its new tail. Cached
   input is included once. Rewrites and changed tools/account/model invalidate usage."
  [history provider model prompt-cache-context & [message-token-counter]]
  (let [count-messages
        (or message-token-counter svar/count-messages)

        measured
        (measured-request-estimator history provider model prompt-cache-context count-messages)]

    (fn [messages]
      (or (measured messages) (long (count-messages model messages))))))

(defn- request-input-token-estimator
  "Validate calibration against the actual Svar route. Nil keeps Svar's prepared-wire
   fallback, rather than replacing it with a canonical-message estimate."
  [history-atom]
  (fn [{:keys [provider-id model messages prompt-cache-context tokenizer]}]
    (let [counter
          (prompt/request-token-counter {:tokenizer tokenizer})

          estimate
          (measured-request-estimator (when history-atom @history-atom)
                                      provider-id
                                      model
                                      prompt-cache-context
                                      counter)]

      (estimate messages))))

(defn- history-fold-projection
  "Return a strictly smaller, fitting projection; never mutate canonical history.
   A carried base is first rebuilt so inherited iterations become foldable. Both
   proactive compaction and overflow recovery use the same graduated fold."
  [{:keys [request-messages base-messages trailer-iters summaries replay-target model
           canonical-base-messages-fn canonical-trailer-iters budget-tokens last-after-tokens
           count-messages-fn conversation-options reason]}]
  (let [count-messages-fn
        (or count-messages-fn #(svar/count-messages model %))

        before-tokens
        (count-messages-fn (or request-messages
                               (into (vec base-messages)
                                     (transcript/conversation-suffix trailer-iters
                                                                     replay-target
                                                                     conversation-options))))

        fits?
        (fn [after]
          (and (< (long after) (long before-tokens))
               (or (nil? budget-tokens) (<= (long after) (long budget-tokens)))
               (or (nil? last-after-tokens) (< (long after) (long last-after-tokens)))))

        canonical-base
        (when canonical-base-messages-fn (vec (canonical-base-messages-fn)))

        base
        (or canonical-base base-messages)

        trailer
        (if canonical-base canonical-trailer-iters trailer-iters)

        canonical
        (when canonical-base
          (into canonical-base
                (transcript/conversation-suffix trailer replay-target conversation-options)))

        canonical-tokens
        (when canonical (count-messages-fn canonical))

        projection
        (or (when (and canonical (fits? canonical-tokens))
              {:messages canonical
               :after-tokens canonical-tokens
               :folded-scopes 0
               :foldable-scopes 0
               :scopes #{}
               :projection-kind :canonical-rebuild})
            (some-> (emergency-fold-projection base
                                               trailer
                                               summaries
                                               replay-target
                                               model
                                               (constantly budget-tokens)
                                               {:count-messages-fn count-messages-fn
                                                :conversation-options conversation-options
                                                :reason reason})
                    (assoc :projection-kind
                      (if (= :budget reason) :proactive-fold :emergency-fold))))]

    (when (and projection (fits? (:after-tokens projection)))
      (cond-> (assoc projection
                :before-tokens before-tokens
                :saved-tokens (- (long before-tokens) (long (:after-tokens projection)))
                :budget-tokens budget-tokens)
        canonical-base
        (assoc :canonical-base-messages
          canonical-base :retry-prompt-base
          :canonical)))))

(defn- pre-request-context-projection
  "Force a fitting history projection at the operating budget, before any send.
   Price the actual pending user/tool input, even on the first resumed iteration.
   This is not an overflow retry and does not consume its bounded rescue budget.
   If immutable input cannot fit, leave the request for normal preflight to reject."
  [{:keys [request-messages model budget-tokens count-messages-fn] :as opts}]
  (let [count-messages-fn (or count-messages-fn #(svar/count-messages model %))]
    (when (and (number? budget-tokens)
               (pos? (long budget-tokens))
               (>= (long (count-messages-fn request-messages)) (long budget-tokens)))
      (some-> (history-fold-projection (assoc opts
                                         :count-messages-fn count-messages-fn
                                         :reason :budget))
              (dissoc :retry-prompt-base)
              (assoc :projection-count-source :request-context-estimate)))))

(defn- context-overflow-recovery!
  "Claim a pre-output overflow rescue and return a strictly smaller request.
   Price the exact refused request and tighten the rejection-derived budget.
   The caller retains a rebuilt base and any transport-only fold intent; persisted
   history and semantic summaries are never changed here."
  [{:keys [error output-started? recovery-state ctx-atom turn-input-tokens request-messages
           base-messages trailer-iters replay-target model conversation-options]
    :as opts}]
  (let [overflow (ex-data error)]
    (when (and (contains? perr/CONTEXT_OVERFLOW_TYPES (:type overflow)) (not @output-started?))
      (let [{:keys [attempts last-after-tokens]}
            (swap! recovery-state update :attempts (fnil inc 0))
            attempt (long attempts)]

        (when (<= attempt (count CONTEXT_OVERFLOW_MARGINS))
          (transcript/stamp-utilization! ctx-atom
                                         (ctx-engine/utilization (:input-tokens overflow)
                                                                 (:max-input-tokens overflow)
                                                                 turn-input-tokens
                                                                 (loop-router/context-fold-budget
                                                                   (:max-input-tokens overflow)
                                                                   model)))
          (let [before-tokens (svar/count-messages model
                                                   (or request-messages
                                                       (into (vec base-messages)
                                                             (transcript/conversation-suffix
                                                               trailer-iters
                                                               replay-target
                                                               conversation-options))))
                budget (overflow-fold-budget {:reported-tokens (:input-tokens overflow)
                                              :reported-limit (:max-input-tokens overflow)
                                              :margin (nth CONTEXT_OVERFLOW_MARGINS (dec attempt))
                                              :cut (nth CONTEXT_OVERFLOW_BLIND_CUTS (dec attempt))}
                                             before-tokens)]

            (when-let [projection (history-fold-projection (assoc opts
                                                             :budget-tokens budget
                                                             :last-after-tokens last-after-tokens))]
              (swap! recovery-state assoc :last-after-tokens (:after-tokens projection))
              (merge projection
                     (transcript/context-overflow-token-data overflow)
                     {:attempt attempt
                      :projection-count-source :svar-message-estimate
                      :projection-counted-from :request-messages
                      :estimator-undercount (transcript/estimator-undercount (:input-tokens
                                                                               overflow)
                                                                             before-tokens)}))))))))

(def ^:private live-voice-projection-prompt
  (str
    "This turn is a hands-free conversation with a screen. Write assistant output as JSON lines, not ordinary prose. "
    "Use one complete JSON object per line. End each record with a newline. Omit record IDs. "
    "For conversation, use {\"type\":\"conversation\",\"text\":\"Your words\",\"phase\":\"answer\"}. "
    "The same text is displayed and spoken. Use phase progress for verified updates before tool calls. "
    "Each final reply must contain an answer conversation, even after earlier progress. State the outcome, caveats, or a question. "
    "Use at most 400 characters per conversation. Split longer conversation into separate records. "
    "Keep conversation plain: no Markdown, code, URLs, citations, hidden reasoning, secrets, or tool narration. "
    "For screen-only content, use {\"type\":\"visual\",\"markdown\":\"Screen content\"}. "
    "Keep diagrams, code, documents, and attachment links in visual records. Escape newlines inside JSON strings. "
    "Use at most 65536 characters and 256 records in each reply. Never wrap records in a code fence. "
    "Only when the user requests silence, use {\"type\":\"silence\",\"reason\":\"user_requested\"} instead of conversation. "
    "Never combine silence and conversation. Visual records alone do not complete a reply. "
    "Each complete record is immutable. Put corrections in new records. Do not repeat earlier conversation at completion. "
    "Before claiming success, check the actual result. Do not describe generated speech as heard. "
    "Keep ordinary permissions, tools, and approvals unchanged."))

(defn- voice-system-prompt
  [system-prompt turn-features]
  (if (and (true? (get turn-features "voice_projection"))
           (true? (get turn-features "voice_segments")))
    (str (when-not (str/blank? (str system-prompt)) (str system-prompt "\n\n"))
         live-voice-projection-prompt)
    system-prompt))

(defn- with-council-execution
  "Keep publication identity and references in execution state across provider
   retries. Detach them before persistence, and clear them on every exit without
   clearing a newer execution installed by another worker."
  [environment active iteration-key f]
  (if-not active
    (f)
    (let [identity
          {:activation-id (:activation-id active) :iteration-key iteration-key}

          current?
          (fn [state]
            (= identity (select-keys (:council state) (keys identity))))

          detach
          (fn [state]
            (if (current? state) (dissoc state :council) state))]

      (ctx-loop/set-turn-state! environment :council (assoc identity :publications []))
      (try (let [result
                 (f)

                 _
                 (when-not (::loop-errors/iteration-error result)
                   (council/acknowledge-input! (:db-info environment)
                                               (str (:session-id environment))
                                               active
                                               iteration-key))

                 state
                 (first (swap-vals! (:turn-state-atom environment) detach))]

             (when-not (current? state)
               (tel/log! {:level :warn
                          :id ::council-execution-superseded
                          :data {:session-id (str (:session-id environment))}}))
             (assoc result
               :council-publications (when (current? state)
                                       (get-in state [:council :publications]))))
           (finally (ctx-loop/swap-turn-state! environment detach))))))

(defn- store-trace!
  "Append one exact trace entry to the turn-local disk journal; retain only its offset."
  [^java.io.RandomAccessFile journal entry]
  (let [offset (.length journal)
        ^bytes frame (storage-codec/encode entry)]
    (.seek journal offset)
    (.writeInt journal (alength frame))
    (.write journal frame)
    offset))

(defn- read-trace
  [^java.io.RandomAccessFile journal entry]
  ;; The terminal entry never becomes carry: preserve it directly, including native
  ;; terminal diagnostics that can contain live callbacks and cannot be serialized.
  (if (integer? entry)
    (do (.seek journal (long entry))
        (let [frame (byte-array (.readInt journal))]
          (.readFully journal frame)
          (storage-codec/decode frame)))
    entry))

(defn- with-trace-store
  "Keep trace bodies on disk until the terminal response needs its transient snapshot.
   The offsets belong to this turn only. A restart discards an unfinished journal."
  [f]
  (let [path (java.nio.file.Files/createTempFile (.toPath (paths/temp-dir))
                                                 "vis-turn-trace-"
                                                 ".visj"
                                                 (make-array java.nio.file.attribute.FileAttribute
                                                             0))]
    (try (with-open [journal (java.io.RandomAccessFile. (.toFile path) "rw")]
           (update (f journal) :trace #(mapv (partial read-trace journal) %)))
         (finally (java.nio.file.Files/deleteIfExists path)))))

(def ^:private RECORDING_STALL_MS
  "How long a turn waits for recordings while the speech worker reports no progress."
  300000)

(defn- transcribe-turn-attachments
  "Join recordings while the speech worker makes progress, without charging local
   speech time to the provider watchdog. Each new percent reaches the live ticker."
  [rows {:keys [hooks cancel-atom cancel-token]}]
  (let [on-chunk (:on-chunk hooks)
        _ (when (and on-chunk (some audio-transcribe/awaits-words? rows))
            (on-chunk {:phase :attachment-transcription :iteration 1}))
        transcribed (audio-transcribe/transcribe-attachments
                      rows
                      (cond-> {:stall-ms RECORDING_STALL_MS
                               :cancelled? #(or (some-> cancel-atom
                                                        deref)
                                                (cancellation/cancelled? cancel-token))}
                        on-chunk
                        (assoc :on-progress
                          #(on-chunk {:phase :attachment-transcription
                                      :iteration 1
                                      :transcription %}))))]
    (when (some #(and (attachments/audio-media-type? (:media-type %))
                      (= audio-transcribe/PENDING (:transcription-status %)))
                transcribed)
      (throw (ex-info (str "Recording transcription made no progress for 5 minutes. "
                           "It continues in the background; the transcript will be saved "
                           "when ready. Try again once it appears.")
                      {:type :vis/recording-transcription-stalled :stall-ms RECORDING_STALL_MS})))
    transcribed))

(defn- request-extra-body
  "The caller's `extra-body` for one request to `resolved-model`: the turn's
   `verbosity` setting becomes `text.verbosity` when that model accepts one and
   the caller named none, and fast service tiers stay on their provider's router
   entry (see [[loop-router/provider-extra-body]])."
  [extra-body resolved-model]
  (let [verbosity (when (and (transcript/verbosity-configurable? resolved-model)
                             (nil? (get-in extra-body ["text" "verbosity"])))
                    (some-> (toggles/value-of "verbosity")
                            name))]
    (loop-router/provider-extra-body (cond-> extra-body
                                       verbosity
                                       (assoc-in ["text" "verbosity"] verbosity)))))

(defn- prepare-turn
  "Resolves what a turn holds constant across its iterations: the routed environment,
   the model and reasoning defaults, the stable prompt, the prompt bases, the turn
   accounting and the chunk and hook emitters. Answers the turn map the iteration
   stages read."
  [environment user-request
   {:keys [system-prompt session-turn-id
           ;; The limit feeds pressure hints and the pre-request budget gate;
           ;; canonical history itself is never trimmed.
           max-context-tokens hooks cancel-atom cancel-token reasoning-default routing extra-body
           reasoning-effort preferred-reasoning-effort turn-features workspace-overrides resume
           request-kind council-entry-id]
    trace-store ::trace-store}]
  (let [system-prompt
        (str (voice-system-prompt system-prompt turn-features)
             (some->> (goals/system-prompt environment)
                      (str "\n\n")))

        trusted-task-id
        (when (and (= :council request-kind) council-entry-id)
          (let [db (:db-info environment)
                parent (:parent_id (agents/info db (:session-id environment)))]
            (when (and parent (= (str parent) (:author_session_id (persistance/db-council-get db council-entry-id))))
              council-entry-id)))

        environment
        (cond-> environment
          trusted-task-id
          (assoc :agent/task-entry-id trusted-task-id)
          (seq turn-features)
          (assoc :turn/features turn-features)

          (seq workspace-overrides)
          (merge workspace-overrides)

          true
          (update :router loop-router/fast-mode-router extra-body turn-features)

          ;; Surface the cancellation token on the environment
          ;; so `run-python-code` can call
          ;; `cancellation/on-cancel!` to register a hard
          ;; `.cancel(true)` on the Python worker future.
          ;; Without this the UI cancel flag (already flipped
          ;; by `vis/cancel!`) only reaches the outer turn
          ;; future; the inner Python worker keeps spinning,
          ;; pins a thread and starves the input loop until
          ;; the eval timeout fires.
          cancel-token
          (assoc :cancel-token cancel-token)

          cancel-atom
          (assoc :cancel-atom cancel-atom)

          ;; Per-turn context surfaced to engine hooks and
          ;; render-time diagnostics.
          true
          (assoc :turn/user-request
            user-request :turn/system-prompt
            system-prompt))

        goal-at-turn-start
        (goals/check-goal environment)

        resolved-model
        (loop-router/resolve-effective-model (:router environment))

        effective-model
        (:name resolved-model)

        _
        (assert effective-model "Router must resolve a root model")

        ;; Clear any sticky best-answer from a PRIOR turn (the atom lives on the
        ;; per-session env) so this turn's cancel-fallback and its answer only ever
        ;; surface what THIS turn actually produced. The subagent handoff marks
        ;; are per turn too: only a turn that used the last iteration gets a handoff.
        _
        (some-> (:turn-state-atom environment)
                (swap! assoc :best-answer
                  nil
                  :agent-claimed? false
                  :agent-handoff? false
                  :agent-handoff-renewed? false))

        has-reasoning?
        (and (nil? reasoning-effort) (transcript/reasoning-effort-configurable? resolved-model))

        base-reasoning-level
        (or (loop-router/normalize-reasoning-level reasoning-default) balanced-reasoning)

        ;; Activate extensions ONCE per session turn. Threaded through both
        ;; the prompt message assembler (core, environment, extension messages)
        ;; and the per-iteration ext hint collector - activation-fn never
        ;; re-fires inside the loop.
        active-exts
        (prompt/active-extensions environment)

        _extensions-snapshot
        (prompt/extensions-snapshot active-exts)

        _
        (perf/timed :turn/sync-symbols
                    (loop-env/sync-active-extension-symbols! environment active-exts))

        session-snapshot
        (fn []
          {:id (:session-id environment)
           :title (some-> (:session-title-atom environment)
                          deref
                          str
                          str/trim
                          not-empty)
           :turn-id session-turn-id
           :user-request user-request})

        _session-base
        (session-snapshot)

        turn-position
        (perf/timed :turn/position (transcript/session-turn-position environment session-turn-id))

        previous-usage
        (perf/timed :turn/previous-usage (transcript/previous-request-usage environment session-turn-id))

        ;; Turn identity must be current before the frozen context and the first
        ;; user message are assembled. This makes every turn boundary explicit on
        ;; iteration 1 rather than waiting for the first tool-result delta.
        _turn-sync
        (when-let [ctx-atom (:ctx-atom environment)]
          (swap! ctx-atom ctx-engine/enter-turn (or turn-position 1)))

        ;; Standing session context (workspace/env/routing/tools) baked into the
        ;; cached system prefix ONCE PER PROCESS and FROZEN (`:standing-ctx-atom`).
        ;; Re-rendering it per turn would change the cached prefix on any state
        ;; change and bust the prompt cache; instead the block is frozen and every
        ;; change rides as an appended `session[...] = …` delta. First turn seeds
        ;; it; later turns reuse the frozen block. (A fresh process renders fresh —
        ;; cold cache anyway.)
        standing-ctx-atom
        (:standing-ctx-atom environment)

        ;; A block rendered now is current: no earlier delta can be missing from it. A
        ;; block saved before `:block-map` existed cannot tell which keys the model holds,
        ;; so it is rendered again once.
        fresh-block?
        (boolean (and standing-ctx-atom (not (contains? @standing-ctx-atom :block-map))))

        _
        (when fresh-block?
          (let [baseline (ctx-loop/render-block! environment ctx-renderer/ctx-static-map)]
            (reset! standing-ctx-atom
              {:block (ctx-loop/render-block! environment ctx-renderer/render-ctx-static)
               :baseline baseline
               :block-map baseline})))

        static-context-str
        (or (:block (some-> standing-ctx-atom
                            deref))
            (ctx-loop/render-block! environment ctx-renderer/render-ctx-static))

        ;; Delta baseline = the LAST-EMITTED map, carried ACROSS turns via
        ;; standing-ctx-atom (NOT re-seeded per turn). Each iter diffs the current
        ;; util-inclusive map against it and appends `session[...] = …` on change.
        last-context-atom
        (atom (or (:baseline (some-> standing-ctx-atom
                                     deref))
                  (ctx-loop/render-block! environment ctx-renderer/ctx-static-map)))

        ;; A child starts every request from the parent handoff: a fold or a later turn
        ;; rebuilds the same prefix, never from a copy of the parent's turns.
        stable-prompt-messages-for
        (fn [session-context]
          (let [db (:db-info environment)
                child (agents/info db (:session-id environment))
                parent-id (or (:parent_id child) (:leader_id child))
                parent-runtime (some->> parent-id (persistance/db-get-session db) :runtime-id)]
            ;; A prefix that names a different runtime cannot be sent with this guest's tool.
            (or (when (and child (= (runtime/session-runtime-id environment)
                                    (runtime/session-runtime-id {:runtime-id parent-runtime})))
                  (agents/stable-prefix environment
                                        session-context
                                        (prompt/subagent-extensions-message environment
                                                                            active-exts)))
                (prompt/assemble-stable-prompt-messages environment
                                                        {:system-prompt system-prompt
                                                         :active-extensions active-exts
                                                         :session-context session-context
                                                         :subagent? (some? child)}))))

        stable-prompt-messages
        (do
          ;; The first prompt must describe the tools that the session bound.
          (when (and (:runtime/guest environment) (runtime/enterable? environment))
            (runtime/context environment))
          (stable-prompt-messages-for static-context-str))

        ;; Image attachments: paths of readable image files mentioned in the
        ;; user message (terminal drop pastes the path) become multimodal
        ;; blocks on the initial user message. Engine-side so every channel
        ;; gets the same behavior; never throws.
        user-attachments
        (let [disk
              (try (attachments/collect-user-images user-request
                                                    {:workspace-root (:workspace/root environment)})
                   (catch Throwable t
                     (tel/log!
                       {:level :warn :id ::user-image-scan-failed :data {:error (ex-message t)}})
                     {:attached [] :skipped []}))]
          ;; INLINE (web/API) uploads — validated in prepare-turn-context and
          ;; carried on the env — ride AHEAD of disk-scanned images; both feed
          ;; the same multimodal assemble seam.
          ;; A RECORDING carries no pixels and no wire takes it, so the local
          ;; speech engine turns it into its own words — once, content-keyed. This
          ;; is the ONE place that waits for them, because this is where they are
          ;; read: the manifest quotes them where the audio cannot go.
          {:attached (transcribe-turn-attachments
                       (into (vec (:user/attachments environment)) (:attached disk))
                       {:hooks hooks :cancel-atom cancel-atom :cancel-token cancel-token})
           :skipped (into (vec (:user/skipped-attachments environment)) (:skipped disk))})

        _
        (when (seq (:attached user-attachments))
          (tel/log! {:level :info
                     :id ::user-images-attached
                     :data {:count (count (:attached user-attachments))
                            :paths (mapv :path (:attached user-attachments))
                            :skipped (mapv :path (:skipped user-attachments))}
                     :msg "attached user-message images"}))

        ;; Resolve once for both image capability and the first-turn utilization
        ;; ceiling. The previous persisted request is the only real measurement
        ;; available before iteration 1.
        initial-resolved-model
        (loop-router/resolve-effective-model (:router environment) (or routing {}))

        ;; Subagents inherit the model that this turn calls, also without a session pick.
        _
        (ctx-loop/set-turn-state! environment
                                  :route
                                  {:provider (some-> (:provider initial-resolved-model)
                                                     name)
                                   :model (:name initial-resolved-model)})

        initial-extra-body
        (request-extra-body extra-body initial-resolved-model)

        ;; Each request hashes its current credentials into this identity. The shared
        ;; router can hold a token that a refresh replaced, so hydrate it the same way.
        initial-prompt-cache-context
        (transcript/resolved-prompt-cache-context (loop-router/hydrate-environment-router environment)
                                                  initial-resolved-model
                                                  routing
                                                  initial-extra-body)

        initial-target-vision?
        (or (empty? (:attached user-attachments))
            (transcript/target-supports-vision? (transcript/replay-context initial-resolved-model)))

        ;; Price the first request with the routed budget the loop uses, not the
        ;; catalog's raw window. A route Svar cannot price keeps the catalog window;
        ;; the request itself reports that failure.
        initial-request-budget
        (try (loop-router/resolved-context-budget environment
                                                  initial-resolved-model
                                                  routing
                                                  initial-extra-body)
             (catch clojure.lang.ExceptionInfo _ nil))

        initial-context-limit
        (loop-router/iteration-context-limit max-context-tokens
                                             nil
                                             initial-resolved-model
                                             initial-request-budget)

        initial-fold-budget
        (loop-router/iteration-fold-budget max-context-tokens
                                           nil
                                           initial-resolved-model
                                           initial-request-budget)

        _initial-utilization
        (when-let [ctx-atom (:ctx-atom environment)]
          ;; Restore the same whole-session operation count used by usage stats.
          ;; Live fold execution increments it before rendering the next delta;
          ;; neither a printed receipt nor a provider measurement is required.
          (when-let [sid (:session-id environment)]
            (swap! ctx-atom assoc
              "engine_fold_count"
              (long (persistance/db-session-fold-count (:db-info environment) sid))))
          (if-let [measured (ctx-engine/utilization (:last-request-tokens previous-usage)
                                                    initial-context-limit
                                                    0
                                                    initial-fold-budget)]
            (transcript/stamp-utilization! ctx-atom measured)
            (swap! ctx-atom (fn [ctx]
                              (if (get ctx "engine_utilization")
                                ctx
                                (assoc ctx
                                  "engine_utilization"
                                  {"last_request_tokens" 0
                                   "turn_total_tokens" 0
                                   "auto_compress_above" initial-fold-budget
                                   "model_input_limit" (long initial-context-limit)
                                   "saturation" 0
                                   "headroom_tokens" (long initial-context-limit)
                                   "measured" false}))))))

        ;; One snapshot gives the boundary and the baseline after it, so the app
        ;; notes that the boundary shows never come back as an iteration delta.
        ;; Every key that the model can hold: the last emitted map and the frozen block.
        old-context-keys
        (keys @last-context-atom)

        ;; The state that the last request showed, before this boundary changes it.
        held-context
        @last-context-atom

        turn-boundary
        (ctx-loop/render-block! environment #(ctx-renderer/turn-boundary % @last-context-atom))

        turn-context
        (:text turn-boundary)

        _
        (when turn-boundary
          (reset! last-context-atom (:baseline turn-boundary))
          (some-> standing-ctx-atom
                  (swap! assoc :baseline (:baseline turn-boundary))))

        ;; A blind target does not lose the user's screenshot: a sighted model on the
        ;; foreground provider gets first refusal before the rest of the fleet. It turns
        ;; each image into text once (the description is content-keyed), and the report
        ;; rides the manifest where the image blocks would have been.
        initial-image-descriptions
        (when-not initial-target-vision?
          (vision-describe/describe-attachments (:router environment)
                                                user-request
                                                (:attached user-attachments)
                                                (:provider initial-resolved-model)))

        ;; This turn's request opens its part of the trailer. An exact carried
        ;; prefix appends the same messages after the prior request instead.
        turn-messages
        (fn [turn-context]
          (prompt/assemble-initial-messages {:initial-user-content user-request
                                             :turn-context turn-context
                                             :user-images (:attached user-attachments)
                                             :skipped-images (:skipped user-attachments)
                                             :vision? initial-target-vision?
                                             :image-descriptions initial-image-descriptions}))

        current-turn-messages
        (turn-messages turn-context)

        ;; The canonical base is the stable system prefix alone: the trailer
        ;; carries the conversation, earlier turns included. A large fold rebases
        ;; the standing block inside the turn. The canonical rewrite that the fold
        ;; forces carries the new block, so the next turn keeps the same prefix.
        canonical-stable-atom
        (atom [static-context-str stable-prompt-messages])

        canonical-messages
        (fn []
          (let [session-context
                (or (:block (some-> standing-ctx-atom
                                    deref))
                    static-context-str)

                [built-for messages]
                @canonical-stable-atom]

            (if (= session-context built-for)
              (vec messages)
              (let [messages (stable-prompt-messages-for session-context)]
                (reset! canonical-stable-atom [session-context messages])
                (vec messages)))))

        summaries-at-turn-start
        (transcript/current-session-summaries environment)

        ;; A running turn keeps the route it was submitted with: a manual pick waits for
        ;; the next turn. Only a route command issued after this point (agent routing,
        ;; the authentication rescue) moves it, at the next model request.
        route-command-at-turn-start
        (session-model/route-command (:session-id environment))

        prompt-cache-state
        (transcript/load-prompt-cache-state (:db-info environment) (:session/state-id environment))

        _
        (when-not prompt-cache-state
          (transcript/log-prompt-cache-checkpoint-miss! (:db-info environment)
                                                        (:session/state-id environment)
                                                        turn-position))

        resumed-message-base
        (transcript/resumable-prompt-message-base prompt-cache-state
                                                  (:provider initial-resolved-model)
                                                  (:name initial-resolved-model)
                                                  initial-prompt-cache-context
                                                  (or turn-position 1)
                                                  summaries-at-turn-start
                                                  stable-prompt-messages
                                                  current-turn-messages)

        ;; The canonical tail has no context deltas; the next boundary states them.
        checkpoint-baseline
        (when (and resumed-message-base (contains? (get-in prompt-cache-state [:entry :completed-turn])
                                                   :canonical-tail))
          (get-in prompt-cache-state [:standing-ctx :baseline]))

        ;; A miss replays earlier turns from the store, without their step deltas, so the
        ;; boundary restates the whole state that they carried.
        ;; A carried prefix holds the deltas of the earlier requests, but the stored steps
        ;; of a parked turn come back without theirs: the boundary states each change
        ;; since the last request.
        restated-boundary
        (when (and turn-boundary
                   (or (nil? resumed-message-base) resume checkpoint-baseline)
                   (not (and fresh-block? (nil? resumed-message-base))))
          (ctx-loop/render-block! environment
                                  #(ctx-renderer/restated-turn-boundary %
                                                                        (cond checkpoint-baseline nil
                                                                               resumed-message-base held-context
                                                                               :else (:block-map @standing-ctx-atom))
                                                                         (if checkpoint-baseline
                                                                           (distinct (concat old-context-keys
                                                                                             (keys checkpoint-baseline)))
                                                                           old-context-keys))))

        current-turn-messages
        (if restated-boundary
          (do (reset! last-context-atom (:baseline restated-boundary))
              (some-> standing-ctx-atom
                      (swap! assoc :baseline (:baseline restated-boundary)))
              (turn-messages (:text restated-boundary)))
          current-turn-messages)

        ;; The carried request ends with this turn's messages: give it the new boundary.
        resumed-message-base
        (if (and resumed-message-base restated-boundary)
          (update resumed-message-base
                  :messages
                  (fn [messages]
                    (into (subvec (vec messages)
                                  0
                                  (- (count messages) (count (turn-messages turn-context))))
                          current-turn-messages)))
          resumed-message-base)

        message-base-atom
        (atom
          (or resumed-message-base
              {:messages (canonical-messages) :summaries summaries-at-turn-start :resumed? false}))

        ;; Transport folds survive subsequent iterations without changing the semantic ledger.
        emergency-summaries-atom
        (atom [])

        ;; Transport projections: folds and canonical rebuilds. Each one can drop the
        ;; steps that carried session deltas.
        transport-projections-atom
        (atom 0)

        ;; The transport projections whose removed deltas a step result already restated.
        restated-transport-folds-atom
        (atom 0)

        compact-trailer
        (fn [entries]
          (transcript/apply-summaries entries
                                      (into @emergency-summaries-atom
                                            (transcript/current-session-summaries environment))))

        initial-messages
        (:messages @message-base-atom)

        ;; Token totals and accrued cost of this turn, folded by `loop.accounting`.
        ;; Context pressure uses the latest single-call input, not cumulative turn
        ;; billing. On the first iteration, seed it from the session's latest
        ;; persisted request.
        accounting-atom
        (atom (accounting/initial-usage previous-usage))

        ;; Every response is priced by the model and provider that ACTUALLY served
        ;; it (svar may fall back mid-turn; the health gate can make
        ;; selected≠actual), so a turn served by a free local model never bills at
        ;; the selected model's rates. The turn's resolved route prices responses
        ;; that name none, and the whole turn when no response was priced.
        turn-pricing
        (accounting/pricing effective-model
                            (:provider initial-resolved-model)
                            extra-body
                            turn-features)

        ;; Svar owns the metric, including route/scope isolation, the rolling window,
        ;; and freshness. Vis retains only the latest wire-ready snapshot for this turn.
        prompt-cache-status-atom
        (atom nil)

        note-prompt-cache-status!
        (fn [status]
          (when (map? status)
            (let [wire-status (wire/->wire status)]
              (reset! prompt-cache-status-atom wire-status)
              (transcript/stamp-prompt-cache-status! (:ctx-atom environment) status))))

        ;; `:on-chunk` is a per-reasoning-chunk streaming hook fired
        ;; from svar's stream callback. It fires dozens of times per
        ;; iteration, not at lifecycle boundaries. Lifecycle callbacks
        ;; now use namespaced `:ext/hooks` phases; on-chunk stays the
        ;; high-frequency streaming-only surface.
        on-chunk
        (:on-chunk hooks)

        emit-hook!
        (fn [hook-fn payload log-message]
          ;; Single-fn caller-hook helper, used by
          ;; on-chunk only.
          (when hook-fn
            (try (hook-fn payload)
                 (catch Exception e
                   (tel/log! {:level :warn :data (loop-errors/format-exception-short e)}
                             log-message)))))]

    {:accounting-atom accounting-atom
     :active-exts active-exts
     :base-reasoning-level base-reasoning-level
     :cancel-atom cancel-atom
     :canonical-messages canonical-messages
     :compact-trailer compact-trailer
     :current-turn-messages current-turn-messages
     :trusted-task-id trusted-task-id
     :emergency-summaries-atom emergency-summaries-atom
     :restated-transport-folds-atom restated-transport-folds-atom
     :transport-projections-atom transport-projections-atom
     :emit-hook! emit-hook!
     :environment environment
     :extra-body extra-body
     :goal-at-turn-start goal-at-turn-start
     :has-reasoning? has-reasoning?
     :initial-messages initial-messages
     :last-context-atom last-context-atom
     :max-context-tokens max-context-tokens
     :message-base-atom message-base-atom
     :note-prompt-cache-status! note-prompt-cache-status!
     :on-chunk on-chunk
     :preferred-reasoning-effort preferred-reasoning-effort
     :prompt-cache-status-atom prompt-cache-status-atom
     :reasoning-effort reasoning-effort
     :route-command-at-turn-start route-command-at-turn-start
     :routing routing
     :session-turn-id session-turn-id
     :stable-prompt-messages stable-prompt-messages
     :standing-ctx-atom standing-ctx-atom
     :summaries-at-turn-start summaries-at-turn-start
     :last-cache-request (volatile! nil)
     :take-user-input (:take-user-input hooks)
     :park-requested? (:park-requested? hooks)
     :resume resume
     :trace-store trace-store
     :turn-position turn-position
     :turn-pricing turn-pricing
     :user-request user-request}))

(defn- start-turn!
  "Publishes the turn-start state and answers the first loop state. Its trailer holds
   the earlier turns' conversation, then this turn's own request. A resumed parked
   turn (`resume` is `{:clean? bool}`) also gets its stored steps and continues its
   step count after them."
  [{:keys [current-turn-messages environment initial-messages resume session-turn-id
           summaries-at-turn-start turn-position user-request]}]
  ;; Turn-start state.
  ;;
  ;; The Python `context` dict is bound separately from tool bindings. The
  ;; visible `<context>` block and live dict share the same projection; see
  ;; ctx-loop/session-snapshot for the read-only guarantee.
  ;; Seed turn-scoped fields on the single turn-state-atom in one swap.
  (ctx-loop/set-turn-state! environment
                            :iteration-id nil
                            :session-turn-id session-turn-id
                            :session-turn-state-id (:state-id
                                                     (last (persistance/db-list-session-turn-states
                                                             (:db-info environment)
                                                             session-turn-id)))
                            :user-request user-request
                            :turn-position (or turn-position 1)
                            :iteration nil
                            :form-idx nil
                            ;; FORCING plan-gate: distinct files mutated THIS turn (reset each turn).
                            ;; The 2nd distinct file without an approved plan arms the gate.
                            :files-mutated #{})
  ;; Archive hot symbols only after a successful answer. Earlier turns enter as their
  ;; requests, settled steps and answers, never with provider-native reasoning.
  (let [position
        (or turn-position 1)

        prior-turns
        (try (transcript/prior-turn-trailer environment
                                            session-turn-id
                                            position
                                            summaries-at-turn-start)
             (catch Throwable t
               (tel/log!
                 {:level :warn
                  :id ::prior-turn-trailer-failed
                  :data {:error (ex-message t)}
                  :msg
                  "Earlier turns could not be loaded; the first request carries only this turn"})
               nil))

        resumed
        (when resume
          (transcript/resumed-turn-steps environment session-turn-id position (:clean? resume)))]

    (when (and resumed (council/enabled? environment))
      (let [db
            (:db-info environment)

            sid
            (str (:session-id environment))]

        (when-let [{:keys [group-id input-state]} (get (council/runtime db sid) sid)]
          (council/restore-input! db
                                  sid
                                  group-id
                                  input-state
                                  (keep (comp :council-input second) (:steps resumed))
                                  session-turn-id))))
    (merge {:iteration (:iteration resumed 0) :messages initial-messages :trace []}
           FRESH_ITER_CARRY
           {:trailer-iters (into (conj (vec prior-turns)
                                       [(str "t" position "/request")
                                        {:turn/boundary :request
                                         :turn/position position
                                         :turn/current? true
                                         :turn/messages (vec current-turn-messages)}])
                                 (:steps resumed))})))

(defn- halted-turn
  "The final result when the turn stops before its next iteration: cancelled, halted
   by its goal, parked for a gateway replacement or refused an iteration slot. Answers
   nil to run the iteration, after publishing its number unless a goal halts the turn.
   A parked turn has no answer: a later process resumes it after its stored steps."
  [{:keys [accounting-atom cancel-atom environment goal-at-turn-start park-requested? turn-pricing]}
   {:keys [iteration trace]}]
  (let [goal-halt (goals/request-halt-result environment goal-at-turn-start)]
    (when-not goal-halt (ctx-loop/set-turn-state! environment :iteration (inc (long iteration))))
    (cond (when cancel-atom @cancel-atom)
          (do (log-stage! :error
                          iteration
                          {:reason :cancelled
                           :cancel-source (cancellation/cancel-reason (:cancel-token environment))})
              ;; Sticky best-answer: surface the latest non-blank answer
              ;; this turn produced instead of a blank answer.
              (let [sticky (some-> (:turn-state-atom environment)
                                   deref
                                   :best-answer
                                   :value)
                    result (merge {:answer sticky
                                   :status :cancelled
                                   :status-id (loop-router/status->id :cancelled)
                                   :trace trace
                                   :iteration-count iteration}
                                  (accounting/turn-cost @accounting-atom turn-pricing))]

                result))
          goal-halt (merge goal-halt
                           {:status-id (loop-router/status->id (:status goal-halt))
                            :answer (if (= :success (:status goal-halt))
                                      (finalize-answer! environment (:answer goal-halt))
                                      (:answer goal-halt))
                            :trace trace
                            :iteration-count iteration}
                           (accounting/turn-cost @accounting-atom turn-pricing))
          (when park-requested? (park-requested?))
          (do (log-stage! :info iteration {:reason :parked})
              (merge {:status :parked
                      :status-id (loop-router/status->id :parked)
                      :park-clean? true
                      :trace trace
                      :iteration-count iteration}
                     (accounting/turn-cost @accounting-atom turn-pricing)))
          (not (agents/claim-iteration! environment))
          ;; The last report of the child stays in the answer, so the parent gets a handoff
          ;; and not only the stop reason.
          (let [sticky (:value (:best-answer (ctx-loop/read-turn-state environment)))]
            (merge {:status :error
                    :status-id (loop-router/status->id :error)
                    :answer (agents/refusal-answer environment sticky)
                    :trace trace
                    :iteration-count iteration}
                   (accounting/turn-cost @accounting-atom turn-pricing))))))

(defn- plan-request
  "Plans the iteration's request: the route, the model and reasoning level, the
   provider extra body and the context budget."
  [{:keys [base-reasoning-level environment extra-body has-reasoning? llm-provider
           max-context-tokens route-command-at-turn-start routing user-request]
    :as state}]
  (let [route-change
        (perf/timed :plan/routing-change
                    (agents/routing-change environment route-command-at-turn-start))

        environment
        (if route-change
          (assoc environment :router (agents/restrict-router environment (loop-router/get-router)))
          environment)

        environment
        (perf/timed :plan/router (loop-router/hydrate-environment-router environment))

        routing
        (if route-change
          (merge (dissoc routing :provider :model)
                 (some-> (:preference route-change)
                         (update :provider keyword)))
          routing)

        environment
        (perf/timed :plan/model-metadata
                    (loop-router/hydrate-request-model-metadata environment routing))

        pre-resolved-model
        (perf/timed :plan/resolve-model
                    (loop-router/resolve-model-info (:router environment)
                                                    (:provider routing)
                                                    (:model routing)))

        raw-reasoning-level
        (when has-reasoning? base-reasoning-level)

        reasoning-level
        (loop-router/casual-reasoning-level pre-resolved-model user-request raw-reasoning-level)

        next-output-budget
        (get-in llm-provider [:error :next-output-budget])

        ;; The compact recovery after an output-budget failure asks for the larger
        ;; budget that Svar named, so the cap that stopped the failed request
        ;; cannot stop it again (#464).
        iteration-extra-body
        (cond-> (request-extra-body extra-body pre-resolved-model)
          next-output-budget
          (assoc "max_tokens" next-output-budget))

        ;; The window the NEXT request is actually measured against —
        ;; the rescued peer's when this turn moved, else the pin's.
        ;; Priority and history live on `iteration-context-limit`.
        served-model
        (when-not route-change (loop-router/turn-served-model environment))

        request-budget-atom
        (atom (perf/timed :plan/context-budget
                          (loop-router/resolved-context-budget environment
                                                               (or served-model pre-resolved-model)
                                                               routing
                                                               iteration-extra-body)))

        effective-fold-budget
        (loop-router/iteration-fold-budget max-context-tokens
                                           served-model
                                           pre-resolved-model
                                           @request-budget-atom)

        _llm-provider-context
        (cond-> {:selected (transcript/llm-id (:provider pre-resolved-model)
                                              (some-> (:name pre-resolved-model)
                                                      str))
                 :routing (cond-> {:fallback? false}
                            (seq routing)
                            (assoc :request routing))}
          (:error llm-provider)
          (assoc :error (:error llm-provider)))

        replay-target
        (transcript/replay-context pre-resolved-model)]

    (assoc state
      :effective-fold-budget effective-fold-budget
      :environment environment
      :iteration-extra-body iteration-extra-body
      :pre-resolved-model pre-resolved-model
      :raw-reasoning-level raw-reasoning-level
      :reasoning-level reasoning-level
      :replay-target replay-target
      :request-budget-atom request-budget-atom
      :route-change route-change
      :routing routing)))

(defn- store-delivered-attachments!
  "Store the prepared files of one delivered message on the running turn, so a
   reopened transcript and later turns keep them, and return the stored ids. A
   message without a queued turn id or a turn stores nothing. Never throws."
  [environment session-turn-id queued-turn-id prepared]
  (if-not (and (seq prepared) session-turn-id (not (str/blank? (str queued-turn-id))))
    #{}
    (try (set (persistance/db-store-queued-turn-attachments! (:db-info environment)
                                                             session-turn-id
                                                             queued-turn-id
                                                             (attachment-storage/offload-attachments
                                                               prepared)))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::user-input-store-failed
                      :data {:queued-turn-id queued-turn-id :error (ex-message t)}})
           #{}))))

(defn- delivered-user-input
  "Queued messages the user marked `→ Send now`, taken once for the step
   `iteration` and prepared for the wire. Inline uploads and image paths in each
   request become attachments with their bytes. The prepared files are stored on the
   running turn first, and `:stored` keeps their metadata for the step record. A
   stored file that cannot go on the wire stays in `:attachments` without bytes, so
   the model gets its id; any other such file stays named in `:skipped`. Never throws: a
   failed take delivers nothing, a failed image scan keeps the text and a failed
   store keeps the delivery."
  [take-user-input environment session-turn-id iteration vision?]
  (when take-user-input
    (let [entries (try (take-user-input {:iteration iteration})
                       (catch Throwable t
                         (tel/log! {:level :warn
                                    :id ::user-input-take-failed
                                    :data {:iteration iteration :error (ex-message t)}})
                         nil))]
      (when (seq entries)
        (mapv
          (fn [{:keys [request attachments queued-turn-id] :as entry}]
            (try
              (let [inline (attachments/prepare-inline-attachments (vec attachments))
                    disk (attachments/collect-user-images request
                                                          {:workspace-root (:workspace/root
                                                                             environment)})
                    prepared (mapv #(assoc % :id (str (java.util.UUID/randomUUID)))
                                   (into (vec (:attached inline)) (:attached disk)))
                    stored-ids (store-delivered-attachments! environment
                                                             session-turn-id
                                                             queued-turn-id
                                                             prepared)
                    ;; Only a stored row may be named by its id.
                    prepared (mapv #(cond-> % (not (contains? stored-ids (:id %))) (dissoc :id))
                                   prepared)
                    wired (attachments/wire-images prepared {:vision? vision?})
                    stored (into []
                                 (comp (filter :id)
                                       (map #(select-keys %
                                                          [:id :media-type :filename :path :size
                                                           :kind :reference])))
                                 prepared)
                    ;; A stored file that stays off the wire is named by its id, not by
                    ;; its name: the model can open it by that id.
                    wired-ids (into #{} (keep :id) (:attached wired))
                    unsent (into [] (remove #(contains? wired-ids (:id %))) stored)
                    unsent-labels (set (map attachments/image-label unsent))]

                (cond-> (assoc entry
                          :attachments (into (vec (:attached wired)) unsent)
                          :skipped (into
                                     []
                                     (remove #(contains? unsent-labels (:path %)))
                                     (concat (:skipped inline) (:skipped disk) (:skipped wired))))
                  (seq stored)
                  (assoc :stored stored)))
              (catch Throwable t
                (tel/log!
                  {:level :warn :id ::user-input-images-failed :data {:error (ex-message t)}})
                (assoc entry
                  :attachments []
                  :skipped []))))
          entries)))))

(defn- project-context
  "Projects the conversation the iteration sends: the prompt base, the summarized
   trailer, the council input and the provider messages, with the context-recovery
   state the provider call shares."
  [{:keys [canonical-messages effective-fold-budget emergency-summaries-atom environment iteration
           restated-transport-folds-atom transport-projections-atom
           iteration-extra-body last-context-atom loop-state message-base-atom pre-resolved-model
           preferred-reasoning-effort raw-reasoning-level reasoning-effort reasoning-level
           replay-target routing session-turn-id standing-ctx-atom take-user-input trailer-iters
           turn-position trusted-task-id user-request]
    :as state}]
  (let [summaries
        (perf/timed :context/summaries (transcript/current-session-summaries environment))

        message-base
        (perf/timed
          :context/message-base
          (transcript/prompt-message-base! message-base-atom summaries canonical-messages))

        messages
        (:messages message-base)

        _
        (log-stage! :iteration/start
                    iteration
                    {:message-count (count messages)
                     :reasoning reasoning-level
                     :reasoning-effort reasoning-effort
                     :preferred-reasoning-effort preferred-reasoning-effort
                     :requested-reasoning raw-reasoning-level})

        transport-summaries
        (into @emergency-summaries-atom summaries)

        summarized-trailer-iters
        (perf/timed :context/apply-summaries
                    (transcript/apply-summaries trailer-iters transport-summaries))

        conversation-options
        {:describe-images
         (transcript/replay-image-describer environment user-request (:provider replay-target))}

        ;; Every later fold estimate reuses the descriptions this render paid for.
        recall-options
        (transcript/recall-options conversation-options)

        ;; The fold ledger sees raw history; an exact carried prefix hides prior turns
        ;; from the request until a fold switches it back to the canonical base.
        {visible-trailer-iters :trailer provider-base :messages}
        (transcript/priced-conversation (:ctx-atom environment)
                                        trailer-iters
                                        summarized-trailer-iters
                                        message-base
                                        replay-target
                                        conversation-options)

        message-token-counter
        (prompt/request-token-counter (select-keys pre-resolved-model [:tokenizer]))

        council-active
        (perf/timed :context/council-runtime
                    (when (council/enabled? environment)
                      (get (council/runtime (:db-info environment) (str (:session-id environment)))
                           (str (:session-id environment)))))

        council-input
        (when council-active
          (council/prepare-input! (:db-info environment)
                                  (str (:session-id environment))
                                  (:activation-id council-active)
                                  (:group-id council-active)
                                  (:input-state council-active)
                                  [session-turn-id iteration]
                                  ;; Conservative: one UTF-8 byte per spare token, plus headroom.
                                  (max 0
                                       (- (long effective-fold-budget)
                                          (long (message-token-counter
                                                  (or (:name pre-resolved-model)
                                                      (:model pre-resolved-model))
                                                  provider-base))
                                          256))
                                  {:trusted-task-id trusted-task-id
                                   :visible-due-ids (council/visible-due-ids provider-base)}))

        ;; Queued messages the user marked `→ Send now`: taken once for this
        ;; step and delivered as user messages after the Council input.
        user-input-vision?
        (transcript/target-supports-vision? replay-target)

        user-input
        (perf/timed :context/user-input
                    (delivered-user-input take-user-input
                                          environment
                                          session-turn-id
                                          (inc (long iteration))
                                          user-input-vision?))

        user-input-messages
        (transcript/user-input-messages user-input user-input-vision?)

        council-trailer
        (cond-> (vec trailer-iters)
          (or (council/input-message council-input) (seq user-input))
          (conj [(inc (long iteration))
                 {:iteration-scope (str "t" (or turn-position 1) "/i" (inc (long iteration)))
                  :council-input council-input
                  :user-input user-input}]))

        append-live-input
        (fn [provider-messages folded?]
          (cond-> (vec (council/append-input
                         provider-messages
                         council-input
                         (when (and folded? council-active)
                           (mapv :entry_id (council/session-pending-replies environment)))))
            (seq user-input-messages)
            (into user-input-messages)

            (:provider-error-feedback loop-state)
            (conj {:role "user" :content (:provider-error-feedback loop-state)})))

        ;; A transport projection drops the steps that carried the last session deltas.
        ;; Until a step result states the values again, each request states them.
        with-pending-restate
        (fn [messages]
          (let [restated (when (< (long @restated-transport-folds-atom)
                                  (long @transport-projections-atom))
                           (some->> @last-context-atom
                                    (ctx-renderer/restate-ctx
                                      (distinct (concat (keys @last-context-atom)
                                                        (keys (:block-map (some-> standing-ctx-atom
                                                                                  deref))))))))]
            (cond-> (vec messages)
              restated (conj {:role "user" :content restated}))))

        provider-messages
        (append-live-input (with-pending-restate provider-base) false)

        effective-messages-atom
        (atom provider-messages)

        ;; A transport fold removes the steps that carried the last session deltas, so
        ;; the projection states again each value that the model held.
        install-projection!
        (fn [projection]
          (when-let [base (:canonical-base-messages projection)]
            (reset! message-base-atom {:messages base :summaries summaries :resumed? false}))
          (when-let [summary (:summary projection)]
            (swap! emergency-summaries-atom conj summary))
          (swap! transport-projections-atom inc)
          (reset! effective-messages-atom
            (append-live-input (with-pending-restate (:messages projection)) true)))

        context-estimator
        (perf/timed :context/estimator
                    (request-context-estimator
                      @(:prompt-cache-history-atom environment)
                      (:provider pre-resolved-model)
                      (or (:name pre-resolved-model) (:model pre-resolved-model))
                      (transcript/resolved-prompt-cache-context environment
                                                                pre-resolved-model
                                                                routing
                                                                iteration-extra-body)
                      message-token-counter))

        _pre-request-fold
        (when-let [projection (perf/timed :context/pre-fold
                                          (pre-request-context-projection
                                            {:request-messages provider-messages
                                             :base-messages messages
                                             :trailer-iters visible-trailer-iters
                                             :summaries transport-summaries
                                             :replay-target replay-target
                                             :model (or (:name pre-resolved-model)
                                                        (:model pre-resolved-model))
                                             :budget-tokens effective-fold-budget
                                             :count-messages-fn context-estimator
                                             :canonical-base-messages-fn
                                             (when (:resumed? message-base) canonical-messages)
                                             :canonical-trailer-iters summarized-trailer-iters
                                             :conversation-options recall-options}))]
          (install-projection! projection)
          (tel/log! {:level :info
                     :id ::context-proactive-fold
                     :data (merge (transcript/request-log-context
                                    environment
                                    iteration
                                    {:prompt-base
                                     (if (:resumed? message-base) :resumed :canonical)})
                                  (dissoc projection :messages :canonical-base-messages :summary))
                     :msg "Context budget reached: compacted history before the request"}))

        ;; Per-ITERATION rescue counter: escalating context-overflow folds.
        context-recovery-state
        (atom {:attempts 0})

        provider-output-started?
        (atom false)

        provider-replay-evidence
        (atom nil)

        provider-stream
        (atom {})

        effective-messages
        @effective-messages-atom]

    (assoc state
      :context-recovery-state context-recovery-state
      :council-active council-active
      :council-input council-input
      :council-trailer council-trailer
      :effective-messages effective-messages
      :effective-messages-atom effective-messages-atom
      :install-projection! install-projection!
      :message-token-counter message-token-counter
      :messages messages
      :provider-output-started? provider-output-started?
      :provider-replay-evidence provider-replay-evidence
      :provider-stream provider-stream
      :recall-options recall-options
      :summaries summaries
      :user-input user-input)))

(defn- call-provider
  "Sends the iteration's request under the council execution scope, retrying through
   [[request-with-retries]], and adds its `:iteration-result`."
  [{:keys [accounting-atom active-exts cancel-atom canonical-messages context-recovery-state
           council-active effective-messages-atom emergency-summaries-atom emit-hook! environment
           install-projection! iteration iteration-extra-body last-cache-request max-context-tokens message-base-atom
           message-token-counter on-chunk pre-resolved-model preferred-reasoning-effort
           provider-output-started? provider-replay-evidence provider-stream reasoning-effort
           reasoning-level recall-options replay-target request-budget-atom route-change
           route-command-at-turn-start routing session-turn-id standing-ctx-atom summaries trailer-iters turn-pricing
           user-request]
    :as state}]
  (let [resolved-model
        pre-resolved-model

        ;; Svar owns auth recovery; providers still serving an auth cooldown
        ;; are excluded up front so a dead credential is not re-probed.
        effective-routing
        (loop-router/apply-auth-recovery-routing routing)

        ;; Follows a mid-turn route change; see `attempt-routing` below.
        iteration-routing
        (atom effective-routing)

        applied-route-command
        (atom (if route-change (:command route-change) route-command-at-turn-start))

        task-view-home
        (atom {})

        ;; Re-sends after a stream broke with output; see `stream-replay-delay-ms`.
        stream-replays
        (atom 0)

        ;; The whole reply of this attempt arrived, so its blocks can run: a later
        ;; failure is not a broken reply stream, and a re-send could run them twice.
        reply-received?
        (atom false)

        iteration-result
        ;; Per-iteration request attempts; see [[request-with-retries]].
        (with-council-execution
          environment
          council-active
          [session-turn-id iteration]
          (fn []
            (request-with-retries
              ;; `env` is threaded so a route change carries its restricted
              ;; router into the next attempt.
              (fn [{:keys [env] current-extra-body :extra-body}]
                (let [route-change
                      (agents/routing-change env @applied-route-command)

                      attempt-routing
                      (if route-change
                        (merge (dissoc @iteration-routing :provider :model)
                               (some-> (:preference route-change)
                                       (update :provider keyword)))
                        @iteration-routing)

                      env
                      (if route-change
                        (assoc env :router (agents/restrict-router env (loop-router/get-router)))
                        env)

                      resolved-model
                      (if route-change
                        (loop-router/resolve-model-info (:router env)
                                                        (:provider attempt-routing)
                                                        (:model attempt-routing))
                        resolved-model)

                      attempt-env
                      (-> (loop-router/hydrate-environment-router env (:provider resolved-model))
                          (update :router #(agents/restrict-router env %))
                          (loop-router/hydrate-request-model-metadata attempt-routing))

                      _
                      (when route-change (reset! applied-route-command (:command route-change)))

                      _
                      (reset! iteration-routing attempt-routing)

                      attempt-base
                      @message-base-atom

                      attempt-summaries
                      (into @emergency-summaries-atom summaries)

                      attempt-trailer
                      (transcript/apply-summaries trailer-iters attempt-summaries)

                      visible-attempt-trailer
                      (transcript/conversation-trailer-for-base attempt-trailer
                                                                (:resumed? attempt-base))

                      request-context
                      (transcript/request-log-context
                        attempt-env
                        iteration
                        {:context-recovery-attempt (:attempts @context-recovery-state)
                         :prompt-base (if (:resumed? attempt-base) :resumed :canonical)
                         :base-message-count (count (:messages attempt-base))
                         :trailer-iteration-count (count (remove (comp :turn/boundary second)
                                                           visible-attempt-trailer))})

                      _fold-estimator
                      (when-let [ca (:ctx-atom attempt-env)]
                        (swap! ca assoc
                          "engine_fold_estimator"
                          (transcript/request-fold-estimator
                            {:message-base-atom message-base-atom
                             :canonical-messages-fn canonical-messages
                             :trailer-iters trailer-iters
                             :emergency-summaries-atom emergency-summaries-atom
                             :replay-target (transcript/replay-context resolved-model)
                             :conversation-options recall-options
                             :count-messages-fn message-token-counter})))

                      answered-usage
                      (atom nil)

                      result
                      (try
                        (when (and cancel-atom @cancel-atom)
                          (throw (ex-info "Provider request cancelled"
                                          {:type :svar.core/stream-cancelled})))
                        (reset! provider-output-started? false)
                        (reset! provider-replay-evidence nil)
                        (reset! provider-stream {})
                        (reset! reply-received? false)
                        (run-iteration
                          (assoc attempt-env :task-view-home task-view-home)
                          @effective-messages-atom
                          {:iteration iteration
                           :request-context request-context
                           :on-cache-request
                           (fn [provider model messages]
                             (when (empty? @emergency-summaries-atom)
                               (vreset! last-cache-request
                                        {:provider provider :model model :messages messages
                                         :iteration-position (inc (long iteration))
                                         :stable-message-count (count (canonical-messages))
                                         :replay-target (transcript/replay-context
                                                          (loop-router/resolve-model-info (:router attempt-env)
                                                                                          provider model))
                                         :summaries summaries
                                         :standing-ctx (some-> standing-ctx-atom deref)})))
                           :message-token-counter message-token-counter
                           :input-token-estimator (request-input-token-estimator
                                                    (:prompt-cache-history-atom environment))
                           :reasoning-level reasoning-level
                           :reasoning-effort reasoning-effort
                           :preferred-reasoning-effort preferred-reasoning-effort
                           :routing @iteration-routing
                           :resolved-model resolved-model
                           :turn-pricing turn-pricing
                           :on-response
                           (fn [response]
                             (reset! reply-received? true)
                             (reset! answered-usage (:api-usage response))
                             (transcript/stamp-served-route! environment response)
                             (when-let [ca (:ctx-atom environment)]
                               (swap! ca transcript/record-provider-input response))
                             (let [served (loop-router/resolve-model-info (:router attempt-env)
                                                                          (:llm-provider response)
                                                                          (:llm-model response))]
                               (reset! request-budget-atom (loop-router/resolved-context-budget
                                                             attempt-env
                                                             served
                                                             @iteration-routing
                                                             current-extra-body)))
                             (when-let [input (get-in response [:api-usage :input-tokens])]
                               (let [served-now (loop-router/turn-served-model environment)
                                     request-budget @request-budget-atom
                                     window (loop-router/iteration-context-limit max-context-tokens
                                                                                 served-now
                                                                                 pre-resolved-model
                                                                                 request-budget)
                                     fold-budget (loop-router/iteration-fold-budget
                                                   max-context-tokens
                                                   served-now
                                                   pre-resolved-model
                                                   request-budget)]

                                 (transcript/stamp-utilization! (:ctx-atom environment)
                                                                (accounting/pending-utilization
                                                                  @accounting-atom
                                                                  input
                                                                  window
                                                                  fold-budget)))))
                           :on-chunk (fn [chunk]
                                       (swap! provider-stream next-provider-stream chunk)
                                       (cond
                                         ;; A Svar re-send starts its attempt over.
                                         (= :provider-retry-reset (:phase chunk))
                                         (do (reset! provider-output-started? false)
                                             (reset! provider-replay-evidence nil))
                                         (provider-output-chunk? chunk)
                                         (do (reset! provider-output-started? true)
                                             ;; A block runs only after the whole reply.
                                             (when (#{:form-start :tool-start :form-result}
                                                    (:phase chunk))
                                               (reset! reply-received? true))
                                             (swap! provider-replay-evidence next-replay-evidence
                                               chunk)))
                                       (emit-hook! on-chunk chunk "Provider chunk hook failed"))
                           :active-extensions active-exts
                           :answer-validation-context
                           {:user-request user-request
                            :previous-blocks (vec (mapcat (comp :blocks second) trailer-iters))}
                           :extra-body current-extra-body})
                        (catch Exception e
                          (if (when-let [replay-delay-ms
                                         (stream-replay-delay-ms
                                           e
                                           {:replays @stream-replays
                                            :replay-evidence @provider-replay-evidence
                                            :reply-received? @reply-received?
                                            :cancelled? (boolean (and cancel-atom @cancel-atom))})]
                                (let [attempt (swap! stream-replays inc)]
                                  (tel/log! {:level :warn
                                             :id ::stream-replay
                                             :data (merge request-context
                                                          @provider-replay-evidence
                                                          {:attempt attempt :delay-ms replay-delay-ms})
                                             :msg "Stream broke after output: re-sending the request"})
                                  (emit-hook! on-chunk
                                              (stream-replay-chunk (inc (long (or iteration 0)))
                                                                   e
                                                                   attempt
                                                                   replay-delay-ms)
                                              "Provider chunk hook failed")
                                  ;; The channels drop the partial reply now, so a Stop
                                  ;; during the wait must not keep it as the answer.
                                  (reset! provider-output-started? false)
                                  (reset! provider-replay-evidence nil)
                                  (reset! provider-stream {})
                                  ;; A Stop during the wait ends the turn as a cancel. The
                                  ;; cancel flag records it; keep the interrupt only without it.
                                  (try (Thread/sleep (long replay-delay-ms))
                                       true
                                       (catch InterruptedException _
                                         (when-not (and cancel-atom @cancel-atom)
                                           (.interrupt (Thread/currentThread)))
                                         false))))
                            ::retry-stream-interrupted
                          (if-let [recovery (context-overflow-recovery!
                                              {:error e
                                               :output-started? provider-output-started?
                                               :recovery-state context-recovery-state
                                               :ctx-atom (:ctx-atom environment)
                                               :turn-input-tokens (:input-tokens @accounting-atom)
                                               :request-messages @effective-messages-atom
                                               :base-messages (:messages attempt-base)
                                               :trailer-iters visible-attempt-trailer
                                               :summaries attempt-summaries
                                               :canonical-base-messages-fn
                                               (when (:resumed? attempt-base) canonical-messages)
                                               :canonical-trailer-iters attempt-trailer
                                               :replay-target replay-target
                                               :conversation-options recall-options
                                               :model (or (:name resolved-model)
                                                          (:model resolved-model))})]
                            (do (install-projection! recovery)
                                (tel/log!
                                  {:level :warn
                                   :id ::context-overflow-emergency-fold
                                   :data
                                   (merge
                                     request-context
                                     (dissoc recovery :messages :canonical-base-messages :summary))
                                   :msg
                                   "Context overflow: retrying with a smaller history projection"})
                                ::retry-context-overflow)
                            (do (when (perr/context-overflow-error? e)
                                  (tel/log!
                                    {:level :warn
                                     :id ::context-overflow-terminal
                                     :data (merge request-context
                                                  (transcript/context-overflow-token-data (ex-data
                                                                                            e))
                                                  {:output-started? @provider-output-started?
                                                   :recovery-attempts (:attempts
                                                                        @context-recovery-state)})
                                     :msg "Context overflow: no emergency-fold retry scheduled"}))
                                (let [failed (loop-errors/handle-iteration-exception!
                                               e
                                               {:iteration iteration
                                                :messages @effective-messages-atom
                                                :routing @iteration-routing
                                                :reasoning-level reasoning-level
                                                :log-id (:request-id request-context)
                                                :cancelled? (boolean (and cancel-atom @cancel-atom))
                                                :stream-recovery (stream-recovery-outcome
                                                                   e
                                                                   @provider-replay-evidence
                                                                   @stream-replays)})]
                                  ;; The provider answered before the block failed: charge that response.
                                  (cond-> failed
                                    (and @answered-usage
                                         (::loop-errors/iteration-error failed)
                                         (nil? (get-in failed
                                                       [::loop-errors/iteration-error :data
                                                        :api-usage])))
                                    (assoc :api-usage @answered-usage))))))))]

                  {:result result :env env}))
              {:extra-body iteration-extra-body :env environment})))]

    (assoc state
      :iteration-result iteration-result
      :task-view-home task-view-home
      :resolved-model resolved-model)))

(defn- apply-result
  "Applies the iteration result. Answers the turn's final result, or
   `{::next-state loop-state}` to run the next iteration from `loop-state`."
  [{:keys [accounting-atom cancel-atom canonical-messages compact-trailer council-input
           council-trailer effective-messages emit-hook! environment
           goal-at-turn-start iteration restated-transport-folds-atom transport-projections-atom
           iteration-result last-context-atom loop-state max-context-tokens message-base-atom
           messages note-prompt-cache-status! on-chunk pre-resolved-model prompt-cache-status-atom
           provider-stream reasoning-effort request-budget-atom resolved-model session-turn-id
           stable-prompt-messages standing-ctx-atom trace trace-store trailer-iters turn-position
           task-view-home turn-pricing user-input user-request]}]
  (if-let [iteration-error-data (::loop-errors/iteration-error iteration-result)]
    ;; Cancellation short-circuit. When the user pressed Esc mid-call, `cancel!`
    ;; flipped the flag BEFORE future-cancel, so the interrupt-shaped error is a
    ;; cancel, not a failure: no error trace entry and no ITERATION N ERROR chunk.
    ;; The text that streamed before the stop stays, because the person already read
    ;; it: the reasoning in one step and the answer text as the turn answer.
    (if (and cancel-atom @cancel-atom)
      (do
        (log-stage! :error
                    iteration
                    {:reason :cancelled
                     :cancel-source (cancellation/cancel-reason (:cancel-token environment))})
        (let [{streamed-reasoning :reasoning streamed-content :content} @provider-stream
              sticky (some-> (:turn-state-atom environment)
                             deref
                             :best-answer
                             :value)
              stored-id (when (util/non-blank-string? streamed-reasoning)
                          (persistance/db-store-iteration!
                           (:db-info environment)
                           {:session-turn-id session-turn-id
                            :council-input council-input
                            :user-input (transcript/persisted-user-input
                                          user-input)
                            :vars []
                            :code ""
                            :thinking streamed-reasoning
                            :duration-ms 0
                            :llm-full-duration-ms 0
                            :llm-messages effective-messages
                            :llm-provider (:provider resolved-model)
                            :llm-model (some-> (:name resolved-model)
                                               str)}))
              stored? (some? stored-id)
              _ (when stored? (ctx-loop/set-turn-state! environment :iteration-id stored-id))
              _ (view/set-task-view-home! task-view-home stored-id)
              result (merge {:answer (or sticky
                                         (when (util/non-blank-string? streamed-content)
                                           {:answer streamed-content}))
                             :status :cancelled
                             :status-id (loop-router/status->id :cancelled)
                             :trace trace
                             :iteration-count (cond-> iteration
                                                stored?
                                                inc)}
                            (accounting/turn-cost @accounting-atom turn-pricing))]

          result))
      (let [output-recovery-exhausted? (and (output-budget-exhausted? iteration-error-data)
                                            (= :llm-provider/output-budget-exhausted
                                               (get-in loop-state [:llm-provider :error :type])))
            fatal? (or (::loop-errors/fatal-iteration-error iteration-result)
                       output-recovery-exhausted?)
            llm-provider-error (llm-provider-error-context iteration iteration-error-data)
            error-feedback (iteration-error-feedback iteration iteration-error-data user-request)
            ;; Preserve the provider's raw reasoning, content and usage on every failure
            ;; path. The same reasoning value populates `:thinking` after success.
            err-data (:data iteration-error-data)
            err-reasoning (:reasoning err-data)
            err-partial-content (or (:content err-data) (:partial-content err-data))
            err-presentation
            (when (handsfree? environment)
              (mapv :block
                    (content/presentation-prefix err-partial-content)))
            err-api-usage (or (:api-usage iteration-result) (:api-usage err-data))
            tc (accounting/response-cost turn-pricing
                                         err-api-usage
                                         (:name resolved-model)
                                         (:provider resolved-model))
            _ (swap! accounting-atom accounting/add-cost tc)
            ;; The turn totals count a failed response too; its time was not measured.
            _ (swap! accounting-atom accounting/add-usage err-api-usage nil)
            trace-entry {:iteration iteration
                         :error iteration-error-data
                         :presentation-content err-presentation
                         :final? false
                         :usage (some-> tc
                                        (select-keys [:tokens :cost-usd]))}
            err-iteration-id
            (persistance/db-store-iteration!
              (:db-info environment)
              (cond-> {:session-turn-id session-turn-id
                       :council-input council-input
                       :user-input (transcript/persisted-user-input user-input)
                       :council-publications (:council-publications iteration-result)
                       :vars []
                       :code (if (handsfree? environment) "" (or err-partial-content ""))
                       :presentation-content err-presentation
                       :thinking err-reasoning
                       :duration-ms 0
                       :llm-full-duration-ms 0
                       :error iteration-error-data
                       :llm-messages effective-messages
                       :llm-provider (transcript/actual-llm-provider resolved-model err-data)
                       :llm-model (transcript/actual-llm-model resolved-model err-data)
                       :llm-routing (failed-iteration-routing resolved-model err-data)
                       :cache-created-tokens (accounting/cache-created-tokens tc)}
                tc
                (assoc :tokens
                  (:tokens tc) :cost-usd
                  (:cost-usd tc))))]

        (ctx-loop/set-turn-state! environment :iteration-id err-iteration-id)
        (view/set-task-view-home! task-view-home err-iteration-id)
        ;; A recoverable iteration error remains useful live feedback.
        ;; Terminal failures instead produce exactly one canonical provider
        ;; card below; emitting this raw chunk first made the TUI show an
        ;; unformatted error followed by the formatted terminal card.
        (when-not fatal?
          (emit-hook! on-chunk
                      {:phase :iteration-error
                       :iteration (inc (long iteration))
                       :thinking err-reasoning
                       :error iteration-error-data
                       :done? true}
                      "on-chunk (iteration error)"))
        (if fatal?
          (let
            [trace' (conj trace trace-entry)
             fallback
             (or
               (when output-recovery-exhausted?
                 [(content/error
                    "output_budget_exhausted"
                    (str
                      "The provider exhausted its output budget again after a compact recovery request."
                      (output-budget-evidence err-data)
                      " Try a smaller task or another model. No partial tool call was executed.")
                    false)])
               (some-> (:error trace-entry)
                       loop-errors/runtime-error-content)
               (when (= :vis/runtime-not-enterable (get-in trace-entry [:error :type]))
                 [(content/error "runtime_not_enterable" (get-in trace-entry [:error :message]))])
               (some-> (:error trace-entry)
                       loop-errors/user-error-content)
               (some-> (:error trace-entry)
                       perr/provider-error-content)
               [(content/error "provider_unavailable"
                               "The model provider failed before Vis received a usable response."
                               true)])
             result (merge {:answer fallback
                            :status :error
                            :status-id (loop-router/status->id :error)
                            :trace trace'
                            :iteration-count (inc (long iteration))}
                           (accounting/turn-cost @accounting-atom turn-pricing))]

            result)
          {::next-state (assoc loop-state
                          :iteration (inc (long iteration))
                          :empty-iteration-streak 0
                          :trailer-iters (compact-trailer council-trailer)
                          :provider-error-feedback error-feedback
                          :llm-provider {:error llm-provider-error}
                          :trace (conj trace (store-trace! trace-store trace-entry)))})))
    (let [_ (note-prompt-cache-status! (:prompt-cache iteration-result))
          _ (swap! accounting-atom accounting/add-usage
              (:api-usage iteration-result)
              (:duration-ms iteration-result))
          cache-warms (cache-warmer/drain-costs! (:prompt-cache-warmer environment) accounting-atom)
          ;; Providers Svar left for rejecting their credentials start the auth
          ;; cooldown first: the re-admission and pick move below read it.
          _ (loop-router/note-auth-rejections! (:llm-routing-trace iteration-result) nil)
          ;; The provider that ACCEPTED the request re-enters routing, never
          ;; the pre-call guess: a turn rescued on a peer used to re-admit the
          ;; dead credential and the next iteration re-probed it (issue #114).
          _ (loop-router/note-provider-request-ok! resolved-model iteration-result)
          ;; …and `session_routing` / `session_utilization` follow the
          ;; provider that answered, so the model budgets against the
          ;; window it is now talking to instead of the pin's.
          _ (transcript/stamp-served-route! environment iteration-result)
          effective-context-limit (loop-router/iteration-context-limit
                                    max-context-tokens
                                    (loop-router/turn-served-model environment)
                                    pre-resolved-model
                                    @request-budget-atom)
          effective-fold-budget (loop-router/iteration-fold-budget max-context-tokens
                                                                   (loop-router/turn-served-model
                                                                     environment)
                                                                   pre-resolved-model
                                                                   @request-budget-atom)
          ;; Publish this response's measurement before rendering its
          ;; context delta. Stamping at the next loop head made the
          ;; next model request read usage from TWO requests ago.
          _ (when-let [ca (:ctx-atom environment)]
              (transcript/stamp-utilization! ca
                                             (accounting/measured-utilization
                                               @accounting-atom
                                               effective-context-limit
                                               effective-fold-budget)))
          ;; …and when the pin is the credential that died, the SESSION
          ;; follows the rescue: the picker chip stops naming a provider
          ;; this session cannot reach, and the next turn no longer re-pins
          ;; it just to pay another 401 (issue #154).
          pick-move (loop-router/reseat-pick-after-auth-rescue! environment iteration-result)
          _ (when pick-move
              (emit-hook! on-chunk
                          (loop-router/pick-moved-chunk (inc (long iteration)) pick-move)
                          "Auth rescue pick-move hook failed"))
          ;; The move rides this turn's OWN routing trace, which every surface
          ;; already carries, so the note under the answer explains the chip that
          ;; changed by itself instead of leaving it a mystery.
          iteration-result
          (cond-> iteration-result
            pick-move
            (update :llm-routing-trace (fnil conj []) (loop-router/pick-move-event pick-move)))
          iteration-result (linked-reports/deliver-iteration environment iteration-result)
          iteration-result (cond-> iteration-result
                             (handsfree? environment)
                             (update :presentation-content #(or % [])))
          {:keys [thinking assistant-prose presentation-content goal-continuation blocks
                  final-result]}
          iteration-result
          runtime-error (runtime/session-retired-error environment)
          block (first blocks)
          ;; Phase 7: merge per-iteration `:lru` stamps
          ;; (collected by the patched resolve-symbol*)
          ;; into the long-lived per-env LRU map. The trailer's
          ;; live-vars view reads this to age user vars out of
          ;; the discovery line after
          ;; `JOURNAL_LRU_TURN_WINDOW` quiet turns.
          ;; Phase 7 LRU merge. Flat: read both ends, then
          ;; a single guarded swap!. No nested when-let.
          lru-atom (:def-resolve-lru-atom environment)
          iteration-lru (not-empty (:lru block))
          _ (when (and lru-atom iteration-lru) (swap! lru-atom merge iteration-lru))
          ;; Each executed block becomes one envelope on the
          ;; :forms column. `:code` is the concatenated block
          ;; bodies for forensics.
          ;; Cursor for envelope keying. `iteration` here
          ;; is the 0-based loop counter; the loop normalizes it to
          ;; 1-based via `ctx-loop/set-turn-state!` at the top of
          ;; each iter. The renderer + cursor-snapshot consume that
          ;; atom, so persisted form scopes and rendered context
          ;; agree.
          cursor {:turn (or (:turn-position (ctx-loop/read-turn-state environment)) 1)
                  :iter (or (:iteration (ctx-loop/read-turn-state environment))
                            (inc (long (or iteration 0))))}
          ;; One block is one form with its own result and Activity snapshot. Resolve
          ;; extension tags through the shared Python-name index; unknown heads fall back to
          ;; the engine's core mutation classifier.
          py-name->tag (ctx-renderer/fold-op-index (extension/op-tag-index))
          head-tag-resolver (fn [head-sym]
                              (when head-sym (get py-name->tag (str head-sym))))
          ;; A provider reply is either one or more py3 calls
          ;; (executable blocks → forms) or a plain-text terminal answer. A
          ;; no-block iteration therefore has an empty form vector, never a
          ;; synthetic error artifact.
          forms-vec (if (seq blocks) (ctx-engine/blocks->forms blocks cursor head-tag-resolver) [])
          block-code (str/join "\n" (keep :code blocks))
          first-block (or (first blocks) {})
          ;; Outbound artifacts a tool call PRODUCED this
          ;; iteration: every artifact a block PRODUCED with
          ;; `attach`, captured at the SOURCE into the
          ;; sandbox sink and stamped with the block's tool-call-id, so
          ;; the image bytes are OWNED by the DB and survive a
          ;; restart / replay (V1 only kept the temp-file path).
          iteration-attachments (into (vec (:linked-report-attachments iteration-result))
                                      (mapcat (fn [b]
                                                (map #(assoc % :tool-call-id (:svar/tool-call-id b))
                                                     (:attachments b))))
                                      blocks)
          reinspection-attachments (into [] (mapcat :reinspect-attachments) blocks)
          ;; Price by the ACTUAL serving model (`:llm-model` =
          ;; routed metadata), not the pre-resolved root — a
          ;; fallback iteration must not bill at the selected
          ;; model's rates.
          tc (accounting/response-cost turn-pricing
                                       (:api-usage iteration-result)
                                       (:llm-model iteration-result)
                                       (:llm-provider iteration-result))
          _ (swap! accounting-atom accounting/add-cost tc)
          iteration-id
          (persistance/db-store-iteration!
            (:db-info environment)
            (let [served (loop-router/resolve-model-info (:router environment)
                                                         (:llm-provider iteration-result)
                                                         (:llm-model iteration-result))
                  ;; Resolution falls back to the router root for missing entries;
                  ;; that is not evidence of the serving model's input window.
                  known-served? (and (:llm-provider iteration-result)
                                     (:llm-model iteration-result)
                                     (= (name (:llm-provider iteration-result))
                                        (some-> (:provider served)
                                                name))
                                     (= (str (:llm-model iteration-result)) (str (:name served))))
                  ;; Persist the same request budget as live CTX, including
                  ;; output reserve and any tighter caller ceiling.
                  limit (when (or known-served? (loop-router/token-limit max-context-tokens))
                          effective-context-limit)
                  budget (if limit
                           effective-fold-budget
                           (loop-router/context-fold-budget nil (:llm-model iteration-result)))]

              (cond-> {:session-turn-id session-turn-id
                       :council-input council-input
                       :user-input (transcript/persisted-user-input user-input)
                       :council-publications (:council-publications iteration-result)
                       :presentation-status (:presentation-status iteration-result)
                       :presentation-repair (:presentation-repair iteration-result)
                       :request-health (cond-> (assoc (:request-health iteration-result)
                                                 :cache-warms cache-warms
                                                 :budget-tokens budget
                                                 :reminder-tokens
                                                 (long (Math/ceil (* 0.75 (double budget)))))
                                         limit
                                         (assoc :model-input-limit limit))
                       :code (or block-code "")
                       :forms forms-vec
                       :attachments (perf/timed :apply/attachment-offload
                                                (attachment-storage/offload-attachments
                                                  iteration-attachments))
                       :duration-ms (long (or (form/envelope-duration-ms (:envelope first-block))
                                              0))
                       :llm-full-duration-ms (long (or (:duration-ms iteration-result) 0))
                       :thinking thinking
                       :assistant-prose assistant-prose
                       :presentation-content presentation-content
                       :answer (when final-result
                                 (transcript/answer-markdown (:answer final-result)))
                       :llm-provider (or (:llm-provider iteration-result)
                                         (:provider resolved-model))
                       :llm-model (:llm-model iteration-result)
                       :llm-returned-empty-code? (:llm-returned-empty-code? iteration-result)
                       :llm-routing (transcript/llm-routing-summary pre-resolved-model
                                                                    iteration-result)
                       :prompt-cache-reusable-tokens (:prompt-cache-reusable-tokens
                                                       iteration-result)
                       :prompt-cache-continuity (:prompt-cache-continuity iteration-result)
                       :cache-created-tokens (accounting/cache-created-tokens tc)}
                tc
                (assoc :tokens
                  (:tokens tc) :cost-usd
                  (:cost-usd tc)))))
          _ (ctx-loop/set-turn-state! environment :iteration-id iteration-id)
          late-attachment-count (long (or (view/set-task-view-home! task-view-home iteration-id) 0))
          ;; A view still open when the block ends outlives the collector that
          ;; block was draining: from here on its record belongs to the
          ;; ITERATION, which is only nameable now.
          _ (view/adopt-open-views! (:session-id environment) iteration-id)
          ;; Context end-of-iter bookkeeping.
          ctx-atom-ref (:ctx-atom environment)
          _ (when ctx-atom-ref
              (swap! ctx-atom-ref (fn [c]
                                    ;; `cursor` is the loop-internal keyword shape
                                    ;; ({:turn :iter} — blocks->forms destructures
                                    ;; it); the ctx is STRING-KEYED, so project to
                                    ;; the "session_scope" shape at the seam.
                                    (ctx-engine/advance-iter
                                      (assoc c
                                        "session_scope"
                                        {"turn" (:turn cursor) "iter" (:iter cursor) "next_form" 1})
                                      forms-vec))))
          _ (when ctx-atom-ref
              (tel/log! {:level :debug
                         :id ::iter-end-ctx
                         :data
                         {:iteration iteration :cursor cursor :pinned-forms (count forms-vec)}}
                        "CTX iter-end: cursor advanced"))
          trace-entry {:iteration iteration
                       :thinking thinking
                       :assistant-prose assistant-prose
                       :presentation-content presentation-content
                       :blocks blocks
                       :reasoning-effort (when reasoning-effort
                                           (transcript/reasoning-effort-iteration-evidence
                                             iteration
                                             reasoning-effort
                                             pre-resolved-model
                                             iteration-result))
                       :usage (some-> tc
                                      (select-keys [:tokens :cost-usd]))
                       :final? (boolean final-result)
                       :presentation-status (:presentation-status iteration-result)
                       :presentation-repair (:presentation-repair iteration-result)}]

      (cond
        (and runtime-error (not (and cancel-atom @cancel-atom)))
        (-> (merge {:answer (loop-errors/runtime-error-content runtime-error)
                    :status :error
                    :status-id (loop-router/status->id :error)
                    :trace (conj trace (assoc trace-entry :error runtime-error))
                    :iteration-count (inc (long iteration))}
                   (accounting/turn-cost @accounting-atom turn-pricing))
            (transcript/attach-llm-routing-summary pre-resolved-model iteration-result))
        final-result
        (do (log-stage! :final
                        iteration
                        {:answer (transcript/answer-markdown (:answer final-result))
                         :iteration-count (inc (long iteration))})
            (log-stage! :iteration/stop
                        iteration
                        {:blocks (count blocks)
                         :errors (count (filter :error blocks))
                         :times (mapv transcript/block-duration-ms blocks)})
            ;; Iteration-final chunk (`:phase :iteration-final`).
            ;; Per-block chunks already streamed every block
            ;; result; this is the trim \"iteration is
            ;; complete, here is the terminal answer\"
            ;; signal. Consumers attach `:final` to
            ;; whatever's already on screen. An answer is plain
            ;; prose with no form slot, so `:answer-position`
            ;; is nil.
            (when on-chunk
              (on-chunk {:phase :iteration-final
                         :iteration (inc (long iteration))
                         :thinking thinking
                         :assistant-prose assistant-prose
                         :presentation-content presentation-content
                         :iteration-id iteration-id
                         :attachment-count (+ (count iteration-attachments) late-attachment-count)
                         :final {:answer (:answer final-result)
                                 :iteration-count (inc (long iteration))
                                 :status :success}
                         :answer-position (:answer-position final-result)
                         ;; Live working-memory snapshot so the F2
                         ;; context dialog updates DURING the turn,
                         ;; not only after it ends.
                         :done? true}))
            (-> (merge {:answer (:answer final-result)
                        :trace (conj trace trace-entry)
                        :iteration-count (inc (long iteration))
                        :utilization (accounting/turn-utilization @accounting-atom
                                                                  effective-context-limit
                                                                  effective-fold-budget
                                                                  @prompt-cache-status-atom)}
                       (accounting/turn-cost @accounting-atom turn-pricing))
                (transcript/attach-llm-routing-summary pre-resolved-model iteration-result)
                (assoc :prompt-cache-completion
                       {:provider (:llm-provider iteration-result)
                        :model (:llm-model iteration-result)
                        :messages (:llm-messages iteration-result)
                        :turn-position (or turn-position 1)
                        :summaries (transcript/current-session-summaries environment)
                        :stable-message-count (count stable-prompt-messages)
                        ;; A resumed request base holds this message, not the canonical answer:
                        ;; the mark keeps the complete answer in a child handoff.
                        :assistant-message (some-> (:assistant-message iteration-result)
                                                   (vary-meta assoc :vis.handoff/kind :answer))})))
        :else
        (if (and (empty? blocks) (not goal-continuation))
          (let [empty-streak (inc (long (or (:empty-iteration-streak loop-state) 0)))]
            (log-stage! :empty iteration {:empty-streak empty-streak})
            (log-stage! :iteration/stop iteration {:blocks 0 :errors 0 :times []})
            (if (>= empty-streak (long CONSECUTIVE_EMPTY_REPLY_LIMIT))
              ;; Too many consecutive empty replies — finalize on the
              ;; best sticky answer (give-up text if none) instead of
              ;; re-invoking forever. Mirrors the forced-finalize shape.
              (let [goal-halt (goals/request-halt-result environment goal-at-turn-start)
                    active-goal? (= "active" (get (goals/check-goal environment) "status"))
                    status (or (:status goal-halt) (if active-goal? :error :success))
                    answer (or (when goal-halt {:answer (:answer goal-halt)})
                               (when active-goal? {:answer empty-replies-give-up-text})
                               (some-> (:turn-state-atom environment)
                                       deref
                                       :best-answer
                                       :value)
                               {:answer empty-replies-give-up-text})]

                (log-stage! :final
                            iteration
                            {:reason :empty-replies :iteration-count (inc (long iteration))})
                (when on-chunk
                  (on-chunk {:phase :iteration-final
                             :iteration (inc (long iteration))
                             :thinking thinking
                             :assistant-prose assistant-prose
                             :presentation-content presentation-content
                             :iteration-id iteration-id
                             :attachment-count (+ (count iteration-attachments) late-attachment-count)
                             :final
                             {:answer answer :iteration-count (inc (long iteration)) :status status}
                             :done? true}))
                (-> (merge {:answer answer
                            :status status
                            :status-id (loop-router/status->id status)
                            :trace (conj trace trace-entry)
                            :iteration-count (inc (long iteration))
                            :utilization (accounting/turn-utilization @accounting-atom
                                                                      effective-context-limit
                                                                      effective-fold-budget
                                                                      @prompt-cache-status-atom)}
                           (accounting/turn-cost @accounting-atom turn-pricing))
                    (transcript/attach-llm-routing-summary pre-resolved-model iteration-result)))
              ;; Transparent auto-continue: re-invoke so a mid-task
              ;; thinking-only blip turns into real output next round.
              {::next-state (merge loop-state
                                   {:iteration (inc (long iteration))
                                    :empty-iteration-streak empty-streak
                                    :trailer-iters (compact-trailer council-trailer)
                                    :trace (conj trace (store-trace! trace-store trace-entry))})}))
          (do
            (log-stage! :iteration/stop
                        iteration
                        {:blocks (count blocks)
                         :errors (count (filter :error blocks))
                         :times (mapv transcript/block-duration-ms blocks)})
            (let [_ blocks
                  ;; ctx-diff for THIS iteration: the standing context
                  ;; AFTER its code ran, captured ONLY if it changed since
                  ;; the model last saw it (this iter started an nREPL,
                  ;; switched model, added a dir, …). It rides INSIDE this
                  ;; iteration's <results> message (see
                  ;; `iteration-results-message`) and advances the running
                  ;; baseline, so the change is attributed to the code that
                  ;; caused it — append-only, no stray context messages.
                  iter-ctx-diff
                  (let [;; util-inclusive: live token usage rides as a cheap
                        ;; appended `session["utilization"] = …` delta (the
                        ;; frozen block stays util-free for cache stability).
                        cur (perf/timed :apply/render-ctx
                                        (ctx-loop/render-block! environment
                                                                ctx-renderer/ctx-delta-map))
                        prev @last-context-atom
                        rebase? (true? (:pending? (some-> (:session-rebase-atom environment)
                                                          deref)))
                        ;; A new fold rewrites the next request without the deltas of the
                        ;; folded steps and of prior turns, so restate the whole state.
                        transport-folds @transport-projections-atom

                        folded? (or (not= (transcript/current-session-summaries environment)
                                          (:summaries @message-base-atom))
                                    (< (long @restated-transport-folds-atom)
                                       (long transport-folds)))

                        _ (reset! restated-transport-folds-atom transport-folds)

                        old-keys (distinct (concat (keys prev)
                                                   (keys (:block-map (some-> standing-ctx-atom
                                                                             deref)))))]

                    (when (and cur (or rebase? folded? (not= cur prev)))
                      (reset! last-context-atom cur)
                      (if rebase?
                        ;; The fold already forces a canonical rewrite. Carry the
                        ;; rebased block in its system prefix, so the next turn
                        ;; starts from the same cached prefix.
                        (do (compaction/rebase-session-context! standing-ctx-atom
                                                                (:session-rebase-atom environment)
                                                                cur
                                                                (runtime/session-context-intro environment))
                            (reset! message-base-atom {:messages (canonical-messages)
                                                       :summaries
                                                       (transcript/current-session-summaries
                                                         environment)
                                                       :resumed? false})
                            ;; Steps that stay in the request can hold older values
                            ;; after the new block, so the delta states the current ones.
                            (ctx-renderer/restate-ctx old-keys cur))
                        (do
                          ;; carry the baseline ACROSS turns so the next turn
                          ;; diffs against the last-emitted state, not a re-render.
                          (some-> standing-ctx-atom
                                  (swap! assoc :baseline cur))
                          ;; structural Python delta (session[…] = … / del),
                          ;; not the whole <context> block — append-only.
                          (if folded?
                            (ctx-renderer/restate-ctx old-keys cur)
                            (ctx-renderer/render-ctx-delta prev cur))))))
                  ;; The immediately preceding provider call consumed any
                  ;; reinspection image. Clear old queues before carrying
                  ;; history forward: reinspection is exactly one request.
                  next-recent (conj
                                (mapv (fn [[pos rec]]
                                        [pos (dissoc rec :reinspect-attachments)])
                                      (or trailer-iters []))
                                [(inc (long iteration))
                                 {:council-input council-input
                                  :user-input user-input
                                  :thinking thinking
                                  :goal-continuation goal-continuation
                                  :blocks blocks
                                  ;; `forms-vec` is the one scope source: persistence
                                  ;; and model context both read it.
                                  :forms-vec forms-vec
                                  ;; Outbound image artifacts this iteration's
                                  ;; tool calls produced with `attach`,
                                  ;; each `{:tool-call-id :media-type :base64 …}`.
                                  ;; The conversation-suffix replays them as a
                                  ;; vision user message so the model SEES its
                                  ;; own images within the turn.
                                  :attachments iteration-attachments
                                  :reinspect-attachments reinspection-attachments
                                  :ctx-diff iter-ctx-diff
                                  :llm-provider (:llm-provider iteration-result)
                                  :llm-model (:llm-model iteration-result)
                                  ;; svar's canonical replay handle for this
                                  ;; iteration. Re-emitted only within this
                                  ;; live user turn via
                                  ;; `append-preserved-thinking-replay`; prior-turn
                                  ;; steps opt out with
                                  ;; `:preserved-thinking/replay? false`.
                                  :assistant-message (:assistant-message iteration-result)
                                  ;; Tool calls for this iteration — iteration-results-message
                                  ;; pairs one `tool_result` block per call's :id (the API requires
                                  ;; every tool_use be answered).
                                  :tool-calls (:tool-calls iteration-result)
                                  :preserved-thinking/replay? true}])
                  ;; Each step must change the next request (#514).
                  request-hash (hash effective-messages)
                  request-sends (if (= request-hash (:request-hash loop-state))
                                  (inc (long (:request-sends loop-state)))
                                  1)
                  repeated? (>= request-sends (long REPEATED_REQUEST_LIMIT))
                  final (when repeated?
                          {:answer {:answer repeated-request-text}
                           :iteration-count (inc (long iteration))
                           :status :error})]

              (when repeated?
                (log-stage! :final
                            iteration
                            {:reason :repeated-request
                             :iteration-count (inc (long iteration))
                             :message-count (count effective-messages)}))
              ;; Tool calls and accepted goal progress remain non-terminal;
              ;; only an accepted answer without active goal work ends the turn.
              (when on-chunk
                (on-chunk {:phase :iteration-final
                           :iteration (inc (long iteration))
                           :thinking thinking
                           :assistant-prose assistant-prose
                           :presentation-content presentation-content
                           :iteration-id iteration-id
                           :attachment-count (+ (count iteration-attachments) late-attachment-count)
                           :final final
                           :done? repeated?}))
              (if repeated?
                (merge final
                       {:status-id (loop-router/status->id :error) :trace (conj trace trace-entry)}
                       (accounting/turn-cost @accounting-atom turn-pricing))
                {::next-state (merge (dissoc loop-state :llm-provider :provider-error-feedback)
                                     {:iteration (inc (long iteration))
                                      :empty-iteration-streak 0
                                      :request-hash request-hash
                                      :request-sends request-sends
                                      :messages messages
                                      :trace (conj trace (store-trace! trace-store trace-entry))
                                      :trailer-iters (compact-trailer next-recent)})}))))))))

(defn- iteration-loop*
  "The core iteration loop. Runs assemble -> ask LLM -> execute -> persist
   until the model emits `:answer` or the user cancels. [[prepare-turn]] resolves
   the turn map once; each iteration threads it with the loop state through
   [[plan-request]], [[project-context]], [[call-provider]] and [[apply-result]]
   unless [[halted-turn]] ends the turn first. Each iteration and the turn log
   their phase times through `perf`."
  [environment user-request opts]
  (let [turn-start
        (perf/now-ns)

        prepare-start
        (perf/now-ns)

        prepare-ledger
        (perf/new-ledger)

        turn
        (binding [perf/*ledger* prepare-ledger]
          (prepare-turn environment user-request opts))

        prepare-ms
        (perf/ms-since prepare-start)

        start-start
        (perf/now-ns)

        first-state
        (start-turn! turn)

        start-ms
        (perf/ms-since start-start)]

    (binding [rt/*rlm-context* (merge rt/*rlm-context* {:rlm-phase :iteration-loop})]
      ;; A settled turn ends running prompt-cache warms; `idle` mode keeps them.
      (try
        (loop [loop-state first-state
               turn-phases {:prepare-turn prepare-ms :start-turn start-ms}
               turn-stages @prepare-ledger
               iterations 0]

          (let [ledger (perf/new-ledger)
                phases (volatile! {})
                timed (fn [k f x]
                        (let [s (perf/now-ns)
                              r (f x)]

                          (vswap! phases assoc k (perf/ms-since s))
                          r))
                iteration-start (perf/now-ns)
                outcome (binding [perf/*ledger* ledger]
                          (or (timed :halted
                                     (fn [_]
                                       (halted-turn turn loop-state))
                                     nil)
                              (->> (assoc turn
                                     :loop-state loop-state
                                     :iteration (:iteration loop-state)
                                     :trace (:trace loop-state)
                                     :trailer-iters (:trailer-iters loop-state)
                                     :llm-provider (:llm-provider loop-state))
                                   (timed :plan plan-request)
                                   (timed :context project-context)
                                   (timed :provider call-provider)
                                   (timed :apply apply-result))))
                _ (perf/close-ledger! ledger)
                _ (perf/log-iteration! (:iteration loop-state)
                                       (perf/ms-since iteration-start)
                                       @phases
                                       @ledger)
                turn-phases (merge-with + turn-phases @phases)
                turn-stages (reduce-kv (fn [m k {:keys [ms n]}]
                                         (-> m
                                             (update-in [k :ms] (fnil + 0.0) ms)
                                             (update-in [k :n] (fnil + 0) n)))
                                       turn-stages
                                       @ledger)]

            (if-let [next-state (::next-state outcome)]
              (recur next-state turn-phases turn-stages (inc (long iterations)))
              (do (perf/log-turn! (inc (long iterations))
                                  (perf/ms-since turn-start)
                                  turn-phases
                                  turn-stages)
                  (if-let [request (when-not (= :parked (:status outcome))
                                     @(:last-cache-request turn))]
                    (assoc outcome :prompt-cache-request
                           (assoc request :turn-position (or (:turn-position turn) 1)))
                    outcome)))))
        (finally (cache-warmer/turn-settled! (:prompt-cache-warmer environment)))))))

(defn iteration-loop
  "Run the core loop with disk-backed trace history, released on every exit path."
  [environment user-request opts]
  (with-trace-store #(iteration-loop* environment user-request (assoc opts ::trace-store %))))
