(ns com.blockether.vis.tui.chat
  "TUI-side projections over the canonical in-process gateway.

   On startup the TUI creates a fresh `:tui` gateway session by default.
   Pass `--session-id ID` or `--resume` to pick up an existing one.
   Session data is persisted in `~/.vis/vis.mdb` so you can come back to it."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.content :as content]
            [com.blockether.vis.tui.composer-attachment-rail :as attachment-rail]
            [com.blockether.vis.tui.composer-attachments :as composer-attachments]
            [com.blockether.vis.tui.terminal-image :as timg]
            [com.blockether.vis.tui.attachments :as attach]
            [com.blockether.vis.tui.iteration :as iteration]
            [com.blockether.vis.tui.recordings :as recordings]
            [taoensso.telemere :as t])
  (:import [java.io PrintWriter StringWriter]))

(set! *unchecked-math* :warn-on-boxed)

(defn- exception->log-data
  "Build a log-friendly map from an exception that preserves EVERYTHING
   diagnostic: class, message, ex-data, full stack trace, and the
   cause chain. The whole point is that when an error reaches the
   chat boundary, the next person reading the role-labelled file under
   `~/.vis/logs/` should not have to guess where it came from - the stack is right there.

   `.printStackTrace` includes nested causes (\"Caused by: ...\" blocks)
   by default, so a single string captures the entire chain without
   manual recursion."
  [^Throwable e]
  (let [sw (StringWriter.)]
    (.printStackTrace e (PrintWriter. sw))
    {:class (.getName (class e))
     :message (or (ex-message e) (.toString e))
     :ex-data (ex-data e)
     :stack (.toString sw)}))

(def ^:private encrypted-reasoning-placeholder
  "[provider returned encrypted reasoning; plaintext reasoning is unavailable]")

(defn- visible-thinking
  [thinking]
  (let [s (some-> thinking
                  str
                  str/trim)]
    (when-not (or (str/blank? (or s "")) (= encrypted-reasoning-placeholder s)) s)))

(defn- visible-code-segments?
  "True when an iteration block has at least one `:code` segment that
   should reach the user. Mirrors the live progress predicate."
  [b]
  (boolean (some #(= :code (:kind %)) (:render-segments b))))

(defn- structurally-silent-block?
  "True for explicitly host-bookkeeping forms that should never appear in user traces."
  [b]
  (boolean (:vis/structurally-silent? b)))

(defn- form-result-kind
  "Mirror `progress/form-result-kind` for restored sessions. A form is
   `:tool`-kind whenever its Python execution touched the tool surface,
   which is recorded by its channel sink entries."
  [{:keys [error channel]}]
  (cond error :error
        (seq channel) :tool
        :else :value))

(defn- form-result-detail
  "Project the first restored channel entry to the detail map the TUI labels consume."
  [{:keys [channel]}]
  (when (seq channel)
    (let [first-ok (or (first (filter #(get % "is_success") channel)) (first channel))]
      (cond-> {}
        (get first-ok "symbol")
        (assoc :op (get first-ok "symbol"))

        (get first-ok "tag")
        (assoc :tag (get first-ok "tag"))))))

(defn- block->form-record
  "Materialize one DB-iteration block into a `:forms` entry. The shape
   matches the live progress tracker's per-form map so the renderer
   uses one code path for live and resumed traces.

   The display metadata is projected through `vis/form->display` — the ONE
   canonical display-key projection (`internal/channel/form.clj`) the live wire and the
   gateway also use. Canonical `:stdout` remains on the record; every channel
   derives presentation locally. On top of the shared projection we layer only
   bounded output/error, duration/channel, computed op metadata, and restore-only
   status flags."
  [block]
  (cond-> (merge (vis/form->display (vis/form-with-display block))
                 {:started-at-ms nil
                  :duration-ms (:duration-ms block)
                  ;; Keep the raw sink slice so the shared `iteration/entry-ops` derives the
                  ;; SAME DISPLAY-state ops the live path derives from its `:channel`.
                  :channel (vec (:channel block))
                  :stdout (:stdout block)
                  ;; Op metadata computed from the persisted block.
                  :result-kind (form-result-kind block)
                  :result-detail (form-result-detail block)
                  :error (:error block)
                  :success? (nil? (:error block))
                  :silent? (and (nil? (:error block))
                                (or (:silent block) (structurally-silent-block? block)))})
    ;; Activity is the form's own bounded receipt, not a display field, so the
    ;; shared projection above does not carry it. Without this line the record
    ;; KEEPS what the step did and the reopened session shows none of it — the
    ;; program and its result survive, the chronology under them does not.
    (some? (:activity block))
    (assoc :activity (:activity block))))

(defn- hydrate-error
  "Rehydrate an error and the gateway-owned provider presentation attached to it."
  ([raw] (when (some? raw) (if (map? raw) (vis/wire->engine raw) raw)))
  ([raw provider-info]
   (cond-> (hydrate-error raw)
     (and (map? raw) (map? provider-info))
     (assoc :provider-error-info (vis/wire->engine provider-info)))))

(defn- user-input-rows
  "Queued messages one step received through `→ Send now`, as the trace entry
   keeps them: the wire rows of a `turn.input` event or of a persisted
   iteration's `user_input`, in queue order, without blank requests."
  [rows]
  (into []
        (keep (fn [row]
                (when (map? row)
                  (let [request (some-> (get row "request")
                                        str
                                        not-empty)]
                    (when request
                      (cond-> {:request request}
                        (get row "queued_turn_id")
                        (assoc :queued-turn-id (str (get row "queued_turn_id")))

                        (get row "display_request")
                        (assoc :display-request (str (get row "display_request")))

                        (seq (get row "attachment_previews"))
                        (assoc :attachment-previews (vec (get row "attachment_previews")))))))))
        (vec (or rows []))))

(defn- it->iteration-entry
  "Turn one persisted iteration row into the same shape the live
   progress tracker produces — a map carrying `:thinking`, `:forms`,
   and `:provider-fallbacks`. The renderer consumes both live and
   resumed traces through this single shape."
  [{:keys [produced-answer? last-iteration-id]} it]
  ;; The persisted shape that drives a restored bubble is the
  ;; per-form `:forms` envelope vec on the iteration row (one entry
  ;; per top-level form the model wrote). Restored bubbles must read those
  ;; same per-form envelopes as live bubbles, otherwise errors and channel
  ;; previews collapse into one opaque iteration card.
  (let [iter-code
        (or (get it "code") "")

        envelopes
        (vec (or (get it "forms") []))

        ;; Sentinel block when the iteration ran no forms (eval timeout,
        ;; pre-eval rejection, etc.). Keep the iteration visible with
        ;; whatever code text we have so the bubble doesn't collapse to
        ;; nothing on restore. A failed model call (a provider 401, for
        ;; example) has no code and no error on its row, because the turn's
        ;; error block reports it. It ran nothing, so it gets no block:
        ;; an empty block made the step digest say RAW EXECUTION.
        fallback-blocks
        (if (and (str/blank? iter-code) (nil? (get it "error")))
          []
          [(cond-> {:position 0 :code iter-code}
             (some? (get it "render_segments"))
             (assoc :render-segments (get it "render_segments"))

             (some? (get it "duration_ms"))
             (assoc :duration-ms (get it "duration_ms"))

             (some? (get it "error"))
             (assoc :error (hydrate-error (get it "error"))))])

        envelope->block
        (fn [idx env]
          (let [src
                (or (get env "src") (get env "source") (get env "code") "")

                segments
                (vis/parse-block-display src)]

            ;; Project the persisted envelope's whole display-key set via
            ;; `vis/form->display`, then layer provenance and parsed source segments.
            (cond-> (merge (vis/form<-wire env)
                           {:position idx
                            :code src
                            ;; `:scope` ("tN/iM/fK") preserves the per-form
                            ;; provenance string the engine stamped at write time.
                            :scope (get env "scope")
                            :tag (get env "tag")})
              (contains? env "stdout")
              (assoc :stdout (get env "stdout"))

              (contains? env "error")
              (assoc :error (hydrate-error (get env "error")))

              ;; Activity is a STRUCTURED snapshot, not a verbatim display field: the
              ;; envelope carries it in wire spelling, so it is rehydrated exactly like
              ;; the live `block.activity` frame. Without this the record KEPT the
              ;; activity and a reopened session painted none of it — every step lost
              ;; its receipt the moment the turn stopped streaming.
              (some? (get env "activity"))
              (assoc :activity (activity-contract/from-wire (get env "activity")))

              (seq segments)
              (assoc :render-segments segments)

              (some? (get env "duration_ms"))
              (assoc :duration-ms (get env "duration_ms"))

              (contains? env "silent")
              (assoc :silent (boolean (get env "silent"))))))

        all-blocks
        (if (seq envelopes) (vec (map-indexed envelope->block envelopes)) fallback-blocks)

        answer-here?
        (and produced-answer? (= (get it "id") last-iteration-id) (seq all-blocks))

        preflight-source?
        (fn [b]
          (let [c (some-> (:code b)
                          str
                          str/triml)]
            (and c (str/starts-with? c "(vis/preflight-error"))))

        preflight-idxs
        (into #{}
              (keep-indexed (fn [i b]
                              (when (or (:preflight? b) (preflight-source? b)) i)))
              all-blocks)

        answer-idx
        (when answer-here?
          (let [idx
                (or (get it "answer_position") (dec (count all-blocks)))

                block
                (when (and (integer? idx) (not (neg? (long idx))) (< (long idx) (count all-blocks)))
                  (get all-blocks idx))]

            (when (and block
                       (not (visible-code-segments? block))
                       (str/includes? (str (:code block)) "done("))
              idx)))

        elide-idxs
        (cond-> preflight-idxs
          (some? answer-idx)
          (conj answer-idx))

        visible
        (into []
              (keep-indexed (fn [idx b]
                              (when-not (contains? elide-idxs idx) b)))
              all-blocks)

        ;; New per-form envelopes carry :duration-ms. Older DB rows do
        ;; not; recover the iteration eval duration when exactly one
        ;; non-answer form remains visible after `(done ...)` elision so
        ;; restored green footers still match live bubbles.
        duration-fallback-idxs
        (when (some? (get it "duration_ms"))
          (into []
                (keep-indexed (fn [idx b]
                                (let [src (some-> (:code b)
                                                  str
                                                  str/triml)]
                                  (when (and (nil? (:duration-ms b))
                                             (not (str/starts-with? (or src "") "done(")))
                                    idx))))
                visible))

        visible
        (if (= 1 (count duration-fallback-idxs))
          (update visible (first duration-fallback-idxs) assoc :duration-ms (get it "duration_ms"))
          visible)

        ;; One restored block per persisted form envelope — parity with the live
        ;; tracker, which emits one start/output pair per top-level form. Keeping
        ;; those envelopes separate preserves every form's stdout and error.
        ;; `:forms` are the PERSISTED proof envelopes (model-facing, one per
        ;; top-level form). `iteration/canonicalize` derives the DISPLAY-state
        ;; `:ops` from each envelope's `:channel` sink slice — `:ops` is what
        ;; the renderer paints as block op rows; `:forms` stays proof-granular.
        forms
        (mapv block->form-record visible)]

    (iteration/canonicalize
      {:position (when-let [p (get it "position")]
                   (dec (long p)))
       :thinking (visible-thinking (get it "thinking"))
       ;; The commentary the model wrote beside its code. The live
       ;; tracker keeps it from the `:assistant-prose` chunk; the row
       ;; persists the same text, so a settled or reopened bubble paints
       ;; the prose block the reader watched land between THINKING and
       ;; the code band instead of dropping it.
       :presentation-content (get it "presentation_content")
       :assistant-prose (if (vector? (get it "presentation_content"))
                          (not-empty (content/presentation-markdown (get it
                                                                         "presentation_content")))
                          (some-> (get it "assistant_prose")
                                  str
                                  str/trim
                                  not-empty))
       :provider-fallbacks (get it "llm_routing_trace")
       :iteration-id (get it "id")
       :attachments (vec (or (get it "attachments") []))
       ;; The queued messages this step received (`→ Send now`),
       ;; painted as a "You" block at the top of the step.
       :user-input (not-empty (user-input-rows (get it "user_input")))
       :forms forms})))

(defn slash-turn-rows?
  "True when gateway iteration rows hold a slash turn's synthetic `user-slash` form."
  [turn-iterations]
  (boolean (some (fn [it]
                   (some #(= "user-slash" (str (get % "tag"))) (get it "forms")))
                 turn-iterations)))

(defn iteration-rows->trace
  "Project canonical gateway iteration rows into the TUI trace shape. Used both
   by restored transcript history and by the terminal refresh of a live turn.
   A slash turn has no trace: its answer is the result, not a raw form (Vis #363)."
  [turn-iterations produced-answer?]
  (if (slash-turn-rows? turn-iterations)
    []
    (let [rows
          (vec (or turn-iterations []))

          last-iteration-id
          (get (last rows) "id")]

      (mapv (partial it->iteration-entry
                     {:produced-answer? produced-answer? :last-iteration-id last-iteration-id})
            rows))))

(def ^:private trace-prose-keys
  "Trace-entry keys the ITERATION bubble paints as answer Markdown: the live
   provider stream (retained while the iteration has no forms) and the persisted
   end-of-iteration commentary. Either can hold the very text a settled answer
   block also carries."
  [:content-stream :assistant-prose])

(defn- settled-prose-markdown
  "Trimmed Markdown of every PROSE block in a settled answer - exactly the
   strings the answer band under the trace will paint."
  [answer]
  (into #{}
        (keep (fn [block]
                (when (and (map? block) (#{"prose" "visual" "conversation"} (get block "type")))
                  (some-> (if (= "conversation" (get block "type"))
                            (get block "text")
                            (get block "markdown"))
                          str
                          str/trim
                          not-empty))))
        (vec (or answer []))))

(defn drop-answered-trace-prose
  "`trace` with every entry's own copy of prose the SETTLED answer already
   carries removed.

   Regression, issue #145: a final iteration that returns no code form keeps its
   live `:content-stream` (the renderer only drops that stream once forms land)
   while the identical Markdown settles as the turn's answer block under a fresh
   block id - so the same text sat twice in the model and painted twice, once
   wrapped to the iteration width inside the bubble and once to the full width
   as the answer. The persisted row carries the same duplicate when the model
   narrates its answer and then passes the SAME text to `done(...)`: once as the
   iteration's `assistant_prose`, once as the turn's content. Normalizing at this
   ONE funnel - every settle path and the transcript restore alike - keeps the
   renderer dumb and keeps `virtual`'s height estimate agreeing with what is
   painted. The turn is over by now, so the answer band owns that prose; live
   streaming never reaches here. The match is exact on the trimmed text, so
   commentary that merely resembles the answer survives."
  [trace answer]
  (let [answer-ids
        (into #{} (map #(get % "id")) answer)

        trace
        (mapv (fn [entry]
                (if-let [blocks (:presentation-content entry)]
                  (let [remaining (filterv #(not (contains? answer-ids (get % "id"))) blocks)]
                    (assoc entry
                      :presentation-content remaining
                      :assistant-prose (not-empty (content/presentation-markdown remaining))))
                  entry))
              trace)

        answered
        (settled-prose-markdown answer)]

    (if (empty? answered)
      trace
      (mapv (fn [entry]
              (if (or (not (map? entry)) (vector? (:presentation-content entry)))
                entry
                (reduce (fn [e k]
                          (if (contains? answered
                                         (some-> (get e k)
                                                 str
                                                 str/trim
                                                 not-empty))
                            (dissoc e k)
                            e))
                        entry
                        trace-prose-keys)))
            (vec trace)))))

(defn user-message
  "Create a canonical user message."
  ([text] (user-message text (java.util.Date.)))
  ([text timestamp]
   (let [markdown (or text "")]
     {:role :user
      :content [{"id" (str (java.util.UUID/randomUUID)) "type" "prose" "markdown" markdown}]
      :text markdown
      :timestamp timestamp})))

(defn error-content
  "Canonical blocks for a failed gateway result."
  [result]
  (let [blocks (vec (or (get result "content") []))]
    (if (seq blocks)
      blocks
      [{"id" (str (java.util.UUID/randomUUID))
        "type" "error"
        "code" "turn_failed"
        ;; The block's own `"code"` is the label both surfaces paint ABOVE the
        ;; sentence, so an `ERROR: ` prefix inside the sentence says the same
        ;; word twice (`turn_failed ERROR: turn failed`). Keep the bare message.
        "message" (vis/error-message (get result "error"))
        "retryable" false}])))

(defn completion-content
  "Canonical blocks for a settled gateway result. A queued turn that the running
   turn took (send now) settles with status `sent` and no answer; it gets one
   notice that names the step, so the bubble says where the message went
   instead of standing empty."
  [result]
  (if (and (= "sent" (get result "status")) (empty? (get result "content")))
    [{"id" (str (java.util.UUID/randomUUID))
      "type" "notice"
      "code" "turn_sent"
      "message" (if-let [step (get result "iteration")]
                  (str "Sent into the running turn · step " step)
                  "Sent into the running turn.")}]
    (get result "content")))

(defn- provider-attempt->text
  "One canonical provider attempt as `provider/model: status reason`."
  [attempt]
  (let [provider
        (vis/non-blank (get attempt "provider"))

        model
        (vis/non-blank (get attempt "model"))

        status
        (vis/non-blank (get attempt "status"))

        reason
        (vis/non-blank (get attempt "reason"))

        route
        (str/join "/" (remove nil? [provider model]))

        verdict
        (str/join " " (remove nil? [status reason]))]

    (not-empty (str route (when (and (seq route) (seq verdict)) ": ") verdict))))

(defn- provider-error->markdown
  "Project one structured provider block without parsing its fallback message."
  [block]
  (let [title
        (vis/non-blank (get block "title"))

        explanation
        (vis/non-blank (get block "explanation"))

        next-step
        (vis/non-blank (get block "next_step"))

        code
        (vis/non-blank (get block "code"))

        body
        (vis/non-blank (get block "body"))

        provider-label
        (if (= "unroutable" (get block "kind")) "Route" "Provider")

        facts
        (remove nil?
          [(when-let [status (vis/non-blank (get block "status"))]
             (str "HTTP " status))
           (when-let [provider (vis/non-blank (get block "provider"))]
             (str provider-label " " provider))
           (when-let [request-id (vis/non-blank (get block "request_id"))]
             (str "Request " request-id))
           (when-let [log-id (vis/non-blank (get block "log_id"))]
             (str "Log " log-id))])

        attempts
        (keep provider-attempt->text (get block "attempts"))

        diagnostics
        (remove str/blank?
          [(when code (str "Error code: `" code "`"))
           (when (seq attempts) (str "**Providers tried:** " (str/join " · " attempts)))
           (when body (str "**Provider response:**\n\n    " (str/replace body "\n" "\n    ")))])]

    (str/join
      "\n\n"
      (remove str/blank?
        [title explanation next-step (when (= "auth" (get block "kind")) "[Sign in](vis:providers)")
         (when (seq facts) (str/join " · " (map #(str "`" % "`") facts)))
         (when (seq diagnostics) (str "**Diagnostics**\n\n" (str/join "\n\n" diagnostics)))]))))

(defn content->markdown
  "Disposable Markdown projection of canonical content blocks."
  [blocks]
  (->> blocks
       (keep
         (fn [block]
           (case (get block "type")
             ("prose" "visual")
             (get block "markdown")

             "conversation"
             (content/presentation-markdown [block])

             "code"
             (str "```" (or (get block "language") "") "\n" (get block "text" "") "\n```")

             "reasoning"
             (get block "text")

             ;; Structured provider failures lead with the canonical diagnosis and
             ;; action, then preserve their upstream evidence below it. Legacy/internal
             ;; errors retain the machine code a bug report quotes and put their message
             ;; in its own paragraph. A NOTICE remains human prose without a duplicate
             ;; machine token.
             "error"
             (let [message
                   (get block "message")

                   code
                   (get block "code")]

               (if (seq (get block "title"))
                 (provider-error->markdown block)
                 (if (and (seq code) (seq message)) (str "**" code "**\n\n" message) message)))

             "notice"
             (get block "message")

             "tool"
             (some-> (get block "output")
                     str)

             nil)))
       (str/join "\n\n")))

(defn render-answer
  "Project canonical content blocks to Markdown for clipboard/export callers."
  [blocks]
  (content->markdown blocks))

(defn assistant-message
  "Create a canonical assistant message from typed content blocks."
  ([blocks] (assistant-message blocks (java.util.Date.)))
  ([blocks timestamp]
   (let [blocks (vec (or blocks []))]
     {:role :assistant :content blocks :text (content->markdown blocks) :timestamp timestamp})))

(def ^:private vis-image-fence-re
  ;; A whole `vis-image` fenced block (the shape input/collapse-paste-placeholders
  ;; emits). Matched so a resume can drop STALE fences whose source path is gone
  ;; before re-emitting durable, DB-backed ones.
  #"(?s)\n?````vis-image\n.*?\n````\n?")

(defn- strip-image-fences
  "Remove every `vis-image` fenced block from `md` - a stale one points at a
   source path that may have vanished; the durable DB-backed fences replace it."
  [md]
  (str/replace (str md) vis-image-fence-re "\n"))

(def ^:private vis-fence-re
  ;; Any four-backtick `vis-*` disclosure block. Its body is DATA the renderer
  ;; parses (image path, mime, the verbatim paste payload) and must survive
  ;; display rewriting untouched.
  #"(?s)\n?````vis-(?:image|paste)\n.*?\n````\n?")

(defn- chip-image-paths
  "`md` with every bare image path in the PROSE collapsed to a `name.png` chip,
   leaving every `vis-image`/`vis-paste` fence body byte-identical. A turn
   persisted with a raw `/var/folders/…/clipboard-….png` (no collapsed display
   copy) then reads as the picture's name instead of an OS temp path, while the
   fences the renderer parses to DRAW pictures keep their real paths."
  [md]
  (let [s
        (str md)

        matcher
        (re-matcher vis-fence-re s)

        out
        (StringBuilder.)]

    (loop [pos 0]
      (if (.find matcher)
        (let [start (.start matcher)
              end (.end matcher)]

          (.append out ^String (attach/text->inline-chips (subs s pos start)))
          (.append out ^String (subs s start end))
          (recur end))
        (do (.append out ^String (attach/text->inline-chips (subs s pos))) (str out))))))

(defn- attachment-image-fence
  "One `vis-image` fenced block pointing at a DURABLE cache file materialized from
   a persisted attachment, so a resumed session re-renders the picture from
   DB-owned bytes even after the original (OS-temp) source path is gone. `n` is
   the 1-based caption index; `desc` a `terminal-image/materialize-attachment`
   descriptor. Body lines mirror `input/collapse-paste-placeholders`: summary,
   path, mime, `WxH`, size-label."
  [n {:keys [path mime filename width height size-label]}]
  (str "\n````vis-image\n"
       "[Image #"
       n
       ": "
       filename
       "]"
       "\n"
       path
       "\n"
       (or mime "")
       "\n"
       (if (and width height) (str width "x" height) "")
       "\n"
       (or size-label "")
       "\n````\n"))

(defn- attachment-transcript-fence
  "One `vis-transcript` fenced block: the words a persisted RECORDING says.

   A terminal cannot play a voice memo, so its chip is the whole of what the reader
   gets — and the chip says only that a file arrived. The gateway transcribed it once
   with its own speech engine on the turn that carried it, and the model was given
   exactly this string; the fence puts the same words one keypress away
   (`render/transcript-code-block?` paints it collapsed, like a paste).

   `n` is the 1-based caption index; body lines mirror the paste shape: the summary
   token, then the payload."
  [n filename transcript]
  (str "\n````vis-transcript\n" "[Transcription #" n ": " filename "]" "\n" transcript "\n````\n"))

(defn- attachment-transcripts
  "Every `vis-transcript` fence one persisted turn's USER recordings earn, in order.
   Empty when nothing was transcribable — an engine-less build, or a memo nothing
   could read, renders exactly as it does today."
  [attachments]
  (->> attachments
       (filter #(= "user" (str (get % "source"))))
       (keep (fn [att]
               (let [transcript (str/trim (str (get att "transcription")))]
                 (when (and (str/starts-with? (str (get att "media_type")) "audio/")
                            (seq transcript))
                   [(str (get att "filename")) transcript]))))
       vec))

(defn- attachment-words-markdown [transcripts]
  (str/join "" (map-indexed (fn [i [filename words]]
                             (attachment-transcript-fence (inc (long i)) filename words))
                           transcripts)))

(defn refresh-attachment-words
  "Replace just the attachment transcripts of a user message. Keep its content ID."
  [message attachments]
  (let [markdown (attachment-words-markdown (attachment-transcripts attachments))
        previous (or (:attachment-words message) "")
        text (str (:text message))]
    (if (or (str/blank? markdown) (= previous markdown))
      message
      (let [base (if (str/ends-with? text previous)
                   (subs text 0 (- (count text) (count previous)))
                   text)
            text (str (str/trimr base) markdown)]
        (-> message
            (assoc :text text :attachment-words markdown)
            (assoc-in [:content 0 "markdown"] text))))))

(defn- attachment-file-chips
  "Visible history labels for USER files with neither a visual nor transcript fence.

   Explicit submission carries no source path in the request text, so documents and
   unread recordings need this durable descriptor-derived fallback."
  [attachments]
  (->> attachments
       (keep-indexed
         (fn [i att]
           (let [media
                 (str (get att "media_type"))

                 transcript
                 (str/trim (str (get att "transcription")))

                 ;; A recording with no words says WHY on the chip. Before this, a
                 ;; memo nothing could read looked exactly like a document.
                 note
                 (when (str/starts-with? media "audio/")
                   (get attachment-rail/transcription-notes
                        (str (get att "transcription_status"))))]

             (when (and (= "user" (str (get att "source")))
                        (not (str/starts-with? media "image/"))
                        (not (timg/video-mime? media))
                        (not (and (str/starts-with? media "audio/") (seq transcript))))
               (str "\n[Attachment #"
                    (inc (long i))
                    ": "
                    (get att "filename")
                    (when note (str " — " note))
                    "]\n")))))
       (str/join "")))

(defn- user-request-with-images
  "Re-render a persisted turn's user attachments from DB-owned descriptors.

   Stills and clips become durable `vis-image` fences, recordings with recognized
   speech become `vis-transcript` fences, and every remaining document or recording
   keeps a visible filename chip. Whatever prose survives goes through
   `attach/text->inline-chips`; this is display-only and never re-sends a path."
  [user-request attachments]
  (let [descs
        (->> attachments
             (filter #(= "user" (str (get % "source"))))
             (keep timg/materialize-attachment)
             vec)

        transcripts
        (attachment-transcripts attachments)

        file-chips
        (attachment-file-chips attachments)]

    (if (and (empty? descs) (empty? transcripts) (str/blank? file-chips))
      (chip-image-paths user-request)
      (str (str/trimr (chip-image-paths (strip-image-fences user-request)))
           (str/join ""
                     (map-indexed (fn [i d]
                                    (attachment-image-fence (inc (long i)) d))
                                  descs))
           file-chips
           (attachment-words-markdown transcripts)))))

(defn user-request-with-staged-attachments
  "Add composer attachments to the optimistic user message before the gateway reply.

   Visual files retain their live source path in a `vis-image` fence; every other
   file gets a filename chip. Persisted history later rebuilds the same content from
   durable gateway descriptors via [[user-request-with-images]]."
  [user-request attachments]
  (let [visual?
        (fn [{:keys [media-type]}]
          (or (str/starts-with? (str media-type) "image/") (timg/video-mime? media-type)))

        visuals
        (->> attachments
             (filter visual?)
             (mapv (fn [{:keys [path media-type filename width height]}]
                     {:path path :mime media-type :filename filename :width width :height height})))

        files
        (->> attachments
             (remove visual?)
             (map-indexed (fn [i {:keys [filename]}]
                            (str "\n[Attachment #" (inc (long i)) ": " filename "]\n")))
             (str/join ""))]

    (if (and (empty? visuals) (str/blank? files))
      (chip-image-paths user-request)
      (str (str/trimr (chip-image-paths (strip-image-fences user-request)))
           (str/join ""
                     (map-indexed (fn [i d]
                                    (attachment-image-fence (inc (long i)) d))
                                  visuals))
           files))))

(defn- turns->messages
  "Wire transcript turns (oldest-first) -> the TUI's flat message vector.
   Returns a vec of {:role :user|:assistant :text str :timestamp #inst ...}.
   Assistant messages include the code execution trace from all iterations.

   PURE projection over whatever rows it is handed, so ONE window of the
   transcript (`vis/gateway-transcript-page`) renders byte-identically to the
   same turns inside a whole-session read. That is what makes lazy paging safe."
  [transcript-turns]
  (try
    (let [turns (->> (or transcript-turns [])
                     ;; Drop the turn currently IN FLIGHT — the caller ATTACHES to it
                     ;; and streams it live (see resume-session / :attach-running-turn),
                     ;; so rebuilding its half-written `:running` row here would double
                     ;; the bubble (once frozen from the DB, once live).
                     (remove #(= "running" (str (get % "status")))))]
      (into
        []
        (mapcat
          (fn [q]
            (let [turn-recordings (recordings/persisted-recordings (get q "attachments"))
                  user-message (cond-> (assoc (user-message (user-request-with-images
                                                              (or (get q "request") "")
                                                              (get q "attachments"))
                                                            (or (some-> (get q "created_at")
                                                                        long
                                                                        ((fn [^long ms]
                                                                           (java.util.Date. ms))))
                                                                (java.util.Date.)))
                                         ;; Reloaded/persisted turns carry no :client-turn-id, so without this
                                         ;; `turn-identity` returns nil and every `[Pasted #N]` disclosure collapses
                                         ;; to the same unscoped node-id (`user:paste:dN`) — clicking one paste would
                                         ;; toggle every paste in the session. Stamp the gateway turn id (same one the
                                         ;; assistant message carries) so reloaded paste ids are turn-scoped, exactly
                                         ;; like the live send path scopes them by :client-turn-id.
                                         :session-turn-id (get q "turn_id")
                                         :turn-position (get q "position")
                                         :attachment-words (attachment-words-markdown
                                                             (attachment-transcripts (get q "attachments")))
                                         :request-kind (some-> (get q "request_kind")
                                                               keyword)
                                         :council (get q "council"))
                                 ;; C-x a p plays the recordings of the turn.
                                 (seq turn-recordings)
                                 (assoc :recordings turn-recordings))
                  ;; `:prior-outcome :cancelled` is how the
                  ;; persistance layer marks an aborted turn (the
                  ;; sweep + cancel paths both write that value).
                  cancelled? (= "cancelled" (str (get q "prior_outcome")))
                  ;; Persisted history carries the same canonical content blocks as live turns.
                  content-blocks (let [stored (vec (or (get q "content") []))]
                                   (if (and cancelled? (empty? stored))
                                     [{"id" (str (get q "turn_id") ":cancelled")
                                       "type" "notice"
                                       "code" "turn_cancelled"
                                       "message" "Cancelled by user."}]
                                     stored))
                  model (get q "model")
                  ;; Canonical string-keyed token shape, passed through to the
                  ;; per-bubble render contract. "input" is TOTAL; the detail
                  ;; keys are subsets. Absent keys stay absent.
                  tokens (cond-> {}
                           (get q "input_tokens")
                           (assoc "input" (get q "input_tokens"))

                           (get q "input_regular_tokens")
                           (assoc "input_regular" (get q "input_regular_tokens"))

                           (get q "input_cache_read_tokens")
                           (assoc "cached" (get q "input_cache_read_tokens"))

                           (get q "input_cache_write_tokens")
                           (assoc "cache_created" (get q "input_cache_write_tokens"))

                           (get q "output_tokens")
                           (assoc "output" (get q "output_tokens"))

                           (get q "output_reasoning_tokens")
                           (assoc "reasoning" (get q "output_reasoning_tokens")))
                  iteration-count (get q "iteration_count")
                  duration-ms (get q "duration_ms")
                  tokens-per-second (get q "tokens_per_second")
                  cost (when-let [total-cost (or (get q "total_cost") (get q "cost"))]
                         (cond-> {"total_cost" total-cost}
                           (get q "provider")
                           (assoc "provider" (get q "provider"))

                           (get q "model")
                           (assoc "model" (get q "model"))))
                  ;; Rebuild trace from gateway transcript iterations + blocks.
                  ;; The answer-bearing form (last expression of
                  ;; the answer iteration, per rule b') is
                  ;; ELIDED from the per-iteration parallel
                  ;; vectors so resumed sessions render the
                  ;; same way live ones do - just the answer
                  ;; text below the iteration trace, never the
                  ;; `(done "...")` call as code above it.
                  turn-iterations (vec (get q "iterations"))
                  last-it (last turn-iterations)
                  llm-routing (cond-> {}
                                (get last-it "llm_selected")
                                (assoc :selected (get last-it "llm_selected"))

                                (get last-it "llm_actual")
                                (assoc :actual (get last-it "llm_actual"))

                                (contains? last-it "is_llm_fallback")
                                (assoc :fallback? (get last-it "is_llm_fallback"))

                                (seq (get last-it "llm_routing_trace"))
                                (assoc :trace (get last-it "llm_routing_trace")))
                  produced-answer? (seq content-blocks)
                  ;; A slash turn persists ONE synthetic iteration whose envelope is
                  ;; tagged `:user-slash`; `iteration-rows->trace` gives it no trace. A
                  ;; `user-bash` form is the bang command's one visible stdout owner
                  ;; and must remain in the trace.
                  slash-turn? (slash-turn-rows? turn-iterations)
                  trace (iteration-rows->trace turn-iterations produced-answer?)
                  ;; The answer band owns prose the settled answer repeats (issue #145);
                  ;; the restore keeps one copy exactly like the live settle path.
                  traces (drop-answered-trace-prose trace content-blocks)
                  assistant-message (cond-> (assistant-message content-blocks
                                                               (or (some-> (get q "created_at")
                                                                           long
                                                                           ((fn [^long ms]
                                                                              (java.util.Date.
                                                                                ms))))
                                                                   (java.util.Date.)))
                                      true
                                      (assoc :session-turn-id
                                        (get q "turn_id") :turn-position
                                        (get q "position"))

                                      ;; The turn holds its team, so its card paints with it.
                                      (seq (get q "agents"))
                                      (assoc :session-agents (vec (get q "agents")))

                                      (map? (get q "team_clock"))
                                      (assoc :session-team-clock (get q "team_clock"))

                                      (seq traces)
                                      (assoc :traces traces)

                                      model
                                      (assoc :model model)

                                      (:selected llm-routing)
                                      (assoc :llm-selected (:selected llm-routing))

                                      (:actual llm-routing)
                                      (assoc :llm-actual (:actual llm-routing))

                                      (contains? llm-routing :fallback?)
                                      (assoc :llm-fallback? (:fallback? llm-routing))

                                      (seq (:trace llm-routing))
                                      (assoc :llm-routing-trace (:trace llm-routing))

                                      iteration-count
                                      (assoc :iteration-count iteration-count)

                                      duration-ms
                                      (assoc :duration-ms duration-ms)

                                      tokens-per-second
                                      (assoc :tokens-per-second tokens-per-second)

                                      cost
                                      (assoc :cost cost)

                                      (seq tokens)
                                      (assoc :tokens tokens)

                                      cancelled?
                                      (assoc :status :cancelled)

                                      slash-turn?
                                      (assoc :slash? true))]

              [user-message assistant-message])))
        turns))
    (catch Exception e
      (t/log! {:level :warn
               :id ::rebuild-history-failed
               :data (exception->log-data e)
               :msg (str "Failed to rebuild history: " (ex-message e))})
      [])))

(defn- lacks-bytes?
  "True when the TUI shows or plays user attachment `att` and has no bytes for it: its
   transcript row has no `base64` and the attachment cache does not hold its file."
  [att]
  (let [media (str (get att "media_type"))]
    (and (= "user" (str (get att "source")))
         (str/blank? (str (get att "base64")))
         (cond (recordings/audio? media) (not (recordings/cached? att))
               (or (str/starts-with? media "image/") (timg/video-mime? media))
               (not (timg/materialized? att))
               :else false))))

(defn- with-attachment-bytes
  "`turns` with the bytes that their transcript rows left out. The gateway sends a large
   user file as a row with a `size` and no `base64`, and the turn attachments route has
   its bytes. This makes one read for each turn that needs it, and no read after the
   attachment cache holds the file. A failed read leaves the row as it came."
  [session-id turns]
  (mapv (fn [turn]
          (if (or (= "running" (str (get turn "status")))
                  (not-any? lacks-bytes? (get turn "attachments")))
            turn
            (let [payloads (try (into {}
                                      (map (juxt #(get % "id") #(get % "base64")))
                                      (vis/gateway-turn-attachments session-id
                                                                    (get turn "turn_id")))
                                (catch Exception _ {}))]
              (update turn
                      "attachments"
                      (partial mapv
                               (fn [att]
                                 (if-let [payload (and (lacks-bytes? att)
                                                       (get payloads (get att "id")))]
                                   (assoc att "base64" payload)
                                   att)))))))
        turns))

(defn rebuild-history
  "The WHOLE session's history. UNBOUNDED: the gateway hydrates every turn and
   every iteration before this returns, which on a long session is seconds of
   work and megabytes of JSON. Kept for surfaces that genuinely need all of it
   (a whole-session export); interactive open goes through `history-page`."
  [session-id]
  (try (turns->messages (with-attachment-bytes session-id (vis/gateway-transcript session-id)))
       (catch Exception e
         (t/log! {:level :warn
                  :id ::rebuild-history-failed
                  :data (exception->log-data e)
                  :msg (str "Failed to rebuild history: " (ex-message e))})
         [])))

(def ^:const resume-tail-turns
  "How many of the NEWEST turns a session opens with. The TUI lands at the
   bottom, so anything above the first viewport is invisible work — it is
   fetched lazily when the user actually scrolls UP."
  10)

(def ^:const older-page-turns "Window size for one scroll-up page of OLDER turns." 10)

(defn history-page
  "ONE window of `session-id`'s history, projected like `rebuild-history`.

   `opts`: `:limit` turns (nil = all), `:offset` 0-based start in the
   OLDEST-FIRST turn list (nil = the NEWEST `:limit` turns). The gateway also
   caps a window in BYTES, so `:offset` comes back as the window it ACTUALLY
   served — always page from THAT, never from your own arithmetic.

   Returns `{:messages [...] :offset n :total n :has-more bool}`, or a
   zero-length page on failure (never nil, so callers need no nil-dance)."
  [session-id opts]
  (try (let [page
             (vis/gateway-transcript-page session-id (select-keys opts [:limit :offset]))

             turns
             (with-attachment-bytes session-id (get page "turns"))]

         {:messages (turns->messages turns)
          :offset (long (or (get page "offset") 0))
          :total (long (or (get page "total") 0))
          :has-more (boolean (get page "has_more"))})
       (catch Exception e
         (t/log! {:level :warn
                  :id ::history-page-failed
                  :data (exception->log-data e)
                  :msg (str "Failed to load history page: " (ex-message e))})
         ;; `:failed` so the scroll-up loader can tell "nothing older exists" from
         ;; "the gateway blew up" — the latter must NOT retire the cursor, or one
         ;; transient error would permanently freeze the session's history at the
         ;; page it happens to have.
         {:messages [] :offset 0 :total 0 :has-more false :failed true})))

(defn older-history
  "The page of turns immediately ABOVE `offset` (the current oldest loaded
   window start). `nil` when there is nothing older left to fetch.

   The window ENDS at `offset`. A session opens on its NEWEST turns and the
   gateway caps a page in BYTES as well, so the oldest loaded turn can sit less
   than one page above the start; asking for a whole page from there serves
   turns the transcript already holds. Duplicated turns give the layout two rows
   per semantic anchor, and the viewport then flips between the copies (#278)."
  [session-id offset]
  (let [offset
        (long (or offset 0))

        limit
        (min (long older-page-turns) offset)]

    (when (pos? limit) (history-page session-id {:limit limit :offset (- offset limit)}))))

(def activity-page-rows
  "Rows ONE Activity window asks for. The contract caps every history-bearing
   response at `max_page_rows`, so asking for exactly that is one round trip per
   window and never a request the gateway has to trim."
  (long activity-contract/page-row-limit))

(defn activity-page
  "ONE window of a form's RETAINED Activity, projected exactly like the bounded
   snapshot the block already carries, so a reader pages without changing what
   they are reading.

   `opts`: `:after`, the EXCLUSIVE cursor the previous window returned as
   `history.next-after` (nil starts at the beginning); `:limit` rows (nil =
   `activity-page-rows`); `:query`, which the gateway matches against EVERY
   retained record of this Activity, not the window in hand; and `:revision`, the
   revision the reader is already looking at.

   Returns the engine-spelled projection, or `{:rows [] :failed true}` when the
   gateway could not answer — `:stale true` as well when the record moved on and
   the only honest continuation is to read it again from the first window. A
   reader has to tell \"nothing is there\" from \"the fetch broke\": only the
   second is worth a retry, and only the first may retire a cursor."
  [session-id activity-id opts]
  (try (let [page (vis/activity-page session-id
                                     activity-id
                                     {:after (:after opts)
                                      :limit (or (:limit opts) activity-page-rows)
                                      :query (:query opts)
                                      :revision (:revision opts)})]
         (cond (= :activity-changed page) {:rows [] :failed true :stale true}
               (nil? page) {:rows [] :failed true}
               :else (or (activity-contract/from-wire page) {:rows [] :failed true})))
       (catch Exception e
         (t/log! {:level :warn
                  :id ::activity-page-failed
                  :data (exception->log-data e)
                  :msg (str "Failed to load Activity page: " (ex-message e))})
         {:rows [] :failed true})))

(defn activity-export
  "The WHOLE retained history of one Activity as plain text: `{:text …}`, or
   `{:failed true}` when the gateway could not answer — `:stale true` as well when
   the record changed while it streamed, which the gateway marks in the body it
   already sent. This is what \"copy everything\" copies: one streamed body from
   the record itself, never the windows a reader happens to have paged through and
   never a body the gateway itself called incomplete. A caller that cannot deliver
   the whole history must deliver NOTHING and say so."
  ([session-id activity-id] (activity-export session-id activity-id nil))
  ([session-id activity-id revision]
   (try (let [exported (vis/activity-export session-id activity-id revision)]
          (cond (= :activity-changed exported) {:failed true :stale true}
                (str/blank? (str exported)) {:failed true}
                :else {:text exported}))
        (catch Exception e
          (t/log! {:level :warn
                   :id ::activity-export-failed
                   :data (exception->log-data e)
                   :msg (str "Failed to export Activity history: " (ex-message e))})
          {:failed true}))))

(defn- event-get
  "Read field `k` off a canonical string-keyed wire map — ONE deterministic
   lookup: the exact spelling `vis/wire-key` emits (snake_case, `foo?` ->
   `is_foo`), the same policy the wire encoder owns."
  [m k]
  (get m (vis/wire-key k)))

(defn- wire-view-kind
  "Rehydrate the CLOSED View kind without minting an arbitrary keyword."
  [event]
  (case (event-get event :kind)
    "input"
    :input

    :input
    :input

    "live"
    :live

    :live
    :live

    nil))

(defn- wire-keyword
  "Rehydrate a keyword-valued wire field without guessing map-key policy."
  [x]
  (cond (keyword? x) x
        (and (string? x) (not (str/blank? x))) (keyword x)
        :else nil))

(defn- wire-error-map
  "Rehydrate the concise structured error shape emitted by the gateway."
  [raw]
  (when (map? raw)
    (cond-> {}
      (event-get raw :type)
      (assoc :type (wire-keyword (event-get raw :type)))

      (event-get raw :message)
      (assoc :message (event-get raw :message))

      (some? (event-get raw :status))
      (assoc :status (event-get raw :status))

      (event-get raw :cause-class)
      (assoc :cause-class (event-get raw :cause-class)))))

(defn- provider-retry-event->chunk
  "Project a canonical `provider.retry` gateway event into the progress reset
   chunk consumed by every TUI path (fresh turn, attach, and reconnect)."
  [event]
  (let [raw-error
        (event-get event :error)

        raw-route
        (event-get event :event)

        attempt
        (event-get event :attempt)

        max-retries
        (event-get event :max-retries)

        delay-ms
        (event-get event :delay-ms)

        reason
        (or (some-> raw-route
                    (event-get :reason)
                    wire-keyword)
            (some-> raw-error
                    (event-get :type)
                    wire-keyword)
            :provider-retry)

        error-type
        (or (some-> raw-error
                    (event-get :type)
                    wire-keyword)
            reason)

        error-message
        (when (map? raw-error) (event-get raw-error :message))

        error
        (cond-> {:type error-type}
          error-message
          (assoc :message error-message)

          (some? attempt)
          (assoc :attempt attempt)

          (some? max-retries)
          (assoc :max-retries max-retries)

          (and (number? delay-ms) (pos? (long delay-ms)))
          (assoc :delay-ms delay-ms))

        route-event
        (cond-> {:event/type :llm.routing/provider-retry :reason reason}
          (some? attempt)
          (assoc :attempt attempt)

          (some? delay-ms)
          (assoc :delay-ms delay-ms)

          (map? raw-route)
          (merge (cond-> {}
                   (event-get raw-route :provider)
                   (assoc :provider (event-get raw-route :provider))

                   (event-get raw-route :model)
                   (assoc :model (event-get raw-route :model)))))]

    {:phase :provider-retry-reset
     :iteration (event-get event :iteration)
     :attempt attempt
     :max-retries max-retries
     :delay-ms delay-ms
     :error error
     :event route-event}))

(defonce ^:private stream-blocks
  ;; block-id -> {:base offset :text text}: the live text of each open model stream
  ;; block. Every subscription of this process feeds the same span, so frames that two
  ;; subscriptions both deliver are harmless.
  (atom {}))

(defn- apply-block-delta
  "The block `span` after one delta. A delta inside the known span keeps the text
   before its offset and appends its own text, so a repeated frame changes nothing.
   Any other delta starts a new span: a gap shows the newest text, and a replay from
   offset 0 rebuilds the whole block."
  [{:keys [base text] :as span} offset delta]
  (let [base
        (long (or base 0))

        text
        (str text)

        offset
        (long (or offset 0))]

    (if (and span (<= base offset (+ base (count text))))
      {:base base :text (str (subs text 0 (- offset base)) delta)}
      {:base offset :text (str delta)})))

(defn- block-delta-text!
  "The full live text of `block-id` after its delta at `offset`."
  [block-id offset delta]
  (:text (get (swap! stream-blocks update block-id apply-block-delta offset delta) block-id)))

(defn- gateway-lifecycle-event->chunk
  "Project a queue, turn, session or view gateway event into its chunk.
  Answer nil for an unknown event."
  [event locals]
  (let [{:keys [type iteration]} locals]
    (case type
      ;; Queue lifecycle for a DIFFERENT (queued) turn on this session — the
      ;; gateway sync/attach subscriptions forward these so every attached TUI
      ;; mirrors the queued backlog live (see state/:sync-queued-turn).
      "turn.queued"
      ;; The submitter's own correlation id (the `idempotency_key` it sent) rides
      ;; along when present: it tells the channel that queued this turn that the
      ;; row is its OWN submission - by id, never by request text.
      (cond-> {:phase :queue-sync
               :op :add
               :turn-id (event-get event :turn-id)
               :text (event-get event :request)}
        ;; Path-free row text derived by the GATEWAY (image paths → chips).
        ;; Only present when the daemon actually derived one, so a plain
        ;; text prompt keeps exactly one source of truth: `:text`.
        (event-get event :request-preview)
        (assoc :preview-text (event-get event :request-preview))

        (event-get event :idempotency-key)
        (assoc :client-id (event-get event :idempotency-key))

        (event-get event :deliver)
        (assoc :deliver (event-get event :deliver)))

      "turn.queued.updated"
      ;; The WHOLE row rides along, `deliver` included: `next_iteration` is a
      ;; row marked to send into the running turn at its next step (from ANY
      ;; channel), `turn_end` is the default turn-end delivery. A row without the
      ;; field keeps the mode the mirror already holds.
      (cond-> {:phase :queue-sync
               :op :update
               :turn-id (event-get event :turn-id)
               :text (event-get event :request)}
        (contains? event (vis/wire-key :deliver))
        (assoc :deliver (event-get event :deliver))

        (event-get event :request-preview)
        (assoc :preview-text (event-get event :request-preview)))

      "turn.queued.moved"
      {:phase :queue-sync :op :move :turn-id (event-get event :turn-id)
       :queue (event-get event :queue)}

      "turn.queued.deleted"
      ;; A plain delete carries nothing extra. A delete that is the fallout of a
      ;; USER CANCEL carries `reason "cancelled"` plus the dropped row's text
      ;; (gateway `drop-cancelled-backlog!`), which is what lets every attached
      ;; channel pull the words back into its editor instead of losing them. Its
      ;; images ride along too, staged here as composer files: a channel that did not
      ;; author the row has no other copy of the bytes once the row is gone.
      (cond-> {:phase :queue-sync :op :delete :turn-id (event-get event :turn-id)}
        (event-get event :reason)
        (assoc :reason (event-get event :reason))

        (event-get event :request)
        (assoc :text (event-get event :request))

        (seq (event-get event :attachments))
        (assoc :attachments
          (into [] (keep composer-attachments/staged-from-wire) (event-get event :attachments))))

      ;; The queue head left the queue because the gateway auto-STARTED it.
      ;; Drop the mirrored entry — the drain/attach machinery renders the
      ;; turn itself; a replayed log nets to zero (queued … drained).
      "turn.queued.drained"
      {:phase :queue-sync :op :delete :turn-id (event-get event :turn-id)}

      ;; A marked row left the queue because the running turn TOOK it at its
      ;; next step (gateway `take-marked-queued!`). Drop the mirrored entry; the
      ;; delivered text paints as a "You" bubble inside the running turn.
      "turn.queued.sent"
      {:phase :queue-sync :op :delete :turn-id (event-get event :turn-id)}

      ;; The messages a running turn received at step `iteration` (`→ Send now`).
      ;; They paint as ONE "You" block at the top of that step, live and on
      ;; replay alike (the step record keeps them as `user_input`).
      "turn.input"
      {:phase :user-input
       :iteration iteration
       :messages (user-input-rows (event-get event :messages))}

      ;; The gateway PAUSED this session's queue after a provider failure instead
      ;; of cascading the next message into a failing provider (see state.clj
      ;; `pause-queue!`). Carry the reason so the Queued strip can show WHY.
      "queue.paused"
      {:phase :queue-paused
       :queue-paused {:reason (event-get event :reason)
                      :held (event-get event :held)
                      :is-breaker-open (event-get event :is-breaker-open)
                      :retry-at (event-get event :retry-at)}}

      ;; The queue resumed (auto-retry or explicit) — clear the paused strip.
      "queue.resumed"
      {:phase :queue-paused :queue-paused nil}

      ;; The turn actually STARTED running. Carries the gateway's canonical
      ;; `started_at` (epoch ms) — the ONE clock every channel shares — so the
      ;; TUI re-seeds its elapsed timer from it (see state/:sync-turn-clock):
      ;; local submit/drain/attach stamps drift from the real run start.
      "turn.started"
      (cond-> {:phase :turn-start
               :turn-id (event-get event :turn-id)
               ;; The request text rides along so an IDLE tab can attach to a
               ;; sibling-started turn (state/:sibling-turn-started) with the real
               ;; user bubble, not a blank one.
               :request (event-get event :request)
               :request-kind (some-> (event-get event :request-kind)
                                     keyword)
               :council (event-get event :council)
               :started-at-ms (event-get event :started-at)
               ;; `ts` is sampled by the gateway in the same event. Consumers derive
               ;; elapsed from ts-started_at, so a device clock cannot skew the timer.
               :server-at-ms (event-get event :ts)}
        (event-get event :idempotency-key)
        (assoc :client-id (event-get event :idempotency-key)))

      ;; The TUI does not show recording measures. Refresh only the words.
      "turn.attachment_updated"
      (when (= "words" (event-get event :change))
        {:phase :turn-attachment-words
         :turn-id (event-get event :turn-id)
         :seq (event-get event :seq)})

      ;; Terminal lifecycle events are also consumed by the persistent per-tab
      ;; subscription. The blocking submit/attach request normally sees the same
      ;; terminal, but it may be stranded across a transport/restart gap; this
      ;; independent projection lets the tab reconcile its optimistic spinner.
      "turn.completed"
      (cond-> {:phase :turn-terminal
               :turn-id (event-get event :turn-id)
               :client-id (event-get event :idempotency-key)
               :request-kind (some-> (event-get event :request-kind)
                                     keyword)
               :subagent (event-get event :subagent)
               :status (event-get event :status)}
        ;; The settled answer prose. A goal completion builds its reply on the
        ;; host and never streams it, so the trace cannot stand in for it.
        (seq (event-get event :content))
        (assoc :content (vec (event-get event :content))))

      "turn.failed"
      (cond-> {:phase :turn-terminal
               :turn-id (event-get event :turn-id)
               :client-id (event-get event :idempotency-key)
               :request-kind (some-> (event-get event :request-kind)
                                     keyword)
               :subagent (event-get event :subagent)
               :status (or (event-get event :status) "failed")}
        ;; The settled failure content (the styled provider card). Without it the
        ;; independent terminal path can only invent a bare "Turn failed." row.
        (seq (event-get event :content))
        (assoc :content (vec (event-get event :content))))

      "turn.cancelled"
      {:phase :turn-terminal
       :turn-id (event-get event :turn-id)
       :client-id (event-get event :idempotency-key)
       :request-kind (some-> (event-get event :request-kind)
                             keyword)
       :subagent (event-get event :subagent)
       :status (or (event-get event :status) "cancelled")}

      ;; A session's title changed — auto-title or a rename, possibly produced
      ;; in a SIBLING process (another TUI, the web, the serve daemon), where
      ;; THIS process's in-process titling listeners never fire. Project it so
      ;; the persistent tab subscription relabels live instead of waiting for a
      ;; tab reopen to re-read the DB title. A copy broadcast onto ANOTHER
      ;; session's stream names its subject in `:titled_session_id` (gateway
      ;; state/broadcast-title-event!) — `:session_id` always identifies the
      ;; stream the event rode in on, never the titled session.
      "session.title_updated"
      {:phase :title-sync
       :session-id (some-> (or (event-get event :titled-session-id) (event-get event :session-id))
                           str)
       :title (event-get event :title)}

      "provider.limits_changed"
      {:phase :provider-limits-changed :provider-id (event-get event :provider-id)}

      ;; A reload in any client (#393). Every tab stream carries a copy with the same id.
      "extensions.reloaded"
      {:phase :extensions-reloaded :reload-id (event-get event :reload-id)}

      ;; `vis.notice` of an extension, live only. It shows as a toast.
      "notification"
      {:phase :notification
       :text (event-get event :text)
       :level (event-get event :level)
       :title (event-get event :title)
       :extension (event-get event :extension)
       :notice-id (event-get event :notice-id)
       :duration-ms (event-get event :duration-ms)
       :scope (event-get event :scope)}

      ;; The session's model preference was changed in ANOTHER channel (the
      ;; companion app, a sibling TUI, an embedded caller). Project it so the
      ;; footer chip tracks the shared pref live instead of this process's last
      ;; local pick. Blank provider/model = the override was cleared.
      "session.model_updated"
      {:phase :model-sync :provider (event-get event :provider) :model (event-get event :model)}

      "session.agent_name_updated"
      {:phase :agent-name-sync :agent-name (event-get event :agent-name)}

      "session.deleted"
      {:phase :session-deleted :session-id (event-get event :session-id)}

      "session.goal_updated"
      {:phase :goal-sync :session-id (event-get event :session-id) :goal (event-get event :goal)}

      ("task.started" "task.updated" "task.ended")
      {:phase :task-sync :event-type type
       :seq (event-get event :seq) :task (event-get event :task)}

      ;; `agents` holds the whole changed team rows, `changes` the row changes, `team_clocks`
      ;; the changed team clocks and `removed` the deleted children (gateway.json `team_update`).
      "session.team_updated"
      {:phase :team-sync
       :session-id (event-get event :session-id)
       :team (event-get event :team)
       :agents (event-get event :agents)
       :changes (event-get event :changes)
       :team-clocks (event-get event :team-clocks)
       :removed (event-get event :removed)}

      ;; Both capabilities cross the process boundary on one lifecycle. Internal
      ;; state remains specialized: input owns the keyboard; live preserves it.
      "view.open"
      (case (wire-view-kind event)
        :input
        {:phase :human-input-open :request (event-get event :view)}

        :live
        {:phase :live-view-open :view (event-get event :view)}

        nil)

      "view.patch"
      (when (= :live (wire-view-kind event))
        ;; The gateway leaves out a large patch of an app: the app is behind `last_seq`.
        (if (event-get event :elided?)
          {:phase :app-view-behind
           :view-id (str (event-get event :view-id))
           :last-seq (event-get event :last-seq)}
          {:phase :live-view-patch
           :patch (event-get event :patch)
           :first-seq (event-get event :first-seq)}))

      "view.close"
      (case (wire-view-kind event)
        :input
        {:phase :human-input-close
         :request-id (some-> (event-get event :view-id)
                             str)
         :reason (event-get (event-get event :result) :reason)}

        :live
        {:phase :live-view-close
         :view-id (some-> (event-get event :view-id)
                          str)
         :result (event-get event :result)}

        nil)

      ;; The mux's synthetic `gateway.connected` / `gateway.disconnected` transport
      ;; edges are deliberately NOT projected: the edge alone is no evidence of a
      ;; gap (the mux resubscribes at this client's cursor, so the ordinary
      ;; reconnect replays what it owes), and acting on it was a guess. The frame
      ;; below carries the daemon's actual turn state, which is what the UI acts on.
      "event.elided"
      (cond-> {:phase :gateway-elided :turn-id (event-get event :turn-id)}
         (get event "is_repair") (assoc :is-repair true))

      "subscription.ready"
      (cond-> {:phase :gateway-ready
               :gateway-turn-id (event-get event :current-turn-id)
                :is-repair (get event "is_repair")
               :is-state-known (some? (event-get event :is-live))
                :tasks (event-get event :tasks)
                :task-seq (or (event-get event :tasks-seq) (event-get event :cursor))}
        (some? (event-get event :agent-name))
        (assoc :agent-name (event-get event :agent-name))

        (some? (event-get event :goal))
        (assoc :goal (event-get event :goal))

        ;; The team rows of this session (gateway.json `subscription_ready`). They replace the
        ;; cached team, so the ready frame is the only team read.
        (some? (event-get event :agents))
        (assoc :agents (event-get event :agents))

        ;; The stored clock of each team of this session.
        (some? (event-get event :team-clocks))
        (assoc :team-clocks (event-get event :team-clocks)))

      nil)))

(defn gateway-event->chunk
  "Project canonical gateway wire events back into the progress chunk shape the
  existing TUI renderer consumes. This is intentionally a client projection: the
  gateway remains the only producer of live turn events. Preserve gateway op
  summaries/displays as synthetic channel sink entries so live TUI renders the
  same LABEL rows and expandable tool cards that restored sessions render."
  [event]
  (let [type
        (event-get event :type)

        iteration
        (event-get event :iteration)

        block-id
        (event-get event :block-id)

        form-index
        (event-get event :form-index)

        code
        (event-get event :code)

        stdout
        (event-get event :stdout)

        error
        (event-get event :error)

        silent
        (event-get event :silent)

        done
        (event-get event :done)

        thinking
        (event-get event :thinking)]

    (case type
      ;; Canonical typed-block delta projected into the TUI's transient progress shape.
      ;; The frame carries only new text and its offset; the progress reducer repaints
      ;; from the block's full live text.
      "content.block.delta"
      (let [full (block-delta-text! block-id (event-get event :offset) (event-get event :text))]
        (cond (= "text" (event-get event :field))
              {:phase :reasoning :iteration iteration :thinking full}
              (str/includes? (str block-id) ":assistant-prose:")
              {:phase :assistant-prose :iteration iteration :text full}
              :else {:phase :content :iteration iteration :content full}))

      "content.block.started"
      (let [block (event-get event :block)]
        (when (#{"conversation" "visual" "silence"} (get block "type"))
          {:phase :presentation :iteration iteration :block block}))

      ;; The settled text arrives on `iteration.completed`; the live span is done.
      "content.block.completed"
      (do (swap! stream-blocks dissoc block-id) nil)

      "block.preview"
      (merge {:phase :tool-preview :iteration iteration :position form-index :code code}
             (vis/form<-wire event))

      "block.started"
      (merge {:phase :form-start :iteration iteration :position form-index :code code}
             ;; Read back the display fields the block already carries while it
             ;; RUNS (its formatted source, its pending headline), so the live
             ;; bubble paints the same card it will keep once the block lands.
             (vis/form<-wire event))

      "block.activity"
      (when-let [activity (activity-contract/from-wire (event-get event :activity))]
        {:phase :form-activity :iteration iteration :position form-index :activity activity})

      "block.output"
      (merge {:phase :form-result
              :iteration iteration
              :position form-index
              ;; Gateway-computed / renamed fields the wire owns:
              ;; bounded stdout + error, the derived silent flag.
              :stdout stdout
              :error error
              :silent? (boolean silent)}
             (when (event-get event :duration-ms) {:duration-ms (event-get event :duration-ms)})
             ;; Read the whole canonical display set back tolerantly, mirroring the
             ;; gateway's `->display`, so a new display field flows live unchanged.
             (vis/form<-wire event))

      "iteration.completed"
      (cond-> {:phase :iteration-final
               :iteration iteration
               :thinking thinking
               :assistant-prose (event-get event :assistant-prose)
               :done? (boolean done)}
        (vector? (event-get event :presentation-content))
        (assoc :presentation-content (event-get event :presentation-content)))

      "iteration.error"
      {:phase :iteration-error
       :iteration iteration
       :thinking thinking
       :error (hydrate-error (or (wire-error-map (event-get event :error-data)) error)
                             (event-get event :provider-error-data))}

      "provider.retry"
      (provider-retry-event->chunk event)

      ;; Coarse live-progress ticker projected back to the spinner's phase.
      "turn.progress"
      (let [progress
            (event-get event :progress)

            cmd
            (event-get event :cmd)

            op
            (event-get event :op)

            label
            (event-get event :label)]

        (case (str progress)
          "extension-readiness"
          (let [wait (event-get event :extension-wait)
                stage (case (event-get wait :stage)
                        "waiting" :waiting
                        "preparing" :preparing
                        nil)
                since-ms (event-get wait :since-ms)
                server-ms (event-get event :ts)
                package (event-get wait :package)]
            (when (and stage (nat-int? since-ms))
              {:phase :extension-readiness
               :extension-wait (cond-> {:stage stage
                                        :since-ms (if (nat-int? server-ms)
                                                    (- (System/currentTimeMillis)
                                                       (max 0 (- (long server-ms) (long since-ms))))
                                                    since-ms)}
                                 (string? package) (assoc :package package))}))

          "starting"
          {:phase :extension-readiness}

          "attachment-transcription"
          (let [wait (event-get event :transcription)
                recording (event-get wait :recording)
                recordings (event-get wait :recordings)
                percent (event-get wait :percent)]
            (cond-> {:phase :attachment-transcription :iteration iteration}
              (and (pos-int? recording) (pos-int? recordings))
              (assoc :transcription (cond-> {:recording recording :recordings recordings}
                                      (nat-int? percent) (assoc :percent percent)))))

          "provider-call"
          (cond-> {:phase :provider-call :iteration iteration}
            (event-get event :reason)
            (assoc :reason (wire-keyword (event-get event :reason)))

            (event-get event :model)
            (assoc :model (str (event-get event :model))))

          ;; The model of the live provider attempt is silent. `:received-ms` lets the
          ;; spinner move both of its clocks between two notices.
          "provider-wait"
          (cond-> {:phase :provider-wait
                   :iteration iteration
                   :silent-ms (event-get event :silent-ms)
                   :awaiting-output? (boolean (event-get event :awaiting-output))
                   :received-ms (System/currentTimeMillis)}
            (event-get event :model)
            (assoc :model (str (event-get event :model)))

            (event-get event :connection)
            (assoc :connection (wire-keyword (event-get event :connection)))

            (event-get event :deadline-in-ms)
            (merge {:deadline-in-ms (event-get event :deadline-in-ms)
                    :deadline-action (wire-keyword (event-get event :deadline-action))}))

          ;; A Python block runs without a tool call. The notice names the busy time, the
          ;; CPU use and the time to the block stop. Without `busy_ms` it ends the notice.
          "python"
          (cond-> {:phase :python :iteration iteration}
            (event-get event :busy-ms)
            (assoc :busy-ms
              (event-get event :busy-ms) :deadline-in-ms
              (event-get event :deadline-in-ms) :received-ms
              (System/currentTimeMillis))

            (event-get event :cpu-percent)
            (assoc :cpu-percent (event-get event :cpu-percent)))

          "response-parse"
          {:phase :response-parse :iteration iteration}

          "bash-run"
          {:phase :bash-run :iteration iteration :cmd (or cmd op)}

          "bash-bg"
          {:phase :bash-bg :iteration iteration :cmd (or cmd op)}

          "tool"
          {:phase :tool-start
           :iteration iteration
           :tool-event (cond-> {:op op}
                         label
                         (assoc :label label)

                         (event-get event :phrase)
                         (assoc :phrase (str (event-get event :phrase))))}

          nil))

      (gateway-lifecycle-event->chunk event {:type type :iteration iteration}))))

(defn- deliver-gateway-event!
  "Deliver turn header metadata independently of an event's visible progress."
  [on-chunk event]
  (when on-chunk
    (let [chunk (gateway-event->chunk event)
          words? (= :turn-attachment-words (:phase chunk))
          turn-id
          (event-get event :turn-id)

          position
          (event-get event :position)

          created-at
          (event-get event :created-at)]

      (when (and chunk (not words?)) (on-chunk chunk))
      (when (and turn-id (or (pos-int? position) (nat-int? created-at)))
        (on-chunk (cond-> {:phase :turn-metadata :turn-id turn-id}
                    (pos-int? position)
                    (assoc :turn-position position)

                    (nat-int? created-at)
                    (assoc :created-at-ms created-at))))
      (when words? (on-chunk chunk)))))

(defn subscribe-session-events!
  "PERSISTENT live event subscription for one open session tab.

   The blocking submit/attach SSE loops exist only WHILE a turn runs in this
   process, so an idle tab is deaf: a sibling TUI/web queueing, editing or
   deleting a message — or starting a whole turn — never reached it (the
   queue-desync + frozen-idle-tab bugs). This subscribes to the session's
   live event stream (from the CURRENT cursor — no replay churn) for the
   tab's whole lifetime and forwards every projectable event as a chunk to
   `on-chunk` (`:queue-sync`, `:turn-start`, …). The caller filters phases
   and dispatches; the TUI handlers are idempotent, so overlap with an
   active attach subscription is harmless. Returns a zero-arg cleanup fn."
  [session-id on-chunk]
  (let [sid
        (str session-id)

        cursor
        (try (vis/gateway-current-seq sid) (catch Throwable _ 0))

        ;; ONE process-wide multiplexed SSE connection carries every open tab's
        ;; session (demuxed by :session_id), so N tabs = 1 socket + 1 server
        ;; heartbeat thread, not N. Returns this tab's cleanup fn.
        cleanup
        (vis/gateway-mux-subscribe! sid
                                    (fn [event]
                                      (try (if (= "gateway.disconnected" (:type event))
                                             ;; The mux's own drop edge. Only the cached agent
                                             ;; team uses it, to show that it can be stale.
                                             (on-chunk {:phase :stream-lost})
                                             (deliver-gateway-event! on-chunk event))
                                           (catch Throwable _ nil)))
                                    cursor)]

    (fn []
      (try (cleanup) (catch Throwable _ nil)))))

(defonce ^:private launch-session-options* (atom {}))

(defonce ^:private open-session-tools* (atom nil))

(defn set-launch-session-options!
  "Send `:sources`, `:extensions`, `:runtime-id` and `:tools` with each new session that this client
   creates. Keep `:open-tools` for the first saved session that it opens."
  [opts]
  (reset! launch-session-options* (select-keys opts [:sources :extensions :runtime-id :tools]))
  (reset! open-session-tools* (:open-tools opts)))

(defn- apply-open-tools!
  "Replace the tool list of `sid` once with the `--tools` list of a resume launch."
  [sid]
  (let [[tools] (reset-vals! open-session-tools* nil)]
    (when tools
      (try (vis/gateway-set-session-tools! sid tools)
           (catch clojure.lang.ExceptionInfo e
             (throw (ex-info (str "--tools: " (ex-message e)) {:vis/user-error true} e)))))))

(defn- create-session*
  [_provider-config {:keys [workspace-id root group-id runtime-id]}]
  (let [root
        (or root
            (when-not workspace-id (vis/workspace-normalize-root (System/getProperty "user.dir"))))

        resp
        (vis/gateway-create-session! (cond-> (merge {:channel :tui} @launch-session-options*)
                                       workspace-id
                                       (assoc :workspace-id workspace-id)

                                       runtime-id
                                       (assoc :runtime-id runtime-id)

                                       root
                                       (assoc :root root)

                                       ;; Started ON a group in the rail: the gateway files it
                                       ;; there as it mints the soul, so the row is never loose
                                       ;; for a beat (BLO-167).
                                       group-id
                                       (assoc :group-id group-id)))]

    {:id (java.util.UUID/fromString (get resp "id"))
     :runtime-id (get resp "runtime_id")
     :history []}))

(defn make-session
  "Create a fresh `:tui` session at this client's invocation root. The gateway
   reuses a warm session when that root matches its own."
  ([_provider-config] (make-session _provider-config nil))
  ([provider-config opts] (create-session* provider-config opts)))

(defn make-session-async
  "Create a session off the input thread. The gateway normally answers from its
   compatible warm pool; a pool miss still never blocks TUI input."
  ([provider-config] (make-session-async provider-config nil))
  ([provider-config opts]
   {:building (vis/worker-future "tui-session-build" #(create-session* provider-config opts))}))

(defn- resolve-resume-id
  "Resolve a resume id to a full `java.util.UUID`, or nil. Accepts a
   full UUID or an unambiguous prefix, which the GATEWAY resolves through an
   `id_prefix` window instead of this channel scanning the fleet for it."
  [session-id]
  (let [cid (some-> session-id
                    str
                    str/trim)]
    (when (seq cid)
      (or (when-let [session (vis/gateway-soul cid)]
            (java.util.UUID/fromString (get session "id")))
          (let [matches (->> (vis/gateway-list-sessions {:id-prefix cid :limit 2})
                             (mapv #(str (get % "id"))))]
            (when (= 1 (count matches)) (java.util.UUID/fromString (first matches))))))))

(defn resume-session
  "Resume an existing gateway-managed session by id — ANY channel, so a
   conversation started in the CLI or elsewhere resumes here too.
   Accepts full UUID or unambiguous short UUID prefix.
   Returns `{:id UUID :history [...]}` with persisted messages. When a turn is
   IN FLIGHT (started here, in the web, or a sibling process) the map ALSO
   carries `:status`, `:current-turn-id`, the running turn's
   `:running-request` text and its canonical gateway `:running-started-at`
   (epoch ms — the ONE clock every attaching channel shares, so two TUIs
   show the SAME elapsed time), so the caller can ATTACH and stream it live (see
   state/:attach-running-turn) instead of showing frozen history. Any queued
   backlog rides along as `:queued-turns`
   `[{:turn-id .. :client-id .. :text .. :queued-at-ms ..}]` in queue order so the
   tab mirrors the gateway's server-side queue on open; `:client-id` is the
   submitter's own correlation id, so a channel recognises which rows it submitted
   by id instead of by request text. `:running-client-id` is the
   same correlation id for the RUNNING turn.

   The first resume after a launch with `--tools` and a resume flag also replaces
   the saved tool list of that session."
  [session-id]
  (when-let [resolved-id (resolve-resume-id session-id)]
    (apply-open-tools! resolved-id)
    (when-let [soul0 (vis/gateway-soul resolved-id)]
      (let
        ;; READ ORDER MATTERS: queued backlog FIRST, running-turn soul SECOND.
        ;; A drain that crosses this pair then always lands on the safe side —
        ;; the turn either already reads `running` in `turns` (so it never
        ;; enters the backlog), or it still reads `queued` there while the
        ;; fresher soul already names it `current_turn_id`, and
        ;; `:attach-running-turn` paints it live AND strips the mirrored row.
        ;; The old order (soul first) produced the inverse: a turn drained
        ;; after the soul read stayed a ghost "Queued" row next to its own
        ;; streaming answer, because `turn.queued.drained` is `{:store? false}`
        ;; (gateway state.clj) — no replay, no poll, nothing ever repeats it.
        [turns (try (vis/gateway-list-turns resolved-id) (catch Throwable _ nil))
         soul (or (vis/gateway-soul resolved-id) soul0)
         tid (get soul "current_turn_id")
         running-turn (when tid
                        (some (fn [t]
                                (when (and (= "running" (str (get t "status")))
                                           (= (str tid) (str (get t "turn_id"))))
                                  t))
                              turns))
         running-request (or (get soul "running_request") (get running-turn "request"))
         running-started-at (or (get soul "running_started_at") (get running-turn "started_at"))
         server-time-ms (get soul "server_time_ms")
         local-running-started-at (when (nat-int? running-started-at)
                                    (if (nat-int? server-time-ms)
                                      (- (System/currentTimeMillis)
                                         (max 0
                                              (- (long server-time-ms) (long running-started-at))))
                                      running-started-at))
         queued-turns (->> turns
                           (filter (fn [t]
                                     (= "queued" (str (get t "status")))))
                           (mapv (fn [t]
                                   {:turn-id (get t "turn_id")
                                    :text (get t "request")
                                    ;; What the row PAINTS: the gateway's path-free preview
                                    ;; (image paths → chips) when it has one. `:text` stays
                                    ;; raw so pulling the row back into the editor re-attaches.
                                    :preview-text (or (get t "request_preview") (get t "request"))
                                    :client-id (get t "idempotency_key")
                                    :queued-at-ms (get t "queued_at")
                                    ;; `next_iteration` = marked to send at the next step.
                                    :deliver (get t "deliver")})))
         ;; Open on the NEWEST turns only. Hydrating the whole session before
         ;; the first paint cost seconds of gateway work and megabytes of JSON
         ;; for content the user never sees (the view lands at the bottom);
         ;; older turns stream in as they scroll UP (`chat/older-history`).
         page (history-page resolved-id {:limit resume-tail-turns})]

        (cond-> {:id resolved-id
                 :runtime-id (get soul "runtime_id")
                 :history (:messages page)
                 :archived-at (get soul "archived_at")
                 :group-id (get soul "group_id")
                 :goal (gateway-contract/newer-session-goal nil (get soul "goal"))
                 :agent (when-let [agent (get soul "agent")]
                          {:role (get agent "role")
                           :parent-id (get agent "parent_id")
                           :leader-id (get agent "leader_id")})
                 ;; Cursor for the lazy scroll-up loader. It rides INSIDE the
                 ;; session map, so it is tab-scoped for free (`:session` is
                 ;; already per-tab state).
                 :history-cursor (select-keys page [:offset :total :has-more])
                 ;; The child counts of a leader. A team of 0 needs no team read on open.
                 :team (get soul "team")
                 :status (get soul "status")}
          tid
          (assoc :current-turn-id tid)

          (some? (get running-turn "idempotency_key"))
          (assoc :running-client-id (get running-turn "idempotency_key"))

          (some? running-request)
          (assoc :running-request
            running-request :running-request-kind
            (some-> (or (get soul "running_request_kind") (get running-turn "request_kind"))
                    keyword)
            :running-council
            (or (get soul "running_council") (get running-turn "council")))

          tid
          (assoc :running-position
            (or (get soul "running_position") (get running-turn "position")) :running-created-at
            (or (get soul "running_created_at") (get running-turn "created_at")))

          (nat-int? local-running-started-at)
          (assoc :running-started-at local-running-started-at)

          (seq queued-turns)
          (assoc :queued-turns queued-turns))))))

(defn turn!
  "Submit a user request through the canonical in-process gateway. Blocking."
  ([session text] (turn! session text {}))
  ([{:keys [id]} text
    {:keys [on-chunk cancel-token reasoning-default extra-body turn-features workspace
            idempotency-key display-text attachments]}]
   (try
     (vis/gateway-submit-turn-sync! id
                                    (cond-> {:request text
                                             :on-event #(deliver-gateway-event! on-chunk %)}
                                      ;; Client-minted correlation id: makes the submit
                                      ;; idempotent AND lets this tab recognise its own
                                      ;; turn in queue events by id, not by text.
                                      idempotency-key
                                      (assoc :idempotency-key idempotency-key)

                                      cancel-token
                                      (assoc :cancel-token cancel-token)

                                      reasoning-default
                                      (assoc :reasoning-default reasoning-default)

                                      extra-body
                                      (assoc :extra-body extra-body)

                                      turn-features
                                      (assoc :turn-features turn-features)

                                      ;; The user's COLLAPSED copy (paste/image tokens
                                      ;; still folded into their `vis-paste`/`vis-image`
                                      ;; fences). `:request` is the expanded agent text, so
                                      ;; without this every channel paints the raw
                                      ;; `/var/folders/…/clipboard-….png` the model reads.
                                      display-text
                                      (assoc :display-request display-text)

                                      (seq attachments)
                                      (assoc :attachments attachments)

                                      (seq workspace)
                                      (assoc :workspace workspace)))
     (catch Exception e
       (cond (:gateway-disconnected (ex-data e)) (throw e)
             (vis/cancellation? e) {"content" [{"id" (str (java.util.UUID/randomUUID))
                                                "type" "notice"
                                                "code" "turn_cancelled"
                                                "message" "Cancelled by user."}]
                                    "status" "cancelled"
                                    "is_local_cancel" true}
             :else {"error" (or (ex-message e) (str e))})))))

(defn attach!
  "Attach to an already submitted gateway turn and return canonical content."
  ([session tid] (attach! session tid {}))
  ([{:keys [id]} tid {:keys [on-chunk]}]
   (try (vis/gateway-attach-turn-sync! id tid {:on-event #(deliver-gateway-event! on-chunk %)})
        (catch Exception e
          (cond (:gateway-disconnected (ex-data e)) (throw e)
                (vis/cancellation? e) {"content" [{"id" (str (java.util.UUID/randomUUID))
                                                   "type" "notice"
                                                   "code" "turn_cancelled"
                                                   "message" "Cancelled by user."}]
                                       "status" "cancelled"
                                       "is_local_cancel" true}
                :else {"error" (or (ex-message e) (str e))})))))

(defn dispose!
  "Release the TUI's env handle. Session data stays in
   `~/.vis/vis.mdb` so other consumers of the `:tui` channel
   (e.g. `vis-agent sessions tui`, future inspectors) still see it."
  [{:keys [id]}]
  (when id (vis/gateway-release-session! id)))
