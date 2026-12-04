(ns com.blockether.vis.tui.progress
  "Streaming progress tracker - leaf module.

   Channels (TUI, CLI agent) consume the iteration loop's
   PHASED chunks via this tracker. Every chunk carries a `:phase`
   keyword that tells the tracker what to do with it; the tracker
   accumulates the chunks into a per-iteration timeline that the
   channel re-renders incrementally.

   Phases (every chunk has exactly one):

     :reasoning        LLM is streaming reasoning text. Updates the
                       iteration entry's `:thinking` field.

     :tool-preview     LLM is streaming the block's code. Carries the
                       cumulative source separately from reasoning/content;
                       the first real form replaces this ephemeral slot.

     :form-start       One block is about to evaluate. Carries
                       `:position` and `:code`. The tracker writes the
                       code immediately so channels can show the
                       currently-running block before the result lands.

     :form-result      One block finished evaluating. Carries
                       `:position`, `:code`, `:stdout`/`:error`,
                       and `:duration-ms` or `:envelope` timestamps. The tracker writes
                       the completed form record into `:forms` at the
                       chunk's display index. Chunks tagged `:silent?`
                       keep their flag so channels can toggle visibility.

     :form-activity    One block's bounded Activity snapshot — what it has DONE
                       beside what it will return. Running and settled revisions are
                       full REPLACEMENTS into the form slot `:position` names, so a
                       dropped running frame costs a repaint and never a wrong picture.
     :iteration-final  Iteration is complete. Carries `:final` (nil
                       when the turn isn't done yet) and `:done?`
                       (true when this iteration produced the
                       turn-terminal answer). The block chunk has
                       already streamed; this is the trim
                       \"iteration done\" marker.

     :iteration-error  Iteration aborted before forms could run
                       (e.g. LLM call failed). Carries `:thinking`
                       and `:error`.

     :provider-retry-reset
                       Provider stream failed before code eval and Vis is
                       retrying the provider call. Clears stale live
                       reasoning/content for this attempt and keeps a retry
                       recap in `:provider-fallbacks`.

     :provider-wait    The model of the live provider attempt has been silent
                       for 20 seconds. Carries `:silent-ms`, `:connection`,
                       `:awaiting-output?`, `:received-ms` and, when Svar has a
                       deadline, `:deadline-in-ms` and `:deadline-action`. It
                       replaces a retry error; the next model output ends it.

     :running-block    A code block runs and has not called a tool for 30
                       seconds. Carries `:busy-ms`, `:deadline-in-ms`,
                       `:received-ms` and, when known, `:cpu-percent`. A chunk
                       without `:busy-ms` ends the notice.

   Public API:

     `(make-progress-tracker)`              - fresh tracker, no callback
     `(make-progress-tracker {:on-update})` - invokes `(on-update timeline chunk)`
                                              on every chunk

   Returns `{:on-chunk fn :get-timeline fn}`. Pass the `:on-chunk` fn
   under `:hooks {:on-chunk ...}` of `sessions/send!`. Each timeline
   entry has the shape:

     {:iteration N
      :thinking  str-or-nil
      :forms     [{:code            str
                   :comment         str-or-nil
                   :render-segments [{:kind ...} ...] ;; source classification
                  :stdout          str-or-nil        ;; canonical printed output
                  :result-kind     :tool|:value|:error
                   :result-detail   map-or-nil        ;; tool metadata
                   :error           map-or-nil
                   :duration-ms     number-or-nil
                   :success?        bool
                   :silent?         bool
                    :started-at-ms   int-or-nil
                    :activity        map-or-nil        ;; bounded tool-call trace} ...]
      :provider-fallbacks [map ...]   ;; routed provider fallback notices
      :activity           nil-or-keyword ;; live coarse phase (:provider-call/:response-parse)
      :elided-form-idxs   #{int ...}  ;; original loop indices hidden from :forms
      :error              nil-or-iteration-error
      :final              nil-or-{:answer :iteration-count :status}
      :done?              bool}

   The pre-existing `:events` interleaving log was removed: it lived
   only in memory (never persisted), and resumed bubbles re-render
   from this single flat layout. One layout path is enough."
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.form :as form]
            [com.blockether.vis.tui.content :as content]
            [com.blockether.vis.tui.iteration :as iteration]
            [com.blockether.vis.tui.util :as util]))

(defn- empty-iteration-entry
  [iteration]
  ;; Per-iteration timeline entry. `:forms` is the canonical per-form vector:
  ;; every form carries source, stdout/error facts, and small display metadata.
  ;; The renderer reads it directly; there are no parallel arrays.
  {:iteration iteration
   :thinking nil
   :forms []
   :provider-fallbacks []
   :activity nil
   :elided-form-idxs #{}
   :error nil
   :final nil
   :done? false})

(defn- pad-forms-to
  "Pad `:forms` with placeholder maps until it has at least `n` entries.
   Tolerates out-of-order chunk arrivals (futures landing at higher
   positions before earlier ones)."
  [forms ^long n]
  (let [c (long (count forms))]
    (if (< c n) (into forms (repeat (- n c) {:position nil})) forms)))

(defn- form-result-kind
  "Classify a form chunk for the channel's result gate. A form is a tool call
   when its py3 channel recorded provider operations; otherwise it
   is an ordinary Python value/output form."
  [chunk]
  (cond (:error chunk) :error
        (seq (:channel chunk)) :tool
        :else :value))

(defn- form-result-detail
  "Project the first provider-operation channel row to the small detail map TUI
   labels consume."
  [chunk]
  (when-let [entry (first (:channel chunk))]
    (let [meta (or (:metadata entry) entry)]
      (cond-> {}
        (or (:symbol entry) (:op entry))
        (assoc :op (or (:symbol entry) (:op entry)))

        (:tag entry)
        (assoc :tag (:tag entry))

        :always
        (merge (select-keys meta [:spec :paths :hit-count :truncated-by :command :cwd :target]))))))

(defn- trimmed-text
  "Plain trim, for streamed provider PROSE. Thinking goes through
   `util/normalize-thinking-text` instead: reasoning also carries blank-line
   runs and the provider's trailing elision marker, neither of which prose may
   lose."
  [text]
  (some-> text
          str
          str/trim))

(defn- display-form-idx
  "Map original engine `form-idx` to the visible vector index after any
   prior silent system-call forms have been elided."
  [entry ^long idx]
  (if (integer? idx)
    (let [elided (or (:elided-form-idxs entry) #{})]
      (- idx (long (count (filter #(< (long %) idx) elided)))))
    idx))

(defn- silent-chunk?
  "Whether a chunk's whole form is hidden from the trace. Driven only by the
   loop's explicit structural `:silent?` flag."
  [chunk]
  (boolean (:silent? chunk)))

(defn- structurally-silent-chunk?
  "True for host-bookkeeping forms that should never appear in user traces."
  [chunk]
  (boolean (:vis/structurally-silent? chunk)))

(defn- chunk->form-start
  "Build the initial `:forms` entry for a `:form-start` chunk. Only the
   code/comment/start timestamp are known; result-side fields stay nil.
   The form is running implicitly: `:started-at-ms` is set and
   `:success?` is nil."
  [chunk]
  (merge
    ;; The display fields a running form already has, projected from the ONE
    ;; canonical list so it paints the same way the completed form does.
    (form/->display chunk)
    {:code (:code chunk)
     :comment (:comment chunk)
     :render-segments (:render-segments chunk)
     :scope (:scope chunk)
     :started-at-ms (:started-at-ms chunk)
     :silent? (silent-chunk? chunk)}))

(defn- chunk->form-result
  "Build the completed `:forms` entry for a `:form-result` chunk. Canonical
   `:stdout` and `:error` facts survive; renderers derive presentation locally.
   The display projections the RUNNING form already carried survive as well,
   unless the result frame authors its own."
  [prev-form chunk]
  (let [errored? (some? (:error chunk))]
    (merge
      ;; The gateway attaches the cached formatted rendering — `:display-code` and the
      ;; language beside it — to the START frame, and the result frame repeats
      ;; only canonical facts. Rebuilding this record from the chunk alone dropped
      ;; that rendering, so a settled block fell back to the model's raw source.
      (form/->display prev-form)
      (form/->display chunk)
      {:code (:code chunk)
       :comment (:comment chunk)
       :render-segments (:render-segments chunk)
       :scope (or (:scope chunk) (:scope prev-form))
       :started-at-ms (or (:started-at-ms chunk) (:started-at-ms prev-form))
       :duration-ms (or (:duration-ms chunk) (form/envelope-duration-ms (:envelope chunk)))
       :stdout (:stdout chunk)
       :result-kind (form-result-kind chunk)
       :result-detail (form-result-detail chunk)
       :error (:error chunk)
       ;; Activity has its own lifecycle frame. Preserve the latest replacement
       ;; when the execution output fills in the rest of this form.
       :activity (:activity prev-form)
       :success? (not errored?)
       :silent? (and (not errored?) (silent-chunk? chunk))})))

(defn- assoc-form
  [entry ^long display-idx form]
  (let [need (inc display-idx)]
    (update entry :forms #(assoc (pad-forms-to % need) display-idx form))))

(defn- drop-form-at
  "Remove the form at display index `idx` from `:forms`. Indices shift
   down; the channel re-numbers in display order."
  [entry idx]
  (update entry
          :forms
          (fn [forms]
            (let [idx
                  (long idx)

                  c
                  (long (count forms))]

              (if (and (vector? forms) (not (neg? idx)) (< idx c))
                (into (subvec forms 0 idx) (subvec forms (inc idx)))
                forms)))))

(defn- insert-empty-form-at
  "Insert a placeholder form at display index `idx`, padding if needed.
   Used by `unhide-form-slot` when a previously silent form must become
   visible without overwriting later visible slots."
  [entry idx]
  (update entry
          :forms
          (fn [forms]
            (let [idx (long idx)]
              (if (and (vector? forms) (not (neg? idx)))
                (let [padded (pad-forms-to forms idx)]
                  (into (conj (subvec padded 0 idx) {:position idx}) (subvec padded idx)))
                forms)))))

(defn- hide-form-slot
  "Remember original form index `idx` as elided and drop its current
   visible slot if present. Future chunks with higher original indices
   are shifted left by `display-form-idx`, avoiding nil holes in live
   progress when a silent system call appears before visible work."
  [entry idx]
  (if (contains? (or (:elided-form-idxs entry) #{}) idx)
    entry
    (let [display-idx (display-form-idx entry idx)]
      (-> entry
          (update :elided-form-idxs (fnil conj #{}) idx)
          (drop-form-at display-idx)))))

(defn- unhide-form-slot
  "Make original form index `idx` visible again. This happens when a block
   first succeeded silently, then was re-emitted with an error."
  [entry idx]
  (if-not (contains? (or (:elided-form-idxs entry) #{}) idx)
    entry
    (let [display-idx (display-form-idx entry idx)]
      (-> entry
          (update :elided-form-idxs disj idx)
          (insert-empty-form-at display-idx)))))

(defn- update-entry
  "Apply a single chunk to its iteration's timeline entry. Dispatches
   on `:phase`; unknown phases pass through unchanged so a future
   loop-side phase doesn't crash older trackers."
  [entry chunk]
  (case (:phase chunk)
    :attachment-transcription
    (assoc entry
      :activity :attachment-transcription
      :activity/transcription (:transcription chunk))

    :provider-call
    ;; `:activity/reason` says WHY the request exists (`:user-submit` /
    ;; `:tool-result`) so a self-driven continuation never reads like a fresh
    ;; human submit.
    (assoc entry
      :activity :provider-call
      :activity/reason (:reason chunk)
      ;; ...and WHO it is waiting on, so the spinner names the resolved model
      ;; instead of "the provider".
      :activity/model (:model chunk))

    :provider-wait
    ;; The silence gets its own line. It replaces the retry error, whose recap stays
    ;; in `:provider-fallbacks`; the next model output ends it (`:activity nil`).
    (cond-> (-> entry
                (assoc :activity :provider-wait
                       :activity/wait (select-keys chunk
                                                   [:silent-ms :connection :awaiting-output?
                                                    :received-ms :deadline-in-ms :deadline-action]))
                (dissoc :error))
      (:model chunk)
      (assoc :activity/model (:model chunk)))

    :running-block
    ;; A chunk without `:busy-ms` keeps the phase and ends the busy notice.
    (assoc entry
      :activity :running-block
      :activity/display-language (:display-language chunk)
      :activity/busy (when (:busy-ms chunk)
                       (select-keys chunk [:busy-ms :deadline-in-ms :cpu-percent :received-ms])))

    :bash-run
    (assoc entry
      :activity :bash-run
      :bash/cmd (:cmd chunk))

    :bash-bg
    (assoc entry
      :activity :bash-bg
      :bash/cmd (:cmd chunk))

    :slash
    (assoc entry
      :activity :slash
      :slash/label (:slash chunk))

    :tool-start
    ;; A sandbox function (`bash`, `grep`, …) began executing INSIDE a
    ;; py3 block. `:form-start` cleared `:activity` to nil, so a
    ;; long-running nested call (e.g. a multi-minute `bash` run) would otherwise
    ;; leave the bubble frozen with no sign anything is happening. Surface it as
    ;; coarse `:tool-call` activity naming the op, so the spinner reads
    ;; "Vis is running: <op>" with a live wall-clock. Reset by the next
    ;; :form-start/:form-result (`:activity nil`).
    (assoc entry
      :activity :tool-call
      :tool/op (some-> (:op (:tool-event chunk))
                       name)
      :tool/label (:label (:tool-event chunk))
      ;; The TOOL's own sentence for the ticker, when it declared one
      ;; (`:ticker-fn`): a private transport's op+id says nothing a human can act
      ;; on, so the renderer prefers this and prints it verbatim.
      :tool/phrase (:phrase (:tool-event chunk)))

    :response-parse
    (if (= :done (:status chunk))
      (-> entry
          (dissoc :content-stream :error)
          (assoc :activity nil
                 :response-parse chunk))
      (-> entry
          (assoc :activity :response-parse
                 :response-parse chunk)
          (dissoc :error)))

    :reasoning
    (let [next-thinking (or (util/normalize-thinking-text (:thinking chunk))
                            (util/normalize-thinking-text (:thinking entry)))]
      (-> entry
          (assoc :thinking next-thinking
                 :activity nil)
          (dissoc :error)))

    :content
    ;; Provider content stream (answer Markdown) — kept on entry as
    ;; `:content-stream` so the live bubble can render it below the
    ;; reasoning text. Cleared by :response-parse :done and
    ;; :iteration-final once the parsed block takes over.
    (let [next-content (or (trimmed-text (:content chunk)) (:content-stream entry))]
      (-> entry
          (assoc :content-stream next-content
                 :activity nil)
          (dissoc :error)))

    :user-input
    ;; The queued messages this step received (`→ Send now`), in queue order. The
    ;; renderer paints them as ONE "You" block at the top of the step, exactly
    ;; where a replayed iteration row's `user_input` puts them.
    (assoc entry :user-input (not-empty (vec (:messages chunk))))

    :presentation
    (let [block
          (:block chunk)

          blocks
          (vec (or (:presentation-content entry) []))

          blocks
          (if (some #(= (get block "id") (get % "id")) blocks) blocks (conj blocks block))]

      (assoc entry
        :presentation-content blocks
        :assistant-prose (not-empty (content/presentation-markdown blocks))
        :content-stream nil
        :activity nil))

    :assistant-prose
    ;; Full end-of-iteration commentary (the "prose beyond the code"). The loop
    ;; emits this AFTER the parse (content-stream already cleared) and BEFORE the
    ;; forms run. Persist it on the entry as `:assistant-prose` so the renderer
    ;; paints it as its OWN block between the thinking trace and the code+result
    ;; — LIVE, not only on the DB-restored trace. Without this the prose vanished
    ;; the moment the code block landed, because `:content-stream` is dropped
    ;; once `:forms` exists (see render's `content-stream (when (empty? forms) …)`).
    (assoc entry
      :assistant-prose (or (some-> (:text chunk)
                                   str
                                   str/trim
                                   not-empty)
                           (:assistant-prose entry))
      :content-stream nil
      :activity nil)

    :provider-fallback
    (-> entry
        (assoc :activity :provider-call)
        (update :provider-fallbacks
                conj
                (or (:event chunk)
                    (select-keys chunk [:reason :failed-provider :new-provider :fallback]))))

    :provider-retry-reset
    ;; Provider stream died after emitting live text. Vis retries the whole
    ;; provider call before any code eval, so rewind the live attempt: drop
    ;; stale reasoning/content/parse state and keep only the retry recap.
    (-> entry
        (assoc :activity :provider-call
               :forms []
               :error (merge (when (map? (:error chunk)) (:error chunk))
                             (select-keys chunk [:attempt :max-retries :delay-ms])))
        (dissoc :thinking :content-stream :response-parse)
        (update :provider-fallbacks
                conj
                (or (:event chunk)
                    (select-keys chunk [:reason :failed-provider :new-provider :fallback]))))

    :tool-preview
    ;; The model is still writing the block and execution has not begun. Reuse
    ;; the form display contract in slot 0 so channels render the code
    ;; immediately; :form-start replaces this preview in place.
    (assoc (assoc-form entry 0 (chunk->form-start chunk)) :activity nil)

    :form-start
    (let [entry'
          (unhide-form-slot entry (:position chunk))

          display-idx
          (display-form-idx entry' (:position chunk))]

      (assoc (assoc-form entry' display-idx (chunk->form-start chunk)) :activity nil))

    :form-activity
    ;; Live Activity for a running form. It updates the SAME slot the settled
    ;; snapshot lands in, so live and history are one view, and it leaves the
    ;; coarse ticker alone.
    (let [display-idx
          (display-form-idx entry (:position chunk))

          form
          (get (:forms entry) display-idx)]

      (if (map? form)
        (assoc-form entry display-idx (assoc form :activity (:activity chunk)))
        entry))

    :form-result
    (let [silent? (structurally-silent-chunk? chunk)]
      (if silent?
        (assoc (hide-form-slot entry (:position chunk)) :activity nil)
        (let [entry' (unhide-form-slot entry (:position chunk))
              display-idx (display-form-idx entry' (:position chunk))
              prev-form (get (:forms entry') display-idx)]

          (assoc (assoc-form entry' display-idx (chunk->form-result prev-form chunk))
            :activity nil))))

    :iteration-final
    (let [duplicate-final?
          (and (:done? entry) (:final entry) (:final chunk))

          presentation
          (or (:presentation-content chunk) (:presentation-content entry))

          base
          (assoc entry
            :thinking (or (util/settled-thinking-text (:thinking chunk))
                          (util/settled-thinking-text (:thinking entry)))
            :presentation-content presentation
            :assistant-prose (if (vector? presentation)
                               (not-empty (content/presentation-markdown presentation))
                               (or (some-> (:assistant-prose chunk)
                                           str
                                           str/trim
                                           not-empty)
                                   (:assistant-prose entry)))
            :activity nil
            :final (:final chunk)
            :done? (boolean (:done? chunk)))

          ;; Structurally silent bookkeeping blocks (for example title updates)
          ;; are hidden as chunks arrive. Other explicitly silent blocks stay in
          ;; the timeline with `:silent? true`; channel settings decide whether
          ;; to render them.
          answer-idx
          (when-not duplicate-final? (when (:final chunk) (:answer-position chunk)))

          silent-idxs
          (if duplicate-final? #{} (or (:silent-form-idxs chunk) #{}))

          base
          (reduce (fn [e engine-idx]
                    (let [display-idx
                          (display-form-idx e engine-idx)

                          c
                          (long (count (:forms e)))]

                      (if (and (integer? display-idx) (< (long display-idx) c))
                        (assoc-in e [:forms display-idx :silent?] true)
                        e)))
                  base
                  (sort silent-idxs))]

      (if (some? answer-idx) (hide-form-slot base answer-idx) base))

    :iteration-error
    (assoc entry
      :thinking (or (util/settled-thinking-text (:thinking chunk))
                    (util/settled-thinking-text (:thinking entry)))
      :activity nil
      :error (:error chunk)
      :done? true)

    ;; Unknown / missing :phase - leave the entry as-is.
    entry))

(defn make-progress-tracker
  "Create a phased progress tracker.

   Returns `{:on-chunk fn :get-timeline fn}`. The `:on-chunk` fn
   accepts the loop's phased chunks and returns nil. The
   `:get-timeline` fn returns the accumulated timeline vec
   (oldest-iteration first).

   `on-update` (when supplied) is called `(on-update timeline chunk)`
   after every chunk update, so the consumer can re-render
   incrementally."
  ([] (make-progress-tracker nil))
  ([{:keys [on-update]}]
   (let [timeline
         (atom (sorted-map))

         ;; Canonicalize every entry as it leaves the tracker: layer the
         ;; shared block-level fields (`:scope` `:code` `:ops` `:status`
         ;; `:duration-ms` `:error` + 0-based `:position`) on top of the
         ;; raw per-iteration accumulation. Stored entries stay raw so the
         ;; chunk reducer keeps its transient bookkeeping; consumers
         ;; (renderer, parity test) see the SAME canonical shape the resume
         ;; path produces.
         canon
         (fn [iteration entry]
           (iteration/canonicalize
             (assoc entry :position (when (integer? iteration) (max 0 (dec (long iteration)))))))

         as-vec
         #(vec (map (fn [[it entry]]
                      (canon it entry))
                    %))]

     {:on-chunk (fn [chunk]
                  ;; Every streaming chunk carries its 1-based iteration
                  ;; POSITION under `:iteration` (the result map uses
                  ;; `:iteration-count` for the TOTAL — a different thing).
                  ;; Skip a chunk with no `:iteration` rather than route it
                  ;; into a `nil` bucket: that bucket sorts BEFORE every
                  ;; real iteration and shifts live numbering by +1.
                  (when-let [iteration (:iteration chunk)]
                    (let [tl (swap! timeline update
                               iteration
                               (fn [entry]
                                 (update-entry (or entry (empty-iteration-entry iteration))
                                               chunk)))]
                      (when on-update (on-update (as-vec tl) chunk)))))
      :get-timeline #(as-vec @timeline)})))
