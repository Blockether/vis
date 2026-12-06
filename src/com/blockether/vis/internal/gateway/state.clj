(ns com.blockether.vis.internal.gateway.state
  "Gateway session manager.

   One process-global registry over the live session fleet: per-session
   ordered event log (monotonic `:seq`, ring-buffered), SSE subscriber
   fan-out, async turn submission with idempotency keys, cancellation,
   and turn/cost metrics.

   The engine is reached ONLY through the same internal surfaces the
   TUI channel uses: `loop/create!`-`send!`-`close!` for the
   lifecycle, `:hooks {:on-chunk ...}` phased chunks for the live
   stream, `ctx-loop/session-snapshot` for the context. No engine state
   lives here - this namespace owns wire bookkeeping (events, turn
   records, subscribers), nothing else."
  (:require
    [clojure.string :as str]
    [com.blockether.vis.internal.runtime.maintenance :as maintenance]
    [com.blockether.svar.core :as svar]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.config.scoped :as scoped]
    [com.blockether.vis.contract.attach :as attach]
     [com.blockether.vis.contract.gateway :as gateway-contract]
    [com.blockether.vis.contract.voice :as voice-contract]
    [com.blockether.vis.internal.activity.core :as activity]
    [com.blockether.vis.internal.attachment.storage :as attachment-storage]
    [com.blockether.vis.internal.attachment.core :as attachments]
    [com.blockether.vis.internal.session.cancellation :as cancellation]
    [com.blockether.vis.internal.council.core :as council]
    [com.blockether.vis.internal.content :as content]
    [com.blockether.vis.internal.channel.form :as form]
    [com.blockether.vis.internal.format :as fmt]
    [com.blockether.vis.internal.workspace.git :as git]
    [com.blockether.vis.internal.session.model :as smodel]
    [com.blockether.vis.internal.session.goals :as goals]
    [com.blockether.vis.internal.session.agents :as agents]
    [com.blockether.vis.internal.context.loop :as ctx-loop]
    [com.blockether.vis.internal.context.prompt :as prompt]
    [com.blockether.vis.internal.context.renderer :as ctx-renderer]
    [com.blockether.vis.internal.bus :as bus]
    [com.blockether.vis.internal.gateway.journal :as journal]
    [com.blockether.vis.internal.gateway.turn-archive :as turn-archive]
    [com.blockether.vis.internal.gateway.event-store :as event-store]
    [com.blockether.vis.internal.gateway.replay-ring :as replay-ring]
    [com.blockether.vis.internal.gateway.diagnostics :as diagnostics]
    [com.blockether.vis.contract.wire :as wire]
    [com.blockether.vis.internal.loop :as lp]
    [com.blockether.vis.internal.loop.environment :as loop-env]
    [com.blockether.vis.internal.loop.router :as loop-router]
    [com.blockether.vis.internal.loop.trajectory :as trajectory]
    [com.blockether.vis.internal.loop.transcript :as transcript]
    [com.blockether.vis.internal.session.titling :as titling]
    [com.blockether.vis.internal.persistance.core :as persistance]
    [com.blockether.vis.internal.provider.auth-health :as auth-health]
    [com.blockether.vis.internal.provider.error :as provider-error]
    [com.blockether.vis.internal.provider.limits :as provider-limits]
    [com.blockether.vis.internal.provider.service :as providers]
    [com.blockether.vis.internal.task :as task]
    [com.blockether.vis.internal.extension.services :as services]
   [com.blockether.vis.internal.extension.readiness :as readiness]
    [com.blockether.vis.internal.sandbox.jail :as process-jail]
    [com.blockether.vis.internal.sandbox.policy :as security-policy]
    [com.blockether.vis.internal.gateway.resources :as resources]
    [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
    [com.blockether.vis.internal.foundation.shell-log :as shell-log]
    [com.blockether.vis.internal.util :as util]
    [com.blockether.vis.internal.gateway.runtime :as runtime]
    [com.blockether.vis.internal.gateway.server.instance :as instance]
    [com.blockether.vis.internal.loop.atif :as atif]
    [com.blockether.vis.internal.session.atif-import :as atif-import]
    [com.blockether.vis.internal.session.runtime :as session-runtime]
    [com.blockether.vis.internal.runtime.activation :as runtime-activation]
    [com.blockether.vis.internal.runtime.packages :as runtime-packages]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
    [com.blockether.vis.internal.session.snapshot :as snapshot]
    [com.blockether.vis.internal.config.sources :as sources]
    [com.blockether.vis.internal.workspace.core :as workspace]
    [taoensso.telemere :as tel])
  (:import [java.util Locale]
           [org.commonmark.ext.gfm.strikethrough StrikethroughExtension]
           [org.commonmark.node Code Node Text]
           [org.commonmark.parser Parser]))

(def ^:private EVENT_RING_MAX
  "Per-session event-log ring size. Older events stay durable in the session
   transcript; the ring only backs short SSE cursor reconnects. Override with
   `VIS_GATEWAY_EVENT_RING_MAX`; values <= 0 use the default of 2000.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (let [configured (some-> (System/getenv "VIS_GATEWAY_EVENT_RING_MAX")
                                  str/trim
                                  parse-long)]
           (if (pos? (long (or configured 0))) (long configured) 2000))))

(def ^:private ERROR_TEXT_LIMIT 2000)

(defn- clamp
  "Cut text without splitting a UTF-16 surrogate pair."
  [^String s ^long limit]
  (if (<= (count s) limit) s (str (util/truncate s limit) " …[truncated]")))

(def ^:private agent-result-title "Subagent result")

(defn- agent-result-prefix [sid] (str "Subagent " sid " — "))

(def ^:private ^Parser council-note-parser
  (-> (Parser/builder)
      (.extensions [(StrikethroughExtension/create)])
      (.build)))

(defn- council-line-text [line]
  (letfn [(node-text [^Node node]
            (cond (instance? Text node) (.getLiteral ^Text node)
                  (instance? Code node) (str "`" (.getLiteral ^Code node) "`")
                  :else (apply str (map node-text (children (.getFirstChild node))))))
          (children [^Node node]
            (take-while some? (iterate (fn [^Node n] (when n (.getNext n))) node)))]
    (node-text (.parse council-note-parser line))))

(defn- one-line [s] (str/trim (str/replace (str s) #"(?U)\s+" " ")))

(defn- agent-note-title [agent team]
  (or (not-empty (one-line (:title agent)))
      (str "#" (->> team
                    (filter #(= (:team_id agent) (:team_id %)))
                    (sort-by :created_at)
                    (take-while #(not= (:session_id agent) (:session_id %)))
                    count
                    inc))))

(defn council-note
  "The plain-text note of a Council turn that a direct child of `sid` started."
  [sid team entry]
  (let [author (or (:author_session_id entry) (:author-session-id entry))
        agent (when author
                (some #(when (and (= (str author) (str (:session_id %)))
                                  (= (str sid) (str (:parent_id %))))
                         %)
                      team))]
    (when agent
      (let [role (one-line (:role agent))
            title (agent-note-title agent team)
            more (count (rest (:entries entry)))
            suffix (when (pos? more) (str " (+" more " more)"))
            limit (- 120 (count suffix))
            body (str (:content entry))
            prefix (agent-result-prefix author)
            result? (and (= "host" (:source entry)) (= agent-result-title (:title entry)))
            text (or (when result?
                       (if (str/starts-with? body prefix)
                         (first (str/split (subs body (count prefix)) #"\R" 2))
                         (second (re-matches #"\S+ \S+: (\S+).*; evidence: \S+" body))))
                     (some-> (some #(when (seq (one-line %)) %) (str/split body #"\R"))
                             str/trim
                             council-line-text))
            ^String note (str (when (seq role) (str (.toUpperCase ^String role Locale/ROOT) " | "))
                              title ": " (one-line text))]
        (str (if (> (.codePointCount note 0 (.length note)) limit)
               (str (subs note 0 (.offsetByCodePoints note 0 (dec limit))) "…")
               note)
             suffix)))))

(defn- council-text
  "The visible request of a Council turn: every entry that it took, joined by a blank line."
  [council]
  (if-let [entries (seq (:entries council))]
    (str/join "\n\n" (map :content entries))
    (:content council)))

(defn- with-council-note [sid team entry]
  (if-let [note (and entry (not (:note entry)) (council-note sid @team entry))]
    (assoc entry :note note)
    entry))

(defn- turn-council
  "The wire `council` of a turn: its note, and the note of each entry that it took."
  [sid team entry]
  (with-council-note sid team (cond-> entry
                                (:entries entry)
                                (update :entries (partial mapv #(with-council-note sid team %))))))

(defn- bounded-json
  "Bound JSON diagnostic text before it enters an event."
  [x ^long limit]
  (let [s (try (wire/json-str x) (catch Exception _ "Could not render error details."))]
    (clamp s limit)))

(defn- bounded-str
  "Bound an already-rendered diagnostic before it enters an event."
  [s ^long limit]
  (clamp (str s) limit))

;; Live reasoning/content/prose deltas arrive per provider token. Each emitted
;; wire frame carries only the text that is new since the last emit (`:text`) and
;; the UTF-16 position where that text starts in the block (`:offset`). A client
;; keeps `text[0, offset)` and appends `:text`, so a repeated frame changes
;; nothing. The replay ring stores every frame of the running iteration, so a
;; reconnect rebuilds the full text from offset 0. Streaming one frame per token
;; reads as jittery token-vomit; instead COALESCE to SENTENCE granularity: emit
;; when a sentence just closed, with a time cap so even a long sentence still
;; ticks. `:done?` frames always pass so the final state lands.
(def ^:private DELTA_TIME_CAP_MS
  "Backstop for the sentence-coalesced live stream: even mid-sentence, a long
   reasoning/prose run still ticks at least this often so the user sees motion."
  2000)

(def ^:private streaming-text-phases
  "Model-generated text and native-call code streamed LIVE over the gateway.
   Reasoning/content/prose become typed content deltas; tool previews keep their
   dedicated `block.preview` event but share the same bounded coalescing policy."
  #{:reasoning :content :assistant-prose :tool-preview})

(defn- delta-text
  "The cumulative text carried by a streaming chunk."
  [{:keys [phase thinking content text code]}]
  (case phase
    :reasoning
    thinking

    :content
    content

    :assistant-prose
    text

    :tool-preview
    code

    nil))

(defn- sentence-closed-in-suffix?
  "True when the newly-arrived tail (chars past `prev-len` of the cumulative
   text) CLOSES a sentence — `. ! ? …` (plus any trailing quotes/brackets) at a
   whitespace/end, or a newline. This flushes the live stream one COMPLETE
   sentence at a time instead of per token."
  [text ^long prev-len]
  (let [s
        (str text)

        n
        (count s)

        tail
        (if (and (pos? prev-len) (<= prev-len n)) (subs s prev-len) s)]

    (boolean (re-find util/sentence-boundary-pattern tail))))

(defn- coalesce-delta?
  "True when this transient reasoning/content/prose delta should be SKIPPED on
   the wire: still mid-sentence AND within `DELTA_TIME_CAP_MS` of the last emit,
   so a fresher frame follows. A just-closed sentence, the time cap,
   `:done?` frames, and every non-streaming phase all pass.
   `last-emit` is [phase iteration] -> {:ms emit-epoch :len emitted-text-length}
   — keyed PER ITERATION so a fresh iteration's stream never inherits the
   previous iteration's emitted length (which swallowed its first frames)."
  [last-emit {:keys [phase done? iteration] :as chunk} now]
  (and (contains? streaming-text-phases phase)
       (not done?)
       (let [{:keys [ms len] :or {len 0}} (get last-emit [phase (long (or iteration 0))])]
         ;; No prior record => FIRST frame of this phase+iteration: always emit.
         (and (some? ms)
              (< (- (long now) (long ms)) (long DELTA_TIME_CAP_MS))
              (not (sentence-closed-in-suffix? (delta-text chunk) len))))))

;; sid (string, see `sid-key`) -> {:next-seq long
;;                :events [event ...]          ; ring, ascending :seq
;;                :subscribers {sub-id fn}     ; SSE sinks
;;                :turns {tid turn-record}     ; :cancel-token stripped on wire
;;                :turn-order [tid ...]
;;                :current-turn tid|nil
;;                :idempotency {key tid}
;;                :last-active epoch-ms}
(defonce ^:private registry (atom {}))

(defonce ^:private session-list-generation (atom 0))

(doseq [source [registry loop-env/cache]]
  (add-watch source ::session-list
             (fn [_ _ before after]
               (when-not (identical? before after) (swap! session-list-generation inc)))))

(def ^:dynamic ^:private *session-list-validation* nil)

(defn- skip-session-list-cache!
  []
  (when *session-list-validation* (vreset! (:valid? *session-list-validation*) false)))

(defn- sid-key
  "THE key one session has in the registry, whatever spelling the caller holds.

   Every HTTP route parses its sid into a `java.util.UUID` (`path-sid`,
   `parse-multi-sids`) while a producer holds the id as a STRING (an event
   payload's `session_id`, a human-input request). Two spellings of one session
   used to be two ENTRIES: the second one had
   used to open a SECOND entry under that spelling: its own `:next-seq` counter,
   its own replay ring, and NO subscribers. Those events reached the
   cross-process journal and never the SSE fan-out, which is exactly how a
   `view.open` sat in the journal while the TUI never drew the form.

   Normalizing lives HERE and nowhere else: nothing below touches `registry`
   directly, every read and write goes through one of the accessors under this
   one, so a new call site cannot forget the conversion. The canonical spelling
   is the STRING one, because that is the spelling everything OUTSIDE this atom
   already uses: the `session_id` on the wire, the `<sid>.ndjson` journal the bus
   tails, and the keys handed to `journal/set-relevant-sids-fn!`."
  [sid]
  (str sid))

(defn- session-entry
  "`sid`'s registry record, or nil when this process never touched the session."
  [sid]
  (get (or (:registry *session-list-validation*) @registry) (sid-key sid)))

(defn- client-subscriber?
  "True for the sink of a client stream. An in-process turn waiter (`gateway-sync-…`,
   `gateway-attach-…`) forwards only the events of its turn, so it never shows a team."
  [sub-id]
  (not (str/starts-with? (str sub-id) "gateway-")))

(defn- client-watched?
  "True when a client stream of this process watches session `sid`."
  [sid]
  (boolean (some client-subscriber? (keys (:subscribers (session-entry sid))))))

;; The team push below reacts to subscribers, model picks, grants and deletes.
(declare team-changed! team-dropped! broadcast-team! team-subscribed!)

;; Goes up when a client stream starts here, or a process starts to watch a session. A client
;; gets the whole team in its `subscription.ready` frame, so the next team push sends whole rows
;; again instead of changes against rows that the new client did not get.
(defonce ^:private team-watch-epoch (atom 0))

(defn session-known?
  "True when this process holds a registry entry for `sid`."
  [sid]
  (contains? @registry (sid-key sid)))

(defn tracked-session-ids
  "Every session this process holds a registry entry for, in registry-key form."
  []
  (keys @registry))

(defn- known-sid
  "`sid` as the key it actually has HERE, or nil when this process is not
   tracking that session."
  [sid]
  (let [k (sid-key sid)]
    (when (contains? @registry k) k)))

(defn- other-session-ids
  "Every session this process tracks EXCEPT `sid`, in registry-key form — a
   broadcast must not hand a session its own event back because the caller
   happened to hold the id in the other spelling."
  [sid]
  (let [k (sid-key sid)]
    (remove #(= % k) (keys @registry))))

(defn- turn-record
  "One turn's internal, keyword-keyed record."
  [sid tid]
  (get-in (or (:registry *session-list-validation*) @registry) [(sid-key sid) :turns tid]))

(defn- read-turn-record
  ([turn]
   (read-turn-record
     turn
     (delay (persistance/db-read-session-turn (lp/db-info) (:session_id turn) (:turn_id turn)))))
  ([turn canonical-row]
   (if (or (::archive turn) (::archive-error turn))
     (merge (try (if-let [archive (::archive turn)]
                   (turn-archive/read-turn archive)
                   (throw (java.io.IOException. "Archive write failed")))
                 (catch Exception _
                   (or (try (when-let [row @canonical-row]
                              (when (not= :running (:status row))
                                {:request (:user-request row)
                                 :content (:content row)
                                 :error (:error row)
                                 :council (:council row)}))
                            (catch Exception _ nil))
                       {:error "Terminal turn history is unavailable"
                        :content [(content/error "history_unavailable"
                                                 "Terminal turn history is unavailable"
                                                 true)]})))
            (dissoc turn ::archive ::run-key ::archive-error ::parked? ::resumes))
     turn)))

(defn- council-state
  [entry]
  (cond (some (fn [[_ turn]]
                (and (= "running" (:status turn)) (:cancel-token turn)))
              (:turns entry))
        "running"
        (and (or (:council-local? entry) (:council entry))
             (some #(= "queued" (:status %)) (vals (:turns entry))))
        (if (:queue-paused entry) "held" "queued")))

(defn- council-transition
  [old entry fresh]
  (when entry
    (let [candidate (cond-> entry
                      (:council old)
                      (assoc :council (:council old)))]
      (if-let [status (council-state candidate)]
        (assoc candidate
          :council (assoc (or (:council old) (:council candidate) (force fresh)) :state status))
        (dissoc candidate :council)))))

(defn- fresh-council [] {:activation-id (str (random-uuid)) :input-state (atom {})})

(defn- retire-council-input!
  [sid before after]
  (let [input-state (get-in before [sid :council :input-state])]
    (when (and input-state
               (not (identical? input-state (get-in after [sid :council :input-state]))))
      (council/retire-input! sid input-state))))

(defn- runtime-value?
  [v]
  (or (fn? v) (instance? clojure.lang.IDeref v) (instance? java.util.concurrent.Future v)))

(defn- durable-value
  "`v` without runtime objects. A map drops each entry whose value is a function, a
   reference or a future, so a restored turn gets fresh runtime state."
  [v]
  (cond (runtime-value? v) nil
        (map? v) (reduce-kv (fn [m k x]
                              (if (runtime-value? x) (dissoc m k) (assoc m k (durable-value x))))
                            v
                            v)
        (vector? v) (mapv durable-value v)
        :else v))

(def ^:private MAX_TURN_CRASH_RESUMES
  "How many times in sequence a gateway start resumes one turn that no gateway
   parked. A turn over this limit becomes interrupted, so a turn that stops each
   gateway cannot loop."
  3)

(defn- turn-resume-limit-ms
  "Milliseconds of the `turn_resume_limit` setting, such as \"8 hours\". nil means
   no limit."
  []
  (when-let [[_ n] (re-matches #"(\d+) hours?" (str (toggles/value-of "turn_resume_limit")))]
    (* (long (parse-long n)) 60 60 1000)))

(defn- resumable-row?
  "True when a gateway start can still resume the parked turn of `row`. A drain can
   park a turn any number of times. The turn stops when it is older than the
   `turn_resume_limit` setting, or when [[MAX_TURN_CRASH_RESUMES]] gateways in
   sequence stopped without a park."
  [row]
  (let [{:keys [crashes turn]}
        (:payload row)

        limit
        (turn-resume-limit-ms)

        started
        (:started_at turn)]

    (and (< (long (or crashes 0)) (long MAX_TURN_CRASH_RESUMES))
         (not (and limit
                   (nat-int? started)
                   (>= (- (long (util/now-ms)) (long started)) (long limit)))))))

;; nil, or `{:started-at ms}` while this gateway drains its turns before a stop.
(defonce ^:private drain-state (atom nil))

(defn draining?
  "True while this gateway drains its turns before a stop. A draining gateway
   starts no turns: new requests queue for the next gateway."
  []
  (some? @drain-state))

(defn end-drain!
  "Let this gateway start turns again. Call it only when a gateway starts."
  []
  (reset! drain-state nil))

(defn- turn-payload
  "The durable part of a turn record or launch map. The settings snapshot can hold
   secret values, so it stays out. A restored turn reads the current settings."
  [m]
  (durable-value (cond-> (dissoc m :cancel-token ::queue-epoch ::cancel-floor)
                   (:engine-opts m)
                   (update :engine-opts dissoc :settings-snapshot))))

(defn- queue-slice
  "The durable part of a session record: its queued turns in queue order and its
   hold marker, or nil when it has neither. A launch claim keeps its queue row
   until the canonical turn write removes it."
  [entry]
  (let [queued
        (into []
              (keep (fn [tid]
                      (let [turn (get-in entry [:turns tid])]
                        (if (= "queued" (:status turn)) turn (::queued-claim turn)))))
              (distinct (:turn-order entry)))

        hold
        (:queue-paused entry)]

    (when (or (seq queued) hold) [queued hold])))

(declare sent-turn-receipt)

;; sid -> the queue slice that the database holds. The lock also orders the writes.
(defonce ^:private persisted-queues (atom {}))

(defn- persist-queue!
  "Write the current queue slice of `sid` when it differs from the stored one. The
   write reads the registry under the lock, so the last write always holds the
   latest state. A failed write logs and keeps the old stored slice."
  [sid]
  (locking persisted-queues
    (let [entry (get @registry sid)
          slice (queue-slice entry)
          receipts (::sent-receipts entry)]
      (when (or (seq receipts) (not= slice (get @persisted-queues sid)))
        (try (persistance/db-replace-session-queue! (lp/db-info)
                                                    sid
                                                    {:turns (mapv (fn [turn]
                                                                    {:turn-id (:turn_id turn)
                                                                     :payload (turn-payload turn)})
                                                                  (first slice))
                                                     :claimed-turn-id (when (::queued-claim
                                                                             (get-in entry [:turns (:current-turn entry)]))
                                                                        (:current-turn entry))
                                                     :hold (durable-value (second slice))
                                                     :sent-receipts (mapv sent-turn-receipt (vals receipts))
                                                     :owner (journal/process-stamp)})
             (when (seq receipts)
               (swap! registry
                      (fn [entries]
                        (if (contains? entries sid)
                          (update-in entries [sid ::sent-receipts] #(apply dissoc % (keys receipts)))
                          entries))))
             (swap! persisted-queues #(if slice (assoc % sid slice) (dissoc % sid)))
             (catch Throwable t
               (tel/log! :warn ["gateway: queued turns not persisted" sid (ex-message t)])
               false))))))

(defn- sync-queue!
  "Persist the queue of `sid` when the registry write changed it."
  [sid before after]
  (let [entry (get after sid)
        previous (get before sid)]
    (when (or (seq (::sent-receipts entry))
              (and (or (not (identical? (:turns previous) (:turns entry)))
                       (not (identical? (:turn-order previous) (:turn-order entry)))
                       (not= (:queue-paused previous) (:queue-paused entry)))
                   (not= (queue-slice previous) (queue-slice entry))))
      (persist-queue! sid))))

(defn- swap-session!
  "Publish initialized activations atomically; retire removed input after the registry write."
  [sid f]
  (let [sid
        (sid-key sid)

        fresh
        (delay (fresh-council))

        [before after :as change]
        (swap-vals! registry
                    update
                    sid
                    (fn [old]
                      (council-transition old (f old) fresh)))]

    (retire-council-input! sid before after)
    change))

(defn- update-session!
  "Publish a registry change and sync any queue change."
  [sid f]
  (let [[before after :as change] (swap-session! sid f)]
    (sync-queue! (sid-key sid) before after)
    change))

(defn- update-existing-session!
  "Apply f only to an existing registry record. Return [before after] registry snapshots."
  [sid f]
  (let [sid
        (sid-key sid)

        fresh
        (delay (fresh-council))

        [before after]
        (swap-vals! registry
                    (fn [reg]
                      (if (contains? reg sid)
                        (update reg
                                sid
                                (fn [old]
                                  (council-transition old (f old) fresh)))
                        reg)))]

    (retire-council-input! sid before after)
    (sync-queue! sid before after)
    [before after]))

(defn- turn-metadata
  "Read the engine's canonical header facts once its durable turn exists.
   The initial turn.started precedes allocation; later events fill the gap."
  ([sid tid]
   (turn-metadata sid tid (delay (persistance/db-read-session-turn (lp/db-info) sid tid))))
  ([sid tid canonical-row]
   (when tid
     (let [turn (turn-record sid tid)]
       (if (and (:position turn) (:created_at turn))
         (select-keys turn [:position :created_at])
         (try (when-let [row @canonical-row]
                (let [metadata (cond-> {}
                                 (pos-int? (:position row))
                                 (assoc :position (:position row))

                                 (instance? java.util.Date (:created-at row))
                                 (assoc :created_at (.getTime ^java.util.Date (:created-at row))))]
                  (when turn
                    (update-existing-session! sid
                                              (fn [entry]
                                                (if (get-in entry [:turns tid])
                                                  (update-in entry [:turns tid] merge metadata)
                                                  entry))))
                  metadata))
              (catch Exception _ (skip-session-list-cache!) nil)))))))

(def ^:private turn-execution-keys
  "Execution inputs and hooks of a turn record. `:engine-opts` holds the settings snapshot
   with secret values, and `::run` holds the stall atom and the worker future of the live
   run, so no archive or wire view keeps these keys."
  [:cancel-token :messages :engine-opts :extra-body :turn-features :reasoning-default
   ::cancel-disposer ::queued-claim ::run ::queue-epoch ::cancel-floor])

(defonce ^:private deferred-parked
  ;; session id -> turn id -> parked row that waits for the running turn of its session.
  (atom {}))

(declare retry-deferred-parked!)

(defn- archive-terminal-turn!
  "Persist the gateway-only projection, then release execution inputs and hooks.
   File I/O and callback disposal must never run inside the registry CAS."
  [sid tid patch]
  (when-let [turn (turn-record sid tid)]
    (let [projection (apply dissoc (merge (read-turn-record turn) patch) turn-execution-keys)
          archive (try (turn-archive/write! projection)
                       (catch Exception e
                         (tel/log!
                           {:level :error
                            :id ::terminal-archive-failed
                            :data {:session-id sid :turn-id tid :error-class (.getName (class e))}})
                         nil))
          displaced (volatile! nil)]

      (update-existing-session!
        sid
        (fn [entry]
          (let [current (get-in entry [:turns tid])
                same-run? (and current
                               (not (::run-key current))
                               (identical? (:cancel-token turn) (:cancel-token current)))]

            (vreset! displaced (when same-run? current))
            (if same-run?
              (cond-> (assoc-in entry
                        [:turns tid]
                        (assoc (select-keys (merge current patch)
                                            [:turn_id :session_id :status :idempotency_key
                                             :event_start_seq :started_at :queued_at :completed_at
                                             :position :created_at :cancelling_at :request_kind ::cancel-floor])
                          ::archive archive
                          ::archive-error (nil? archive)
                          ::run-key (or (::run-key current)
                                        (cancellation/cancellation-atom (:cancel-token current))
                                        ::untokened-turn)))
                (= tid (:current-turn entry))
                (assoc :current-turn nil))
              entry))))
      (if-let [previous @displaced]
        (do (when-let [dispose (::cancel-disposer previous)]
              (dispose))
            (when-let [old (::archive previous)]
              (turn-archive/delete! old)))
        (when archive (turn-archive/delete! archive)))
      ;; The turn left the session slot: a parked turn that waits for it tries again.
      (retry-deferred-parked! sid))))

(defn- install-turn-cancel-disposer!
  "Dispose a late registration immediately if completion won the launch race."
  [sid tid cancel-token dispose]
  (let [installed? (volatile! false)]
    (update-existing-session!
      sid
      (fn [entry]
        (let [turn (get-in entry [:turns tid])
              live?
              (and turn (not (::run-key turn)) (identical? cancel-token (:cancel-token turn)))]

          (vreset! installed? live?)
          (if live? (assoc-in entry [:turns tid ::cancel-disposer] dispose) entry))))
    (when-not @installed? (dispose))))

(defn- install-turn-run!
  "Record the stall state and the worker of the live run of `tid`, for
   [[running-turn-progress]]. A run that already ended records nothing, and the
   terminal of the turn drops the record."
  [sid tid cancel-token stall worker]
  (update-existing-session!
    sid
    (fn [entry]
      (let [turn (get-in entry [:turns tid])]
        (if (and turn (not (::run-key turn)) (identical? cancel-token (:cancel-token turn)))
          (assoc-in entry [:turns tid ::run] {:stall stall :worker worker})
          entry)))))

(defn- put-session! [sid entry] (update-session! sid (constantly entry)))

(defn council-runtime
  "The gateway registry projection Council reads as its runtime presence: each
   tracked session (or only `session-id`) with an active Council record, with its
   group and title."
  [db session-id]
  (into {}
        (keep (fn [[sid entry]]
                (when-let [active (:council entry)]
                  (when-let [record (persistance/db-get-session db sid)]
                    (when-let [gid (council/session-group db record)]
                      [sid
                       (assoc active
                         :group-id gid
                         :title (:title record))])))))
        (if session-id (select-keys @registry [session-id]) @registry)))

(defonce ^:private delete-fence-lock (Object.))
(defonce ^:private delete-fences (atom {}))

(defn- fence-session-delete!
  [ticket ids]
  (let [ids (into #{} (map sid-key) ids)]
    (locking delete-fence-lock
      ;; Invalidate lookups that began before the fence, even if the delete ends first.
      (swap! delete-fences #(-> % (assoc :version (Object.)) (update-in [:active ticket] (fnil into #{}) ids))))))

(defn- begin-session-delete!
  [sid]
  (let [ticket (Object.)
        lock (event-store/lock-for sid)]
    (locking lock
      (fence-session-delete! ticket [sid]))
    ticket))

(defn- end-session-delete!
  [ticket]
  (locking delete-fence-lock
    (swap! delete-fences update :active dissoc ticket)))

(defn- deleted-in-memory?
  [sid entry]
  (let [sid (sid-key sid)]
    (or (:deleted? entry) (some #(contains? % sid) (vals (:active @delete-fences))))))

(defn- drop-session-entry!
  [sid]
  (let [sid (sid-key sid)
        [before after] (swap-vals! registry dissoc sid)]
    (swap! deferred-parked dissoc sid)
    (retire-council-input! sid before after)
    (sync-queue! sid before after)
    (event-store/discard-replaced! (get-in before [sid :events]) [] nil)
    (doseq [turn (vals (get-in before [sid :turns]))]
      (when-let [dispose (::cancel-disposer turn)]
        (dispose))
      (when-let [archive (::archive turn)]
        (turn-archive/delete! archive)))))

(defn- drop-session!
  "Forget `sid`'s registry record entirely."
  [sid]
  (let [lock (event-store/lock-for sid)]
    (locking lock (drop-session-entry! sid)))
  (journal/sync-watching! sid #(client-watched? sid))
  nil)

(defn- drop-subscriber!
  "Unregister one SSE sink. The last client stream of `sid` removes its watch marker."
  [sid sub-id]
  (let [lock (event-store/lock-for sid)]
    (locking lock
      (update-existing-session! sid #(update % :subscribers dissoc sub-id))))
  (when (client-subscriber? sub-id) (journal/sync-watching! sid #(client-watched? sid)))
  nil)

(defonce ^:private metrics
  (atom {:turns-total 0
         :turns-failed 0
         :tokens-input 0
         :tokens-output 0
         :cost-total 0.0
         :duration-ms-total 0
         :per-session {}}))

(def ^:private MAX_CONCURRENT_TURNS
  "Process-wide cap for simultaneously executing gateway turns. Each turn can
   own a Python session and substantial transient heap, so per-session
   serialization alone is insufficient. Override with
   `VIS_GATEWAY_MAX_CONCURRENT_TURNS`; values <= 0 use the default of 50.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (let [configured (some-> (System/getenv "VIS_GATEWAY_MAX_CONCURRENT_TURNS")
                                  str/trim
                                  parse-long)]
           (if (pos? (long (or configured 0))) (long configured) 50))))

;; A `delay`: the permit count is read from the environment, so the semaphore
;; itself must be built by the RUNNING process, never baked into the image heap.
(defonce ^:private turn-permits
  (delay (java.util.concurrent.Semaphore. (int @MAX_CONCURRENT_TURNS) true)))

(defonce ^:private turns-executing (atom 0))

(defonce ^:private turns-waiting (atom 0))

(defn- acquire-turn-permit!
  "Wait for a process-wide slot. Register the lease and its count before the
   backstop can abandon it. An abandoned or cancelled lease cannot acquire."
  [cancel-token lease]
  (swap! turns-waiting inc)
  (try (loop []
         (let [result (locking lease
                        (cond (or (false? @lease) (cancellation/cancelled? cancel-token)) :closed
                              (try (.tryAcquire ^java.util.concurrent.Semaphore @turn-permits
                                                100
                                                java.util.concurrent.TimeUnit/MILLISECONDS)
                                   (catch InterruptedException _ false))
                              (do (swap! turns-executing inc) (vreset! lease true) :acquired)
                              :else :wait))]
           (case result
             :closed false
             :acquired true
             :wait (recur))))
       (finally (swap! turns-waiting dec))))

(defn- release-turn-permit!
  "Close the lease once, whether the worker still waits or already holds a slot."
  [lease]
  (locking lease
    (let [held? (true? @lease)]
      (vreset! lease false)
      (when held?
        (swap! turns-executing dec)
        (.release ^java.util.concurrent.Semaphore @turn-permits)))))

;; Event log + fan-out

(defn- frame-bytes ^long [descriptor] (long (::event-store/bytes descriptor 0)))

(declare form-coordinate)

(defn- ring-key
  "The replace key of a stored frame: one per form for an Activity snapshot with a
   coordinate, one per session for a progress ticker, else nil. The ring keeps one
   materialized frame for each key (see [[replace-in-ring]])."
  [descriptor]
  (case (get descriptor "type")
    "block.activity"
    (some->> (form-coordinate descriptor)
             (vector :activity))

    "turn.progress"
    :progress

    nil))

(defn- as-ring
  "`events` as a replay ring keyed by [[ring-key]]."
  [events]
  (replay-ring/ring events ring-key))

(defn- ring-stats
  "Reuse the byte total while the ring is the same object."
  [stats ring]
  (if (identical? ring (:ring stats))
    stats
    {:ring ring :bytes (reduce (fn [^long total descriptor] (+ total (frame-bytes descriptor))) 0 ring)}))

(defn- conj-ring
  "Append to the raw log. The floor is the greatest sequence lost to a bound."
  [entry event retired]
  (let [queue (as-ring (:events entry))
        stats (ring-stats (::ring-stats entry) queue)
        max-events (long @EVENT_RING_MAX)]
    (loop [ring (conj queue event)
           bytes (+ (long (:bytes stats)) (frame-bytes event))
           floor (long (:evicted-through entry 0))
           retired retired]
      (if (and (seq ring) (or (> (count ring) max-events) (> bytes (long event-store/*max-bytes*))))
        (let [oldest (peek ring)]
          (recur (pop ring) (- bytes (frame-bytes oldest))
                 (max floor (long (get oldest "seq"))) (conj retired oldest)))
        [{:events ring :evicted-through floor ::ring-stats {:ring ring :bytes bytes}} retired]))))

(defn- form-coordinate
  "The transport coordinate shared by one form's running and terminal frames."
  [event]
  (let [turn-id
        (get event "turn_id")

        iteration
        (get event "iteration")

        form-index
        (get event "form_index")]

    (when (and (some? turn-id) (some? iteration) (some? form-index))
      [turn-id iteration form-index])))

(defn- replace-in-ring
  "Replace earlier materialized frames with the same key."
  [entry event]
  (let [ring (as-ring (:events entry))
        [kept removed] (replay-ring/remove-key ring (ring-key event))
        stats (ring-stats (::ring-stats entry) ring)]
    (conj-ring (assoc entry :events kept ::ring-stats
                      {:ring kept :bytes (- (long (:bytes stats)) (long (reduce + 0 (map frame-bytes removed))))})
               event removed)))

(defn- materialized-transient?
  "True for a transient event whose latest value the replay ring keeps: one Activity
   snapshot per form and one progress ticker without clocks per session."
  [event]
  (case (get event "type")
    "block.activity"
    (some? (form-coordinate event))

    "turn.progress"
    (not (attach/clock-progress? event))

    false))

(defn- replay-descriptor
  [store? event]
  (cond (or store? (materialized-transient? event))
        (event-store/write-event! event)

        ;; A client can bind a queue before it opens the stream. Keep the queue
        ;; edits in the replay ring, but not the bytes used to restore a live draft.
        (str/starts-with? (get event "type") "turn.queued")
        (event-store/write-event! (dissoc event "attachments"))))

(defn- retain-event
  "Plan the replay fields and retired descriptors under the session's event lock."
  [entry descriptor]
  (cond (::event-store/missing? descriptor)
        [{:events nil :evicted-through (long (get descriptor "seq")) ::ring-stats nil} (:events entry)]

        (ring-key descriptor)
        (replace-in-ring entry descriptor)

        descriptor
        (conj-ring entry descriptor [])

        :else nil))

(def ^:private unknown-chunk-type-prefix
  "Event type prefix of an iteration chunk whose phase has no dedicated wire event."
  "chunk.")

(defn- replay-window
  [entry cursor]
  (filterv #(> (long (get % "seq")) (long (or cursor 0))) (:events entry)))

(defn- unreadable-replay
  [e]
  (ex-info "Replay history is unavailable; reset the cursor" {:type ::replay-unavailable} e))

(defn- with-activity-fallbacks
  [event]
  (if (and (= "block.activity" (get event "type")) (map? (get event "activity")))
    (update event "activity" activity/stamp-fallbacks-if-valid)
    event))

(defn- read-activity-event
  [descriptor]
  (with-activity-fallbacks (event-store/read-event descriptor)))

(defn- read-replay!
  "Read stored events under the event lock. A damaged body fails only this read."
  [sid cursor]
  (try (mapv read-activity-event (replay-window (session-entry sid) cursor))
       (catch Exception e (throw (unreadable-replay e)))))

(def ^:dynamic *replay-page-count* 128)
(def ^:dynamic *replay-page-bytes* (* 2 1024 1024))

(defn- replay-cost ^long [descriptor]
  (let [size (frame-bytes descriptor)]
    (if (> size (long *replay-page-bytes*)) 0 size)))

(defn- page-of
  "Select a prefix using uncompressed frozen sizes. An oversized descriptor contributes only an elision."
  [descriptors]
  (loop [n 0 bytes 0]
    (if (or (= n (count descriptors)) (= n (long *replay-page-count*)))
      n
      (let [cost (replay-cost (nth descriptors n))]
        (if (> (+ bytes cost) (long *replay-page-bytes*)) n (recur (inc n) (+ bytes cost)))))))

(defn- load-page!
  [page]
  (try
    ;; Keep the selected prefix. Legacy stamps may use its unspent bytes, but must
    ;; not displace a stored frame or send an over-budget page.
    (loop [descriptors (seq page)
           spare (- (long *replay-page-bytes*) (long (reduce + 0 (map replay-cost page))))
           events (transient [])]
      (if-let [descriptor (first descriptors)]
        (if (> (frame-bytes descriptor) (long *replay-page-bytes*))
          (recur (next descriptors) spare
                 (conj! events (gateway-contract/elided-event descriptor "replay_unavailable")))
          (let [stored (event-store/read-event descriptor)
                stamped (with-activity-fallbacks stored)
                growth (if (= stored stamped) 0
                         (- (event-store/decoded-size stamped) (frame-bytes descriptor)))
                fits? (<= growth spare)]
            (recur (next descriptors) (if fits? (- spare growth) spare)
                   (conj! events (if fits? stamped stored)))))
        (persistent! events)))
    (catch Exception e
      (throw (unreadable-replay e)))))

(defn- replay-gap
  [sid through]
  (gateway-contract/elided-event
    (gateway-contract/stamp-session-event {} sid through (util/now-ms) "replay")
    "replay_unavailable"))

(defn- replay-plan
  [sid cursor]
  (let [entry (session-entry sid)
        through (:next-seq entry 0)
        gap? (not (<= (:evicted-through entry 0) cursor through))]
    {:descriptors (if gap? [] (replay-window entry cursor))
     :through through
     :cursor (if gap? through cursor)
     :gap? gap?
     :turn-id (get-in entry [:open-step :turn-id])}))

(defn read-replay-page!
  "Read one page from an atomically captured plan. If the ring changed, do not read retired bodies."
  [sid descriptors]
  (let [n (page-of descriptors)
        page (subvec descriptors 0 n)
        lock (event-store/lock-for sid)]
    (locking lock
      (let [entry (session-entry sid)
            current (:events entry)]
        (when-not (every? #(replay-ring/retains? current %) page)
          (throw (ex-info "Replay history is unavailable; reset the cursor"
                          {:type ::replay-unavailable})))
        {:events (load-page! page)
         :remaining (subvec descriptors n)}))))

(defn events-page
  "Read one page of stored events for a polling subscriber."
  [sid cursor]
  (let [lock (event-store/lock-for sid)]
    (locking lock
      (let [entry (session-entry sid)
            through (:next-seq entry 0)
            floor (:evicted-through entry 0)]
        (cond
          (> cursor through)
          {:events [(replay-gap sid through)] :cursor through}

          (< cursor floor)
          {:events [(replay-gap sid floor)] :cursor floor}

          (= cursor through)
          {:events [] :cursor through}

          :else
          (let [window (replay-window entry cursor)
                n (page-of window)
                page (subvec window 0 n)]
            (try {:events (load-page! page)
                  :cursor (if (< n (count window)) (get (peek page) "seq") through)}
                 (catch clojure.lang.ExceptionInfo e
                   (if (= ::replay-unavailable (:type (ex-data e)))
                     {:events [(replay-gap sid through)] :cursor through}
                     (throw e))))))))))

(defn- fan-out!
  "Deliver `event` to every local SSE sink for `sid`. Runs on the APPENDING
   (turn) thread, so sinks must be NON-BLOCKING — server.clj registers a
   bounded-queue enqueue (`sse-sink`), never a raw socket write. A sink that
   throws is dropped - one dead connection must never poison the appender or
   siblings."
  [sid event descriptor exact-size?]
  (let [size (frame-bytes descriptor)
        large? (and exact-size? (pos? size)
                    (> (+ size (count (str "id: " (get event "seq") "\nevent: "
                                           (get event "type") "\ndata: \n\n")))
                       (long gateway-contract/max-sse-frame-bytes)))
        stub (when large? (gateway-contract/elided-event event "frame_size"))]
    (doseq [[sub-id sink] (:subscribers (session-entry sid))]
      (try (sink (cond (nil? stub) event
                       (::attach-sse (meta sink)) {::live-reference stub}
                       (::bounded-sse (meta sink)) stub
                       :else event))
           (catch Throwable t
             (drop-subscriber! sid sub-id)
             (tel/log! :debug ["gateway: dropped dead subscriber" sub-id (ex-message t)]))))))

(defn read-event-reference
  "Load the live frame named by an attachment queue reference."
  [sid {n "seq"}]
  (when-let [descriptor (some #(when (= n (get % "seq")) %) (:events (session-entry sid)))]
    (read-activity-event descriptor)))

(defn- fresh-entry
  "A brand-new registry entry for `sid`, seeding `:next-seq` from the journal's
   high-water so a RESTARTED daemon keeps numbering ABOVE a client's stale
   monotonic replay cursor instead of resetting to 0 (which the client's
   `seq > cursor` filter would silently drop — dropping a whole reconnect turn,
   the orphan-reap terminal included). The ring cannot replay positions below
   that high-water, so a request below it resets."
  [sid]
  (let [high-water (journal/journal-high-water-seq sid)]
    {:next-seq high-water :evicted-through high-water}))

(defonce ^:private event-taps
  ;; key -> (fn [sid event]) run AFTER an event is stored, fanned out and
  ;; published. Side-channel observers (push notifications) attach here so
  ;; they see every locally-produced event without this ns depending on them.
  (atom {}))

(defn add-event-tap!
  "Register `f` (`[sid event]`, canonical string-keyed event) under `k`, replacing
   any previous tap with that key. A tap that throws is swallowed — an observer
   must never break the appender."
  [k f]
  (swap! event-taps assoc k f)
  k)

(defn remove-event-tap! [k] (swap! event-taps dissoc k) k)

(defn- run-event-taps!
  [sid event]
  (doseq [[k f] @event-taps]
    (try (f sid event)
         (catch Throwable t
           (tel/log!
             {:level :debug :id ::event-tap-failed :data {:tap k :error (ex-message t)}})))))

(defn- voice-receipt-scope
  [sid voice-id]
  {:extension-id 'com.blockether.vis.internal.gateway.voice
   :kind "admission"
   :session-soul-id sid
   :index-data {"voice_session_id" voice-id}})

(defn voice-receipts
  "Read bounded admission receipts from session history, without restoring native state."
  [sid voice-id]
  (if (and sid (parse-uuid (str voice-id)))
    (->> (persistance/db-list-extension-aggregates (lp/db-info)
                                                   (assoc (voice-receipt-scope sid voice-id)
                                                     :limit (:max-admissions
                                                              voice-contract/limits)))
         (map :content)
         (sort-by #(get % "utterance_id"))
         vec)
    []))

(defn- persist-voice-receipt!
  [sid payload]
  (let [receipt
        (select-keys payload
                     ["voice_session_id" "utterance_id" "idempotency_key" "text" "revision"
                      "turn_id" "status" "error"])

        voice-id
        (get receipt "voice_session_id")

        stored
        (persistance/db-put-extension-aggregate! (lp/db-info)
                                                 (assoc (voice-receipt-scope sid voice-id)
                                                   :aggregate-key [voice-id
                                                                   (get receipt "utterance_id")]
                                                   :content receipt))]

    (when-not stored
      (throw (ex-info "The voice admission receipt could not be stored"
                      {:type ::voice-receipt-unavailable})))))

(defn append-event!
  "Append one event for `sid`, fan it out to LOCAL subscribers, and publish
   it on the cross-process bus so watchers in OTHER processes stream it too.

   The event is normalized to THE canonical wire shape (`wire/canonical`:
   snake_case STRING keys) BEFORE it is stored/fanned/published, so every
   consumer — in-process sink, replay ring, `/poll`, SSE, journal tail —
   reads the IDENTICAL string-keyed map.

   Assigns the next monotonic seq atomically. `:store? false` events are
   normally fanned out live but kept out of the replay ring. Two are deliberate
   exceptions. The ring materializes the latest `block.activity` snapshot per running
   form and the latest `turn.progress` ticker per session, each replacing the previous
   one. SSE reconnect and `/poll` then recover canonical current state without
   retaining the transient stream.
   A subscriber sink that throws is dropped - one dead SSE connection must never
   poison the appender or sibling subscribers.

   `:mirror? false` keeps a transient event out of the cross-process journal too.
   Use it only for an event that no other process can apply. `:when-current?`
   checks under the event lock whether a frame is still current. With
   `:require-journal?`, return the event only after the journal confirms its write."
  ([sid type payload] (append-event! sid type payload {:store? true}))
  ([sid type payload {:keys [store? mirror? when-current? require-journal?] :or {mirror? true}}]
   ;; Serialize cursor assignment, disk publication, and local delivery. Disk I/O
   ;; never occurs in a retryable registry update. Shared journals keep their own seq.
   (let [canonical-payload
         (let [payload (wire/canonical payload)
                merged (merge payload (wire/canonical (turn-metadata sid (get payload "turn_id"))))]
            (if (= "turn.started" type) (attach/valid-start-payload merged) merged))

         lock
         (event-store/lock-for sid)

         [event receipt]
         (locking lock
           (when (or (nil? when-current?) (when-current?))
             (let [before
                   (or (session-entry sid) (fresh-entry sid))

                   n
                   (journal/next-seq! sid (:next-seq before 0))

                   event
                   (with-activity-fallbacks
                     (gateway-contract/stamp-session-event
                       (cond-> canonical-payload
                         (and (:open-step before)
                              (attach/stream-type? type)
                              (nil? (get canonical-payload "iteration"))
                              (= (get canonical-payload "turn_id") (get-in before [:open-step :turn-id])))
                         (assoc "iteration" (get-in before [:open-step :iteration] 1)))
                                                           (str sid)
                                                           n
                                                           (util/now-ms)
                                                           (wire/->wire type)))

                   descriptor
                   (do (when (and store? (= type "voice.admission"))
                       (persist-voice-receipt! sid canonical-payload))
                     (replay-descriptor store? event))

                   [replay retired]
                   (retain-event before descriptor)

                   open-step
                   (attach/compact attach/limits (:open-step before) event)]

               (update-session! sid
                                (fn [entry]
                                  (-> (assoc (or entry before) :next-seq
                                             n :last-active
                                             (util/now-ms))
                                      (cond->
                                        (and (= type "turn.started")
                                             (get-in entry [:turns (:turn_id payload)]))
                                        (assoc-in [:turns (:turn_id payload) :event_start_seq] n))
                                      (assoc :open-step open-step)
                                      (cond-> (= "session.deleted" type) (assoc :deleted? true))
                                      (merge replay))))
               (run! event-store/delete-event! retired)
               (fan-out! sid event descriptor (or store? (materialized-transient? event)))
               [event (when (or mirror? store?)
                        (journal/publish! sid event {:store? store?
                                                     :truncate? (= type "turn.started")
                                                     :defer-receipt? true}))])))]

     ;; Wait for the journal and notify observers outside the replay lock.
     (when event
       (let [confirmed? (and store? (some? receipt) (journal/await-write! receipt))]
         (when (and store? (some? receipt) (not confirmed?))
           (tel/log! :warn ["gateway: local event has no confirmed journal write" (str sid) (get event "seq")]))
         (run-event-taps! sid event)
         (when (or (not require-journal?) confirmed?) event))))))

(defn- publish-turn-attachment-update!
  "Tell subscribers to read the new metadata, also when the turn already ended."
  [{:keys [session-id turn-id attachment-id]} change]
  (try (append-event! (str session-id)
                      gateway-contract/turn-attachment-updated-event
                      {:turn-id (str turn-id) :attachment-id (str attachment-id) :change (name change)})
       (catch Exception e
         (tel/log! {:level :warn :id ::turn-attachment-update-failed :error e}))))

(defonce attachment-update-listener
  (persistance/set-turn-attachment-update-listener! #'publish-turn-attachment-update!))

(defn ingest-mirrored-event!
  "Deliver a FOREIGN gateway event (produced in another process, arriving via
   the cross-process bus, already in the canonical string-keyed wire shape)
   into THIS process's registry so a TUI watcher streams a
   turn running elsewhere in real time.

   The foreign event is RE-SEQUENCED onto this process's OWN monotonic `\"seq\"`,
   never the producer's. Each process runs an independent seq counter, but the
   SSE wire treats `\"seq\"` as a single strictly-increasing per-connection cursor;
   adopting the producer's raw counter would let a watcher whose local seq is
   already past that value (e.g. it ran an earlier turn on this session) silently
   drop the entire foreign turn. Re-sequencing keeps THIS process's stream
   monotonic for its own subscribers regardless of the producer's counter — and
   is safe because only the producer persists the turn; the mirror is live-only.

   Stored in the ring when `store?`; `:current-turn` mirrored so the session
   list lights up while the turn runs elsewhere. A running TURN ROW is
   materialized in `:turns`/`:turn-order` on `turn.started` (and marked terminal
   on `turn.completed`/`turn.failed`) so `list-turns` frames the mirrored turn
   exactly like a locally-started one — user bubble, running chip, correct live
   placement — instead of leaking bare deltas under the previous answer.

   Ignores sessions this process has never touched (no local registry entry), so
   no state accrues for conversations nobody here is watching."
  [sid store? event]
  (let [lock (event-store/lock-for sid)
        type (get event "type")
        deleted? (= type "session.deleted")
        frame (if (= type "turn.started")
                (let [envelope (select-keys event ["schema" "type" "session_id" "ts" "seq"])]
                  (merge envelope (attach/valid-start-payload (apply dissoc event (keys envelope)))))
                event)]
    (locking lock
      (when deleted?
        (locking delete-fence-lock (swap! delete-fences assoc :version (Object.))))
      (when-let [before (session-entry sid)]
        (let [tid (get event "turn_id")
              n (journal/next-seq! sid (:next-seq before 0))
              ev (with-activity-fallbacks (assoc frame "seq" n))
              terminal? (contains? #{"turn.completed" "turn.failed" "turn.cancelled"} type)
              descriptor (replay-descriptor store? ev)
              [replay retired] (retain-event (cond-> before (= type "turn.started") (assoc :current-turn tid))
                                             descriptor)
              open-step (attach/compact attach/limits (:open-step before) ev)]

          (update-session!
            sid
            (fn [entry]
              (-> (cond-> (assoc entry
                            :next-seq n
                            :last-active (util/now-ms))
                    (= type "turn.started")
                    (-> (assoc :current-turn tid)
                        (assoc-in [:turns tid]
                                  {:turn_id tid
                                   :session_id (str sid)
                                   :status "running"
                                   ::mirrored? true
                                   :request (get event "request")
                                   :request_kind (get event "request_kind")
                                   :council (some-> (get event "council") (update-keys keyword))
                                   :event_start_seq n
                                   :started_at (or (get event "started_at") (util/now-ms))})
                        (update :turn-order
                                (fn [order]
                                  (if (some #{tid} order) order ((fnil conj []) order tid))))))
                  (assoc :open-step open-step)
                  (cond-> (= "session.deleted" type) (assoc :deleted? true))
                  (merge replay))))
          (when (and terminal? tid)
            (archive-terminal-turn! sid
                                    tid
                                    (assoc (into {}
                                                 (map (fn [[k v]]
                                                        [(keyword k) v]))
                                                 (dissoc event "type" "seq" "turn_id"))
                                      :status (or (get event "status")
                                                  (case type
                                                    "turn.failed"
                                                    "failed"

                                                    "turn.cancelled"
                                                    "cancelled"

                                                    "completed")))))
          (run! event-store/delete-event! retired)
          (fan-out! sid ev descriptor (or store? (materialized-transient? ev)))))
      (when deleted? (drop-session-entry! sid)))
    (when deleted? (journal/sync-watching! sid #(client-watched? sid))))
  nil)

(defn- ensure-session-entry!
  "Make sure `sid` HAS a registry entry, so a mirror path that no-ops on an
   unknown session (`ingest-mirrored-event!`) can deliver into it."
  [sid]
  (let [fresh (or (session-entry sid) (fresh-entry sid))]
    (update-session! sid #(or % fresh))))

(defn- resumable-parked-rows
  "The parked gateway turn rows in `db` that a start can still resume."
  [db]
  (try (filterv #(and (= "parked" (:kind %)) (resumable-row? %))
         (:turns (persistance/db-list-pending-turns db)))
       (catch Throwable t (tel/log! :warn ["gateway: parked turns unreadable" (ex-message t)]) [])))

(defn- session-parked-turn-ids
  [db sid]
  (try (into #{}
             (comp (filter (fn [row]
                             (or (get-in row [:payload :publisher-parked?])
                                 (and (not (journal/stamp-alive? (select-keys row [:owner_pid :owner_started_at])))
                                      (resumable-row? row)))))
                   (map (comp str :turn-id)))
             (persistance/db-list-session-parked-turns db sid (constantly true)))
       (catch Exception e
         (tel/log! :warn ["gateway: parked turns unreadable" (ex-message e)])
         #{})))

(defn- resumable-session-park?
  [db sid]
  (when-let [parked (not-empty (session-parked-turn-ids db sid))]
    (let [live (journal/live-turn-id sid)]
      (or (nil? live) (contains? parked live)))))

(defn- clear-parked-mirror!
  [sid]
  (let [entry (session-entry sid)
        tid (:current-turn entry)
        turn (get-in entry [:turns tid])]
    (when (and (::mirrored? turn) (contains? (session-parked-turn-ids (lp/db-info) sid) tid))
      (let [lock (event-store/lock-for sid)]
        (locking lock
          (update-existing-session! sid
            #(if (and (= tid (:current-turn %))
                      (identical? turn (get-in % [:turns tid])))
               (-> % (assoc :current-turn nil) (dissoc :open-step)) %)))))))

(defn- hydrate-foreign-turn!
  "Hydrate a sibling turn once. A second attach waits for the same hydration."
  [sid]
  (let [own (promise)
        lock (event-store/lock-for sid)
        completion (locking lock
                     (when-let [entry (session-entry sid)]
                       (or (:hydrating entry)
                           (when (and (nil? (:current-turn entry)) (nil? (:open-step entry)))
                             (swap! registry assoc-in [(sid-key sid) :hydrating] own)
                             own))))]
    (when completion
      (if (identical? own completion)
        (try (when-not (resumable-session-park? (lp/db-info) sid)
               (journal/hydrate! sid #(some? (:current-turn (session-entry sid)))))
             (finally
               (update-existing-session! sid #(if (identical? (:hydrating %) own) (dissoc % :hydrating) %))
               (deliver own true)))
        @completion))))

(defn- subscribe-captured!
  "Capture and enqueue the first frame before the live sink, under the event lock.
   A closed lease or a deleted session cannot install a sink."
  [sid sub-id sink current? capture enqueue!]
  (let [lock (event-store/lock-for sid)]
    (when (locking lock
            (when (current?) (ensure-session-entry! sid) true))
      (hydrate-foreign-turn! sid)
      (when-let [[value held]
                 (locking lock
                   (when (current?)
                     (ensure-session-entry! sid)
                     (let [entry (session-entry sid)
                           value (capture)
                           held (when (client-subscriber? sub-id) (:held-notices entry))]
                       (when (and (current?) (enqueue! value))
                         (update-session! sid
                                          #(cond-> (assoc-in % [:subscribers sub-id] sink)
                                             held (dissoc :held-notices)))
                         [value held]))))]
        (when (client-subscriber? sub-id)
          (swap! team-watch-epoch inc)
          (journal/sync-watching! sid #(client-watched? sid))
          (team-subscribed! sid))
        (doseq [notice held]
          (append-event! sid "notification" notice {:store? false}))
        value))))

(defn subscribe!
  "Register an in-process sink and read its stored replay under the event lock."
  [sid sub-id sink cursor]
  (subscribe-captured! sid sub-id sink (constantly true)
                       #(read-replay! sid cursor) (constantly true)))

(defn subscribe-live!
  "Register an in-process sink without replay."
  [sid sub-id sink]
  (subscribe-captured! sid sub-id sink (constantly true) (constantly nil) (constantly true))
  nil)

(defn subscribe-replay!
  "Capture the raw replay plan and register the live sink under the event lock."
  [sid sub-id sink cursor current?]
  (subscribe-captured! sid sub-id sink current? #(replay-plan sid cursor) (constantly true)))

(declare session-exists?)

(defn attachment-registered?
  "Check that an attachment retry still has a sink and a persisted session."
  [sid sub-id current?]
  (loop []
    (let [{:keys [version]} @delete-fences]
      (when (and (current?) (not (deleted-in-memory? sid (session-entry sid))) (session-exists? sid))
        (let [lock (event-store/lock-for sid)
              result (locking lock
                       (locking delete-fence-lock
                         (let [entry (session-entry sid)]
                           (cond (or (not (current?)) (deleted-in-memory? sid entry)) nil
                                 (not (identical? version (:version @delete-fences))) ::retry
                                 :else (contains? (:subscribers entry) sub-id)))))]
          (if (= result ::retry) (recur) result))))))

(defn- prepare-attach!
  [sid current? lock]
  (loop []
    (let [{:keys [version]} @delete-fences]
      (when (and (current?) (not (deleted-in-memory? sid (session-entry sid))) (session-exists? sid))
        (let [fresh (when-not (session-entry sid) (fresh-entry sid))
              ready? (and (current?) (session-exists? sid))
              result (when ready?
                       (locking lock
                         (locking delete-fence-lock
                           (let [entry (session-entry sid)]
                             (cond (or (not (current?)) (deleted-in-memory? sid entry)) nil
                                   (not (identical? version (:version @delete-fences))) ::retry
                                   :else (let [life (or (:attach-life entry) (Object.))]
                                           (swap! registry update (sid-key sid) #(assoc (or % fresh) :attach-life life))
                                           [life version]))))))]
          (if (= result ::retry) (recur) result))))))

(defn subscribe-attach!
  "Queue the immutable capture and install the sink under the session event lock."
  [sid sub-id sink current? enqueue! epoch request]
  (let [lock (event-store/lock-for sid)
        request (if (= epoch (get request "epoch")) (assoc request "epoch" epoch) (dissoc request "epoch"))]
    (loop []
      (when-let [[life version] (prepare-attach! sid current? lock)]
        (hydrate-foreign-turn! sid)
        (clear-parked-mirror! sid)
        (let [result (locking lock
                       (locking delete-fence-lock
                         (let [entry (session-entry sid)]
                           (cond
                             (or (not (current?)) (deleted-in-memory? sid entry)) nil
                             (not (identical? version (:version @delete-fences))) ::retry
                             (identical? life (:attach-life entry))
                             (let [capture {:sid sid :request request :epoch epoch
                                            :head (:next-seq entry 0) :floor (:evicted-through entry 0)
                                            :step (:open-step entry)}
                                   held (:held-notices entry)]
                               (when (enqueue! capture)
                                 (swap! registry update (sid-key sid)
                                        #(-> % (assoc-in [:subscribers sub-id] sink) (dissoc :held-notices)))
                                 [held]))))))]
          (if (= result ::retry) (recur)
            (when result
              (swap! team-watch-epoch inc)
              (journal/sync-watching! sid #(client-watched? sid))
              (team-subscribed! sid)
              (doseq [notice (first result)] (append-event! sid "notification" notice {:store? false}))
              true)))))))

(defn read-attach-range
  "Read and project the stored range. Nil means the client must reset."
  [sid after head project]
  (let [descriptors (let [entry (session-entry sid)]
                      (when (and entry (<= (:evicted-through entry 0) after))
                        (into [] (filter (fn [descriptor]
                                          (and (< (long after) (long (get descriptor "seq")))
                                               (<= (long (get descriptor "seq")) (long head))
                                               (not (attach/stream-frame? descriptor)))))
                              (:events entry))))]
    (when (some? descriptors)
      (loop [xs (seq descriptors) events [] bytes 0]
        (if-let [descriptor (first xs)]
          (when (< (count events) (long (:max-missed-events attach/limits)))
            (let [event (project (read-activity-event descriptor))
                  size (+ bytes (attach/json-bytes event))]
              (when (<= size (long (:max-missed-bytes attach/limits)))
                (recur (next xs) (conj events event) size))))
          events)))))

(defn attach-frame
  "Build a snapshot from the captured open step and the stored range."
  [{:keys [request epoch head floor step]} stored]
  (let [now (util/now-ms)
        given {"server_time_ms" now "epoch" epoch "head" head "floor" floor
               "state" (attach/open-turn step) "stored" stored}]
    (assoc (attach/attached-frame given request) "server_time_ms" now)))

(defn unsubscribe! [sid sub-id] (drop-subscriber! sid sub-id) nil)

;; Fleet watch (§ the session list's delta feed)

(def ^:private FLEET_POLL_MS
  "Tick of the fleet watcher: how fast a status change ANYWHERE on this machine
   reaches a list that is watching. One tick is two tiny directory listings
   (`journal/live-turns`, `journal/waiting-requests`), both already cached for 200 ms —
   far cheaper than the windowed list read a client used to repeat every 10 s to
   learn the same fact, and it runs only while a stream is open."
  1000)

(defonce ^:private fleet-sinks
  ;; sub-id -> (fn [event]). Same NON-BLOCKING contract as `fan-out!`:
  ;; server.clj registers a bounded-queue enqueue, never a socket write.
  (atom {}))

(defonce ^:private fleet-seq
  ;; Monotonic sequence in the fleet payload, not an SSE resume ID.
  (atom 0))

(defonce ^:private fleet-watcher (atom nil))

(defn fleet-snapshot
  "What the fleet is DOING right now: `{sid {\"is_live\" … \"is_awaiting_input\" …
   \"awaiting_input_count\" … \"current_turn_id\" …}}`, holding only sessions that
   are running or parked on a human — its size is the busy fleet, never the store.

   Read from the cross-process markers (`journal/live-turns`, `journal/waiting-requests`),
   never from this registry: a sibling process's turn is mirrored here only once
   somebody SUBSCRIBES to that session, so a registry answer would light up
   exactly the sessions the asking client already watched."
  []
  (let [live
        (journal/live-turns)

        waiting
        (journal/waiting-requests)]

    (reduce (fn [acc sid]
              ;; The COUNT beside the flag: a session parked on two requests is
              ;; down to one the moment the operator answers one of them, and a
              ;; list that reads `true` both times cannot show that anything moved.
              (let [pending (count (get waiting sid))]
                (assoc acc
                  sid {"is_live" (contains? live sid)
                       "is_awaiting_input" (pos? pending)
                       "awaiting_input_count" pending
                       "current_turn_id" (get live sid)})))
            {}
            (into (set (keys live)) (keys waiting)))))

(defn fleet-status-frames
  "PURE diff of two [[fleet-snapshot]]s: one `session.status` frame per session
   whose fleet-visible state changed. A session that left both indexes gets the
   idle frame — that transition is exactly what a list needs to stop painting a
   spinner, and it is the one a snapshot cannot carry by absence.

   Carries no `seq`/`ts`: `publish-fleet!` stamps those, so this stays a function
   of its arguments and a test can state the contract without a clock."
  [before after]
  (let [idle
        {"is_live" false "is_awaiting_input" false "awaiting_input_count" 0 "current_turn_id" nil}]
    (into []
          (keep (fn [sid]
                  (let [was (get before sid idle)
                        now (get after sid idle)]

                    (when (not= was now)
                      (assoc now
                        "schema" 1
                        "type" "session.status"
                        "session_id" sid)))))
          (into (set (keys before)) (keys after)))))

(defn- publish-fleet!
  "Stamp each frame with the stream's monotonic id and the server clock, then
   offer it to every open fleet sink. A sink that throws is dropped — one dead
   socket must never kill the watcher for every other client."
  [frames]
  (doseq [frame frames]
    (let [stamped (assoc frame
                    "seq" (swap! fleet-seq inc)
                    "ts" (util/now-ms))]
      (doseq [[sub-id sink] @fleet-sinks]
        (try (sink stamped)
             (catch Throwable err
               (swap! fleet-sinks dissoc sub-id)
               (tel/log! :debug
                         ["gateway: dropped dead fleet subscriber" sub-id (ex-message err)])))))))

(defn publish-fleet-event!
  "Offer one event that belongs to no session, such as a frame of a global app,
   to every fleet stream. The payload takes the canonical wire shape. The stream
   keeps no replay, so a client reads the list again after a gap."
  [type payload]
  (publish-fleet! [(assoc (wire/canonical payload)
                     "schema" 1
                     "type" (wire/->wire type))]))

(defn- publish-settings-changed!
  "Tell every client that a setting changed, so an open settings view reads it again."
  [{:keys [scope target-id id]}]
  (publish-fleet-event! "settings.changed"
                        (cond-> {:target (cond-> {:scope (name (or scope "global"))}
                                           target-id
                                           (assoc :target-id (str target-id)))}
                          id
                          (assoc :id (str id)))))

(defonce scoped-settings-listener (scoped/add-listener! publish-settings-changed!))

(defonce toggle-settings-listener
  ;; A persisted toggle write outside the scoped writer, such as a model command.
  (toggles/add-listener! (fn [{:keys [id persist?]}]
                           (when (and (not (false? persist?)) (:persist? (toggles/toggle-spec id)))
                             (publish-settings-changed! {:id id})))))

(defn- fleet-title-tap
  "Forward a session's OWN rename to fleet watchers. `broadcast-title-event!` also
   copies that event into every other session (the copy carries
   `titled_session_id`), so forwarding only the original keeps ONE frame per
   rename instead of one per session in the store.

   Honest limit: this is a tap on LOCALLY appended events, so a rename in a
   sibling process reaches a watcher on its next cold read, not as a frame."
  [sid event]
  (when (and (= "session.title_updated" (get event "type")) (nil? (get event "titled_session_id")))
    (publish-fleet! [{"schema" 1
                      "type" "session.title_updated"
                      "session_id" (str sid)
                      "title" (str (get event "title"))}])))

(defn- spawn-fleet-watch-thread!
  "Create, mark daemon and START the single fleet watcher. While no stream is
   open it does NO directory work and holds no baseline. The first tick announces
   the busy fleet too: a run that started after a client's cold read must not be
   swallowed as the initial baseline."
  []
  (let [t (Thread. ^Runnable
                   (fn []
                     (loop [before nil]
                       (let [next-snapshot
                             (try (if (empty? @fleet-sinks)
                                    nil
                                    (let [after (fleet-snapshot)]
                                      (publish-fleet! (fleet-status-frames (or before {}) after))
                                      after))
                                  (catch Throwable err
                                    (tel/log! :debug
                                              ["gateway: fleet watch tick failed" (ex-message err)])
                                    before))]
                         (when-not (Thread/interrupted)
                           (try (Thread/sleep (long FLEET_POLL_MS))
                                (catch InterruptedException _ (.interrupt (Thread/currentThread))))
                           (recur next-snapshot)))))
                   "vis-gateway-fleet-watch")]
    (.setDaemon t true)
    (.start t)
    t))

(defn- ensure-fleet-watch!
  "Start the watcher — or RESURRECT it. The loop exits on interrupt, and an atom
   still holding that corpse would leave every later subscriber attached to a
   connected, heartbeating socket that can never produce a frame: worse than no
   stream at all, because the client stops asking. `::starting` gates a
   concurrent spawn and must never outlive this block."
  []
  (let [cur @fleet-watcher]
    (when (and (not= ::starting cur)
               (or (nil? cur) (not (.isAlive ^Thread cur)))
               (compare-and-set! fleet-watcher cur ::starting))
      (try (reset! fleet-watcher (spawn-fleet-watch-thread!))
           (catch Throwable err
             (compare-and-set! fleet-watcher ::starting nil)
             (tel/log! :debug ["gateway: fleet watch start failed" (ex-message err)])))))
  nil)

(defn subscribe-fleet!
  "Attach `sink` to the FLEET stream: every session's status transitions, not one
   session's events. The sink must be NON-BLOCKING for the same reason
   [[subscribe!]]'s must be.

   There is NO replay and no cursor. The stream is a delta feed layered on a cold
   `/v1/sessions` read: a client resyncs by re-reading the window — one windowed
   read, not a rewind — so a missed frame heals itself and a reconnect costs
   nothing to arrange."
  [sub-id sink]
  (swap! fleet-sinks assoc sub-id sink)
  (add-event-tap! ::fleet fleet-title-tap)
  (ensure-fleet-watch!)
  nil)

(defn unsubscribe-fleet!
  "Drop one fleet stream. The watcher stays parked — without sinks it scans
   nothing — and the last subscriber out removes the title tap."
  [sub-id]
  (when (empty? (swap! fleet-sinks dissoc sub-id)) (remove-event-tap! ::fleet))
  nil)

(defn current-seq
  "Highest event `:seq` assigned for `sid` so far. Subscribing with this
   as the cursor yields a live-only stream (empty replay)."
  [sid]
  (:next-seq (session-entry sid) 0))

(defn current-turn-id
  "Turn id this process is running for `sid` right now, or nil when the session
   is idle. The registry's `:current-turn` mirror: set on `turn.started`, cleared
   by that turn's terminal event, and maintained for FOREIGN turns too (a sibling
   process's turn is hydrated into this registry on subscribe).

   This is the one fact a reconnecting client needs and cannot infer from its own
   stream: whether the turn it is still painting is the turn the daemon is still
   running. The raw stream includes it in its first frame."
  [sid]
  (:current-turn (session-entry sid)))

(defn task-events-since
  "Read a bounded page of Task ends. Return nil when the caller needs a new Task snapshot."
  [sid cursor]
  (let [lock (event-store/lock-for sid)]
    (locking lock
      (let [entry (session-entry sid)
            current (:next-seq entry 0)
            floor (:evicted-through entry 0)]
        (cond
          (and (<= 0 cursor) (< cursor floor))
          (when-let [ends (:recovered-task-ends entry)]
            (let [page (into [] (comp (take *replay-page-count*) (map val)) (subseq ends > cursor))]
              (when (seq page) {:cursor (get (peek page) "seq") :events page})))

          (and (= cursor current) (<= floor cursor))
          {:events [] :cursor current}

          (<= floor cursor current)
          (let [ends (filterv #(and (= "task.ended" (get % "type"))
                                    (> (long (get % "seq")) cursor))
                              (:events entry))
                n (page-of ends)
                page (subvec ends 0 n)]
            (try {:cursor (if (< n (count ends)) (get (peek page) "seq") current)
                  :events (load-page! page)}
                 (catch clojure.lang.ExceptionInfo e
                   (if (= ::replay-unavailable (:type (ex-data e))) nil (throw e))))))))))

(defn running-turn-count
  "Number of live turns currently owned by this gateway process. Used by the
   daemon lifecycle gate: the server may only self-stop when this is zero AND
   the client refcount is zero."
  []
  (->> (vals @registry)
       (keep (fn [entry]
               (let [tid (:current-turn entry)]
                 (when (and tid (not (get-in entry [:turns tid ::parked?]))) tid))))
       count))

(declare stall-exempt-phases)

(defn- turn-working?
  "True while the worker of the current turn `tid` of `sid` runs a block or a
   tool: a phase of [[stall-exempt-phases]], in which minutes can pass with no
   event. A turn whose worker ended, or whose session waits for a person, is not
   working: with no client left, nothing moves it."
  [sid entry tid]
  (let [{:keys [stall worker]} (get-in entry [:turns tid ::run])]
    (boolean (and stall
                  (not (future-done? worker))
                  (contains? stall-exempt-phases (:phase @stall))
                  (not (journal/session-waiting? sid))
                  (zero? (long (journal/raised-waiting-count sid)))))))

(defn running-turn-progress
  "How many turns this gateway still counts as running, how far their event
   rings have advanced, and how many of them are `:working` ([[turn-working?]]).
   A turn that streams moves `:seq` every few hundred milliseconds. A turn inside
   a block or a tool can append no event for minutes, and `:working` counts it.
   A GHOST turn - one whose worker died, was killed mid-launch, or is parked on
   human input nobody will ever answer - keeps `:current-turn` set forever while
   `:seq` stands still and `:working` stays 0. The daemon lifecycle gate reads
   exactly that difference, because `running-turn-count` alone cannot tell the
   two apart."
  []
  (reduce-kv (fn [acc sid entry]
               (if-let [tid (:current-turn entry)]
                 (cond-> (-> acc
                             (update :turns inc)
                             (update :seq + (long (:next-seq entry 0))))
                   (turn-working? sid entry tid)
                   (update :working inc))
                 acc))
             {:turns 0 :seq 0 :working 0}
             @registry))

(defn session-busy?
  "True when `sid` still has work the daemon owns: a live `:current-turn`, or a
   turn parked in the queue. THE guard for view-close teardown — a session is
   shared, so \"my last view closed\" never proves \"nobody is working here\":
   another channel (companion app, web, a second TUI) may be attached to and
   streaming that very turn."
  [sid]
  (let [entry (session-entry sid)]
    (boolean (or (:current-turn entry)
                 (some (fn [turn]
                         (contains? #{"running" "queued"}
                                    (some-> (:status turn)
                                            name)))
                       (vals (:turns entry)))))))

;; Per-session model preference

(defn- model-wire-label
  "Provider/model/reason as the plain string every client reads, or nil when absent."
  [v]
  (cond (nil? v) nil
        (keyword? v) (name v)
        :else (not-empty (str v))))

(defn set-session-model!
  "Set (or clear, with blank model) the per-session PROVIDER + MODEL preference
   used by the next submitted turn. This is composer state, not a command for the
   active request: submission snapshots the pair, so a later selector change
   neither cancels a running turn nor rewrites work already queued. Channel-agnostic:
   web + TUI + embedded callers all set it here, persisted in the DB and shared
   across channels.

   A changed manual preference also receives a small durable audit sidecar for
   the `usage` section of `read_session()`; the live `session.model_updated`
   event remains non-replayable so old cursor events cannot overwrite a newer preference."
  [sid provider model]
  ;; `fresh-entry`, never a bare zero: an entry seeded at 0 restarts the seq
  ;; counter below a live client's cursor and silently kills its stream.
  (update-session! sid #(assoc (or % (fresh-entry sid)) :last-active (util/now-ms)))
  (let [db
        (lp/db-info)

        before
        (smodel/model-of db sid)

        result
        (smodel/set-model! db sid provider model)]

    (smodel/record-switch! db sid before result :gateway)
    ;; A human pick locks routing. A new model pushes the team row through its model event, so
    ;; only a pick of the same model pushes here.
    (when (= before result) (team-changed! sid true))
    result))

(defn- broadcast-model-event!
  "Turn one pick change into a live `session.model_updated` frame.

   Registered on the session-model STORE, not called from the writer above, so every
   writer broadcasts through one path — the web picker, the TUI, an embedded caller,
   and the engine's own auth rescue, which repoints a session off a dead credential
   without ever touching this facade (loop.clj `reseat-pick-after-auth-rescue!`).
   Without it a change made in one surface stayed invisible in the others until they
   happened to re-read - the \"I switched the model and nothing moved\" desync.

   Live-only: the pref is persisted, so a cursor replay must not re-apply an old pick
   over a newer one. `reason` is present only for a NON-manual move, so a surface can
   say why the chip changed under the user's hands."
  [sid {:keys [provider model reason]}]
  (append-event! sid
                 "session.model_updated"
                 (cond-> {:provider (model-wire-label provider) :model (model-wire-label model)}
                   (some? reason)
                   (assoc :reason (model-wire-label reason)))
                 {:store? false}))

(defonce model-listener
  ;; Registered ONCE at namespace load, mirroring `title-listener` below.
  (smodel/add-model-listener! #'broadcast-model-event!))

(defonce goal-listener
  (goals/add-listener! (fn [sid goal]
                         (append-event! sid "session.goal_updated" {:goal goal} {:store? false}))))

(defn session-model
  "The session's persisted model preference as `{:provider :model}`
   (DB-backed shared store), or nil for the router default."
  [sid]
  (smodel/model-of (lp/db-info) sid))

(defn session-model-cached
  "Cached variant of `session-model` for hot render paths. Still part of the
  gateway facade: callers do not reach into the session-model store directly."
  [sid]
  (smodel/model-of-cached (lp/db-info) sid))

(defn- session-state-id
  "Latest persisted state id for soul `sid`, or nil."
  [db sid]
  (persistance/db-latest-session-state-id db (str sid)))

(defn- live-env
  "The session's LIVE env, or nil. A cache lookup only: hot render paths must not
   build or resume an environment for an idle session."
  [sid]
  (if *session-list-validation*
    (:environment (get (:envs *session-list-validation*) (loop-env/cache-key sid)))
    (try (lp/live-env-for sid) (catch Throwable _ nil))))

(defn- resolve-state-id
  "Latest session_state id for soul `sid`, falling back to the id stamped on the
   LIVE env for a freshly-created session whose row the DB re-query can't see
   yet (the create-environment race loop.clj guards the same way). nil when the
   session is unknown."
  [db sid]
  (or (session-state-id db sid) (:session/state-id (live-env sid))))

(defn- resolve-workspace
  "Workspace record pinned to soul `sid`: latest session_state -> workspace,
   falling back to the LIVE env's pinned workspace (which create-environment
   always mints) when the session_state re-query hasn't settled. nil when the
   session is unknown. This is why adding a filesystem root works even before
   the session's first turn."
  [db sid]
  (or (some->> (session-state-id db sid)
               (workspace/for-session db))
      (some->> (:workspace/id (live-env sid))
               (persistance/db-workspace-get db))))

(defn- session-project-root
  "The PROJECT a session belongs to: the `root` of its workspace. The same key
   clients group the list by, so a `root=` window is exactly one project's
   column of the navigator."
  [db id]
  (try (:root (resolve-workspace db id)) (catch Throwable _ (skip-session-list-cache!) nil)))

(defn- group-project-root
  "Folder of the project that owns session group `group-id`, or nil."
  [group-id]
  (try (some->> (some-> group-id
                        lp/get-session-group
                        :project-id)
                (persistance/db-get-project (lp/db-info))
                :workspace-root
                not-empty)
       (catch Throwable _ (skip-session-list-cache!) nil)))

(defn- session-project-roots
  "The project root of each session by string id, read in one batch: the value that
   `session-project-root` reads with two queries for one session. A session that is
   missing here, such as a new one with only a live env, keeps the single read."
  [db]
  (or (try (persistance/db-session-workspace-roots db)
           (catch Throwable _ (skip-session-list-cache!) nil))
      {}))

(defn- listed-project-root
  "Folder of the project that lists session `id`. A session in a group is in the
   project of that group, also when it works in another folder. `group-root` gives
   the project folder of a group id. `roots` is a `session-project-roots` map."
  ([db id group-id group-root] (listed-project-root db id group-id group-root nil))
  ([db id group-id group-root roots]
   (or (when (seq (str group-id)) (group-root group-id))
       (get roots (str id))
       (session-project-root db id))))

(defn- publish-session-created!
  "Tell fleet watchers that the wire `session` now exists, then return it.

   The frame names the project root, the project and the group of the session. A
   client then reads only the list that now holds the new or forked row, not every
   project it shows. A frame without them asks for a full read."
  [db session]
  (when-let [sid (some-> session
                         (get "id")
                         str
                         not-empty)]
    (let [{:keys [project-id group-id]}
          (when db (try (persistance/db-get-session db sid) (catch Throwable _ nil)))
          root (when db (listed-project-root db sid group-id group-project-root))]

      (publish-fleet! [(cond-> {"schema" 1 "type" "session.created" "session_id" sid}
                         root
                         (assoc "root" (str root))

                         project-id
                         (assoc "project_id" (str project-id))

                         group-id
                         (assoc "group_id" (str group-id)))])))
  session)

(defn session-default-model
  "The default `{:provider :model}` that the turns of soul `sid` use when the
   session pins no model, or nil when its workspace is unknown.

   A gitignored project overlay (`<project>/.vis/config.yml`) can set its own
   default pair, and the session's router follows it. So this reads the config
   under the session's workspace root, as `loop.router/get-router` does. An
   unbound read, such as `GET /v1/router`, gives only the GLOBAL default
   (issue #311).

   The router fleet is the bound config's providers first, then the shared
   picker fleet. Read that shared fleet OUTSIDE the binding: its cache is global,
   and a project fleet must never fill it."
  [sid]
  (try (when-let [root (some-> (lp/db-info)
                               (resolve-workspace sid)
                               :root)]
         (let [shared-fleet (providers/picker-fleet)
               {:keys [provider-id model]}
               (binding [workspace/*workspace-root* root]
                 (let [cfg (or (config/load-config false) {})
                       configured (vec (:providers cfg))
                       ids (into #{} (map :id) configured)]

                   (providers/resolve-default-selection
                     cfg
                     (into configured (remove #(contains? ids (:id %))) shared-fleet))))]

           (when provider-id {:provider (name provider-id) :model model})))
       (catch Throwable _ nil)))

(defn- lean-workspace
  "The lean `workspace` map a session payload carries - `{root label}` - or nil
   when the session's workspace cannot be resolved.

   Deliberately NO git status: that stays in the per-session
   `session-workspace-info`. It belongs to `soul`, so a LIST row and a
   SINGLE-session answer (`GET`/`PATCH /v1/sessions/:sid`, `PUT
   /v1/sessions/:sid/group`) carry the SAME key. They did not: only the list path
   attached it, so a detail row arrived carrying `project_name` and no path at
   all. A client keys a row to its project BY PATH, so that row keyed to the empty
   path and painted a SECOND project header beside the one it was already under.
   `w` is the record of `resolve-workspace`."
  [w]
  (try (when w (wire/canonical {:root (:root w) :label (:label w)})) (catch Throwable _ nil)))

(def ^:dynamic ^:private *agent-name-for-root*
  "Request-local resolver, shared by page and awaiting rows; nil outside listings."
  nil)

(defn- root-agent-name
  "The agent name configured for workspace `root`, or the global name for nil."
  [root]
  (let [agent-name ((or *agent-name-for-root* config/agent-name) root)]
    (when *session-list-validation* (vswap! (:names *session-list-validation*) assoc root agent-name))
    agent-name))

(defn session-agent-name
  "Resolve identity on the gateway from this session's workspace, never a client's cwd."
  [sid]
  (root-agent-name (when-let [db (lp/db-info)]
                     (:root (resolve-workspace db sid)))))

(defn set-agent-name!
  "Save the gateway identity before notifying every open session. Reconnects read
   the current identity from session metadata, not stale replayed rename events.
   `locked?` true also locks the name and false removes the lock; an open settings
   view then reads the row again."
  ([value] (set-agent-name! value nil))
  ([value locked?]
   (let [agent-name (config/set-agent-name! value locked?)]
     (doseq [sid (other-session-ids nil)]
       (append-event! sid "session.agent_name_updated" {:agent-name agent-name} {:store? false}))
     (when (some? locked?) (publish-settings-changed! {:id "agent_name"}))
     agent-name)))

(defn set-machine-name!
  "Save the machine name, then tell every client, so an open settings view and a
   machine list read it again. nil or a blank value removes the saved name."
  [value]
  (let [machine-name (config/set-machine-name! value)]
    (publish-settings-changed! {:id "machine_name"})
    machine-name))

(defn- workspace-info
  [ws agent-name]
  (when ws
    (try (wire/canonical {:id (:id ws) :root (:root ws) :agent-name agent-name
                          :label (:label ws) :git (git/workspace-status (:root ws))})
         (catch Throwable _ nil))))

(defn session-runtime-id
  "Read the saved runtime without creating a session environment."
  [sid]
  (some-> (lp/db-info) (persistance/db-get-session sid) :runtime-id))

(defn check-session-runtime!
  "Check the session package pin without creating a session environment."
  [sid]
  (when-let [{:keys [runtime-id runtime-artifact-digest]} (some-> (lp/db-info)
                                                                  (persistance/db-get-session sid))]
    (runtime-activation/check-session-pin! runtime-id runtime-artifact-digest)))

(defn session-workspace-info
  "Read the workspace metadata for a session, or nil if it is not available."
  [sid]
  (try (when-let [db (lp/db-info)]
         (when-let [ws (resolve-workspace db sid)]
           (workspace-info ws (config/agent-name (:root ws)))))
       (catch Throwable _ nil)))

(defn- request-health-metrics
  "Derive session metrics once from the persisted measured request. Clients only
   render these values: budget state, rounded percent, clamped meter ratio,
   remaining/overage tokens, estimate deltas and linked-root counts. A recorded
   estimate is authoritative; older records can sum their stored rows here, never
   in a client or by rereading instructions. Missing facts remain absent."
  [{:keys [last-request-tokens budget-tokens reminder-tokens model-input-limit
           estimated-input-tokens breakdown roots]
    :as health}]
  (let [input
        (long last-request-tokens)

        budget
        (long (or budget-tokens 0))

        budget?
        (pos? budget)

        at?
        (fn [n]
          (and (number? n) (>= input (long n))))

        estimate
        (cond (number? estimated-input-tokens) (long estimated-input-tokens)
              (seq breakdown) (reduce (fn [^long total part]
                                        (+ total (long (:tokens part))))
                                      0
                                      breakdown))

        difference
        (when (some? estimate) (- (long estimate) input))]

    (cond-> (assoc health
              :budget-state (cond (not budget?) :budget-unreported
                                  (at? model-input-limit) :input-limit
                                  (at? budget) :over-budget
                                  (at? reminder-tokens) :fold-reminder
                                  :else :within-budget))
      budget?
      (assoc :budget-used-percent
        (Math/round (* 100.0 (/ (double input) (double budget)))) :budget-used-ratio
        (max 0.0 (min 1.0 (/ (double input) (double budget)))))

      (and budget? (< input budget))
      (assoc :budget-remaining-tokens (- budget input))

      (and budget? (>= input budget))
      (assoc :budget-overage-tokens (- input budget))

      (some? estimate)
      (assoc :estimated-input-tokens
        estimate :estimate-difference-tokens
        difference)

      (and (some? difference) (pos? input))
      (assoc :estimate-difference-percent
        (* (if (neg? (long difference)) -1.0 1.0)
           (/ (double (Math/round (* 10.0
                                     (Math/abs (* 100.0 (/ (double difference) (double input)))))))
              10.0)))

      (some? roots)
      (assoc :root-count
        (count roots) :estimated-root-count
        (count (filter #(= "available" (get-in % [:guidance :status])) roots))))))

(defn- usage-percent
  ^long [part total]
  (if (pos? (long total))
    (min 100 (long (Math/round (* 100.0 (/ (double part) (double total))))))
    0))

(defn session-usage-info
  "Whole-session USAGE rollup for `sid` in THE canonical string-keyed wire shape,
   or nil when it has no turns and no extension children.

   `cache_read_share_percent` is provider cache reads over ALL logical input, so
   it describes cost. `reusable_prefix_coverage_percent` is provider reads over
   what the previous same-route request could still have left in the cache — a
   fold, a rewrite or an expiry is CLASSIFIED and stays in that denominator, so
   the number cannot flatter itself by dropping its own misses, and
   `prompt_cache_sample_count` says how many calls carried one. Both percentages
   are measured over ONE population: every LLM call the session made, including
   the calls an interrupted turn's rollup never recorded. Their token numerators
   and denominators ride beside both percentages. `health` is the persisted request
   enriched by `request-health-metrics`, the single owner of metric calculations
   for Companion and TUI. Clients format values but never reconstruct them.

   `cost_usd` is the session's own cost. `subagents` and `extensions` give
   the cost of each child type, if present. `total_cost_usd` adds all three costs.
   Never throws."
  [sid]
  (try (when-let [db (lp/db-info)]
         (let [extensions (persistance/db-session-extension-usage db sid)]
           (when-let [u (if extensions
                          (persistance/db-session-usage-stats db sid true)
                          (persistance/db-session-usage-stats db sid))]
             (let [input (long (or (:input-tokens u) 0))
                   cached (long (or (:input-cache-read-tokens u) 0))
                   reusable (long (or (:prompt-cache-reusable-tokens u) 0))
                   reused (long (or (:prompt-cache-reused-tokens u) 0))
                   subagents (persistance/db-session-subagent-usage db sid)
                   total-cost (+ (double (or (:cost-usd u) 0.0))
                                  (double (or (:cost-usd subagents) 0.0))
                                  (double (or (:cost-usd extensions) 0.0)))]

               (wire/canonical (cond-> (assoc u :total-cost-usd total-cost)
                                 subagents
                                 (assoc :subagents subagents)

                                 extensions
                                 (assoc :extensions extensions)

                                 (:health u)
                                 (update :health request-health-metrics)

                                 (contains? u :prompt-cache-estimated-sample-count)
                                 (assoc :reusable-prefix-estimated
                                   (pos? (long (or (:prompt-cache-estimated-sample-count u) 0))))

                                 (pos? input)
                                 (assoc :cache-read-share-percent (usage-percent cached input))

                                 (pos? reusable)
                                 (assoc :reusable-prefix-coverage-percent
                                   (usage-percent reused reusable))))))))
       (catch Throwable _ nil)))

(defonce ^:private projects-overview-epoch
  ;; Invalidation counter for the `projects-overview` cache when a PROJECT moves to
  ;; another folder. The overview groups sessions by `session-project-root`, so a
  ;; moved project root re-draws a header while every session fact beside it stands
  ;; still. A moved SESSION root is counted by `workspace/root-change-count`.
  (atom 0))

(defn change-root!
  "Repoint the session pinned to `sid` at `path` as its PRIMARY root, then return
   the refreshed `session-workspace-info` (whose `:id` is the newly pinned
   workspace). Server-side so the change lands in the daemon that runs the turns.
   The session also moves to the project of its new root; see
   `workspace/change-session-root!`."
  [sid path]
  (when-let [db (lp/db-info)]
    (when-let [state-id (resolve-state-id db sid)]
      (workspace/change-session-root! db sid state-id path)))
  (session-workspace-info sid))

;; Chunk -> event translation (§8)

(defn- error->wire-text
  "LEAN client-facing text for a form error: the message (+ source line/col
   when present, + the recovery hint when it isn't already in the message).
   Never the serialized error map — the raw map nests trace/host chains no
   user or client can act on."
  [error]
  (if-not (map? error)
    (str error)
    (let [msg
          (or (:message error)
              (some-> (:type error)
                      str)
              "error")

          hint
          (:hint error)

          {:keys [line column]}
          (:data error)]

      (cond-> msg
        (and line column)
        (str " (line " line ", col " column ")")

        (and hint (not (str/includes? msg (str hint))))
        (str "\nhint: " hint)))))

(defn iteration-attachments
  "Ordered OUTBOUND artifacts (images and documents from `attach`) a tool call
   persisted under iteration `iid` as METADATA ONLY — the
   `db-list-iteration-attachments-meta` shape, never a byte of payload — or `[]`.
   THE canonical, ordered, UNFILTERED list. Everything a client sees is derived
   from it by [[user-iteration-attachments]], which is what both the descriptors
   and the byte endpoint go through; the ONE artifact the endpoint then serves
   fetches its own bytes in [[attachment-bytes]].

   Listing the bytes here made LISTING cost the whole iteration: every
   `iteration.completed` frame read (and base64-encoded) every figure it was
   only going to describe, and serving image N of a gallery re-read all N — a
   9-image gallery paid 81 image reads for 9. nil/unparsable id -> `[]`."
  [iid]
  (try (if-let [iid (some-> iid
                            str
                            parse-uuid)]
         (vec (persistance/db-list-iteration-attachments-meta (lp/db-info) iid))
         [])
       (catch Throwable t
         (tel/log! :warn ["gateway: iteration-attachments read failed" (str iid) (ex-message t)])
         [])))

(defn user-iteration-attachments
  "[[iteration-attachments]] minus the rows a human is never shown (audience
   `model`) — THE list index N addresses.

   One list, filtered ONCE, is the whole contract: the descriptors number this
   seq and `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx` serves from
   it. Filtering on the descriptor side alone re-numbered what survived while
   the byte endpoint still indexed the raw rows, so an iteration whose first
   artifact was model-only handed every later index the wrong bytes — and handed
   the human the artifact that was hidden from it."
  [iid]
  (into [] (remove attachments/hidden-from-user?) (iteration-attachments iid)))

(defn- decode-base64 ^bytes [^String s] (.decode (java.util.Base64/getDecoder) s))

(defn attachment-bytes
  "Raw bytes for ONE attachment map (an [[iteration-attachments]] element),
   fetched LAZILY — listing describes, only this reads. An inline `:base64` the
   caller already holds is decoded; an external `:storage-uri` goes through the
   storage rail; otherwise the row's own `:id` is re-read from the store, which
   is why the metadata listers can stay byte-free.

   TOTAL: a corrupt payload, a vanished row or an unreachable storage backend is
   `nil` — the endpoint answers a clean 404 instead of throwing a 500 out of a
   `Base64` decoder."
  ^bytes [{:keys [base64 storage-uri id has-bytes]}]
  (try (cond (some? base64) (decode-base64 base64)
             (some? storage-uri) (attachment-storage/resolve-bytes storage-uri)
             (and (some? id) (not (false? has-bytes)))
             (persistance/db-read-attachment-bytes (lp/db-info) id)
             :else nil)
       (catch Throwable t
         (tel/log! :warn ["gateway: attachment-bytes read failed" (str id) (ex-message t)])
         nil)))

(defn- attachment-descriptors
  "Lean wire descriptors — metadata ONLY, NEVER base64 — for ONE iteration's
   ordered attachment `rows` (the [[iteration-attachments]] shape). `:index` is
   the position in that list — the EXACT list (and order) that
   `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx` serves — so a
   persist-skipped artifact is absent from both and index N always names the SAME
   artifact live, in history, and at the byte endpoint. `:attachment_id` is the
   stable row identity an assistant's `attachment://…` prose link names; unlike the
   positional byte route, it lets a client resolve that link back to this descriptor.
   THE one descriptor shape: the live `iteration.completed` frame and the persisted
   transcript ship it verbatim, so a remote client (iOS/Android/web) renders a
   produced image with one code path instead of two.

   `rows` is ALREADY the human's own list ([[user-iteration-attachments]]): a
   model-only artifact is dropped there, by the very call the byte endpoint
   indexes, so the gallery a person scrolls stays the one the agent meant them
   to review AND index N names the same artifact on both sides."
  [iteration-id rows]
  (into
    []
    (map-indexed
      (fn [idx
           {:keys [id tool-call-id kind media-type filename size audience version transcription
                   transcription-segments transcription-status view-id owner storage-uri duration
                   peaks]}]
        (cond-> {:index idx
                 :iteration_id (str iteration-id)
                 :tool_call_id tool-call-id
                 :kind (or kind "image")
                 :media_type (str (or media-type "application/octet-stream"))
                 :filename filename
                 ;; VERSION: re-attaching a filename is the next cut of THAT
                 ;; artifact, so a client groups the gallery by name and
                 ;; shows the newest version with its history behind it.
                 :version (long (or version 1))
                 :audience (attachments/normalize-audience audience)
                 :size (long (or size 0))}
          id
          (assoc :attachment_id (str id))

          view-id
          (assoc :view_id (str view-id))

          owner
          (assoc :owner (wire/->wire owner))

          ;; REFERENCE: a file larger than the attachment limit stays on the
          ;; gateway machine, and the database keeps only its path (#450). The
          ;; byte route streams it from disk; a media element plays it from the
          ;; content_url of the file preview of that path.
          (attachment-storage/reference-path storage-uri)
          (assoc :storage
            "reference" :path
            (attachment-storage/reference-path storage-uri))

          ;; TRANSCRIPTION: a recording's own words, transcribed on the way
          ;; in. It rides the DESCRIPTOR rather than the bytes so a client
          ;; can offer "Transcription" under the player without fetching a
          ;; single audio byte.
          (not-empty (str transcription))
          (assoc :transcription (str transcription))

          ;; …and WHY there are none when there are none, so a client can paint
          ;; "transcribing…" under the player instead of a band that reads the
          ;; same as a recording nobody ever spoke into
          ;; ([[com.blockether.vis.internal.attachment.audio-transcribe/statuses]]).
          (not-empty (str transcription-status))
          (assoc :transcription_status (str transcription-status))

          ;; …and WHERE each line of those words is spoken, in seconds. The
          ;; transcript alone cannot be FOLLOWED: a player needs to know which
          ;; sentence is sounding to highlight it, and where to seek when the
          ;; reader taps one.
          (seq transcription-segments)
          (assoc :transcription_segments (wire/->wire (vec transcription-segments)))

          ;; The length and loudness bars of a stored recording, so a client draws its
          ;; player before it reads one byte of the audio.
          (some? duration)
          (assoc :duration duration)

          (seq peaks)
          (assoc :peaks (vec peaks)))))
    rows))

(defn- live-attachment-descriptors
  "[[attachment-descriptors]] for the artifacts iteration `iteration-id`
   persisted, so a native client (iOS/RN) learns 'image N produced' on the LIVE
   `iteration.completed` frame and lazy-fetches the bytes from
   `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx` rather than bloating
   every SSE frame with 100s of KB. `[]` on any read failure."
  [iteration-id]
  (attachment-descriptors iteration-id (user-iteration-attachments iteration-id)))

(defn append-iteration-attachment!
  "Store a late produced artifact and return its wire descriptor.

   The version rule is the engine's own and lives in the writer: re-using the
   filename is the next CUT of that artifact, not a second file with the same
   name. Everything a client already knows how to do with an artifact - list
   it, thread it by name, fetch its bytes by index - then works on the new cut
   unchanged.

   `att` is `{:filename :media-type :base64}`. nil when the iteration is unknown
   or the payload could not be stored."
  [iid att]
  (try (when-let [iid (some-> iid
                              str
                              parse-uuid)]
         (when-let [stored (persistance/db-append-iteration-attachment! (lp/db-info) iid att)]
           (let [rows (user-iteration-attachments iid)
                 idx (first (keep-indexed (fn [i row]
                                            (when (= (str (:id row)) (str (:id stored))) i))
                                          rows))]

             (when idx
               (assoc (nth (attachment-descriptors iid rows) idx) :turn-id (:turn-id stored))))))
       (catch clojure.lang.ExceptionInfo e (throw e))
       (catch Throwable t
         (tel/log! :warn ["gateway: append-iteration-attachment! failed" (str iid) (ex-message t)])
         nil)))

(def ^:private turn-progress-phases
  "Coarse 'Vis is doing X' phases surfaced to the live ticker but never pinned
   into the durable trace."
  #{:attachment-transcription :provider-call :response-parse :running-block :bash-run :bash-bg
    :tool-start})

(defn- progress-chunk->event
  "Ephemeral `turn.progress` wire event `[type store? payload]`, or nil."
  [{:keys [phase cmd iteration reason model busy-ms deadline-in-ms cpu-percent transcription display-language]
    :as chunk}]
  (when (and (turn-progress-phases phase)
             (not (and (= phase :response-parse) (= :done (:status chunk)))))
    (let [op
          (some-> (:op (:tool-event chunk))
                  name)

          label
          (:label (:tool-event chunk))

          ;; The tool's OWN sentence, when it declared a `:ticker-fn`. Channels print
          ;; it verbatim instead of assembling `op` + `label` themselves, so the
          ;; terminal and the app say the same thing about the same call.
          phrase
          (:phrase (:tool-event chunk))

          progress
          (if (= phase :tool-start) "tool" (name phase))]

      ["turn.progress" false
       (cond-> {:progress progress}
         (some? iteration)
         (assoc :iteration iteration)

         ;; WHY the provider request exists (`user-submit` / `tool-result`).
         (some? reason)
         (assoc :reason (name reason))

         ;; WHO the turn is waiting on. The silence between the request leaving and
         ;; the first token is the longest one a turn has (measured on this machine:
         ;; 6.4s median from submit to the first painted token, 10.5s at p90), and the
         ;; engine is the only side that knows which model the router resolved to. A
         ;; channel left without it can only print the same generic sentence for the
         ;; whole wait.
         (some? model)
         (assoc :model (str model))

         (some? cmd)
         (assoc :cmd (str cmd))

         (some? op)
         (assoc :op op)

         (some? phrase)
         (assoc :phrase (str phrase))

         (some? label)
         (assoc :label (str label))

         ;; A block that computes without a tool call: how long, how hard, and when
         ;; its wall stops it. A `running-block` event without these fields ends the notice.
         (some? display-language)
         (assoc :display-language display-language)

         (some? busy-ms)
         (assoc :busy-ms busy-ms)

         (some? deadline-in-ms)
         (assoc :deadline-in-ms deadline-in-ms)

         (some? cpu-percent)
         (assoc :cpu-percent cpu-percent)

         ;; Which recording the turn waits on, and how much of it is text already.
         (some? transcription)
         (assoc :transcription (select-keys transcription [:recording :recordings :percent])))])))

(defn- form-activity-chunk->event
  "`block.activity` frame `[type store? payload]` carrying one full replacement of a
   form's Activity snapshot, or nil.

   Running revisions are transient while the reducer is active; the explicit settled
   revision is durable. Both route on `form_index`, the position shared by the form's
   start and output frames.

   The snapshot ships whole. A durable block's snapshot is already a contract page
   (`x-vis-max-page-rows`, `x-vis-page-target-bytes`) whose later rows stay reachable
   through `history`; a second cut here would drop rows the client cannot page back."
  [{:keys [phase position activity iteration settled?]}]
  (when (and (= phase :form-activity) (map? activity))
    ["block.activity" (boolean settled?)
     (cond-> {:form-index position :activity activity}
       (some? iteration)
       (assoc :iteration iteration))]))

(defn- form-start-payload
  "Carry the display fields the block already has while it RUNS - its formatted
   source and pending headline - so the live bubble paints the same card it keeps
   once the block lands."
  [{:keys [position code] :as chunk}]
  (assoc (form/->display (form/with-display chunk)) :form-index position :code code))

(defn- form-result-payload
  "Canonical facts and authored metadata only. Presentation is derived by each
   channel; no rendered copy rides beside `:stdout`."
  [{:keys [position code error silent? envelope] :as chunk}]
  (let [stdout
        (form/clip-to-wire (:stdout chunk) chunk)

        duration-ms
        (let [{:keys [started-at-ms finished-at-ms]} envelope]
          (when (and (nat-int? started-at-ms) (nat-int? finished-at-ms))
            (max 0 (- (long finished-at-ms) (long started-at-ms)))))]

    (merge (form/->display chunk)
           (cond-> {:form-index position :code code :silent (boolean silent?)}
             stdout
             (assoc :stdout stdout)

             (some? error)
             (assoc :error (bounded-str (error->wire-text error) ERROR_TEXT_LIMIT))

             (some? duration-ms)
             (assoc :duration-ms duration-ms)))))

(defn- block-delta-payload
  "Live model text appended to its canonical block. `:text` is the new text since
   the last emit and `:offset` is its UTF-16 start position in the block text."
  [{:keys [stream-delta stream-block-id stream-offset]} field]
  {:block-id stream-block-id
   :field field
   :text (or stream-delta "")
   :offset (long (or stream-offset 0))})

(defn- reasoning-delta-payload
  "Live thinking, on its OWN block so a client paints it as the thinking trace -
   distinct from prose. The text is raw: each client normalizes what it shows."
  [chunk]
  (block-delta-payload chunk "text"))

(defn- prose-delta-payload
  "Live provider Markdown appended to the canonical prose block."
  [chunk]
  (block-delta-payload chunk "markdown"))

(defn- iteration-final-payload
  "The iteration's complete reasoning and assistant prose - the canonical,
   PERSISTED final text - plus descriptors of the artifacts it produced."
  [{:keys [done? thinking assistant-prose presentation-content iteration-id attachment-count]}]
  (cond-> {:done (boolean done?) :thinking (util/settled-thinking-text thinking)}
    ;; An ordinary iteration has no presentation. Its event must not carry the key.
    (some? presentation-content)
    (assoc :presentation-content presentation-content)

    (some-> assistant-prose
            str
            str/trim
            not-empty)
    (assoc :assistant-prose (str/trim (str assistant-prose)))

    (and iteration-id (pos? (long (or attachment-count 0))))
    (assoc :attachments (live-attachment-descriptors iteration-id))))

(defn- iteration-error-payload
  "Carry the SAME canonical provider-error map the final settled turn bubble paints
   the styled CARD from (`provider-error-info` -> `:vis/provider-error-data`)."
  [{:keys [error thinking]}]
  (cond-> {:error (when (some? error) (bounded-str (error->wire-text error) ERROR_TEXT_LIMIT))
           :thinking (util/settled-thinking-text thinking)}
    (map? error)
    (assoc :error-data (select-keys error [:type :message :status :cause-class]))

    (some? error)
    (assoc :provider-error-data (provider-error/provider-error-info error))))

(defn- provider-retry-payload
  "Structured retry metadata: the attempt, its budget and delay, and the provider
   event that caused it."
  [{:keys [attempt max-retries delay-ms error event]}]
  (cond-> {:attempt attempt :max-retries max-retries :delay-ms delay-ms}
    (map? error)
    (assoc :error (select-keys error [:type :message :status :cause-class]))

    (map? event)
    (assoc :event
      (select-keys event
                   [:event/type :reason :provider :model :from-provider :from-model :attempt
                    :delay-ms :status :error]))))

(defn- unknown-chunk-payload
  "Bounded dump of a chunk whose phase has no dedicated wire event."
  [chunk]
  {:detail (bounded-json (dissoc chunk :phase) ERROR_TEXT_LIMIT)})

(def ^:private chunk-events
  "Durable wire event per iteration-chunk phase: its `:type` and `:payload` builder.
   Payload keys are kebab-case; `append-event!` canonicalizes them onto the wire. A
   phase absent here ships as `chunk.<phase>` with [[unknown-chunk-payload]]."
  {:tool-preview {:type "block.preview" :payload form-start-payload}
   :form-start {:type "block.started" :payload form-start-payload}
   :form-result {:type "block.output" :payload form-result-payload}
   :reasoning {:type "content.block.delta" :payload reasoning-delta-payload}
   :content {:type "content.block.delta" :payload prose-delta-payload}
   :assistant-prose {:type "content.block.delta" :payload prose-delta-payload}
   :iteration-final {:type "iteration.completed" :payload iteration-final-payload}
   :iteration-error {:type "iteration.error" :payload iteration-error-payload}
   :provider-retry-reset {:type "provider.retry" :payload provider-retry-payload}})

(defn- chunk->event
  "Translate one phased iteration chunk (progress.clj contract) into a
   `[type store? payload]` wire event triple. Model text phases
   (reasoning/content/prose) stream LIVE - the caller coalesces them to sentence
   granularity - as replayable `content.block.delta` frames; the iteration
   boundary still ships the complete text on `iteration.completed`, which is what
   persists."
  [{:keys [phase iteration] :as chunk}]
  ;; Every streaming chunk carries its iteration POSITION under `:iteration`.
  ;; It MUST ride the wire event, or `make-progress-tracker` silently DROPS the
  ;; chunk (it skips chunks with no iteration) — which is how `block.started` /
  ;; `block.output` once lost their forms.
  (or (progress-chunk->event chunk)
      (form-activity-chunk->event chunk)
      (let [{:keys [type payload]} (get chunk-events
                                        phase
                                        {:type (str unknown-chunk-type-prefix (name phase))
                                         :payload unknown-chunk-payload})]
        ;; Block deltas are replayable: reconnect applies the same ordered event
        ;; sequence instead of reconstructing text from renderer state.
        [type true
         (cond-> (payload chunk)
           (some? iteration)
           (assoc :iteration iteration))])))

(defn context-snapshot
  "The read-only ctx mirror the model sees as its bound `session`
   (`ctx-loop/session-snapshot`), for an existing session, ENRICHED for
   the USER with `:session/archived` (the GC'd/summarized entities that are
   no longer in the model's live ctx). Resolving the env
   through `lp/env-for` rehydrates an evicted session on demand.
   nil when the session does not exist."
  [sid]
  (when (lp/by-id sid)
    (when-let [env (lp/env-for sid)]
      (ctx-loop/session-snapshot env))))

(defn prompt-map
  "The stable system prompt of session `sid` as wire data, see `prompt/prompt-map`.
   It renders the same session block and turn rules that the next turn sends.
   nil when the session does not exist."
  [sid opts]
  (when (lp/by-id sid)
    (when-let [env (lp/env-for sid)]
      (prompt/prompt-map env
                         (assoc opts
                           :system-prompt (goals/system-prompt env)
                           :session-context (ctx-loop/render-block! env ctx-renderer/render-ctx-static))))))

(defn- emit-context-updated!
  "Append post-turn utilization only if the session has a live environment.
   The snapshot runs extension ctx hooks without the interrupt flag set by a
   user cancel. Restore the flag after the snapshot."
  [sid]
  (let [interrupted?
        (Thread/interrupted)

        snapshot
        (try (when-let [env (lp/live-env-for sid)]
               (ctx-loop/session-snapshot env))
             (catch Throwable _ nil)
             (finally (when interrupted? (.interrupt (Thread/currentThread)))))]

    ;; `snapshot` is the STRING-KEYED session-view (`eng/session-view`).
    (when-let [utilization (get snapshot "session_utilization")]
      (append-event! sid "context.updated" {:utilization utilization}))))

;; Turn records

(defn- answer-content
  "Normalize the engine's final answer into canonical typed content blocks."
  [answer]
  (content/answer-content answer))

(defn- distinct-attachments
  "Keep explicitly referenced images distinct, even when filenames match. An
   unreferenced path also named by an upload is still just one attachment."
  [rows]
  (reduce (fn [acc row]
            (let [filename
                  (:filename row)

                  reference
                  (attachments/image-reference row)]

              (if (some #(and (= filename (:filename %))
                              (or (nil? reference) (= reference (attachments/image-reference %))))
                        acc)
                acc
                (conj acc row))))
          []
          rows))

(defn- inline-attachment-preview
  "Byte-free chip payload for ONE inline (already base64-encoded) upload."
  [{:keys [filename media-type base64] :as a}]
  (let [size (long (* 3 (quot (count (str base64)) 4)))]
    (when-not (str/blank? (str filename))
      (cond-> {:filename (str filename)
               :media_type (if (str/blank? (str media-type)) "image" (str media-type))
               :size size
               :size_label (fmt/format-bytes size)}
        (attachments/image-reference a)
        (assoc :reference (attachments/image-reference a))))))

(defn- attachment-previews
  "What a channel needs to PAINT one user message's images - filename, media
   type, human size - with no pixel bytes at all.

   Two authoring styles feed the same list: inline uploads (companion/web/API
   post base64) and image PATHS inside the request text (the TUI's drag-drop or
   clipboard paste). Both resolve HERE, once, at submit time, so a queued row
   renders identically in every channel instead of each one re-deriving it (or,
   as before, showing a raw `/var/folders/.../clipboard-....png`).
   Explicit image references stay distinct; repeated unreferenced paths are deduped."
  [request inline workspace]
  (let [root
        (:root workspace)

        from-inline
        (keep inline-attachment-preview (or inline []))

        from-text
        (try (map (fn [d]
                    {:filename (:filename d)
                     :media_type (:media-type d)
                     :size (:size d)
                     :size_label (:size-label d)
                     :path (:path d)})
                  (attachments/scan-image-descriptors request {:workspace-root root}))
             (catch Throwable _ nil))]

    (distinct-attachments (concat from-inline from-text))))

(defn- request-preview-text
  "The prose a QUEUE ROW should show for `request`.

   Image paths collapse to `name.png` chips (see
   `attachments/text->chip-preview`); nil means the message was nothing but
   images and the channel should paint its attachment chips alone. The
   untouched `:request` still travels beside it, so pulling a queued message
   back into a composer restores the exact text — paths included — that
   re-attaches on re-send."
  [request _previews]
  (try (attachments/text->chip-preview request)
       (catch Throwable _ (not-empty (str/trim (str (or request "")))))))

(defn- wire-turn
  [turn]
  (when turn
    (let [;; Archive recovery and header hydration must share the same database read.
          canonical-row
          (delay (persistance/db-read-session-turn (lp/db-info) (:session_id turn) (:turn_id turn)))

          turn
          (merge (read-turn-record turn canonical-row)
                 (turn-metadata (:session_id turn) (:turn_id turn) canonical-row))

          turn-id
          (str (or (:turn_id turn) (:id turn)))

          started-at
          (or (:created_at turn) (:started_at turn) (:queued_at turn))]

      (-> (apply dissoc
                 turn
                 :attachments
                 :id ::archive
                 ::run-key ::parked?
                 ::resumes turn-execution-keys)
          ;; Inline uploads carry base64 pixels: a turn LIST must never ship
          ;; them. `:attachment_previews` is the byte-free chip payload.
          (assoc :turn_id turn-id
                 :request (or (council-text (:council turn)) (:request turn))
                 :request_kind (or (:request_kind turn) "user")
                 :role (or (:role turn) "assistant")
                 :content (vec (or (:content turn) []))
                 :created_at started-at)
          (cond-> (:council turn)
            (assoc :council (turn-council (:session_id turn)
                                         (delay (persistance/db-agent-list (lp/db-info) (:session_id turn)))
                                         (:council turn))))
          (update :status #(if (= "running" %) "streaming" %))))))

(defn- date->ms [d] (when (instance? java.util.Date d) (.getTime ^java.util.Date d)))

(defn get-turn
  "Canonical (string-keyed) wire view of one turn record, or nil."
  [sid tid]
  (some-> (wire-turn (turn-record sid tid))
          wire/canonical))

(defn- request-text-attachments
  "The images a turn's own request TEXT points at, loaded WITH their pixel bytes.

   Not every image arrives as an upload. The TUI's drag-drop and clipboard paste
   author a message that merely NAMES the file - an absolute path inside a
   `vis-image` fence - and only the ENGINE turns those paths into stored bytes,
   under its own session-turn id, once the turn lands. So this authoring style
   had no byte source at all while the turn was in flight, and the app's live
   user bubble painted a filename chip with no picture in it until the session
   was reloaded. `attachment-previews` already resolves BOTH authoring styles for
   the byte-free chips; this is that same resolution with the pixels, in the
   shape a transcript row carries. Never throws."
  [turn]
  (try (let [workspace
             (:workspace turn)

             root
             (:root workspace)]

         (into []
               (map-indexed (fn [position {:keys [path media-type base64 size]}]
                              {:filename (.getName (java.io.File. (str path)))
                               :media_type media-type
                               :base64 base64
                               :size size
                               :kind "image"
                               :source "user"
                               :audience "both"
                               :position position}))
               (:attached (attachments/collect-user-images (:request turn)
                                                           {:workspace-root root}))))
       (catch Throwable _ nil)))

(defn- live-turn-attachments
  "The images that a running or queued turn record holds in memory, as transcript
   rows: its inline uploads and the files that its request text names. nil when it
   has none."
  [turn]
  (seq (wire/canonical (distinct-attachments (into (vec (:attachments turn))
                                                   (request-text-attachments turn))))))

(defn turn-attachments
  "The FULL attachments (filename / media_type / base64) of ONE turn.

   The live rail and the queue mirror ship byte-free `:attachment_previews`, and
   a turn's persisted row only exists once it LANDS — so between submit and
   landing the SENDER's own in-memory copy was the only thing that could paint
   the user bubble's images. Restart the app (or open the session on a second
   device) mid-turn and they were gone for good.

   The gateway can reach those bytes the whole time, from all THREE sources a
   user's image has: `:attachments` on the registry entry of a running/queued
   turn (inline uploads), the paths the turn's own request text names (the TUI's
   drag-drop and clipboard paste, which upload nothing), and the attachment store
   once the turn lands. This serves them, in the SAME shape a transcript row
   carries, so a channel can lazily fetch what it does not have. nil when the
   turn is unknown or carried no images.

   A queued message that was sent into a running turn (`→ Send now`) answers the
   files its step stored on that turn, also after a gateway restart.

   `:attachment-id` selects a row without reading its siblings. `:inline-limit`
   leaves a larger stored payload in the store. Stored result vectors carry
   `::stored?` metadata so callers can distinguish them from live uploads."
  ([sid tid] (turn-attachments sid tid nil))
  ([sid tid {:keys [attachment-id] :as opts}]
   (when (and sid tid)
     (let [turn (turn-record sid tid)
           ;; No match is nil, not []: an empty vector would stop the `or` below
           ;; before the store, where a landed turn keeps the ids that clients ask for.
           live #(when-let [rows (live-turn-attachments (read-turn-record turn))]
                   (not-empty (cond->> rows
                                attachment-id (filterv (fn [row] (= (str attachment-id) (get row "id")))))))
           stored (fn [lister]
                    (try (when-let [rows (get (if opts
                                               (lister (lp/db-info) [tid] opts)
                                               (lister (lp/db-info) [tid]))
                                             (str tid))]
                           (with-meta (wire/canonical rows) {::stored? true}))
                         (catch Throwable _ nil)))
           landed #(stored persistance/db-list-turns-attachments)
           queued #(stored persistance/db-list-queued-turn-attachments)]
       (cond (= "sent" (:status turn)) (or (queued) (live))
             ;; The loop stores the files of a turn when the turn starts. Those rows
             ;; have ids, a duration and a waveform, and a smaller recording; the
             ;; registry keeps each upload as it arrived. Stored copies have new ids,
             ;; so a client can still name a live upload.
             :else (let [rows (landed)]
                     (if (seq rows) rows (or (live) rows (queued)))))))))

(defn turn-attachment
  "Metadata of attachment `aid` on turn `tid`, or nil. Live rows can carry
   inline bytes; stored payloads are read by [[attachment-bytes]]."
  [sid tid aid]
  (when-not (str/blank? (str aid))
    (first (turn-attachments sid tid {:attachment-id aid :inline-limit -1}))))

(def ^:private TRANSCRIPT_INLINE_ATTACHMENT_BYTES
  "The largest user attachment, in decoded bytes, that a transcript row or a turn
   history row carries inline. A larger row keeps its `size` and has no `base64`:
   a client reads those bytes with [[turn-attachments]] when it shows them.

   Without this limit one 32 MiB recording made each transcript read of session
   475b983a-62be-400c-aaf7-ff7bb4822c88 a 44.8 MB response."
  (* 256 1024))

(defn- row-attachments
  "The stored user attachments of `turn-ids` for transcript rows, keyed by turn id.
   A payload over [[TRANSCRIPT_INLINE_ATTACHMENT_BYTES]] stays in the store, unless
   `full?` asks for each payload (the standalone export has no gateway to ask)."
  ([db turn-ids] (row-attachments db turn-ids false false))
  ([db turn-ids full? descriptors-only?]
   (try (if full?
          (persistance/db-list-turns-attachments db turn-ids)
          (persistance/db-list-turns-attachments db
                                                 turn-ids
                                                 {:inline-limit
                                                  (if descriptors-only? -1 TRANSCRIPT_INLINE_ATTACHMENT_BYTES)}))
        (catch Throwable _ {}))))

(def ^:private persisted-status->wire
  "Durable engine turn status -> wire status. A map lookup rather than `case`:
   the constants collide on hash, so `case` degrades to a linear scan anyway."
  {nil "completed"
   "" "completed"
   "success" "completed"
   "done" "completed"
   "interrupted" "cancelled"
   "error" "failed"
   "running" "streaming"})

(defn- wire-turn-status
  "The wire status of one durable turn row. `list-turns` and the fork points send it."
  [row]
  (let [raw (some-> (:status row)
                    name)]
    (get persisted-status->wire raw raw)))

(defn- persisted-turn->wire
  "Project one durable engine turn into the canonical role/content message shape."
  [sid team row]
  (let [id
        (str (:id row))

        status
        (wire-turn-status row)

        created-at
        (some-> (:created-at row)
                date->ms)]

    {:turn_id id
     :session_id (str sid)
     :position (:position row)
     :role "assistant"
     :status status
     :request (or (council-text (:council row)) (:user-request row))
     :request_kind (:request-kind row)
     :council (turn-council sid team (:council row))
     :content (vec (or (:content row) []))
     :iteration_count (:iteration-count row)
     :duration_ms (:duration-ms row)
     :tokens {"input" (:input-tokens row)
              "input_regular" (:input-regular-tokens row)
              "cache_created" (:input-cache-write-tokens row)
              "cached" (:input-cache-read-tokens row)
              "output" (:output-tokens row)
              "reasoning" (:output-reasoning-tokens row)}
     :cost (cond-> {"total_cost" (:total-cost row)}
             (:model row)
             (assoc "model" (:model row))

             (:provider row)
             (assoc "provider" (:provider row)))
     :created_at created-at
     :completed_at (when (and created-at (:duration-ms row))
                     (+ (long created-at) (long (:duration-ms row))))}))

(defn list-turns
  "Canonical (string-keyed) wire views of every turn for `sid`, oldest-first.

   A turn has one id from submission through persistence. While its durable row
   is still `running`, the live gateway row owns the paint. Once persistence
   settles that same id, the durable row replaces the overlay exactly."
  [sid]
  (let [{:keys [turns turn-order]}
        (session-entry sid)

        live0
        (->> (or turn-order [])
             (keep #(some-> (get turns %)
                            wire-turn))
             vec)

        persisted-rows
        (try (vec (persistance/db-list-session-turns (lp/db-info) sid))
             (catch Throwable t
               (tel/log! :warn ["gateway: turn-history hydration failed" (ex-message t)])
               []))

        settled-ids
        (into #{} (comp (remove #(= :running (:status %))) (map (comp str :id))) persisted-rows)

        live
        (->> live0
             (remove #(contains? settled-ids (str (:turn_id %))))
             vec)

        live-ids
        (into #{} (map (comp str :turn_id)) live)

        att-by-soul
        (row-attachments (lp/db-info) (map :id persisted-rows))

        team
        (delay (persistance/db-agent-list (lp/db-info) sid))

        persisted
        (->> persisted-rows
             (remove #(contains? live-ids (str (:id %))))
             (map (fn [row]
                    (let [wire (persisted-turn->wire sid team row)]
                      (if-let [atts (seq (get att-by-soul (:turn_id wire)))]
                        (assoc wire :attachments atts)
                        wire))))
             vec)]

    (wire/canonical (vec (concat persisted live)))))

(defn stored-turn
  "Canonical (string-keyed) wire view of the durable row of one turn, or nil.

   A turn that an earlier gateway process ran has no live record, so [[get-turn]]
   does not know it. This view answers for such a turn after a restart."
  [sid tid]
  (try
    (let [db (lp/db-info)]
      (or (some->> (persistance/db-read-session-turn db sid tid)
                   (persisted-turn->wire sid (delay (persistance/db-agent-list db sid)))
                   wire/canonical)
          (:content (persistance/db-get-extension-aggregate
                      db {:extension-id 'com.blockether.vis.internal.gateway.state
                          :kind "sent-turn"
                          :session-soul-id sid
                          :aggregate-key tid}))))
    (catch Throwable t (tel/log! :warn ["gateway: stored turn read failed" (ex-message t)]) nil)))

(defn- queued-turns-for-entry
  [{:keys [turns turn-order]}]
  (into []
        (keep (fn [id]
                (let [turn (get turns id)]
                  (when (= "queued" (:status turn)) (wire-turn turn)))))
        turn-order))

(defn list-queued-turns
  "Read only the queued turns, in queue order. Queued turns are not in the transcript."
  [sid]
  (wire/canonical (queued-turns-for-entry (session-entry sid))))

(defn- with-display-form
  [{:keys [error timeout?] :as row}]
  (cond-> (form/with-display row)
    (:activity row)
    (update :activity
            (fn [receipt]
              (let [outcome (if (and error
                                     (not timeout?)
                                     (not (contains? #{:vis/interrupted "vis/interrupted"
                                                       ":vis/interrupted"}
                                                     (:type error)))
                                     (not= "java.lang.InterruptedException"
                                           (or (:message error) error)))
                              :failed
                              :cancelled)]
                (activity/stamp-fallbacks-if-valid receipt (activity/settle-inline receipt outcome)))))))

(defn- with-display-iteration
  "Attach channel display projections absent from the durable store, and leave out
   request health: per-request token provenance no channel renders, which every
   transcript page and turn trace otherwise downloaded for each iteration."
  [iteration]
  (cond-> (-> iteration
              (dissoc :request-health)
              (update :thinking util/settled-thinking-text))
    (contains? iteration :presentation-content)
    (dissoc :assistant-prose)

    (seq (:forms iteration))
    (update :forms #(mapv with-display-form %))

    (map? (:error iteration))
    (update :error assoc
            :provider-error-info (provider-error/provider-error-info (:error iteration)))))

(def ^:private in-flight-turn-statuses
  "Persisted turn statuses that mean the turn has NOT finished. The engine writes
   the row at submit and patches it at the terminal frame, so everything else —
   `:success`, `:error`, `:cancelled`, … — is a settled turn."
  #{"running" "streaming" "queued" "pending"})

(defn- persisted-tokens-per-second
  "Output rate of a persisted turn. Only iterations with a timed model response
   count; error and preflight iterations store a zero model time."
  [iterations]
  (svar/tokens-per-second (keep (fn [{:keys [output-tokens llm-full-duration-ms]}]
                                  (when (pos? (long (or llm-full-duration-ms 0)))
                                    {:tokens {:output output-tokens}
                                     :duration-ms llm-full-duration-ms}))
                                iterations)))

(defn- read-or
  "Call `f` for a store or bus read. When it throws, log a warning with the read name in
   `data` and the error, then answer `fallback`, so a page shows less but still opens."
  [data fallback f]
  (try (f)
       (catch Throwable t
         (skip-session-list-cache!)
         (tel/log!
           {:level :warn :id ::read-failed :data (assoc data :error (ex-message t)) :error t}
           "gateway: a store read failed; the answer uses its fallback")
         fallback)))

(defn- team-wire
  "The wire team summary of one leader: its queued or running and its total children."
  [counts]
  {:active (long (or (:active counts) 0)) :total (long (or (:total counts) 0))})

(defn- team-counts
  "The child counts of leader `sid`, in one read."
  [sid]
  (read-or {:read :team-counts :session-id (str sid)}
           nil
           #(some-> (lp/db-info)
                    (persistance/db-agent-team-counts [sid])
                    (get (str sid)))))

(declare agent-view agent-activity child-turns clock-rows)

;; Two seconds keeps the worst case (each child changes all the time) below the reads of the
;; old 3 s and 5 s client polls, and still shows a step sooner than those polls did.
(def ^:private team-step-ms "The shortest time between two step pushes of one child." 2000)

;; The one thread that builds and appends `session.team_updated`, so pushes keep their order
;; and no row is built on the turn thread of a child. [[stop-team-pusher!]] ends it.
(defonce ^:private team-pusher (atom nil))

(def ^:private empty-team-queue {:pending {} :timers {} :sent {}})

;; The push queue. `:pending` holds the changed children of each leader for its next push, each
;; with its change kind, `:timers` the children that wait for a step push with their kind, and
;; `:sent` the last push time of a child. A kind is `:urgent` (a lifecycle or request change: rebuild
;; the row and send it whole), `:full` (rebuild the row) or `:activity` (only the Activity line
;; changed).
(defonce ^:private team-queue (atom empty-team-queue))

;; The last pushed row of each queued or running child (`:rows`) and the last team summary of each
;; leader with an active child (`:teams`). Only the push thread writes it, so an Activity push
;; reuses them without a store read.
;; `:pushed` holds, for each leader with an active child, the wire rows that the clients have now,
;; as `leader -> {:epoch e :rows {child row} :whole {child ms}}`. A push sends only the changes
;; against them. They count only while `team-watch-epoch` is still `e`. `:whole` is the time of the
;; last whole row of each child, which `team-whole-ms` limits.
;; `:recent` holds each child with a `:full` change in the last `team-recent-ms` as
;; `child -> [leader ms]`, so a new watcher also gets a child that ended just before it came.
(def ^:private empty-team-cache {:rows {} :teams {} :recent {} :pushed {}})

(def ^:private team-recent-ms
  "How long a child counts as recently changed for a new watcher of its leader."
  10000)

(def ^:private team-whole-ms
  "How old the last whole row of a child can be before its next push sends it whole again. A change
   applies only to the row that a client has, and a client can lack that row: a client of another
   process gets ready rows without the keys that only this process holds, the bus drops a transient
   event when its queue is full, and a push built before a ready frame can arrive after it. Thus
   the first push of a child after this time sends its whole row and repairs a wrong row. A child
   that pushes nothing, for example while it waits for an answer, keeps its row until its next push."
  30000)

(defonce ^:private team-cache (atom empty-team-cache))

(defn- pusher
  "The push thread, started on first use."
  ^java.util.concurrent.ScheduledExecutorService []
  (or @team-pusher
      (locking team-pusher
        (or @team-pusher
            (reset! team-pusher (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
                                  (util/daemon-thread-factory "vis-team-push")))))))

(defn stop-team-pusher!
  "Stop the push thread and drop its queue and row cache. Pushes are live only, so nothing is lost
   for a reconnect: its `subscription.ready` frame has the team again. A later change starts a new thread."
  []
  (when-let [executor (first (reset-vals! team-pusher nil))]
    (.shutdownNow ^java.util.concurrent.ScheduledExecutorService executor)
    ;; The cache has one writer: let a running push end before the reset.
    (.awaitTermination ^java.util.concurrent.ScheduledExecutorService executor
                       1
                       java.util.concurrent.TimeUnit/SECONDS))
  (reset! team-queue empty-team-queue)
  (reset! team-cache empty-team-cache)
  nil)

;; The leader id of each session that sent a team event, or false for a session without a leader.
;; The push thread fills it, so an event tap never reads the store on the turn thread.
(defonce ^:private team-leaders (atom {}))

;; The team id of each child that the push thread read, as `child -> team_id`. A team id never
;; changes. Only the push thread writes it.
(defonce ^:private team-of (atom {}))

(def ^:private team-kind-rank "The strength of each change kind." {:activity 1 :full 2 :urgent 3})

(defn- team-kind
  "The stronger of two change kinds: `:urgent` wins over `:full`, `:full` over `:activity`, and nil
   adds nothing."
  [a b]
  (if (> (long (team-kind-rank a 0)) (long (team-kind-rank b 0))) a (or b a)))

(defn- team-pend
  "`queue` with `child` pending for the next push of `leader` with change `kind`, and `:push` when
   that push is not asked for yet."
  [queue leader child kind]
  [(update-in queue [:pending leader child] team-kind kind)
   (when (empty? (get-in queue [:pending leader])) :push)])

(defn- team-mark
  "Mark child `child` of `leader` as changed at `now` with change `kind`. Answers `[queue action]`.
   A lifecycle or request change (`urgent?`) is an `:urgent` change, pending at once, and takes the
   step timer away. A step change is pending at once when the last push of the child is
   `team-step-ms` old. Else one timer for each child sends it later with the strongest kind of its
   steps, so more steps in that time add no work. `action` is `:push`, `[:timer ms]` or nil."
  [queue leader child now urgent? kind]
  (let [wait (if-let [sent (get-in queue [:sent child])]
               (- (+ (long sent) (long team-step-ms)) (long now))
               0)]
    (cond urgent? (team-pend (update queue :timers dissoc child) leader child :urgent)
          (contains? (:timers queue) child) [(update-in queue [:timers child] team-kind kind) nil]
          (<= wait 0) (team-pend queue leader child kind)
          :else [(assoc-in queue [:timers child] kind) [:timer wait]])))

(defn- team-due
  "The timer of `child` ended: answers `[queue action]` with the child pending for `leader` with
   the kind of its steps. An urgent change took the timer away and already sent the row, so then
   nothing changes."
  [queue leader child]
  (if-let [kind (get-in queue [:timers child])]
    (team-pend (update queue :timers dissoc child) leader child kind)
    [queue nil]))

(defn- team-take
  "`queue` after a push of `leader` at `now`: no pending child of `leader`, and each pushed child
   sent at `now`. A send time older than `team-step-ms` limits nothing, so it goes."
  [queue leader now]
  (let [children (keys (get-in queue [:pending leader]))]
    (-> queue
        (update :pending dissoc leader)
        (update :sent
                (fn [sent]
                  (merge
                    (into {} (filter #(< (- (long now) (long (val %))) (long team-step-ms))) sent)
                    (zipmap children (repeat now))))))))

(defn- team-live?
  "True for the status of a queued or running child."
  [status]
  (contains? #{"queued" "running"} status))

(defn- team-plan
  "Split the `pending` children of one push, `{child kind}`, by the `cache` rows. Answers
   `{:full [child] :reuse [row]}`: an Activity change of a child with a cached row reuses that
   row, and each other change rebuilds the row."
  [cache pending]
  (reduce (fn [plan [child kind]]
            (if-let [row (when (= :activity kind) (get-in cache [:rows child]))]
              (update plan :reuse conj row)
              (update plan :full conj child)))
          {:full [] :reuse []}
          (sort-by key pending)))

(defn- team-remember
  "`cache` after a push of `leader`: each pushed row of a queued or running child is kept, each
   other pushed child is forgotten, and the team summary is kept while the team has an active
   child."
  [cache leader children rows team]
  (let [live (into {} (keep #(when (team-live? (:status %)) [(str (:session_id %)) %])) rows)]
    (-> cache
        (update :rows #(merge (apply dissoc % children) live))
        (update :teams
                #(if (pos? (long (:active team 0))) (assoc % leader team) (dissoc % leader))))))

(defn- team-forget
  "`cache` without the rows of `children` and without the team summary and sent rows of `leader`."
  [cache leader children]
  (-> cache
      (update :rows #(apply dissoc % children))
      (update :teams dissoc leader)
      (update :pushed dissoc leader)))

(defn- team-pushed
  "The pushed rows of `leader` in `cache`, `{:rows {child row} :whole {child ms}}`, or an empty
   map when they are of an earlier watch `epoch`: a client that came since then has other rows."
  [cache leader epoch]
  (let [pushed (get-in cache [:pushed leader])]
    (if (= (:epoch pushed) epoch) pushed {})))

(defn- team-base
  "The wire rows of the children of `leader` that the clients have, `{child row}`, in watch
   `epoch`. A child of `urgent` and a child whose last whole row is `team-whole-ms` old at `now`
   has no base row, so it goes whole."
  [cache leader epoch urgent now]
  (let [{:keys [rows whole]} (team-pushed cache leader epoch)]
    (into {}
          (remove (fn [[child _]]
                    (or (contains? urgent child)
                        (<= (long team-whole-ms) (- (long now) (long (get whole child 0)))))))
          rows)))

(defn- team-sent
  "`cache` after a push at `now` of the whole wire `rows` of children of `leader` in watch `epoch`,
   of which `agents` went whole. They are the base of the next changes while `team` has an active
   child. Without one, the next push sends whole rows."
  [cache leader epoch rows agents team now]
  (if (pos? (long (:active team 0)))
    (let [{old-rows :rows old-whole :whole}
          (team-pushed cache leader epoch)

          by-id
          #(get % "session_id")]

      (assoc-in cache
        [:pushed leader]
        {:epoch epoch
         :rows (into (or old-rows {}) (map (juxt by-id identity)) rows)
         :whole (into (or old-whole {}) (map (juxt by-id (constantly now))) agents)}))
    (update cache :pushed dissoc leader)))

(defn- team-change
  "The change from the wire row `base` to the wire row `row` of one child: `session_id`, each key
   that changed and null for each key that went away. Null and a missing key mean the same, so a
   key that is null or missing in both rows did not change. Nil when nothing changed."
  [base row]
  (let [change (-> (into {}
                         (remove (fn [[k v]]
                                   (= v (get base k))))
                         row)
                   (into (keep #(when-not (or (contains? row %) (nil? (get base %))) [% nil]))
                         (keys base)))]
    (when (seq change) (assoc change "session_id" (get row "session_id")))))

(defn- team-split
  "Split the whole wire `rows` of one push by the `base` rows that the clients have. Answers
   `{:agents [row] :changes [change]}`: a child without a base row goes whole, each other child
   as its change, and a child without a change not at all."
  [base rows]
  (reduce (fn [out row]
            (if-let [old (get base (get row "session_id"))]
              (if-let [change (team-change old row)]
                (update out :changes conj change)
                out)
              (update out :agents conj row)))
          {:agents [] :changes []}
          rows))

(defn- team-note
  "`cache` after a push of `leader` at `now` with `pending`, `{child kind}`: each `:full` or
   `:urgent` child is recent at `now`, and each recent entry older than `team-recent-ms` goes."
  [cache leader pending now]
  (update cache
          :recent
          (fn [recent]
            (into (into {}
                        (filter #(< (- (long now) (long (second (val %)))) (long team-recent-ms)))
                        recent)
                  (keep (fn [[child kind]]
                          (when (#{:full :urgent} kind) [child [leader now]])))
                  pending))))

(defn- team-recent
  "The `[leader child]` pairs in `cache` of a leader of `leaders` and a child with a `:full` change
   in the last `team-recent-ms`."
  [cache leaders now]
  (keep (fn [[child [leader at]]]
          (when (and (contains? leaders leader) (< (- (long now) (long at)) (long team-recent-ms)))
            [leader child]))
        (:recent cache)))

(defn- run-team!
  "Run `f` on the push thread. A failure is logged and stops only that push."
  ([f] (run-team! f 0))
  ([f delay-ms]
   (.schedule
     (pusher)
     ^Runnable
     (fn []
       (try (f)
            (catch Throwable t
              (tel/log! {:level :warn :id ::team-push-failed :data {:error (ex-message t)} :error t}
                        "gateway: a team push failed"))))
     (long delay-ms)
     java.util.concurrent.TimeUnit/MILLISECONDS)))

(defn- team-watched?
  "True when a client can see the team of `leader`: a client stream of this process or of another
   live process watches it. A `/poll` client never gets a live-only event, so it does not count."
  [leader]
  (or (client-watched? leader) (journal/watched-elsewhere? leader)))

(defn- team-row
  "The row of `cached` with a fresh Activity line. Only a queued or running row has one."
  [cached activity]
  (cond (not (team-live? (:status cached))) cached
        activity (assoc cached :activity activity)
        :else (dissoc cached :activity)))

(defn- team-id!
  "The team id of child `child`, read from the store once. Only the push thread calls it."
  [child]
  (or (get @team-of child)
      (when-let [team (some-> (agents/info (lp/db-info) child)
                              :team_id
                              str)]
        (swap! team-of assoc child team)
        team)))

(defn- team-watchers
  "The children of `leader` that a client stream watches, as `{child team_id}`. Only the push
   thread calls it."
  [leader]
  (into {}
        (keep (fn [[child l]]
                (when (and (= leader l) (team-watched? child))
                  (when-let [team (team-id! child)]
                    [child team]))))
        @team-leaders))

(defn- child-team-event
  "The part of `event`, a team push of a leader, that the stream of its child `child` in team
   `team` shows, as the `subscription.ready` frame of that stream gives its team: the rows, changes,
   clocks and deleted children of that team, with the team summary of `child` itself. `teams` maps
   each child in `event` to its team. Nil when nothing of that team changed."
  [event teams team child]
  (let [in?
        #(= team (get teams (str %)))

        agents
        (filterv #(in? (get % "session_id")) (:agents event))

        changes
        (filterv #(in? (get % "session_id")) (:changes event))

        removed
        (filterv in? (:removed event))

        clocks
        (filterv #(= team (str (:turn_id %))) (:team_clocks event))]

    (when (or (seq agents) (seq changes) (seq removed) (seq clocks))
      (cond-> {:team (team-wire (team-counts child)) :agents agents}
        (seq changes)
        (assoc :changes changes)

        (seq clocks)
        (assoc :team_clocks clocks)

        (seq removed)
        (assoc :removed removed)

        (some-> (:child_id event)
                in?)
        (assoc :child_id (:child_id event))))))

(defn- send-team!
  "Send the team push `event` of `leader` on the stream of `leader`, and the part of each team on
   the stream of each watched child of that team ([[child-team-event]]). `teams` maps each child in
   `event` to its team. Only the push thread calls it, so it is the one writer of
   `session.team_updated`."
  [leader event teams]
  (when (team-watched? leader) (append-event! leader "session.team_updated" event {:store? false}))
  (doseq [[child team] (team-watchers leader)]
    (when-let [part (child-team-event event teams team child)]
      (append-event! child "session.team_updated" part {:store? false}))))

(defn- push-team!
  "Send the rows of the pending children of `leader` live on its stream, with its team summary.
   Only the push thread calls it, so this is the one writer of `session.team_updated` and of
   `team-cache`. Without a watcher it builds nothing and forgets the rows that it skips. An
   Activity change reuses the cached row and team summary, so it reads no store. A step or
   Activity change of a child whose last pushed row the clients still have goes as its change in
   `changes`. An urgent change, a child without such a row and a child whose last whole row is
   `team-whole-ms` old go whole in `agents`. A push with a rebuilt row also has the stored clocks
   of the leader turns of that row in `team_clocks`."
  [leader]
  (let [[old _]
        (swap-vals! team-queue team-take leader (util/now-ms))

        pending
        (get-in old [:pending leader])

        children
        (vec (keys pending))]

    (when (seq pending) (swap! team-cache team-note leader pending (util/now-ms)))
    (cond (empty? pending) nil
          (and (not (team-watched? leader)) (empty? (team-watchers leader)))
          (swap! team-cache team-forget leader children)
          :else
          (let [{:keys [full reuse]}
                (team-plan @team-cache pending)

                ;; A failed build must not leave a stale row for a later Activity push.
                _
                (swap! team-cache update :rows #(apply dissoc % full))

                db
                (lp/db-info)

                built
                (read-or {:read :team-rows :session-id leader}
                         []
                         #(->> full
                               (keep (fn [child]
                                       (agents/info db child)))
                               (mapv (fn [child]
                                       (agent-view db child)))))

                rows
                (->> reuse
                     (map #(team-row % (agent-activity (:session_id %))))
                     (concat built)
                     (sort-by (juxt :created_at :session_id))
                     vec)

                team
                (or (when (empty? full) (get-in @team-cache [:teams leader]))
                    (team-wire (team-counts leader)))

                epoch
                @team-watch-epoch

                wire-rows
                (mapv wire/canonical rows)

                now
                (util/now-ms)

                urgent
                (into #{}
                      (keep (fn [[child kind]]
                              (when (= :urgent kind) child)))
                      pending)

                {:keys [agents changes]}
                (team-split (team-base @team-cache leader epoch urgent now) wire-rows)

                ;; The clients have these rows and this team summary already.
                same?
                (and (empty? agents) (empty? changes) (= team (get-in @team-cache [:teams leader])))

                ;; Only a rebuilt row can change a clock: the clocks of its leader turns.
                clocks
                (when (and (not same?) (seq built))
                  (read-or {:read :team-clocks :session-id leader}
                           []
                           #(clock-rows db leader (into #{} (mapcat :turn_ids) built))))]

            (swap! team-cache #(-> (team-remember % leader children rows team)
                                   (team-sent leader epoch wire-rows agents team now)))
            (when-not same?
              (send-team!
                leader
                (cond-> {:team team :agents agents}
                  (seq changes)
                  (assoc :changes changes)

                  (seq clocks)
                  (assoc :team_clocks clocks)

                  (= 1 (count children))
                  (assoc :child_id (first children)))
                (into {} (map (juxt (comp str :session_id) (comp str :team_id))) rows)))))))

(defn- step-team!
  "Apply `f`, a queue step that answers `[queue action]`, and start what the action asks."
  [leader child f]
  (let [action (volatile! nil)]
    (swap! team-queue (fn [queue]
                        (let [[queue' a] (f queue)]
                          (vreset! action a)
                          queue')))
    (let [a @action]
      (cond (= :push a) (run-team! #(push-team! leader))
            (vector? a) (run-team! #(step-team! leader
                                                child
                                                (fn [queue]
                                                  (team-due queue leader child)))
                                   (second a))))))

(defn- mark-team!
  ([leader child urgent?] (mark-team! leader child urgent? :full))
  ([leader child urgent? kind]
   (let [leader
         (str leader)

         child
         (str child)]

     ;; A wait reads no Activity line, so only other changes wake it.
     (when-not (= :activity kind) (agents/signal! [:team leader]))
     (step-team! leader child #(team-mark % leader child (util/now-ms) urgent? kind)))))

(defn- resolve-leader!
  "Read the leader of session `sid` once, keep it, and push the row of `sid` when it has one. The
   push builds the row after each event that came during the read."
  [sid]
  (let [info
        (agents/info (lp/db-info) sid)

        leader
        (some-> (:leader_id info)
                str)]

    (when-let [team (:team_id info)]
      (swap! team-of assoc sid (str team)))
    (swap! team-leaders #(if (= ::resolving (get % sid)) (assoc % sid (or leader false)) %))
    (when leader (mark-team! leader sid true))))

(defn- team-subscribed!
  "A client stream of session `sid` started. Read and keep the leader and the team of `sid` once,
   on the push thread and without a push, so each later push of its team also reaches that stream."
  [sid]
  (let [sid (str sid)]
    (run-team! #(when-not (contains? @team-leaders sid)
                  (let [info (agents/info (lp/db-info) sid)]
                    (when-let [team (:team_id info)]
                      (swap! team-of assoc sid (str team)))
                    (swap! team-leaders (fn [leaders]
                                          (if (contains? leaders sid)
                                            leaders
                                            (assoc leaders
                                              sid (or (some-> (:leader_id info)
                                                              str)
                                                      false))))))))))

(defn- team-changed!
  "Session `sid` changed: push its row to its leader, when it has one. `urgent?` is false for a
   step, and `kind` is `:activity` for a step that changes only the Activity line. The first event
   of a session reads its leader on the push thread, once."
  ([sid urgent?] (team-changed! sid urgent? :full))
  ([sid urgent? kind]
   (let [sid
         (str sid)

         [old _]
         (swap-vals! team-leaders #(if (contains? % sid) % (assoc % sid ::resolving)))

         leader
         (get old sid ::none)]

     (cond (string? leader) (mark-team! leader sid urgent? kind)
           (= ::none leader) (run-team! #(resolve-leader! sid))))))

(defn- broadcast-team!
  "Push the rows of `child-ids`, children of `leader`, live on its stream, so each client shows a
   new, finished or cancelled subagent at once instead of at its next read."
  [leader child-ids]
  (when leader
    (doseq [child child-ids]
      (swap! team-leaders assoc (str child) (str leader))
      (mark-team! leader child true))))

(defn- team-open?
  "True when registry entry `entry` has a running or queued turn."
  [entry]
  (boolean (or (:current-turn entry) (some #(= "queued" (:status %)) (vals (:turns entry))))))

(defn- team-watch-interest?
  "True when this process has an open or recently changed child, so a new watcher elsewhere may
   lack its row."
  []
  (boolean (or (some (fn [[sid leader]]
                       (and (string? leader) (team-open? (session-entry sid))))
                     @team-leaders)
               (some (fn [[_ [_ at]]]
                       (< (- (util/now-ms) (long at)) (long team-recent-ms)))
                     (:recent @team-cache)))))

(defn- team-watched-elsewhere!
  "Another process got its first client of each session of `sids`. Push the rows of the open and
   the recently changed children of those leaders that this process knows, because a push of the
   last second may have seen no watcher. An older finished child is not pushed again."
  [sids]
  (swap! team-watch-epoch inc)
  (let [sids
        (set (map str sids))

        open
        (keep
          (fn [[child leader]]
            (when (and (string? leader) (contains? sids leader) (team-open? (session-entry child)))
              [leader child]))
          @team-leaders)

        recent
        (team-recent @team-cache sids (util/now-ms))]

    (doseq [[leader child] (distinct (concat open recent))]
      (mark-team! leader child true))))

(defn- team-dropped!
  "Forget the cached rows and the recent change of deleted session `sid`, on the push thread that
   owns them."
  [sid]
  (let [sid (str sid)]
    (run-team! #(swap! team-cache (fn [cache]
                                    (-> (team-forget cache sid [sid])
                                        (update :recent
                                                (fn [recent]
                                                  (into {}
                                                        (remove (fn [[child [leader _]]]
                                                                  (or (= sid child)
                                                                      (= sid leader))))
                                                        recent)))))))))

(defn- team-removed!
  "Tell the stream of `leader` that its child `child` is deleted. `turns` are the leader turns in
   which the child worked. The event names the child in `removed` and gives a clock for each of
   those turns: the stored clock, or a clock without time when the team has none now. So the row
   and a clock that ran for it stop at each client. It runs on the push thread, the one writer of
   `session.team_updated` and of `team-cache`."
  [leader child team turns]
  (run-team! #(let [stored
                    (into {}
                          (map (juxt :turn_id identity))
                          (clock-rows (lp/db-info) leader (set turns)))] (swap! team-cache
                                                                           team-forget
                                                                           leader
                                                                           [child])
                (send-team! leader
                            {:team (team-wire (team-counts leader))
                             :agents []
                             :removed [child]
                             :team_clocks (mapv (fn [turn]
                                                  (get stored turn {:turn_id turn :worked_ms 0}))
                                                (sort turns))}
                            {child team}) (swap! team-of dissoc child))))

(def ^:private team-event-types
  "Events of a child that change its row or the team summary of its leader. A model change also
   moves `routing_locked`."
  #{"turn.queued" "turn.queued.deleted" "turn.started" "turn.completed" "turn.failed"
    "turn.cancelled" "session.model_updated"})

(defn- team-tap
  "Event tap: after a child turn, model or step event, push the row of the child to its
   leader. The terminal events come after `agents/finish!` stored the child status. A
   `block.activity` changes only the Activity line; `iteration.completed` also changes the note,
   usage and iterations."
  [sid event]
  (let [type (get event "type")]
    (cond (contains? team-event-types type) (team-changed! sid true)
          (= "iteration.completed" type) (team-changed! sid false :full)
          (= "block.activity" type) (team-changed! sid false :activity))))

(defonce team-listener (add-event-tap! ::team #'team-tap))

(defn input-changed!
  "A form of session `sid` opened or closed: push the row of `sid` to its leader, because
   `pending_input` changed. The form itself is an event of the session that shows it, so no
   event of `sid` says this."
  [sid]
  (team-changed! sid true))

(defonce team-watch (journal/set-watch-hooks! #'team-watch-interest? #'team-watched-elsewhere!))

(def ^:dynamic ^:private *turn-iterations*
  "Request-local iterations of a whole-transcript read, by string turn id, from
   one batch read; nil when each turn reads its own."
  nil)

(def ^:dynamic ^:private *iteration-attachments*
  "Request-local attachment metadata of a whole-transcript read, by string iteration
   id, from one batch read; nil when each turn reads its own."
  nil)

(def ^:private display-iterations-opts
  "Store read options for iterations that a transcript shows. It leaves out request
   health, which [[with-display-iteration]] drops."
  {:request-health? false})

(defn- turn-iterations
  "The iterations of `turn`: the batch of the request when it holds the turn, else one read."
  [db turn]
  (let [k (str (:id turn))]
    (if (contains? *turn-iterations* k)
      (get *turn-iterations* k)
      (persistance/db-list-session-turn-iterations db (:id turn)))))

(defn- iterations-attachments
  "Attachment metadata rows of `iteration-ids`, by string iteration id: the batch of the
   request when it holds them, else one read."
  [db iteration-ids]
  (if-let [batch *iteration-attachments*]
    (select-keys batch (map str iteration-ids))
    (persistance/db-list-iterations-attachments-meta db iteration-ids)))

(defn- turn-batch
  "The iterations of `turns` and their attachment metadata, read in one batch each, as
   `[by-turn attachments]`. A failed read answers nil in its place, so each turn reads its own."
  [db turns]
  (let [by-turn
        (read-or {:read :turns-iterations}
                 nil
                 #(persistance/db-list-session-turns-iterations db
                                                                (map :id turns)
                                                                display-iterations-opts))

        attachments
        (when by-turn
          (read-or {:read :iterations-attachments}
                   nil
                   #(persistance/db-list-iterations-attachments-meta
                      db
                      (into [] (comp (mapcat val) (keep :id)) by-turn))))]

    [by-turn attachments]))

(defn- with-turn-iterations
  "Call `f` with the iterations of every turn in `turns`, and their attachment metadata,
   read in one batch each. A failed batch leaves each turn to its own read."
  [db turns f]
  (let [[by-turn attachments] (turn-batch db turns)]
    (binding [*turn-iterations* by-turn
              *iteration-attachments* attachments]

      (f))))

(def ^:private page-batch-turns
  "The turns that one batch read of a windowed page covers. A page with step limits
   usually stops after about eight turns."
  8)

(defn- prefetching-hydrate
  "Wrap `hydrate` for a `window` that is read newest first. A turn with no batch yet reads
   itself and the older turns of its batch in one read each, so eight turns cost two reads
   instead of twenty-four."
  [db window hydrate]
  (let [index
        (zipmap (map (comp str :id) window) (range))

        batch
        (atom [{} {}])]

    (fn [turn]
      (let [k (str (:id turn))]
        (when-not (contains? (first @batch) k)
          (let [i (long (get index k 0))
                [by-turn attachments]
                (turn-batch db (subvec window (max 0 (- i (dec (long page-batch-turns)))) (inc i)))]

            (when by-turn
              (swap! batch (fn [[held-turns held-attachments]]
                             [(merge held-turns by-turn)
                              (when (and held-attachments attachments)
                                (merge held-attachments attachments))])))))
        (let [[held-turns held-attachments] @batch]
          (binding [*turn-iterations* held-turns
                    *iteration-attachments* held-attachments]

            (hydrate turn)))))))

(defn- repair-missing-duration
  "For an ended turn without a stored duration, use the span to its latest step end."
  [turn iterations]
  (if (and (zero? (long (or (:duration-ms turn) 0)))
           (not (contains? in-flight-turn-statuses (some-> (:status turn) name)))
           (:created-at turn))
    (let [start (inst-ms (:created-at turn))
          end (transduce (keep #(some-> (:finished-at %) inst-ms)) max start iterations)]
      (if (< (long start) (long end))
        (assoc turn :duration-ms (- (long end) (long start)))
        turn))
    turn))

(defn- append-json-member
  "Add a fixed field and an already encoded value to a canonical JSON object."
  [^String object field ^String value]
  (str (subs object 0 (dec (.length object))) (when (> (.length object) 2) ",")
       "\"" field "\":" value "}"))

(defn- trace-revision
  "A retry replaces the persisted steps with new IDs. IDs also detect added or removed steps."
  [iterations]
  (persistance/iteration-trace-revision (mapv :id iterations)))

(defn- transcript-turn
  "Hydrate one persisted turn in the canonical remote-channel shape and attach
   the canonical TUI/CLI bubble-footer strings."
  [db att-by-soul turn & [iteration-limit encode-page?]]
  (let [all-iterations
        (try (vec (turn-iterations db turn))
             (catch Throwable t
               (tel/log! :warn
                         ["gateway: turn-iteration hydration failed" (:id turn) (ex-message t)])
               []))

        turn
        (repair-missing-duration turn all-iterations)

        window-start
        (if iteration-limit (max 0 (- (count all-iterations) (max 1 (long iteration-limit)))) 0)

        window-rows
        (try (mapv with-display-iteration (subvec all-iterations window-start))
             (catch Throwable t
               (tel/log! :warn
                         ["gateway: turn-iteration hydration failed" (:id turn) (ex-message t)])
               []))

        sized-rows
        (when iteration-limit
          ;; A single tool result can exceed a megabyte. Keep a contiguous suffix
          ;; within 128 KiB; older details remain available through the turn trace.
          (loop [remaining
                 (rseq window-rows)

                 rows
                 '()

                 bytes
                 0]

            (if-let [row (first remaining)]
              (let [canonical (wire/canonical row)
                    json (wire/canonical-json-str canonical)
                    size (alength (.getBytes json java.nio.charset.StandardCharsets/UTF_8))
                    total (+ (long bytes) (long size))]

                (if (> total (* 128 1024))
                  (vec rows)
                  (recur (next remaining) (conj rows [row canonical json]) total)))
              (vec rows))))

        iteration-rows
        (if iteration-limit (mapv first sized-rows) window-rows)

        iteration-offset
        (- (count all-iterations) (count iteration-rows))

        ;; Produced artifacts (images and documents from `attach`) as the
        ;; SAME lean descriptors the live `iteration.completed` frame carries —
        ;; byte-free, so history costs nothing on the wire, and a remote client
        ;; lazy-fetches the bytes from the attachment endpoint. Without this a
        ;; produced image existed only for the seconds the live frame was on
        ;; screen and vanished on the next transcript read.
        atts-by-iter
        (if (seq iteration-rows)
          (try (into {}
                     (map (fn [[iter-id rows]]
                            ;; The HUMAN's own list, filtered once — the very door
                            ;; the live frame and the byte endpoint go through — so
                            ;; a model-only artifact is absent from history too and
                            ;; index N names the same picture on every surface.
                            [(str iter-id) (into [] (remove attachments/hidden-from-user?) rows)]))
                     (iterations-attachments db (keep :id iteration-rows)))
               (catch Throwable _ {}))
          {})

        descriptors
        (mapv (fn [it]
                (when-let [rows (seq (get atts-by-iter (str (:id it))))]
                  (attachment-descriptors (:id it) rows)))
              iteration-rows)

        last-it
        (peek iteration-rows)

        tokens-per-second
        (persisted-tokens-per-second all-iterations)

        tokens
        (cond-> {}
          (:input-tokens turn)
          (assoc "input" (:input-tokens turn))

          (:input-regular-tokens turn)
          (assoc "input_regular" (:input-regular-tokens turn))

          (:input-cache-write-tokens turn)
          (assoc "cache_created" (:input-cache-write-tokens turn))

          (:input-cache-read-tokens turn)
          (assoc "cached" (:input-cache-read-tokens turn))

          (:output-tokens turn)
          (assoc "output" (:output-tokens turn))

          (:output-reasoning-tokens turn)
          (assoc "reasoning" (:output-reasoning-tokens turn)))

        cost
        (when-let [total-cost (or (:total-cost turn) (:cost turn))]
          (cond-> {"total_cost" total-cost}
            (:provider turn)
            (assoc "provider" (:provider turn))

            (:model turn)
            (assoc "model" (:model turn))))

        meta-source
        (cond-> {:duration-ms (:duration-ms turn)}
          (seq tokens)
          (assoc :tokens tokens)

          cost
          (assoc :cost cost)

          (:provider turn)
          (assoc :provider (:provider turn))

          (:model turn)
          (assoc :model (:model turn))

          (:llm-selected last-it)
          (assoc :llm-selected (:llm-selected last-it))

          (:llm-actual last-it)
          (assoc :llm-actual (:llm-actual last-it))

          (contains? last-it :llm-fallback?)
          (assoc :llm-fallback? (:llm-fallback? last-it))

          (seq (:llm-routing-trace last-it))
          (assoc :llm-routing-trace (:llm-routing-trace last-it))

          tokens-per-second
          (assoc :tokens-per-second tokens-per-second))

        ;; The footer summarises a FINISHED turn. A row that is still RUNNING
        ;; already carries the last completed iteration's `:llm-actual`, so
        ;; hydrating one mid-turn shipped a bare "provider/model" line — no
        ;; tokens, no cost, no duration — and every channel painted a
        ;; settled-looking footer under work that is still in flight.
        ;; The engine's terminal status is an OPEN set (`:success`, `:error`, …),
        ;; so ask the negative question: only a row the engine still has in flight
        ;; is withheld.
        in-flight?
        (contains? in-flight-turn-statuses
                   (some-> (:status turn)
                           name))

        meta-summary
        (when-not in-flight? (fmt/meta-summary-line meta-source))

        fallback-note
        (when-not in-flight? (fmt/meta-fallback-note meta-source))

        row
        (cond-> (-> turn
                    (dissoc :id :user-request)
                    (assoc :turn-id (str (:id turn))
                           :request (or (council-text (:council turn)) (:user-request turn))))
          (some? iteration-limit)
          (assoc :iterations-offset iteration-offset :iterations-total (count all-iterations))

          (and (pos? iteration-offset) (not in-flight?))
          (assoc :trace-revision (trace-revision all-iterations))

          (seq (get att-by-soul (str (:id turn))))
          (assoc :attachments (get att-by-soul (str (:id turn))))

          meta-summary
          (assoc :meta-summary meta-summary)

          fallback-note
          (assoc :meta-fallback-note fallback-note)

          tokens-per-second
          (assoc :tokens-per-second tokens-per-second))]

    (if encode-page?
      [row
       (mapv (fn [[_ canonical json] attachments]
               (if attachments
                 (let [atts (wire/canonical attachments)
                       row (assoc canonical "attachments" atts)]
                   [row (if (contains? canonical "attachments")
                          (wire/canonical-json-str row)
                          (append-json-member json "attachments" (wire/canonical-json-str atts)))])
                 [canonical json]))
             sized-rows descriptors)]
      (assoc row :iterations
        (mapv (fn [it attachments]
                (cond-> it attachments (assoc :attachments attachments)))
              iteration-rows descriptors)))))

(defn- turn-agent-decorator
  "Put the team rows of each turn of `rows` (canonical transcript turns) into that turn as
   `agents`, in the row shape of the `subscription.ready` frame, and the stored clock of that team
   as `team_clock`. A child belongs to each turn in its `turn_ids`: the turn that started it and
   the turn of each follow-up Council ping. So the transcript shows the team with the rest of the
   turn, and a client does not wait for a second read. A turn without subagents gets no key. One
   read lists the children of `sid` and one read its clocks; only the children of these turns are
   built. The same roster supplies the Council notes."
  [db sid turn-ids]
  (let [team (delay (persistance/db-agent-list db sid))
        ids
        (into #{} (map str) turn-ids)

        views
        (->> @team
             (keep (fn [child]
                     (let [own (filterv ids (child-turns child))]
                       (when (seq own) [own (agent-view db child)]))))
             (reduce (fn [acc [own view]]
                       (reduce #(update %1 %2 (fnil conj []) view) acc own))
                     {}))

        clocks
        (when (seq views)
          (into {} (map (juxt :turn_id identity)) (clock-rows db sid (set (keys views)))))]

    (fn [row]
            (let [turn (get row "turn_id")
                  entry (some-> (get row "council") (update-keys keyword))
                  council (turn-council sid team (cond-> entry
                                                  (:entries entry)
                                                  (update :entries (partial mapv #(update-keys % keyword)))))]
              (cond-> row
                (get views turn)
                (assoc "agents" (wire/canonical (get views turn)))

                (get clocks turn)
                (assoc "team_clock" (wire/canonical (get clocks turn)))

                council
                (assoc "council" (wire/canonical council)))))))

(defn- with-turn-agents [db sid rows]
  (mapv (turn-agent-decorator db sid (map #(get % "turn_id") rows)) rows))

(defn transcript
  "Rich persisted transcript rows for `sid` in THE canonical wire shape
  (`wire/canonical`): turns oldest-first, each carrying its persisted iteration
  rows under `:iterations`. Canonicalizing AT THE SOURCE makes the HTTP hop an
  identity — an in-process reader and a remote gateway client (TUI / web /
  mobile) see the SAME maps, so there is exactly ONE transcript shape and a
  channel can never again be written against a shape only one transport sees."
  [sid]
  (try (let [db
             (lp/db-info)

             turns
             (persistance/db-list-session-turns db sid)

             att-by-soul
             (row-attachments db (map :id turns))]

         ;; One batch read for the iterations of all turns: a read for each turn
         ;; took 20 ms of a 40-turn transcript, the batch 9 ms.
         (with-turn-agents db
                           sid
                           (with-turn-iterations db
                                                 turns
                                                 #(wire/canonical
                                                    (mapv (partial transcript-turn db att-by-soul)
                                                          turns)))))
       (catch Throwable t
         (tel/log! :warn ["gateway: transcript hydration failed" (ex-message t)])
         [])))

(def ^:private TRANSCRIPT_PAGE_MAX_BYTES
  "Byte ceiling for ONE WINDOWED transcript page — the fact that makes a page a
   page, because turn COUNT does not bound BYTES. Real sessions carry single
   turns of 5 MB (one grep whose result held a 2.9 MB file), so the newest 24
   turns of a 38-turn session encode to 9.5 MB: the exact cost paging exists to
   avoid, silently back. A windowed request therefore hydrates NEWEST-FIRST and
   stops BEFORE the encoded rows exceed this many bytes — the page shrinks in ROWS
   instead of growing without bound, and the rows it drops raise `:offset`,
   which is precisely where the client's next `load earlier` resumes. Never
   applies to an UNWINDOWED request (the TUI's whole-transcript GET). At least
   one row always comes back, so an oversized turn still arrives and paging
   always advances. Override with `VIS_GATEWAY_TRANSCRIPT_PAGE_MAX_BYTES`;
   values <= 0 use the default of 2 MiB.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (let [configured (some-> (System/getenv "VIS_GATEWAY_TRANSCRIPT_PAGE_MAX_BYTES")
                                  str/trim
                                  parse-long)]
           (if (pos? (long (or configured 0))) (long configured) (* 2 1024 1024)))))

(defn- window-turns
  "Read the full rows of the metadata rows in `window`, in window order.
   A page lists metadata only, so it reads payloads for its window and not for the whole session.
   A row that the read does not return keeps its metadata."
  [db sid window]
  (let [by-id (persistance/db-read-session-turns db sid (map :id window))]
    (mapv #(get by-id (str (:id %)) %) window)))

(defn- budgeted-page-turns
  "Hydrate `window` (oldest-first rows) from its NEWEST row BACKWARDS, stopping
   AT the row that first exceeds `byte-limit` — that row is still
   INCLUDED, so the page overshoots by at most one turn and a page is never
   empty. Hydration is where a page's cost lives, so a stopped page never pays
   for the rows it does not send. Returns `[rows dropped]` — `rows` still
   oldest-first, `dropped` the number of OLDEST window rows left out, which the
   caller adds to `:offset`. Each row carries its encoded JSON for the HTTP response."
  [hydrate decorate window byte-limit]
  (loop [i
         (dec (count window))

         rows
         '()

         bytes
         0]

    (if (neg? i)
      [(vec rows) 0]
      (let [[turn encoded-iterations]
            (let [hydrated (hydrate (nth window i))]
              (if (vector? hydrated) hydrated [hydrated nil]))

            canonical
            (decorate (wire/canonical turn))

            row
            (if encoded-iterations (assoc canonical "iterations" (mapv first encoded-iterations)) canonical)

            ^String json
            (if encoded-iterations
              (append-json-member (wire/canonical-json-str canonical)
                                  "iterations" (str "[" (str/join "," (map second encoded-iterations)) "]"))
              (wire/canonical-json-str row))

            bytes'
            (+ (long bytes)
               (alength (.getBytes json java.nio.charset.StandardCharsets/UTF_8)))

            rows
            (conj rows [row json])]

        ;; The busting row is KEPT, not deferred. Deferring it silently ate the
        ;; newest turn that carried a user image: one 3 MB inline upload two
        ;; turns from the head cut a 24-turn page down to the one turn above it,
        ;; so re-entering the session showed no image at all until the user
        ;; happened to scroll back. Overshoot is bounded by that single row, and
        ;; the page still always advances (`dropped` counts the rows below it).
        (if (> bytes' (long byte-limit))
          [(vec rows) i]
          (recur (dec i) rows bytes'))))))

(defn transcript-page
  "A WINDOW of `sid`'s transcript, hydrated LAZILY — the whole point is that only
  the rows in the window pay for iteration/attachment hydration, which is where
  a big session's cost lives (a 247-turn session: ~26 ms to list, ~750 ms to
  hydrate all of it, ~50 ms to hydrate the newest 30).

  The cursor is an INDEX into the oldest-first list, NOT `:position` — positions
  are neither unique nor monotonic in practice (one real 247-turn session has
  172 distinct positions), so they cannot page anything. New turns only ever
  append, so an offset counted from the OLDEST row is stable while paging
  backwards.

  A windowed request is ALSO capped in bytes (`TRANSCRIPT_PAGE_MAX_BYTES`): the
  newest rows are hydrated first and the oldest ones fall out of the page, so
  `:offset` can come back HIGHER than the one asked for. Clients must page from
  the RETURNED `:offset`, never from their own arithmetic.

  `opts`: `:limit` window size (nil = every row, unbudgeted — the TUI's
  whole-transcript read), `:offset` 0-based start in the oldest-first list
  (nil = the NEWEST `:limit` rows). `:iteration-limit` keeps recent steps
  within 128 KiB per turn and reduces the page budget to 256 KiB. Each turn
  reports `iterations_offset` and `iterations_total`. The turn trace endpoint
  keeps the complete history. Answers are not truncated. A user attachment over
  `TRANSCRIPT_INLINE_ATTACHMENT_BYTES` comes without its `base64`, unless
  `:full-attachments?` is set.

  Returns `{:turns <oldest-first window> :total <turn count> :offset <window
  start> :has-more <older rows exist>}`."
  [sid {:keys [limit offset iteration-limit full-attachments? descriptors-only? retain-json?]}]
  (try
    (let [db
          (lp/db-info)

          {:keys [total start window]}
          (if limit
            (let [{:keys [total offset turns]} (persistance/db-session-turn-window db sid limit offset)]
              {:total total :start offset :window (window-turns db sid turns)})
            (let [all (vec (persistance/db-list-session-turns db sid))
                  total (count all)
                  start (if offset (max 0 (min (long offset) total)) 0)]
              {:total total :start start :window (subvec all start)}))

          att-by-soul
          (row-attachments db (map :id window) full-attachments? descriptors-only?)

          hydrate
          (if iteration-limit
            #(transcript-turn db att-by-soul % iteration-limit (some? limit))
            #(transcript-turn db att-by-soul %))

          [page dropped]
          (if limit
            (budgeted-page-turns (prefetching-hydrate db window hydrate)
                                 (turn-agent-decorator db sid (map :id window))
                                 window
                                 (if iteration-limit
                                   (min (long @TRANSCRIPT_PAGE_MAX_BYTES) (* 256 1024))
                                   @TRANSCRIPT_PAGE_MAX_BYTES))
            [(with-turn-iterations db window #(wire/canonical (mapv hydrate window))) 0])

          from
          (long (+ start (long dropped)))]

      (cond-> {:turns (if limit (mapv first page) (with-turn-agents db sid page))
               :total total :offset from :has-more (pos? from)}
        (and limit retain-json?) (assoc :turns-json (mapv second page))))
    (catch Throwable t
      (tel/log! :warn ["gateway: transcript page hydration failed" (ex-message t)])
      {:turns [] :total 0 :offset 0 :has-more false})))

(defn session-artifacts
  "EVERY artifact the whole SESSION produced, oldest turn first — the index
   behind a client's artifacts gallery.

   A transcript is read newest-page-first, so a client that derives its gallery
   from the rows it happens to HOLD can only list what the reader already
   scrolled past: a 200-turn session opens on an empty sheet and grows one page
   at a time. This reads only metadata for the whole session. The client
   gets the blobs from `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx`.

   The rows are the SAME [[attachment-descriptors]] the live frame and the
   transcript ship, with `:turn` and `:turn_id` added: the 1-based ordinal of the
   turn that produced it, counted from the start of the session, and the ID of
   that turn. So `index` names the same artifact here, in history and at the byte
   endpoint, and an SDK program takes the files of one turn. Model-only rows are
   dropped by the very filter the byte endpoint indexes
   ([[user-iteration-attachments]]), and a user's own uploaded image is not an
   artifact the model produced, so it is not here either."
  [sid]
  (try
    (let [db
          (lp/db-info)

          ordinal
          (into {}
                (map-indexed (fn [i turn]
                               [(str (:id turn)) (inc (long i))]))
                (persistance/db-list-session-turns-meta db sid))

          rows
          (->> (persistance/db-list-session-attachments-meta db sid)
               (filter :iteration-id)
               (remove attachments/hidden-from-user?))]

      (->> (group-by #(str (:iteration-id %)) rows)
           (mapcat (fn [[iid group]]
                     ;; `(tool_call_id, position)` is the order
                     ;; `db-list-iteration-attachments-meta` serves, so index N is
                     ;; the same N the byte endpoint resolves.
                     (let [ordered (vec (sort-by (juxt #(str (:tool-call-id %))
                                                       #(or (:position %) 0))
                                                 group))]
                       (map (fn [descriptor row]
                              (let [turn-id (str (:turn-soul-id row))]
                                (assoc descriptor
                                  :turn (get ordinal turn-id 0)
                                  :turn_id turn-id)))
                            (attachment-descriptors iid ordered)
                            ordered))))
           (sort-by (juxt :turn :iteration_id :index))
           vec))
    (catch Throwable t
      (tel/log! :warn ["gateway: session artifacts read failed" (str sid) (ex-message t)])
      [])))

(defn- hydrated-turn-trace
  "Canonical persisted iteration rows for `turn-id`.

   Each iteration carries the same attachment descriptors as the transcript: the
   human's own list, without bytes. `:iteration_id` and `:index` name the byte
   endpoint row, so a client loads an earlier step's image from there."
  [db iterations]
  (let [iters
        (mapv with-display-iteration iterations)

        atts-by-iter
        (when (seq iters)
          (try (into {}
                     (map (fn [[iter-id rows]]
                            [(str iter-id) (into [] (remove attachments/hidden-from-user?) rows)]))
                     (persistance/db-list-iterations-attachments-meta db (keep :id iters)))
               (catch Throwable _ {})))]

    (wire/canonical (mapv (fn [it]
                            (if-let [rows (seq (get atts-by-iter (str (:id it))))]
                              (assoc it :attachments (attachment-descriptors (:id it) rows))
                              it))
                          iters))))

(defn turn-trace-response
  "Read only the prefix when the window still describes these persisted steps."
  [tid before revision]
  (try (when-let [turn-id (some-> tid str parse-uuid)]
         (let [db (lp/db-info)
                trace (persistance/db-read-turn-trace db turn-id before revision)]
            (update trace :iterations #(hydrated-turn-trace db %))))
       (catch Throwable t
         (tel/log! :warn ["gateway: turn-trace hydration failed" tid (ex-message t)])
         nil)))

(defn turn-trace
  "Read the full persisted trace for one turn, or nil on failure."
  [_sid tid]
  (:iterations (turn-trace-response tid nil nil)))

(defn- report-agent-outcome!
  [db sid tid child]
  (when (council/enabled?)
      (let [cancelled? (= "cancelled" (:status child))
            position (some #(when (= (str tid) (str (:id %))) (:position %))
                           (persistance/db-list-session-turns-meta db sid))
            content (str (or (:id child) sid) " " (or (:role child) "subagent") ": "
                         (:status child)
                         (if (agents/missing-verifier-outcome? child)
                           " [no outcome]"
                           (when-let [outcome (:outcome child)] (str " [" outcome "]")))
                         (when-let [headline (not-empty (one-line (:result child)))]
                           (str " - " (util/truncate headline agents/result-max-length)))
                         "; evidence: " sid "/" (if position (str "t" position) tid))
            ;; Runtime-owned outcome: fixed persisted owner, never an arbitrary peer.
            ;; Cancellation records the result without restarting the stopped team.
            entry (council/publish!
                    db
                    #(council/runtime db)
                    {:session-id (str sid)
                     :source "host"
                     :activation-id (str "agent-result:" tid)
                     :self-wake? true}
                    {:title agent-result-title
                     :content content
                     :ping (if cancelled? [] (vec (distinct [(:parent_id child) (:leader_id child)])))
                     :idempotency_key (str "agent-result:" tid)})]
        ;; The outcome answers the delegated task: the child sends no reply of its own. A later
        ;; outcome also closes a task that an interrupted run left open.
        (when-not cancelled?
          (persistance/db-council-settle! db (str sid)))
        entry)))

(defonce ^:private agent-lock
  ;; Serialize attempt registration, admission and terminal snapshots.
  (Object.))

(declare settle-dependents!)

(defn- settle-after-end!
  "Start, block or re-arm the tasks with after among the siblings of child `sid`, which changed
   its status. A failure only logs; the next admission checks the same queue."
  [db sid]
  (try (when-let [parent (:parent_id (agents/info db sid))]
         (settle-dependents! db parent))
       (catch Exception e
         (tel/log! {:level :warn
                    :id ::agent-settle-failed
                    :data {:session-id sid :error-class (.getName (class e))}}))))

(def ^:private RATE_LIMIT_HOLD_MS
  "How long Council holds the notifications of a session after a provider rate limit failed its
   turn. Each such failure in a row doubles the time, to [[RATE_LIMIT_HOLD_MAX_MS]]."
  60000)

(def ^:private RATE_LIMIT_HOLD_MAX_MS 900000)

(defn- note-rate-limit!
  "Record on the registry whether a provider rate limit failed the turn of `sid` that ends with
   `patch`. Until `:until`, Council holds the notifications of the session: see [[council-wake!]].
   Each such failure in a row doubles the hold. Any other end clears it. A restart forgets it:
   the next refusal records it again."
  [sid patch]
  (let [limited? (and (= "failed" (:status patch))
                      (some #(= "provider_rate_limit" (get % "code")) (:content patch)))]
    (update-existing-session!
      sid
      (fn [entry]
        (if limited?
          (let [streak (inc (long (get-in entry [:rate-limit :streak] 0)))
                hold (min (long RATE_LIMIT_HOLD_MAX_MS)
                          (bit-shift-left (long RATE_LIMIT_HOLD_MS) (min 8 (dec streak))))]

            (assoc entry :rate-limit {:streak streak :until (+ (long (util/now-ms)) hold)}))
          (dissoc entry :rate-limit))))))

;; Regression, reported in Vis session 3c5c6319: the user stopped the leader turn, and each later
;; subagent result started one more leader turn.
(defn- note-stop!
  "Record on the registry whether a stop ended the turn of `sid` that ends with `patch`. Council
   does not wake a stopped session until the person starts a turn: see [[council-wake-eligible?]].
   Any other end clears it. Without a record, as after a restart, the store gives the answer."
  [sid patch]
  (update-existing-session! sid #(assoc % :stopped? (= "cancelled" (:status patch)))))

(defn- stopped?
  "True when a stop ended the latest turn of `sid`. The registry knows each turn end of this
   process. A gateway that started again reads the latest turn from the store."
  [db sid entry]
  (if (contains? entry :stopped?)
    (:stopped? entry)
    (= "cancelled" (some-> (peek (persistance/db-list-session-turns-meta db sid)) :status name))))

(declare cancel-children!)

(defn- stop-team!
  "Cancel each active child of leader `sid`. `source` names the end of the leader turn."
  [db sid source]
  (try (when-let [ids (seq (agents/active-child-ids db sid))]
         (cancel-children! {:db-info db} (str sid) (vec ids) source))
       (catch Exception e
         (tel/log! {:level :warn
                    :id ::team-stop-failed
                    :data {:session-id sid :error-class (.getName (class e))}}))))

(defn- finish-turn!
  [sid tid patch]
  ;; Before the turn leaves the registry: a wake that sees the session idle sees the hold too.
  (note-rate-limit! sid patch)
  (note-stop! sid patch)
  ;; A council.changed watch belongs to the turn that made it. An end and a cancel close it.
  (agents/end-request-watches! sid)
  ;; A subagent's background shells, REPLs and Tasks end with its turn. Nothing else stops them,
  ;; and a leftover can hold a shared lock for hours. Before the result: the leader sees them gone.
  (when (agents/info (lp/db-info) sid)
    (try (binding [resources/*stop-reason* :turn] (resources/stop-all! sid))
         (task/cancel-running! sid :turn)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::agent-resources-stop-failed
                      :data {:session-id sid :error-class (.getName (class t))}}))))
  (let [db (lp/db-info)]
    (if-let [child (agents/info db sid)]
      (let [finished (locking agent-lock
                       (binding [agents/*finishing-content* (or (:content patch) [])]
                         (agents/finish! db sid (:status patch))
                         (archive-terminal-turn! sid tid patch)
                         (let [row (or (agents/info db sid) child)]
                           (agents/settle-task! {:db-info db :router (loop-router/get-router)} row)
                           row)))]
        ;; Before the result: the leader that it wakes sees the tasks that start now.
        (settle-after-end! db sid)
        ;; The last active child is gone: no request can come, so the leader's watch ends.
        (agents/settle-idle-watches! db (:parent_id child))
        (try (report-agent-outcome! db sid tid finished)
             (catch Exception e
               (tel/log! {:level :warn
                          :id ::agent-outcome-failed
                          :data {:session-id sid :error-class (.getName (class e))}}))))
      (do
        ;; Regression, user report: a leader turn that failed left its children at work, and no
        ;; turn read their results. A gateway that stops keeps the team for its next start.
        (when (and (contains? #{"failed" "cancelled"} (:status patch))
                   (not (contains? #{:gateway-shutdown :gateway-drain}
                                   (some-> (turn-record sid tid) :cancel-token cancellation/cancel-reason))))
          (stop-team! db sid (if (= "failed" (:status patch)) :parent-failed :parent-cancel)))
        (archive-terminal-turn! sid tid patch)))))

(defn- turn-terminal-payload
  "Payload for a TERMINAL turn event (`turn.completed` / `turn.failed` /
   `turn.cancelled`), carrying the SAME `idempotency_key` correlation id that
   `turn.started` stamps.

   Channels reconcile their optimistic bubble against the terminal event
   INDEPENDENTLY of the blocking submit/attach worker (the TUI's
   `:sync-turn-terminal`), and a tab whose submit ack is still in flight knows
   only the correlation id it minted - never the gateway turn id. Emitting the
   terminal without that id made the whole independent path unreachable in
   exactly the case it exists for: the spinner kept running and the answer
   painted late, when the stranded worker finally returned."
  ([sid tid status] (turn-terminal-payload sid tid status (read-turn-record (turn-record sid tid))))
  ([sid tid status completion]
   (let [turn
         (merge (turn-record sid tid) completion)

         key
         (:idempotency_key turn)

         ;; A failed turn ships its settled content and reason, so the event alone
         ;; describes the failure. A completed turn ships its visual prose together
         ;; with the semantic speech projection. The terminal frame can overtake a
         ;; client's throttled body deltas (notably in browsers), so speech alone
         ;; would settle the bubble with a footer but no visible answer until transcript
         ;; persistence catches up. Code/tool payloads remain transcript-only.
         ;; A leader stop ships its notice: without it a client says a user cancelled.
         content
         (not-empty (if (= "failed" status)
                      (vec (:content turn))
                      (filterv #(or (contains? #{"prose" "speech" "conversation" "visual" "silence"
                                                 "notice"}
                                               (get % "type"))
                                    (content/leader-cancel-notice? %))
                        (:content turn))))

         error
         (when (= "failed" status)
           (not-empty (some-> (:error turn)
                              str)))]

     (cond-> {:turn_id tid
              :status status
              :request_kind (or (:request_kind turn) "user")
              :subagent (boolean (agents/info (lp/db-info) sid))}
       key
       (assoc :idempotency_key key)

       content
       (assoc :content content)

       error
       (assoc :error error)))))

(defn turn-answer-text
  "Plain-text projection of ONE finished turn's answer content, or nil.

   Read the single terminal archive; this never loads the whole transcript.
   Used by push notifications after the terminal event is appended."
  [sid tid]
  (try (some-> (:content (read-turn-record (turn-record sid tid)))
               content/text-projection
               str/trim
               not-empty)
       (catch Throwable _ nil)))

(defn newest-answer-text
  "Plain-text projection of this session's NEWEST settled answer, or nil.

   [[turn-answer-text]] answers for a turn the caller can name - the push tap
   reads that id off the event it just fired on. A client that alerts from
   POLLING holds no turn id, so the newest row is read here: a one-turn
   transcript page, never the whole session. A Council turn is never that
   answer - it does not advance `answer_count`, so no banner is about one."
  [sid]
  (try (let [turn (last (:turns (transcript-page sid {:limit 1})))]
         (when-not (= "council" (get turn "request_kind"))
           (some-> (get turn "content")
                   content/text-projection
                   str/trim
                   not-empty)))
       (catch Throwable _ nil)))

(defn- record-metrics!
  [sid {:keys [tokens cost duration-ms status]}]
  (let [input
        (long (or (get tokens "input") 0))

        output
        (long (or (get tokens "output") 0))

        cost-total
        (double (or (get cost "total_cost") 0.0))

        duration
        (long (or duration-ms 0))

        failed?
        (contains? #{:error :cancelled} status)]

    (swap! metrics (fn [m]
                     (-> m
                         (update :turns-total inc)
                         (update :turns-failed (if failed? inc identity))
                         (update :tokens-input + input)
                         (update :tokens-output + output)
                         (update :cost-total + cost-total)
                         (update :duration-ms-total + duration)
                         (update-in
                           [:per-session (str sid)]
                           (fnil (fn [s]
                                   (-> s
                                       (update :turns inc)
                                       (update :tokens-input + input)
                                       (update :tokens-output + output)
                                       (update :cost-total + cost-total)))
                                 {:turns 0 :tokens-input 0 :tokens-output 0 :cost-total 0.0})))))))

;; Turn execution

(declare drain-next-queued!
         drop-cancelled-backlog!
         next-drainable-turn
         pause-queue!
         resume-queue!
         after-turn-terminal!)

(def ^:private TURN_STALL_TIMEOUT_MS
  "Daemon backstop: force-cancel a turn wedged with NO meaningful progress for
   this long. Set ABOVE svar's 5-minute semantic stream timeout so it fires ONLY
   when svar's own idle/semantic stream watchdogs miss a stalled connection — the
   'calling the provider… 8m, nothing moving' hang that freezes the session's
   turn queue. Gated on [[stall-exempt-phases]] (NOT just `:provider-call`) so a
   long tool or code execution phase is never force-cancelled, while a
   wedge in ANY engine/provider-internal phase — including the between-iteration
   `:iteration-final` gap where the next provider call is built / auth headers
   refreshed — is still caught. Without this, such a wedge emits no terminal
   event, so the turn never finishes and the queued backlog never drains."
  (* 6 60 1000))

(def ^:private TURN_FIRST_OUTPUT_TIMEOUT_MS
  "Backstop for a started turn with no output while no provider call has named its
   own window. Each provider call supplies a window past Svar's worst case for one
   attempt, and each Svar re-send starts a new one. Reaching this backstop is
   terminal; the gateway never replays a failed turn."
  120000)

(def ^:private first-output-exempt-phases
  "Phases where a started turn may legitimately still owe its first output:
   queueing for the process-wide execution permit behind another session's turn is
   waiting, not wedging. Such a turn is still held to the full
   [[TURN_STALL_TIMEOUT_MS]]. A `:slash` turn runs a local command or an automation
   callback and calls no provider, so it owes no model output at all."
  #{:awaiting-permit :slash})

(defn- stall-detail-text
  "What the watchdog actually observed, recorded by it on the shared `stall` atom.
   The failure the user reads must name the real idle time and phase — quoting
   [[TURN_STALL_TIMEOUT_MS]] told a turn killed at the first-output ceiling that it
   had waited six minutes."
  [stall]
  (or (:stall-detail (some-> stall
                             deref))
      (str "no new output for " (fmt/format-duration TURN_STALL_TIMEOUT_MS))))

(defn- stall-attribution
  "WHO went quiet: the provider and model named by the live `:provider-call`
   marker, as `\"<provider> / <model>\"`. nil when the turn died before reaching a
   provider at all — attribution is stamped BY that marker, so there is nothing
   truthful to say before it."
  [stall]
  (let [{:keys [provider model]}
        (some-> stall
                deref)

        p
        (some-> provider
                name
                str/trim
                not-empty)

        m
        (some-> model
                str
                str/trim
                not-empty)]

    (cond (and p m) (str p " / " m)
          :else (or p m))))

(defn- stall-reached-provider?
  "Whether this turn ever got as far as the provider. The `:provider-call` marker
   is what stamps attribution, and streamed output can only have come from a
   provider — so before either of those, the turn stalled with NO provider
   involved at all: queueing for the execution permit, or building/entering its
   own session engine."
  [stall]
  (let [{:keys [provider produced?]} (some-> stall
                                             deref)]
    (boolean (or provider produced?))))

(defn- stall-command
  "The label of the local command that the turn of `stall` runs, from its `:slash`
   marker: a slash command or the `extension/key` of an automation callback. nil
   when the turn runs no command."
  [stall]
  (:command (some-> stall
                    deref)))

(defn- stall-phase-text
  "Plain words for the phase a stalled turn was in."
  [phase]
  (case phase
    :slash
    "while the command ran"

    (:provider-call :provider-retry-reset :provider-fallback)
    "while waiting for the model to answer"

    :reasoning
    "while the model was thinking"

    (:content :assistant-prose)
    "while the model was writing its answer"

    :response-parse
    "while Vis read the answer"

    :iteration-final
    "between two steps"

    :awaiting-permit
    "while waiting for another turn to finish"

    :engine-start
    "while Vis prepared the session"

    (if phase (str "in the " (name phase) " step") "before any progress")))

(def ^:private stall-next-step
  "What a reader can do after the watchdog stopped a turn that reached a provider."
  "NEXT STEP: send \"continue\" to try again. If it happens again, switch to another model.")

(defn- stall-failure-text
  "The stall failure a human reads. `Provider stream stalled: no output for
   362142ms in phase :provider-call` named the symptom and nothing else, so the
   card could not say that it was github-copilot / claude-opus-5 whose
   connection died — the log knew, the turn did not. It also gave the reader raw
   milliseconds and an engine phase instead of a duration and a next step.

   A turn that never reached a provider must not blame one either: a turn parked
   on its own session's wedged engine died with `Provider stream stalled: no
   output for 360047ms in phase :awaiting-permit`, sending the reader after a
   network that was never touched.

   A turn that runs a local command names that command (#490): a model-free
   automation callback died as `Provider stopped responding ... switch to another
   model`."
  [stall]
  (let [who
        (stall-attribution stall)

        command
        (stall-command stall)]

    (cond (stall-reached-provider? stall) (str "Provider stopped responding" (when who
                                                                               (str " (" who ")"))
                                               ": " (stall-detail-text stall)
                                               ". Vis stopped the turn. " stall-next-step)
          command (str "The command "
                       command
                       " did not end: "
                       (stall-detail-text stall)
                       ". Vis stopped the turn.")
          :else (str "Turn stalled before reaching the provider: "
                     (stall-detail-text stall)
                     ". NEXT STEP: send your message again."))))

(defn- stall-failure-code
  "The error code of a stalled turn: `provider_stream_stalled` after the provider,
   `command_stalled` while a local command ran, else `turn_stalled`. An automation
   retries only `turn_stalled`: no model output and no command means that nothing ran."
  [stall]
  (cond (stall-reached-provider? stall) "provider_stream_stalled"
        (stall-command stall) "command_stalled"
        :else "turn_stalled"))

(def ^:private stall-exempt-phases
  "Phases where a running turn may legitimately produce no chunk for a long time:
   shell or code execution, Activity waits and local recording transcription. The
   watchdog never cancels these phases. Other phases (provider-call, reasoning/content streaming,
   response-parse, and the between-iteration `:iteration-final` gap) are
   engine/provider-internal and must never sit idle for `TURN_STALL_TIMEOUT_MS`."
  #{:form-start :form-activity :form-result :tool-start :bash-run :bash-bg :running-block
    :attachment-transcription})

(def ^:private provider-attempt-phases
  "Markers that start a provider attempt with no output yet: the call itself, a
   Svar re-send after a broken stream, and a switch to another provider."
  #{:provider-call :provider-retry-reset :provider-fallback})

(def ^:private stall-lifecycle-phases
  "Phases whose chunks are engine LIFECYCLE markers, not model output. `loop`
   emits `{:phase :provider-call}` the moment it STARTS the call, so counting it
   as output made a turn that never received one token look like a producing turn:
   it kept the full cancel grace and the full [[TURN_STALL_TIMEOUT_MS]] ceiling.
   The marker still moves the idle deadline — the wait legitimately begins there —
   it just no longer claims the model said anything. Output already produced by an
   earlier iteration remains turn-level progress. Every provider attempt marker is
   such a marker. So is `:slash`: it starts a local command, and no model wrote it."
  (conj provider-attempt-phases :attachment-transcription :slash))

(def ^:private provider-stream-phases
  "Chunks of a live provider stream: text deltas, the empty transport heartbeats
   among them, the `:tool-input` sign that the model writes a native tool call and
   the `:provider-thinking` keepalive of thinking that sends no text."
  #{:reasoning :content :tool-input :provider-thinking})

(def ^:private PROVIDER_WAIT_NOTICE_MS
  "Model silence in one provider attempt before channels name the wait: the model,
   the silence, the connection state and the time left until Svar's next watchdog."
  20000)

(def ^:private PROVIDER_ALIVE_WINDOW_MS
  "A stream event this recent, inside the silence, shows a live connection. Hidden
   thinking sends only keepalives, about 30 seconds apart, so the window is twice that."
  60000)

(def ^:private PROVIDER_WAIT_REFRESH_MS
  "Repeat interval of an unchanged wait notice. The event is not stored, so a
   channel that connects during the wait gets it with the next repeat."
  10000)

(def ^:private PROVIDER_WAIT_DRIFT_MS
  "Change of the deadline estimate that sends a new wait notice at once."
  2000)

(defn- provider-attempt
  "The provider attempt that an attempt marker opens. `:started-ms` is when Svar
   sends the request; a re-send first waits its announced delay. `:retry?` says
   if Svar can still re-send the attempt when its watchdog closes it."
  [{:keys [attempt]} {:keys [phase iteration reason resend-limits started-at-ms delay-ms] :as chunk}
   now]
  (let [sent
        (:attempt chunk)

        allowed
        (:max-retries chunk)]

    (cond-> (merge (when-not (= :provider-call phase)
                     (select-keys attempt [:iteration :reason :resend-limits]))
                   {:started-ms (case phase
                                  :provider-call
                                  (long (or started-at-ms now))

                                  :provider-retry-reset
                                  (+ (long now) (long (or delay-ms 0)))

                                  (long now))
                    :retry? (or (not= :provider-retry-reset phase)
                                (not (number? sent))
                                (not (number? allowed))
                                (< (long sent) (long allowed)))})
      (some? iteration)
      (assoc :iteration iteration)

      (some? reason)
      (assoc :reason reason)

      (some? resend-limits)
      (assoc :resend-limits resend-limits))))

(defn- advance-turn-stall-state
  "Records the live phase, but moves the deadline only for real progress.
   Streaming callbacks carry cumulative text plus `:delta`; an empty delta is
   an SSE heartbeat/no-op and must not keep a wedged turn alive.

   `:produced?` is stricter than the deadline: only actual model output sets it,
   never a [[stall-lifecycle-phases]] marker. It is the flag that separates a turn
   the provider is answering slowly from one it never answered at all.
   `:call-output?` is the same flag for the current provider attempt, which each
   [[provider-attempt-phases]] marker starts again.

   `:attempt` follows the live provider attempt for the wait notice: the last
   stream event, heartbeats included (`:byte-ms`), the last model output
   (`:output-ms`, `:output-phase`), the last keepalive of hidden thinking
   (`:thinking-ms`), answer output after which Svar no longer re-sends
   (`:answer?`) and the end of the stream (`:done?`). Hidden thinking moves the
   deadline, but it is not output.

   `:command` is the label of the local command that a `:slash` marker starts. That
   marker can carry `:stall-timeout-ms`: the deadline of an automation callback owns
   the wait, and the watchdog stays behind it."
  [state chunk now]
  (let [phase
        (:phase chunk)

        meaningful?
        (or (not (contains? chunk :delta)) (seq (:delta chunk)) (:done? chunk))

        thinking?
        (= :provider-thinking phase)

        output?
        (and meaningful? (not thinking?) (not (contains? stall-lifecycle-phases phase)))

        provider-call?
        (= :provider-call phase)

        stream?
        (and (contains? provider-stream-phases phase) (some? (:attempt state)))

        answer?
        (or (= :tool-input phase) (and (= :content phase) (seq (:delta chunk))))

        state
        (cond-> (assoc state :phase phase)
          provider-call?
          (-> (dissoc :first-output-timeout-ms :stall-timeout-ms)
              (update :produced? boolean))

          (contains? provider-attempt-phases phase)
          (merge {:call-output? false :attempt (provider-attempt state chunk now)}))]

    (cond-> state
      ;; Provider calls may carry a wider provider-owned prefill envelope. Keep
      ;; it with the lifecycle marker so the gateway backstop cannot undercut
      ;; the request watchdog that actually owns the network phase.
      (some? (:first-output-timeout-ms chunk))
      (assoc :first-output-timeout-ms (long (:first-output-timeout-ms chunk)))

      (some? (:stall-timeout-ms chunk))
      (assoc :stall-timeout-ms (long (:stall-timeout-ms chunk)))

      ;; Attribution is stamped by the `:provider-call` marker and kept: the
      ;; streaming chunks that follow carry none of their own, and the failure
      ;; card must still be able to name the connection that went silent.
      (:provider chunk)
      (assoc :provider (:provider chunk))

      (:model chunk)
      (assoc :model (:model chunk))

      (:slash chunk)
      (assoc :command (:slash chunk))

      meaningful?
      (assoc :last-ms now)

      output?
      (merge {:produced? true :call-output? true})

      stream?
      (assoc-in [:attempt :byte-ms] now)

      (and stream? output?)
      (update :attempt assoc :output-ms now :output-phase phase)

      (and stream? thinking?)
      (assoc-in [:attempt :thinking-ms] now)

      (and stream? answer?)
      (assoc-in [:attempt :answer?] true)

      (and stream? (:done? chunk))
      (assoc-in [:attempt :done?] true))))

(defn- provider-in-flight?
  "True while the provider attempt of this stall state still streams: its marker
   or a stream chunk is the live phase, and the stream has not ended."
  [{:keys [phase attempt]}]
  (and (some? attempt)
       (not (:done? attempt))
       (or (contains? provider-attempt-phases phase) (contains? provider-stream-phases phase))))

(defn- provider-wait-notice
  "Ephemeral `provider-wait` progress payload for a provider attempt whose model
   has been silent for [[PROVIDER_WAIT_NOTICE_MS]], or nil. `:connection` is
   `alive` when stream events arrived during the silence. `:deadline-in-ms` is
   the time left until Svar's next watchdog. It then re-sends the request
   (`retry`) or ends it (`timeout`)."
  [{:keys [attempt model] :as state} now]
  (let [{:keys [iteration started-ms byte-ms output-ms answer? retry? resend-limits]}
        attempt

        quiet-since
        (or output-ms started-ms)

        silent-ms
        (when quiet-since (- (long now) (long quiet-since)))]

    (when (and (provider-in-flight? state)
               silent-ms
               (>= (long silent-ms) (long PROVIDER_WAIT_NOTICE_MS)))
      (let [deadline
            (svar/watchdog-deadline-ms resend-limits attempt now)

            alive?
            (and byte-ms
                 (> (long byte-ms) (long quiet-since))
                 (< (- (long now) (long byte-ms)) (long PROVIDER_ALIVE_WINDOW_MS)))]

        (cond-> {:progress "provider-wait"
                 :silent-ms silent-ms
                 :connection (if alive? "alive" "silent")
                 :awaiting-output (nil? output-ms)}
          (some? iteration)
          (assoc :iteration iteration)

          (some? model)
          (assoc :model (str model))

          deadline
          (merge {:deadline-in-ms (- (long deadline) (long now))
                  :deadline-action (if (and retry? (not answer?)) "retry" "timeout")}))))))

(defn- provider-wait-due?
  "True when the wait notice must go out now: it is new, or its attempt,
   connection or deadline changed, or [[PROVIDER_WAIT_REFRESH_MS]] passed since
   it last went out."
  [shown notice started-ms now]
  (let [{prior :notice at :ms prior-started :started-ms}
        shown

        deadline-at
        (fn [n t]
          (some-> (:deadline-in-ms n)
                  (+ (long t))))

        before
        (when shown (deadline-at prior at))

        after
        (deadline-at notice now)]

    (boolean (or (nil? shown)
                 (not= prior-started started-ms)
                 (not= (:connection prior) (:connection notice))
                 (not= (:deadline-action prior) (:deadline-action notice))
                 (not= (some? before) (some? after))
                 (and before
                      after
                      (> (Math/abs (- (long after) (long before))) (long PROVIDER_WAIT_DRIFT_MS)))
                 (>= (- (long now) (long at)) (long PROVIDER_WAIT_REFRESH_MS))))))

(defn- publisher-current?
  [entry tid cancel-token]
  (let [turn (get-in entry [:turns tid])]
    (and turn (not (::run-key turn)) (= tid (:current-turn entry))
         (identical? cancel-token (:cancel-token turn)))))

(defn- step-current?
  "A frame belongs to the publisher and to this step or a later step."
  [sid tid cancel-token iteration]
  (let [{:keys [open-step] :as entry} (session-entry sid)]
    (and (publisher-current? entry tid cancel-token)
         (= tid (:turn-id open-step))
         (or (nil? iteration) (<= (:iteration open-step) iteration)))))

(defn- publish-provider-wait!
  "Send the provider wait notice of this turn when it is due. When the silence
   ends with output that channels do not draw (a native tool call being
   written), put their provider-call line back. Only the turn watchdog thread
   calls this, so `shown`, a volatile with the last notice, needs no lock."
  [sid tid cancel-token state shown now]
  (let [notice
        (provider-wait-notice state now)

        started-ms
        (get-in state [:attempt :started-ms])]

    (cond notice (when (provider-wait-due? @shown notice started-ms now)
                   (append-event! sid "turn.progress" (assoc notice :turn_id tid) {:store? false
                                   :when-current? #(step-current? sid tid cancel-token (:iteration notice))})
                   (vreset! shown {:notice notice :started-ms started-ms :ms now}))
          @shown (do (vreset! shown nil)
                     (when (and (provider-in-flight? state)
                                (= :tool-input (get-in state [:attempt :output-phase])))
                       (let [{:keys [iteration reason]}
                             (:attempt state)

                             [type _ payload]
                             (progress-chunk->event {:phase :provider-call
                                                     :iteration iteration
                                                     :reason reason
                                                     :model (:model state)})]

                         (append-event! sid type (assoc payload :turn_id tid) {:store? false
                                                                             :when-current? #(step-current? sid tid cancel-token iteration)})))))))

(defonce ^:private turn-terminal-claims
  ;; `[sid tid]` -> the claim key of the run that owns the turn's one terminal
  ;; landing. The token identity prevents racing worker/watchdog/cancel paths
  ;; from publishing more than one terminal event.
  (java.util.concurrent.ConcurrentHashMap.))

(defn- turn-terminal-claim-key
  "Identity of ONE run of a turn. Every launch mints a fresh cancellation token
   (`drain-next-queued!`, `submit-turn!`), so the token's flag atom identifies
   the run; a token-less turn falls back to a shared sentinel."
  [cancel-token]
  (or (cancellation/cancellation-atom cancel-token) ::untokened-turn))

(defn- current-turn-run?
  "True when `cancel-token` belongs to the turn's live run. A turn removed from
   the registry cannot pin a session and is treated as live."
  [sid tid cancel-token]
  (if-let [turn (turn-record sid tid)]
    (= (turn-terminal-claim-key cancel-token)
       (or (::run-key turn) (turn-terminal-claim-key (:cancel-token turn))))
    true))

(defn- take-turn-terminal!
  "Choose one terminal owner for the live run: either a landing or a park.
   Recheck the run under the same per-turn transition that records the winner."
  [sid tid cancel-token park?]
  (and (current-turn-run? sid tid cancel-token)
       (let [^java.util.concurrent.ConcurrentHashMap claims turn-terminal-claims
             run-key (turn-terminal-claim-key cancel-token)
             winner (if park? [::parked run-key] run-key)
             taken? (volatile! false)]
         (.compute claims [(sid-key sid) tid]
                   (reify java.util.function.BiFunction
                     (apply [_ _ prev]
                       (if (and (not= prev run-key)
                                (not= prev [::parked run-key])
                                (current-turn-run? sid tid cancel-token))
                         (do (vreset! taken? true) winner)
                         prev))))
         @taken?)))

(defn- claim-turn-terminal!
  "Claim the right to publish the terminal record and event, once per run."
  [sid tid cancel-token]
  (take-turn-terminal! sid tid cancel-token false))

#_{:clj-kondo/ignore [:unused-private-var]}

(defn- release-turn-terminal-claim!
  "Forget `tid`'s terminal claim. Used only to isolate tests; production turns are
   single-use and are never re-queued under the same id."
  [sid tid]
  (.remove ^java.util.concurrent.ConcurrentHashMap turn-terminal-claims [(sid-key sid) tid])
  nil)

(def ^:private CANCEL_TERMINAL_GRACE_MS
  "How long a cancelled turn's worker gets to land its OWN terminal before the
   backstop lands one for it.

   A worker unwinding on a fired token normally finishes in milliseconds. When it
   does not, it is stuck somewhere `cancel!` cannot reach (the observed case: the
   between-turns Python GC parked on a GIL held by another session's shell), and
   the terminal event sits BEHIND that park — so the session stays pinned to a
   turn nobody is running and its queued backlog never drains."
  30000)

(def ^:private SILENT_CANCEL_TERMINAL_GRACE_MS
  "Grace for a cancelled turn whose engine never produced ONE chunk.

   A user stop lands empty content either way, so a turn that never streamed has
   nothing for its worker to flush and no open block to close. All the full grace
   buys such a turn is half a minute of \"Vis is cancelling\" on screen after the
   user already pressed stop — the observed wedge: a turn that sat 3m47s without
   a single iteration, then took the whole 30s backstop to settle. The terminal
   claim still guarantees exactly one landing if the worker thaws mid-grace."
  2000)

(defn- cancel-terminal-grace-ms
  "How long THIS cancelled turn's worker may keep its own terminal: the full
   [[CANCEL_TERMINAL_GRACE_MS]] once it has produced output or runs a local command,
   whose callback must settle, and the much shorter
   [[SILENT_CANCEL_TERMINAL_GRACE_MS]] while it has done neither."
  ^long [stall]
  (if (or (:produced? (some-> stall
                              deref))
          (stall-command stall))
    (long CANCEL_TERMINAL_GRACE_MS)
    (long SILENT_CANCEL_TERMINAL_GRACE_MS)))

(defn- condemn-stuck-turn-env!
  [sid tid]
  ;; The forced terminal owner calls this before archive can hand the entry off.
  (when (= tid (:current-turn (session-entry sid)))
    (try (loop-env/condemn-env! sid) (catch Throwable _ nil))))

(defn- start-cancel-terminal-backstop!
  "Daemon backstop for ONE cancelled turn: if `tid` is still the session's current
   turn and nobody has landed its terminal `grace-ms` after the cancel, land
   `turn.cancelled` here and drain the queue.

   This is the last line of defence for a wedged worker: the stall watchdog only
   fires `cancel!`, and a thread parked in uninterruptible native code (or any
   post-engine cleanup) ignores it forever.

   Once the grace elapses, `release-capacity!` abandons the worker's process-wide
   execution slot even if another terminal path already moved the session on.
   Launched workers pass a one-shot lease, so a worker that later thaws cannot
   release the semaphore twice. Callers that own no execution slot use five args."
  ([sid tid cancel-token grace-ms land!]
   (start-cancel-terminal-backstop! sid
                                    tid
                                    cancel-token
                                    grace-ms
                                    land!
                                    (fn []
                                      nil)))
  ([sid tid cancel-token grace-ms land! release-capacity!]
   (doto (Thread.
           ^Runnable
           (fn []
             (try (Thread/sleep (long grace-ms))
                  ;; Capacity cannot wait behind the terminal landing itself:
                  ;; persistence, fan-out, or engine condemnation may also be
                  ;; the code that is wedged. The one-shot lease makes this
                  ;; safe if the worker's own `finally` wins at the same time.
                  (try (release-capacity!) (catch Throwable _ nil))
                  (when (= tid (:current-turn (session-entry sid)))
                    (diagnostics/capture!
                      {:session-id sid :turn-id tid :reason :cancel-backstop :grace-ms grace-ms})
                    (tel/log! :warn
                              ["gateway: cancelled turn never landed a terminal — backstopping" tid
                               (str grace-ms "ms after cancel")])
                    (land! sid tid cancel-token #(condemn-stuck-turn-env! sid tid)))
                  (catch InterruptedException _ nil)
                  (catch Throwable _ nil)))
           (str "gateway-turn-cancel-backstop-" tid))
     (.setDaemon true)
     (.start))
   nil))

(def ^:private TURN_LAUNCH_TIMEOUT_MS
  "How long a LAUNCHED turn may report NO worker activity at all — not a phase,
   not even the stamp the worker writes before it queues for an execution permit
   — before it is declared orphaned.

   `turn.started` is on the wire and `:current-turn` points at the turn the
   moment `launch-turn-worker!` runs, but EVERYTHING that could finish it lives
   in the worker body. When that body never begins — a throw between the started
   event and the worker future, a cancel racing the launch that no hook observed,
   a drain path whose exception a daemon thread swallowed — nothing ever lands a
   terminal: the session sits on a spinner that cannot be answered, retried or
   cancelled. Entering the body takes microseconds, so a minute is pure slack."
  60000)

(def ^:private TURN_WATCHDOG_TICK_MS
  "Longest sleep of the turn watchdog between two checks. One second keeps the
   provider wait notice on time."
  1000)

(def ^:private TURN_SUSPEND_GAP_MS
  "How much later than its sleep a watchdog tick can arrive before the watchdog
   counts the excess as a host or process suspension. A suspended host (macOS
   sleep, a stopped process) runs no turn code and no watchdog tick. The wall
   clock continues, so the next tick sees a large gap."
  5000)

(defn- suspension-credit-ms
  "Milliseconds of suspension to remove from the idle time of a turn. `gap-ms`
   is the wall-clock time between two watchdog ticks and `idle-ms` the idle time
   that is not yet excused. A tick that is late by more than
   [[TURN_SUSPEND_GAP_MS]] excuses the late part, but never more than `idle-ms`."
  [gap-ms check-ms idle-ms]
  (let [late-ms (- (long gap-ms) (long check-ms))]
    (if (> late-ms (long TURN_SUSPEND_GAP_MS)) (max 0 (min late-ms (long idle-ms))) 0)))

(defn- turn-stall-decision
  [{:keys [phase started? produced? call-output? first-output-timeout-ms stall-timeout-ms]} idle-ms]
  (let [owes-output?
        (and started? (not (contains? first-output-exempt-phases phase)))

        silent?
        (and owes-output? (not produced?))

        ;; A later provider call keeps its own first-output window: the stall
        ;; ceiling would cancel the turn before Svar's own deadlines fire.
        awaiting-output?
        (and owes-output? (not call-output?))

        ceiling-ms
        (long (cond (not started?) TURN_LAUNCH_TIMEOUT_MS
                    silent? (or first-output-timeout-ms TURN_FIRST_OUTPUT_TIMEOUT_MS)
                    (and awaiting-output? first-output-timeout-ms) first-output-timeout-ms
                    :else (or stall-timeout-ms TURN_STALL_TIMEOUT_MS)))]

    {:awaiting-output? awaiting-output?
     :ceiling-ms ceiling-ms
     :tripped? (and (or (not started?) (not (contains? stall-exempt-phases phase)))
                    (>= (long idle-ms) ceiling-ms))}))

(defn- turn-watchdog-live?
  "True while THIS run of `tid` still owes the session a terminal.

   The session pin is the primary signal, but a turn whose record still says
   `running` is unfinished even when something else took the `:current-turn`
   slot — and that clash is exactly how a turn ends up with `turn.started` and no
   terminal. Guarding on the pin ALONE let the watchdog exit silently and leave
   the orphan behind."
  [sid tid cancel-token]
  (let [entry
        (session-entry sid)

        turn
        (get-in entry [:turns tid])]

    (and (current-turn-run? sid tid cancel-token)
         (or (= tid (:current-turn entry)) (= "running" (:status turn))))))

(defn- persist-forced-terminal!
  "Settle the canonical durable turn when a watchdog or cancellation backstop
   owns the terminal but the worker cannot reach its own write.

   The running row normally already exists. A turn cancelled before `lp/send!`
   began has no row yet, so create that same canonical id as running and settle it
   immediately. A concurrent creator may win the insert; the second compare-and-set
   then lands this claimed terminal. Persistence failure is logged but never leaves
   the in-memory session pinned."
  [sid tid opts]
  (let [db-info
        (lp/db-info)

        turn
        (turn-record sid tid)]

    (try (let [landed? (or (persistance/db-update-session-turn! db-info tid opts)
                           (do (try (persistance/db-store-session-turn!
                                      db-info
                                      (cond-> {:parent-session-id sid
                                               :session-turn-id tid
                                               :user-request (:request turn)
                                               :request-kind (or (:request_kind turn) :user)
                                               :council-entry-id (get-in turn [:council :entry_id])
                                               :status :running}
                                        (seq (:attachments turn))
                                        (assoc :attachments (:attachments turn))))
                                    (catch Throwable _ nil))
                               (persistance/db-update-session-turn! db-info tid opts)))]
           (when-not landed? (tel/log! :warn ["gateway: forced terminal was not persisted" tid]))
           (boolean landed?))
         (catch Throwable t
           (tel/log! :error ["gateway: forced terminal persistence failed" tid (ex-message t)])
           false))))

(defn- fail-orphaned-turn!
  "Land `turn.failed` for a turn nobody else finished. Claim-guarded, so it is a
   no-op the instant a real terminal exists.

   Reported as a STALL-class failure (`:stalled? true`), never a user stop. The
   failed request remains terminal and any distinct queued backlog is held for an
   explicit resume. `code` is the error code of the card, `turn_failed` by default."
  ([sid tid cancel-token reason] (fail-orphaned-turn! sid tid cancel-token reason "turn_failed"))
  ([sid tid cancel-token reason code] (fail-orphaned-turn! sid tid cancel-token reason code nil))
  ([sid tid cancel-token reason code before-land!]
   (when (claim-turn-terminal! sid tid cancel-token)
     (when before-land! (before-land!))
     (tel/log! :error ["gateway: orphaned turn — landing turn.failed" tid reason])
     (let [block (content/error code reason false)]
       (persist-forced-terminal!
         sid
         tid
         {:status :error :content [block] :error block :prior-outcome :error})
       (finish-turn! sid
                     tid
                     {:status "failed"
                      :role "assistant"
                      :content [block]
                      :error reason
                      :completed_at (util/now-ms)})
       (append-event! sid
                      "turn.failed"
                      (turn-terminal-payload sid tid "failed" {:content [block] :error reason})))
     (emit-context-updated! sid)
     (after-turn-terminal! sid tid {:failed? true :cancel-token cancel-token :stalled? true})
     true)))

(defn- publish-extension-readiness!
  "Publish a changed readiness mark after a second. Do not change the stall clock."
  [sid tid cancel-token stall shown now]
  (let [{:keys [phase extension-readiness]} @stall]
    (if-not (and (= phase :engine-start) extension-readiness)
      (vreset! shown nil)
      (let [{:keys [stage package since-ms] :as wait} @extension-readiness
            notice (cond (and wait (not= wait @shown) (or @shown (>= (- now since-ms) 1000)))
                         {:progress "extension-readiness"
                          :extension-wait (cond-> {:stage (name stage) :since-ms since-ms}
                                            package (assoc :package package))}
                         (and (nil? wait) @shown) {:progress "starting"})]
        (when (and notice
                   (append-event! sid "turn.progress" (assoc notice :turn_id tid)
                                  {:store? false
                                   :when-current? #(and (= :engine-start (:phase @stall))
                                                        (= wait @extension-readiness)
                                                        (not (cancellation/cancelled? cancel-token))
                                                        (step-current? sid tid cancel-token nil))}))
          (vreset! shown wait))))))

(defn- start-turn-stall-watchdog!
  "Daemon thread guarding ONE turn from `turn.started` — not from its first chunk
   — until a terminal exists for it.

   While the turn still owes a terminal ([[turn-watchdog-live?]]) it polls the
   shared `stall` atom (`run-turn!` records the live phase, the last
   meaningful-progress wall-clock, and whether the model has produced anything at
   all; the worker stamps `:started?` the moment its body begins). Three ceilings:

     - a turn whose worker body NEVER began trips after
       [[TURN_LAUNCH_TIMEOUT_MS]] — the orphaned launch;
     - a started turn whose current provider attempt has shown NO output trips
       after that call's first-output window, or [[TURN_FIRST_OUTPUT_TIMEOUT_MS]]
       before any output — the provider that never answered;
     - a started turn that streamed and then went quiet in a non-exempt phase
       trips after that call's stall window, or [[TURN_STALL_TIMEOUT_MS]] — the
       stalled provider stream.

   Tripping cancels the token, closing the in-flight stream so the blocked worker
   unwinds and the queue drains. A wedged worker can ignore `cancel!` forever
   (uninterruptible native code) — and a launch that never produced a worker has
   nothing to unwind at all — so the watchdog then GUARANTEES the terminal: if
   nobody landed one within this turn's [[cancel-terminal-grace-ms]] it lands
   `turn.failed` itself. Every `turn.started` therefore ends in a terminal event.

   It also sends notices while a turn waits for extensions ([[publish-extension-readiness!]])
   or the model has not responded ([[publish-provider-wait!]]).

   Host suspension is not inactivity. When a tick arrives much later than its
   sleep ([[suspension-credit-ms]]), the watchdog removes the late part from the
   idle time until the turn makes progress again. A resumed turn thus gets its
   full window, and a hang while the host is awake still trips.

   Self-terminating: exits as soon as the turn no longer owes a terminal."
  [sid tid cancel-token stall]
  (let [check-ms
        (-> (min (long TURN_STALL_TIMEOUT_MS)
                 (long TURN_FIRST_OUTPUT_TIMEOUT_MS)
                 (long TURN_LAUNCH_TIMEOUT_MS))
            (quot 8)
            (max 25)
            (min (long TURN_WATCHDOG_TICK_MS)))

        shown-wait
        (volatile! nil)

        shown-readiness
        (volatile! nil)

        ;; Wall clock of the previous tick, and the suspension excused since the
        ;; progress stamp `:last-ms`. Only this thread reads or writes them.
        tick-ms
        (volatile! (util/now-ms))

        excused
        (volatile! {:last-ms nil :ms 0})]

    (doto
      (Thread.
        ^Runnable
        (fn []
          (try
            (loop []

              (Thread/sleep check-ms)
              (when (turn-watchdog-live? sid tid cancel-token)
                (let [{:keys [phase last-ms started?] :as stall-state}
                      @stall

                      now
                      (util/now-ms)

                      last-ms
                      (long (or last-ms 0))

                      excused-ms
                      (let [{prior-last :last-ms prior-ms :ms}
                            @excused

                            prior-ms
                            (if (= prior-last last-ms) (long prior-ms) 0)]

                        (+ prior-ms
                           (suspension-credit-ms (- now (long @tick-ms))
                                                 check-ms
                                                 (- now last-ms prior-ms))))

                      _
                      (do (vreset! tick-ms now) (vreset! excused {:last-ms last-ms :ms excused-ms}))

                      idle-ms
                      (- now last-ms excused-ms)

                      {:keys [awaiting-output? tripped?]}
                      (turn-stall-decision stall-state idle-ms)]

                  (if tripped?
                    (let [idle
                          (or (fmt/format-duration idle-ms) "0ms")

                          detail
                          (cond (not started?) (str "no worker activity for " idle)
                                awaiting-output? (str "no response for " idle
                                                      " " (stall-phase-text phase))
                                :else (str "no new output for " idle " " (stall-phase-text phase)))

                          _
                          (swap! stall assoc :stalled? true :stall-detail detail)

                          reason
                          (if started?
                            (stall-failure-text stall)
                            (str "turn never started running: " detail))]

                      (diagnostics/capture! {:session-id sid
                                             :turn-id tid
                                             :reason :turn-stall
                                             :phase phase
                                             :idle-ms idle-ms})
                      (tel/log! :warn
                                ["gateway: turn made no progress — force-cancelling" tid reason])
                      (cancellation/cancel! cancel-token
                                            (if started? :stall-watchdog :launch-watchdog))
                      ;; Last line of defence: the cancel normally makes the
                      ;; worker (or the cancel hook) land the terminal. When
                      ;; neither can, land it here — a `turn.started` with no
                      ;; terminal is what wedges a session forever. A turn
                      ;; that produced nothing has nothing to flush, so it
                      ;; gets the short grace.
                      (Thread/sleep (cancel-terminal-grace-ms stall))
                      (when (turn-watchdog-live? sid tid cancel-token)
                        (if started?
                          (fail-orphaned-turn! sid
                                               tid
                                               cancel-token
                                               reason
                                               (stall-failure-code stall)
                                               #(condemn-stuck-turn-env! sid tid))
                          (fail-orphaned-turn! sid tid cancel-token reason))))
                    (do (publish-extension-readiness! sid tid cancel-token stall shown-readiness now)
                        (publish-provider-wait! sid tid cancel-token stall-state shown-wait (util/now-ms))
                        (recur))))))
            (catch InterruptedException _ nil)
            (catch Throwable t
              (tel/log! :error ["gateway: turn watchdog failed" tid (ex-message t)]))))
        (str "gateway-turn-stall-watchdog-" tid))
      (.setDaemon true)
      (.start))
    nil))

(defn- worker-exception-diagnostic
  "Bounded, redacted throwable details; never include exception data or raw throwables."
  [^Throwable throwable]
  (mapv (fn [^Throwable cause]
          (let [message (some-> (.getMessage cause)
                                util/redact-secret-text)]
            {:class (.getName (class cause))
             :message (when message (util/truncate message 4096))
             :stack (mapv #(util/redact-secret-text (str %)) (take 64 (.getStackTrace cause)))}))
        (take 8 (take-while some? (iterate #(.getCause ^Throwable %) throwable)))))

(defn- queued-before-floor?
  [floor turn]
  (and (some? floor) (< (long (or (::queue-epoch turn) 0)) (long floor))))

(defn- left-queued-by-cancel?
  "Do not start a turn from before the last user cancel unless the user resumes it."
  [entry turn]
  (queued-before-floor? (:cancel-floor entry) turn))

(defn- marked-for-next-iteration?
  "True when queued `turn` was marked `next_iteration` (send now)."
  [turn]
  (and (= "queued" (:status turn)) (= "next_iteration" (:deliver turn))))

(defn- queued-turn-input
  "The delivered shape of one queued turn record: what the engine adds to the next
   request and what the step record keeps. Attachments ride in full here; the
   persisted copy keeps metadata only."
  [turn]
  (cond-> {:queued-turn-id (:turn_id turn) :request (:request turn)}
    (:display_request turn)
    (assoc :display-request (:display_request turn))

    (seq (:attachments turn))
    (assoc :attachments (vec (:attachments turn)))

    (seq (:attachment_previews turn))
    (assoc :attachment-previews (vec (:attachment_previews turn)))))

(defn- sent-turn
  [turn into-tid iteration sent-at]
  (-> (apply dissoc turn :attachments :deliver turn-execution-keys)
      (assoc :status "sent" :into_turn_id into-tid :iteration iteration :sent_at sent-at)))

(defn- sent-turn-receipt
  [turn]
  {:extension-id 'com.blockether.vis.internal.gateway.state
   :kind "sent-turn"
   :session-soul-id (:session_id turn)
   :aggregate-key (:turn_id turn)
   :content (wire/canonical
              (assoc (select-keys turn [:turn_id :session_id :status :request :display_request
                                        :attachment_previews :idempotency_key :into_turn_id
                                        :iteration :sent_at :queued_at])
                :created_at (or (:created_at turn) (:queued_at turn))
                :request_kind (or (:request_kind turn) "user")
                :role "assistant"
                :content []))})

(defn- take-marked-queued!
  "Atomically remove every queued turn of `sid` marked `next_iteration`, in queue
   order, for delivery into running turn `into-tid` at step `iteration`. Returns the
   taken rows as [[queued-turn-input]] maps, or nil when nothing was marked.

   The gateway owns this take: the engine asks once per step through its
   `:take-user-input` hook and never keeps a queue of its own. A row the cancel
   gate holds ([[left-queued-by-cancel?]]) stays queued. Every channel drops its
   mirrored row on `turn.queued.sent`; the stored `turn.input` places the messages
   on the step for live viewers and for replay.

   A taken row leaves `:turn-order` (no queue view or turn list shows it again) but
   stays in `:turns` as a terminal `sent` record with its idempotency keys: a replayed
   submit answers that receipt instead of a second delivery, and `get-turn` or an
   attach that missed `turn.queued.sent` still learns where the message went. The
   durable queue write stores the receipt and removes the queued row together."
  [sid into-tid iteration live?]
  (let [taken (volatile! [])
        sent-at (util/now-ms)]
    (update-session! sid
                     (fn [entry]
                       (let [tids (when (live?)
                                    (filterv (fn [tid]
                                               (let [turn (get-in entry [:turns tid])]
                                                 (and (marked-for-next-iteration? turn)
                                                      (not (left-queued-by-cancel? entry turn)))))
                                      (:turn-order entry)))]
                         (vreset! taken (mapv #(get-in entry [:turns %]) tids))
                         (if (seq tids)
                           (let [sent (into {} (map (fn [turn]
                                                     [(:turn_id turn)
                                                      (sent-turn turn into-tid iteration sent-at)]))
                                            @taken)]
                             (-> entry
                                 (update :turns merge sent)
                                 (update ::sent-receipts merge sent)
                                 (update :turn-order #(into [] (remove (set tids)) %))))
                           entry))))
    (when (seq @taken)
      (doseq [turn @taken]
        (when-let [dispose (::cancel-disposer turn)]
          (dispose)))
      ;; The swap above is the one mutation. A failed publication costs a live
      ;; mirror event, never the message: the rows are returned regardless and the
      ;; step record keeps the durable copy.
      (try (doseq [turn @taken]
             (append-event! sid
                            "turn.queued.sent"
                            {:turn_id (:turn_id turn) :into_turn_id into-tid :iteration iteration}))
           (append-event!
             sid
             "turn.input"
             {:turn_id into-tid
              :iteration iteration
              :messages (mapv (fn [turn]
                                (cond-> {:queued_turn_id (:turn_id turn) :request (:request turn)}
                                  (:display_request turn)
                                  (assoc :display_request (:display_request turn))

                                  (seq (:attachment_previews turn))
                                  (assoc :attachment_previews (vec (:attachment_previews turn)))))
                              @taken)}
             {:store? true :when-current? live?})
           (catch Throwable t
             (tel/log! {:level :warn
                        :id ::queued-sent-publish-failed
                        :data {:session-id sid
                               :turn-id into-tid
                               :iteration iteration
                               :turn-ids (mapv :turn_id @taken)
                               :error (ex-message t)}
                        :msg
                        "queue send-now: event publication failed; messages still delivered"})))
      (mapv queued-turn-input @taken))))

(defn- store-resume-row!
  "Store the row that lets the next gateway process resume the running turn `tid`:
   the turn record, the `launch` inputs, `clean?` and the resume count. A clean turn
   stopped at an iteration boundary. Keep its Council activation for pings not yet read.
   The row counts no crash: this process wrote it."
  [sid tid launch clean? publisher-parked?]
  (let [turn (turn-record sid tid)
        activation-id (get-in (session-entry sid) [:council :activation-id])]
    (persistance/db-store-parked-turn!
      (lp/db-info)
      sid
      {:turn-id tid
       :payload {:turn (turn-payload (apply dissoc turn ::resumes turn-execution-keys))
                 :launch (turn-payload (update launch :engine-opts dissoc :resume :hooks))
                 :clean? (boolean clean?)
                 :publisher-parked? (boolean publisher-parked?)
                 :resumes (long (or (::resumes turn) 0))
                 :crashes 0
                 :council-activation-id activation-id}}
      (journal/process-stamp))))

(defn- park-turn!
  "Keep the running turn `tid` for the next gateway process and release its run.
   Park and terminal landing compete for the same claim. If the row write fails,
   the row from the start of the turn stays for forced recovery."
  ([sid tid launch clean?]
   (park-turn! sid tid launch clean? (:cancel-token (turn-record sid tid))))
  ([sid tid launch clean? cancel-token]
   (when-let [turn (turn-record sid tid)]
     (when (let [lock (event-store/lock-for sid)]
             (locking lock
               (when (take-turn-terminal! sid tid cancel-token true)
                 (update-existing-session! sid #(if (and (publisher-current? % tid cancel-token)
                                                          (= tid (get-in % [:open-step :turn-id])))
                                                   (dissoc % :open-step) %))
                 true)))
       (try (store-resume-row! sid tid launch clean? true)
            (tel/log! :info
                      ["gateway: turn parked for the next gateway" tid {:clean? (boolean clean?)}])
            (catch Throwable t
              (tel/log! :error
                        ["gateway: turn not parked; the next gateway resumes it as a forced stop" tid
                         (ex-message t)])))
       (update-existing-session!
         sid
         (fn [entry]
           (if-let [current (get-in entry [:turns tid])]
             (if (and (not (::run-key current)) (identical? cancel-token (:cancel-token current)))
               (update-in entry [:turns tid] assoc ::parked? true ::run-key (Object.))
               entry)
             entry)))
       (when-let [dispose (::cancel-disposer turn)]
         (try (dispose)
              (catch Throwable t
                (tel/log! :warn
                          ["gateway: cancel hook of a parked turn not disposed" tid
                           (ex-message t)]))))))))

(defn- forget-resume-row!
  "Delete the resume row of the turn `tid` once it ends in this process."
  [sid tid]
  (when-not (get-in (session-entry sid) [:turns tid ::parked?])
    (try (persistance/db-delete-pending-turn! (lp/db-info) tid)
         (catch Throwable t
           (tel/log! :warn ["gateway: resume row of a turn not deleted" tid (ex-message t)])))))

(defn- speech-commit-update
  "Commit complete presentation records. Stop speech if a provider changes a committed prefix."
  [previous text final?]
  (let [text
        (str text)

        prefix
        (:prefix previous "")

        seen
        (long (:seen previous 0))]

    (if (or (> (count text) (long (:max-projection-chars voice-contract/limits)))
            (not (str/starts-with? text prefix)))
      {:invalidated? true :records [] :segments []}
      (try (let [records
                 (content/presentation-records text final?)

                 fresh
                 (subvec records seen)

                 kinds
                 (set (map #(get-in % [:block "type"]) records))]

             (if (and (contains? kinds "silence") (contains? kinds "conversation"))
               {:invalidated? true :records [] :segments []}
               {:prefix (if-let [record (last records)]
                          (subs text 0 (:end record))
                          prefix)
                :seen (count records)
                :records fresh
                :segments (filterv #(= "conversation" (get-in % [:block "type"])) fresh)}))
           ;; An invalid record is not speech. The engine can repair final presentation once.
           (catch clojure.lang.ExceptionInfo _
             (assoc previous
               :records []
               :segments []))))))

(defn- run-turn!
  "Worker body for one submitted turn. Streams phased chunks into the
  event log, runs the blocking `lp/send!`, then lands the terminal turn
  record + events. Never throws - a worker failure becomes a `failed`
  turn record and a `turn.failed` event."
  [sid tid request
   {:keys [messages provider model reasoning-default cancel-token extra-body turn-features
           engine-opts attachments display-request stall]}]
  (let [caller-on-chunk
        (get-in engine-opts [:hooks :on-chunk])

        owns-terminal?
        (volatile! false)

        ;; The inputs that start this turn again in the next gateway, if it parks.
        launch
        {:request request
         :messages messages
         :provider provider
         :model model
         :reasoning-default reasoning-default
         :extra-body extra-body
         :turn-features turn-features
         :engine-opts engine-opts
         :attachments attachments
         :display-request display-request}

        claim-terminal!
        (fn []
          (let [owned? (claim-turn-terminal! sid tid cancel-token)]
            (when owned? (vreset! owns-terminal? true))
            owned?))

        ;; phase -> last emitted cumulative length and timestamp
        last-delta-ms
        (volatile! {})

        started-blocks
        (volatile! #{})

        ;; Blocks opened and NOT yet closed. An iteration's reasoning/prose block
        ;; used to stay open until the TERMINAL flush, so a 72-iteration turn
        ;; streamed 146 half-open blocks for ten minutes and closed them all in one
        ;; 3ms burst at the end: every consumer that renders an open reasoning
        ;; block as live kept the LAST thinking on screen, as if the work never
        ;; finished. Close them at the iteration boundary that actually ended them.
        open-blocks
        (volatile! #{})

        close-blocks!
        (fn [block-ids]
          (doseq [block-id block-ids]
            (vswap! open-blocks disj block-id)
            (let [iteration (parse-long (last (str/split block-id #":")))]
              (append-event! sid "content.block.completed"
                             {:turn_id tid :block_id block-id :iteration iteration}
                             {:store? true :when-current? #(step-current? sid tid cancel-token iteration)}))))

        close-iteration-blocks!
        (fn [iteration]
          (let [suffix (str ":" (long (or iteration 0)))]
            (close-blocks! (filter #(str/ends-with? (str %) suffix) @open-blocks))))

        speech-streams
        (volatile! {})

        speech-disabled?
        (volatile! false)

        commit-speech!
        (fn [chunk]
          (when (and (true? (get turn-features "voice_segments")) (not @speech-disabled?))
            (let [phase
                  (:phase chunk)

                  iteration
                  (long (or (:iteration chunk) 0))

                  projection?
                  (contains? #{:content :assistant-prose :iteration-final} phase)

                  text
                  (if (= phase :iteration-final) (:assistant-prose chunk) (delta-text chunk))

                  update
                  (cond (= phase :provider-retry-reset) {:invalidated? true}
                        (and projection? (string? text)) (speech-commit-update
                                                           (get @speech-streams iteration {})
                                                           text
                                                           ;; The loop sends `:assistant-prose` once, with the whole
                                                           ;; note, before the code runs. Speak it then, not after.
                                                           (contains? #{:assistant-prose :iteration-final}
                                                                      phase)))]

              (when update
                (if (:invalidated? update)
                  (do (vreset! speech-disabled? true)
                      (append-event! sid
                                     "speech.invalidated"
                                     {:turn-id tid :reason "projection_changed"}
                                     {:store? true :when-current? #(step-current? sid tid cancel-token iteration)}))
                  (do (vswap! speech-streams assoc iteration (dissoc update :records :segments))
                      (doseq [{:keys [block index start end]}
                              (:records update)

                              :let [block-id
                                    (get block "id")]
                              :when (and (turn-watchdog-live? sid tid cancel-token)
                                         (not (contains? @started-blocks block-id)))]

                        (vswap! started-blocks conj block-id)
                        (append-event! sid
                                       "content.block.started"
                                       {:turn_id tid :iteration iteration :block block}
                                       {:store? true :when-current? #(step-current? sid tid cancel-token iteration)})
                        (append-event! sid
                                       "content.block.completed"
                                       {:turn_id tid :iteration iteration :block_id block-id}
                                       {:store? true :when-current? #(step-current? sid tid cancel-token iteration)})
                        (when (= "conversation" (get block "type"))
                          (append-event! sid
                                         "speech.committed"
                                         {:turn-id tid
                                          :iteration iteration
                                          :segment-index index
                                          :source (str "presentation:" block-id)
                                          :block-id block-id
                                          :phase (get block "phase")
                                          :text (get block "text")
                                          :source-start start
                                          :source-end end}
                                         {:store? true :when-current? #(step-current? sid tid cancel-token iteration)})))))))))

        on-chunk
        (fn [chunk]
          ;; A terminal path owns the canonical state. A worker that thaws after a
          ;; watchdog/backstop may return values, but none of its late frames exist.
          (when (turn-watchdog-live? sid tid cancel-token)
            ;; Empty cumulative stream callbacks are transport heartbeats, not model
            ;; progress. Keep their live phase for diagnostics without moving the
            ;; stall deadline.
            (when stall (swap! stall advance-turn-stall-state chunk (util/now-ms)))
            (try
              (when caller-on-chunk
                (try (caller-on-chunk chunk)
                     (catch Throwable t
                       (tel/log! :warn ["gateway: caller chunk hook failed" (ex-message t)]))))
              (commit-speech! chunk)
              (let [phase
                    (:phase chunk)

                    now
                    (util/now-ms)]

                (when-not (coalesce-delta? @last-delta-ms chunk now)
                  (let [streaming?
                        (contains? streaming-text-phases phase)

                        cumulative
                        (str (delta-text chunk))

                        stream-key
                        (when streaming? [phase (long (or (:iteration chunk) 0))])

                        previous-len
                        (long (get-in @last-delta-ms [stream-key :len] 0))

                        block-id
                        (when streaming?
                          (str tid ":" (name phase) ":" (long (or (:iteration chunk) 0))))

                        ;; A provider that rewrites its text (shorter than what was sent)
                        ;; restarts the block at offset 0, which replaces it.
                        offset
                        (when streaming? (if (<= previous-len (count cumulative)) previous-len 0))

                        delta
                        (when streaming? (subs cumulative offset))

                        chunk
                        (cond-> chunk
                          (and (true? (get turn-features "voice_segments"))
                               (= :iteration-final phase))
                          (assoc :presentation-content
                            (if (contains? chunk :presentation-content)
                              (:presentation-content chunk)
                              (try (mapv :block
                                         (content/presentation-records (:assistant-prose chunk)
                                                                       true))
                                   (catch clojure.lang.ExceptionInfo _ []))))

                          (true? (get turn-features "voice_segments"))
                          (dissoc :assistant-prose)

                          streaming?
                          (assoc :stream-block-id
                            block-id :stream-delta
                            delta :stream-offset
                            offset))

                        ;; A streaming phase that has said NOTHING yet is not content.
                        ;; Opening its block on the first empty tick is what filled the
                        ;; journals with reasoning noise: 1009 of 1227 reasoning blocks
                        ;; were `started -> "" delta -> completed` inside ~200ms, one
                        ;; per iteration, whether or not the model thought at all. Stay
                        ;; silent until the provider actually says something — the first
                        ;; non-blank tick opens the block AND carries its text, so no
                        ;; consumer ever sees a delta for a block it was not told about.
                        nothing-said?
                        (and streaming?
                             (not= phase :tool-preview)
                             (not (contains? @started-blocks block-id))
                             (str/blank? cumulative))

                        ;; A provider heartbeat repeats the cumulative text. Its empty
                        ;; delta is no news, and channels that took it for output
                        ;; cleared the provider wait notice on every keepalive.
                        unchanged?
                        (and streaming?
                             (not (:done? chunk))
                             (contains? @started-blocks block-id)
                             (= (count cumulative) previous-len))]

                    ;; `:tool-input` and `:provider-thinking` are signs of life for the turn
                    ;; watchdog only.
                    (when-not (or nothing-said?
                                  (and (true? (get turn-features "voice_segments"))
                                       (contains? #{:content :assistant-prose} phase))
                                  unchanged?
                                  (contains? #{:tool-input :provider-thinking} phase))
                      (when streaming?
                        (when (and (not= phase :tool-preview)
                                   (not (contains? @started-blocks block-id)))
                          (vswap! started-blocks conj block-id)
                          (vswap! open-blocks conj block-id)
                          (append-event! sid
                                         "content.block.started"
                                         {:turn_id tid
                                          :iteration (:iteration chunk)
                                          :block (if (= phase :reasoning)
                                                   (content/reasoning block-id "" "private")
                                                   (content/prose block-id ""))}
                                         {:store? true :when-current? #(step-current? sid tid cancel-token (:iteration chunk))}))
                        (vswap! last-delta-ms assoc stream-key {:ms now :len (count cumulative)}))
                      (let [[type store? payload] (chunk->event chunk)]
                        (append-event! sid type (assoc payload :turn_id tid) {:store? store?
                                                                            :when-current? #(step-current? sid tid cancel-token (:iteration chunk))})))
                    ;; The iteration is over — its live blocks are settled text now.
                    (when (= phase :iteration-final)
                      (close-iteration-blocks! (:iteration chunk))))))
              (catch Throwable t
                (tel/log! :warn ["gateway: chunk translation failed" (ex-message t)])))))]

    ;; A crash keeps this row, so the next gateway resumes the turn as a forced stop.
    ;; A resumed turn already has its row.
    (when-not (:resume engine-opts)
      (try (store-resume-row! sid tid launch false false)
           (catch Throwable t
             (tel/log! :warn ["gateway: resume row of a turn not stored" tid (ex-message t)]))))
    (try
      (let [opts
            (cond-> (assoc (or engine-opts {})
                      :hooks {:on-chunk on-chunk
                              :claim-terminal! claim-terminal!
                              :park-requested? draining?
                              :take-user-input (fn [{:keys [iteration]}]
                                                 (take-marked-queued! sid tid iteration #(step-current? sid tid cancel-token iteration)))
                              :prepare-result (fn [result]
                                                ;; Normalize before the engine claims and persists the terminal.
                                                ;; A watchdog abort must not survive in history as a user Stop.
                                                (if (and stall (:stalled? @stall))
                                                  (let [block
                                                        (content/error (stall-failure-code stall)
                                                                       (stall-failure-text stall)
                                                                       true)

                                                        prior
                                                        (try (answer-content (:answer result))
                                                             (catch Throwable _ []))]

                                                    (assoc result
                                                      :status :error
                                                      :error block
                                                      :answer (conj prior block)))
                                                  result))}
                      :cancel-token cancel-token
                      :session-turn-id tid
                      :extension-readiness (some-> stall deref :extension-readiness))
              provider
              (assoc :provider provider)

              model
              (assoc :model model)

              display-request
              (assoc :display-text display-request)

              reasoning-default
              (assoc :reasoning-default reasoning-default)

              extra-body
              (assoc :extra-body extra-body)

              turn-features
              (assoc :turn/features turn-features)

              (seq attachments)
              (assoc :user/attachments attachments))

            result
            (lp/send! sid (or messages request) opts)

            parked?
            (= :parked (:status result))

            answer
            (:answer result)

            needs-input?
            (= :needs-input (:vis/answer-mode answer))

            ;; The REAL cause of a failed turn: an explicit result :error, else the
            ;; last iteration error in the trace — the provider failure (429 quota,
            ;; 529 overload, rate-limit, retries exhausted) that actually killed the
            ;; turn. Used for BOTH the content card AND the headline so neither ever
            ;; shows the misleading "Final answer must be canonical content or
            ;; Markdown prose" that a non-answer-shaped fallback would otherwise
            ;; produce.
            terminal-error
            (or (:error result) (some :error (reverse (:trace result))))

            content-blocks
            (try (answer-content answer)
                 (catch Throwable _
                   ;; answer-content threw — the loop's terminal fallback didn't
                   ;; pass content validation. Build readable content from the real
                   ;; provider failure instead of the misleading validation string.
                   (or (when (some? terminal-error)
                         (seq (provider-error/provider-error-content terminal-error)))
                       [(content/error "turn_failed" "Turn failed" false)])))

            stalled?
            (boolean (and stall (:stalled? @stall)))

            status
            (cond stalled? "failed"
                  (= :cancelled (:status result)) "cancelled"
                  (= :error (:status result)) "failed"
                  needs-input? "suspended"
                  :else "completed")

            ;; A leader stop names itself: no person cancelled this subagent turn.
            content-blocks
            (cond-> content-blocks
              (= "cancelled" status)
              (content/with-cancel-notice tid (cancellation/cancel-reason cancel-token)))

            ;; A "failed" turn must NEVER ship empty. Channels reconcile the
            ;; terminal event independently of the blocking worker; with no content
            ;; and no :error all they can paint is a fabricated bare "Turn failed."
            ;; row - the unstyled line reported next to a lost answer.
            failure-code
            (cond stalled? (stall-failure-code stall)
                  (and (= "failed" status) (empty? content-blocks)) "turn_failed")

            failure-text
            (cond stalled? (stall-failure-text stall)
                  failure-code (or ;; Prefer the real provider failure's headline
                                   ;; (e.g. "Provider rate-limited") over a raw
                                   ;; result :error, which on a validation-throw
                                   ;; path is the misleading canonical-content
                                   ;; string rather than the actual cause.
                                 (when (some? terminal-error)
                                   (some-> (provider-error/provider-error-title terminal-error)
                                           str/trim
                                           not-empty))
                                 (some-> (:error result)
                                         str
                                         str/trim
                                         not-empty)
                                 (some-> (:message result)
                                         str
                                         str/trim
                                         not-empty)
                                 "The turn failed before producing any output."))

            patch
            {:status status
             :role "assistant"
             :content (cond-> content-blocks
                        (and failure-code
                             (not-any? #(= failure-code (get % "code")) content-blocks))
                        (conj (content/error failure-code failure-text true)))
             :is_needs_input needs-input?
             :model (or (get-in result [:cost "model"])
                        (:model result)
                        (some-> stall
                                deref
                                :model))
             :provider (or (get-in result [:cost "provider"])
                           (:provider result)
                           (some-> stall
                                   deref
                                   :provider
                                   name))
             :llm_selected (:llm-selected result)
             :llm_actual (:llm-actual result)
             :is_llm_fallback (:llm-fallback? result)
             :llm_routing_trace (:llm-routing-trace result)
             :tokens (:tokens result)
             :cost (:cost result)
             :confidence (:confidence result)
             :eval (:eval result)
             :iteration_count (:iteration-count result)
             :duration_ms (:duration-ms result)
             :tokens_per_second (:tokens-per-second result)
             :utilization (:utilization result)
             :error (when failure-code failure-text)
             :completed_at (util/now-ms)}]

        (if parked?
          (park-turn! sid tid launch (:park-clean? result) cancel-token)
          (when (or @owns-terminal? (claim-terminal!))
            (close-blocks! @open-blocks)
            (finish-turn! sid tid patch)
            (record-metrics! sid result)
            (append-event! sid
                           (case status
                             "failed"
                             "turn.failed"

                             "cancelled"
                             "turn.cancelled"

                             "turn.completed")
                           (turn-terminal-payload sid tid status patch))
            (emit-context-updated! sid)
            ;; A user cancel means "stop", not "advance": the backlog queued BEFORE
            ;; the cancel is DROPPED with it (`drop-cancelled-backlog!`) so nothing
            ;; can resurrect it later; the channel keeps its own copy and pulls it
            ;; back into the editor. A message submitted AFTER the cancel fired is
            ;; the OPPOSITE intent — "stop that, run THIS" — so it survives the drop
            ;; and drains the moment this worker unwinds.
            ;; A STALL force-cancel, though, is a FAILURE not a user stop — the token
            ;; is cancelled either way, so distinguish on the stall flag and drain.
            (after-turn-terminal!
              sid
              tid
              {:failed? (= "failed" status) :cancel-token cancel-token :stalled? stalled?}))))
      (catch Throwable t
        ;; A drain that ran out of time cancels the turn: keep it for the next gateway.
        (if (= :gateway-drain (cancellation/cancel-reason cancel-token))
          (park-turn! sid tid launch false cancel-token)
          (let [stalled?
                (boolean (and stall (:stalled? @stall)))

                ;; A USER CANCEL unwinds this worker by THROWING (the engine aborts on
                ;; the fired token), and this path used to call that "failed": it wrote
                ;; `turn.failed`, and `after-turn-terminal!` then saw a failure with a
                ;; backlog and PAUSED the queue with `provider_error` — a TERMINAL pause
                ;; with no auto-resume. One Esc therefore wedged the whole session: the
                ;; next message sat held forever and every channel showed a dead turn
                ;; whose live panel never closed. Esc is not a provider outage — it is
                ;; exactly a cancelled token that did not stall and carries the
                ;; `:cancelling_at` stamp `cancel-turn!` writes.
                user-cancel?
                (boolean (and (not stalled?)
                              (cancellation/cancelled? cancel-token)
                              (some? (:cancelling_at (turn-record sid tid)))))

                status
                (if user-cancel? "cancelled" "failed")

                data
                (ex-data t)

                eval
                (when (= :vis/unsupported-reasoning-effort (:type data))
                  {:valid? false
                   :invalid-reasons [{:type :unsupported-reasoning-effort
                                      :requested (:requested data)
                                      :provider (some-> (:provider data)
                                                        name)
                                      :model (:model data)
                                      :supported (vec (:supported data))}]
                   :reasoning-effort {:requested (:requested data) :iterations []}})

                diagnostic-id
                (when-not user-cancel? (str (random-uuid)))

                exception
                (when-not user-cancel? (worker-exception-diagnostic t))

                err
                (cond user-cancel? nil
                      stalled? (str (stall-failure-text stall) " (force-cancelled)")
                      :else (let [{:keys [class message]} (first exception)]
                              (if (str/blank? message) class message)))

                content
                (cond user-cancel?
                      (content/with-cancel-notice [] tid (cancellation/cancel-reason cancel-token))
                      ;; A provider failure that unwound the worker (rate limit, auth
                      ;; rejection, dead connection) is the SAME failure the in-loop path
                      ;; renders as a styled card. Emitting the bare `ex-message` here is
                      ;; why an error Vis formats perfectly elsewhere sometimes landed in
                      ;; the TUI (and the app) as raw unformatted text.
                      (and (not stalled?) (provider-error/provider-failure? t))
                      (provider-error/provider-error-content t)
                      :else [(content/error diagnostic-id
                                            "turn_failed"
                                            (str err " (Diagnostic: " diagnostic-id ")")
                                            false)])]

            (if user-cancel?
              (tel/log! :info ["gateway: turn cancelled by user" tid])
              (tel/log!
                {:level :error
                 :data
                 {:diagnostic-id diagnostic-id :session-id sid :turn-id tid :exception exception}}
                ["gateway: turn worker failed" tid err]))
            (when (claim-terminal!)
              ;; The worker unwound BEFORE the engine's own terminal write (a throw out
              ;; of the iteration loop — an interrupted retry backoff, a dead provider
              ;; connection — escapes `run-normal-turn!` without `persist-turn-outcome!`).
              ;; The in-memory registry alone forgetting the turn is not enough: the
              ;; canonical durable row stayed `running` until the next process start
              ;; swept it, so reopening the session from a fresh client (or after a
              ;; journal rollover) showed a dead turn still spinning with no failure and
              ;; no answer (Blockether/vis#211). Settle it here, under the same claim
              ;; and with the same content the channels see; the compare-and-set from
              ;; `running` keeps a terminal the engine did land authoritative.
              (persist-forced-terminal!
                sid
                tid
                (if user-cancel?
                  {:status :interrupted :content content :prior-outcome :cancelled}
                  (cond-> {:status :error :content content :prior-outcome :error}
                    (seq content)
                    (assoc :error (first content)))))
              (close-blocks! @open-blocks)
              (finish-turn! sid
                            tid
                            (cond-> {:status status
                                     :role "assistant"
                                     :content content
                                     :completed_at (util/now-ms)}
                              err
                              (assoc :error err)

                              eval
                              (assoc :eval eval)))
              (append-event! sid
                             (if user-cancel? "turn.cancelled" "turn.failed")
                             (turn-terminal-payload sid tid status {:content content :error err}))
              (emit-context-updated! sid)
              (after-turn-terminal!
                sid
                tid
                {:failed? (not user-cancel?) :cancel-token cancel-token :stalled? stalled?})))))
      (finally (forget-resume-row! sid tid)))))

(def ^:private WATCHDOG_CANCEL_REASONS
  "Cancel reasons that mean \"nobody ever ran this turn\", never \"the user stopped
   it\": both are [[start-turn-stall-watchdog!]] force-cancelling a turn that made
   no progress."
  #{:stall-watchdog :launch-watchdog})

(defn- cancel-waiting-turn!
  "Land a turn cancelled while waiting for the global execution permit without
   constructing a Python environment. Also the backstop's landing path.

   Claims the turn's ONE terminal, so it is a no-op when the worker already
   landed (or is about to land) its own.

   WHO fired the token decides WHICH terminal this is, because a force-cancel has
   TWO landing paths racing on the same grace: the watchdog's own
   [[fail-orphaned-turn!]] and this one, reached through the backstop or the
   launch's cancel hook. Landing a watchdog cancel as `turn.cancelled` told
   [[after-turn-terminal!]] the turn had ended cancelled but neither stalled nor
   stopped by the user, which drains nothing, re-queues nothing and pauses
   nothing: the request was silently dropped and the whole backlog stayed `queued`
   behind a session with no current turn, so re-sending only added another row
   that could never run. A stall is a failure — delegate it."
  ([sid tid cancel-token]
   (cancel-waiting-turn! sid tid cancel-token nil))
  ([sid tid cancel-token before-land!]
    (if-let [why (WATCHDOG_CANCEL_REASONS (cancellation/cancel-reason cancel-token))]
      (fail-orphaned-turn! sid
                           tid
                           cancel-token
                           (if (= :launch-watchdog why)
                             "turn never started running: force-cancelled with no worker activity"
                             "provider stream stalled: force-cancelled with no output")
                           "turn_failed"
                           before-land!)
      (when (claim-turn-terminal! sid tid cancel-token)
        (when before-land! (before-land!))
        ;; A leader stop names itself: no person cancelled this subagent turn.
        (let [blocks (content/with-cancel-notice [] tid (cancellation/cancel-reason cancel-token))]
          (persist-forced-terminal! sid
                                    tid
                                    {:status :interrupted :content blocks :prior-outcome :cancelled})
          (finish-turn!
            sid
            tid
            {:status "cancelled" :role "assistant" :content blocks :completed_at (util/now-ms)})
          (append-event! sid
                         "turn.cancelled"
                         (turn-terminal-payload sid tid "cancelled" {:content blocks}))
          (emit-context-updated! sid)
          (after-turn-terminal! sid
                                tid
                                {:failed? false :cancel-token cancel-token :stalled? false}))))))

(defn- launch-turn-worker!
  [sid tid request
   {:keys [messages provider model reasoning-default cancel-token queued? extra-body turn-features
           engine-opts attachments display-request]}]
  ;; `turn.started` is the point of no return: from there on the turn is public
  ;; and `:current-turn` points at `tid`, while everything that could finish it is
  ;; still being wired up below. The announcement itself used to sit outside this
  ;; guard, so a throw in its fan-out — like any throw before the watchdog was
  ;; armed — left a turn nobody runs and nobody ends. One try covers the whole
  ;; launch, and the watchdog is armed before the turn is announced.
  (try
    (let [stall
          (atom {:phase nil :last-ms (util/now-ms) :extension-readiness (readiness/cell)})

          ;; Armed BEFORE the turn is announced, so it also covers the window in
          ;; which the announcement — or the worker — fails to come into existence.
          _
          (start-turn-stall-watchdog! sid tid cancel-token stall)

          _
          (append-event! sid
                         "turn.started"
                         (cond-> {:turn_id tid
                                  :request (or display-request request)
                                  :display_request display-request
                                  :request_kind (or (:request_kind (turn-record sid tid)) "user")
                                  :council (turn-council sid
                                                         (delay (persistance/db-agent-list (lp/db-info) sid))
                                                         (:council (turn-record sid tid)))
                                  :started_at (or (:started_at (turn-record sid tid))
                                                  (util/now-ms))}
                           queued?
                           (assoc :queued? true)

                           ;; A restart announces a parked turn again. Clients keep
                           ;; the steps that they already show.
                           (:resume engine-opts)
                           (assoc :resumed true)

                           (:idempotency_key (turn-record sid tid))
                           (assoc :idempotency_key (:idempotency_key (turn-record sid tid)))

                           ;; Descriptors only. One recording made this frame 38 MB: the
                           ;; journal stored it, and the event stream sent `event.elided`
                           ;; in its place. A client reads the bytes from the turn
                           ;; attachments route.
                           (seq attachments)
                           (assoc :attachments (mapv #(dissoc % :base64) attachments)))
                         {:store? true :when-current? #(publisher-current? (session-entry sid) tid cancel-token)})

          ;; Single-claim ticket for this turn's ONE terminal landing. `turn.started`
          ;; is already on the wire and `:current-turn` already points at `tid`, so
          ;; EXACTLY one of {the worker body, the cancel hook} must finish the turn.
          ;; Zero would pin the session to a turn nobody is running: the UI shows an
          ;; empty assistant row forever and every later message piles up `queued`
          ;; with nothing to drain it.
          claimed
          (java.util.concurrent.atomic.AtomicBoolean. false)

          ;; A cancelled Future can report itself done while its platform thread is
          ;; still parked in uninterruptible native code. Model the permit as a
          ;; one-shot lease so the terminal backstop can abandon that worker's slot;
          ;; the worker's own `finally` becomes a no-op if it ever thaws.
          permit-lease
          (volatile! nil)

          release-held-permit!
          #(release-turn-permit! permit-lease)

          worker
          (fn []
            (when (.compareAndSet claimed false true)
              ;; Proof of life for the watchdog: the body BEGAN. Waiting for the
              ;; process-wide permit is legitimate work, so it moves the deadline
              ;; off the launch ceiling and onto the stall ceiling.
              (swap! stall assoc :phase :awaiting-permit :started? true :last-ms (util/now-ms))
              (if (acquire-turn-permit! cancel-token permit-lease)
                (try (if (and (true? @permit-lease) (not (cancellation/cancelled? cancel-token)))
                       (do (swap! stall assoc :phase :engine-start :last-ms (util/now-ms))
                           (run-turn! sid
                                      tid
                                      request
                                      {:messages messages
                                       :provider provider
                                       :model model
                                       :reasoning-default reasoning-default
                                       :cancel-token cancel-token
                                       :extra-body extra-body
                                       :turn-features turn-features
                                       :engine-opts engine-opts
                                       :attachments attachments
                                       :display-request display-request
                                       :stall stall}))
                       (cancel-waiting-turn! sid tid cancel-token))
                     (finally (release-held-permit!)))
                (cancel-waiting-turn! sid tid cancel-token))))

          fut
          ;; Turn work can block in embedded Python, native SDKs, or subprocesses.
          ;; Keep it off the virtual-thread scheduler so a pinned cancelled worker
          ;; cannot prevent the next turn from beginning.
          (cancellation/worker-future (str "gateway-turn-" tid) worker {:platform? true})]

      (install-turn-run! sid tid cancel-token stall fut)
      ;; Deliberately NOT `cancellation-set-future!`. That registers a bare
      ;; `.cancel(true)`, and a `FutureTask` cancelled BEFORE its thread enters
      ;; `run` never invokes the body at all — so a cancel racing the launch (or a
      ;; token already cancelled when the queue head drains: app backgrounded,
      ;; view closed, stop pressed) killed the worker after `turn.started` and
      ;; before anything could emit a terminal. THAT is the wedged-session bug.
      ;; Interrupt the worker, then land the cancellation ourselves iff we win the
      ;; claim — winning means the body has not started and never will.
      (install-turn-cancel-disposer!
        sid
        tid
        cancel-token
        (cancellation/on-cancel!
          cancel-token
          (fn []
            (try (.cancel ^java.util.concurrent.Future fut true) (catch Throwable _ nil))
            (if (.compareAndSet claimed false true)
              ;; Off the cancelling thread: this lands a terminal and drains the
              ;; queue, which must never run inside an HTTP/UI cancel handler.
              ;; It must also remain runnable while a cancelled turn pins native code.
              (cancellation/worker-future (str "gateway-turn-cancel-" tid)
                                          (fn []
                                            (cancel-waiting-turn! sid tid cancel-token))
                                          {:platform? true})
              ;; The body IS running, so it owns the terminal — unless it never
              ;; gets there. `cancel!` only fires a token; a worker parked in
              ;; uninterruptible code (native GIL, stuck cleanup) ignores it and the
              ;; session stays pinned to a turn nobody runs, with its backlog held.
              (start-cancel-terminal-backstop! sid
                                               tid
                                               cancel-token
                                               (cancel-terminal-grace-ms stall)
                                               cancel-waiting-turn!
                                               release-held-permit!)))))
      fut)
    (catch Throwable t
      (tel/log! :error ["gateway: turn launch failed" tid (ex-message t)])
      (fail-orphaned-turn! sid tid cancel-token (str "turn launch failed: " (ex-message t)))
      nil)))

(defn- next-drainable-turn
  "The oldest queued turn for `entry` that may auto-start: the first `queued`
   entry in `:turn-order` that is not [[left-queued-by-cancel?]] (every turn when
   `force?`, the explicit user resume). A row marked `next_iteration` (send now)
   that the running turn ended before delivering goes first, in queue order among
   marked rows: the mark means \"as soon as possible\". Returns `[tid turn]` or nil.

   Gating at SELECTION, not after picking the head, is what keeps the queue from
   wedging: a pre-cancel straggler that survived [[drop-cancelled-backlog!]]
   (a submit that raced the cancel sweep, a re-queue) is skipped over rather than
   parked at the head blocking the message queued AFTER the cancel — the \"stop
   that, run THIS\" intent."
  [entry force?]
  (let [drainable (fn [pred]
                    (some (fn [tid]
                            (let [turn (get-in entry [:turns tid])]
                              (when (and (= "queued" (:status turn))
                                         (pred turn)
                                         (or force? (not (left-queued-by-cancel? entry turn))))
                                [tid turn])))
                          (:turn-order entry)))]
    (or (drainable marked-for-next-iteration?) (drainable (constantly true)))))

(defn- replace-last-user-message-content
  "Return `messages` with the last user message content replaced by `text`.

  Queued web/API turns may carry both the display `:request` and provider
  `:messages`. Editing a queued prompt must update both; otherwise the queue
  drains with the old provider payload and appears to answer the previous ask."
  [messages text]
  (if (vector? messages)
    (if-let [idx (->> (map-indexed vector messages)
                      reverse
                      (some (fn [[i m]]
                              (when (= "user" (:role m)) i))))]
      (assoc-in messages [idx :content] text)
      messages)
    messages))

(defn- drain-next-queued!
  "Start the oldest DRAINABLE queued turn for `sid`, if one exists. Returns the
   started turn.

   THE single place a queued turn becomes running — so it is also the single
   place the cancel provenance gate lives ([[next-drainable-turn]] /
   [[left-queued-by-cancel?]]): a turn queued BEFORE the session's last user
   cancel NEVER auto-starts. Without that gate a later terminal or attach kick
   could resurrect the stopped backlog and fire it as an uninterruptible follow-up — the
   queue-storm bug. `:force?` is the explicit user resume that deliberately
   overrides the cancel gate. A paused queue waits for a fresh submission or
   explicit resume; background attach must not start its held head."
  ([sid] (drain-next-queued! sid nil))
  ([sid {:keys [force?]}]
   (let [started-at (util/now-ms)
         fresh-token (delay (cancellation/cancellation-token))
         [old-registry new-registry]
         (update-session!
           sid
           (fn [entry]
             (if (or (nil? entry) (:current-turn entry) (:queue-paused entry) (draining?))
               entry
               (if-let [[tid turn] (next-drainable-turn entry force?)]
                 (-> entry
                     (assoc :current-turn tid :last-active started-at)
                     (assoc-in [:turns tid]
                               (-> (dissoc turn :deliver)
                                   (assoc :status "running"
                                          ::queued-claim turn
                                          :cancel-token (or (:cancel-token turn) @fresh-token)
                                          :started_at started-at))))
                 entry))))
         sid-key (sid-key sid)
         after (get new-registry sid-key)
         tid (:current-turn after)]
     (when (and tid (nil? (get-in old-registry [sid-key :current-turn])))
       (let [{:keys [request display_request] :as turn} (get-in after [:turns tid])]
         (append-event! sid "turn.queued.drained" {:turn_id tid} {:store? false})
         (launch-turn-worker! sid
                              tid
                              request
                              (assoc (select-keys turn [:messages :provider :model :reasoning-default
                                                        :cancel-token :extra-body :turn-features
                                                        :engine-opts :attachments])
                                :queued? true
                                :display-request display_request))
         (get-turn sid tid))))))

(defn drain-idle!
  "Start the oldest queued turn for `sid` IF the session is idle (no turn in
   flight). No-op returning nil otherwise. Lets an attaching channel kick an
   orphaned backlog — submitted from another channel while this one was away —
   into motion the moment a client opens/resumes, instead of letting it sit
   forever.

   The cancel provenance gate is NOT re-implemented here: `drain-next-queued!`
   owns it for every caller, so a backlog the user stopped with Esc can never be
   resurrected by a background attach (tab open, project switch) either.

   Safe to call redundantly: `drain-next-queued!` guards on `:current-turn`."
  [sid]
  (drain-next-queued! sid))

(defn- count-queued [entry] (count (filter #(= "queued" (:status %)) (vals (:turns entry)))))

(defn- pause-queue!
  "Hold the distinct queued backlog after a failed turn. The failed turn remains
   terminal and is never re-queued; only an explicit resume may start the next
   user request. A fresh submission can overtake terminal handling, in which case
   its running recovery must not be paused by the older failure."
  [sid {:keys [reason]}]
  (let [captured (volatile! nil)]
    (update-session! sid
                     (fn [entry]
                       (when entry
                         (let [held (count-queued entry)]
                           (if (and (pos? (long held)) (nil? (:current-turn entry)))
                             (let [gen (inc (long (get-in entry [:queue-paused :gen] 0)))
                                   paused {:reason reason :held held :gen gen :at (util/now-ms)}]

                               (vreset! captured paused)
                               (assoc entry :queue-paused paused))
                             entry)))))
    (when-let [{:keys [held]} @captured]
      (append-event! sid "queue.paused" {:reason reason :held held}))))

(defn resume-queue!
  "Clear a paused backlog and start its head. A failed turn is never replayed;
   resume advances only to a distinct queued request. No-op when not paused."
  [sid {:keys [auto?]}]
  (let [was (volatile! false)]
    (update-session! sid
                     (fn [entry]
                       (when entry
                         (when (:queue-paused entry) (vreset! was true))
                         (cond-> (dissoc entry :queue-paused)
                           (not auto?)
                           (dissoc :cancel-floor)))))
    (when @was
      (append-event! sid "queue.resumed" {:is_auto (boolean auto?)})
      (drain-next-queued! sid {:force? (not auto?)}))))

(defn queue-paused-info
  "The live `:queue-paused` marker for `sid` (`{:reason :held :gen …}`), or nil
   when the queue is running."
  [sid]
  (:queue-paused (session-entry sid)))

(defn- drop-cancelled-backlog!
  "Terminally drop every turn still QUEUED for `sid` that was submitted BEFORE
   turn `tid`'s user cancel advanced the queue epoch. Stop means stop:
   the pre-cancel backlog dies WITH the cancel, in ONE atomic registry swap,
   instead of lingering as a record no path may auto-start.

   This is what makes the queue race-free rather than merely race-guarded. The
   old policy left those rows queued and relied on each CLIENT to delete them by
   turn id — a delete that raced the late-bound id, skipped rows mirrored from a
   sibling, and silently lost on a transport error. Every survivor then either
   resurrected on a later turn's terminal (the same prompt re-running minutes
   later) or sat forever as a ghost \"Queued\" row that also BLOCKED a genuinely
   post-cancel message behind it. Deleting server-side makes client cleanup
   optional, settles any client blocked on such a turn (`turn.queued.deleted` is
   terminal for a waiter), and leaves a message queued AFTER the cancel — the
   \"stop that, run THIS\" intent — untouched at the head.

   [[cancel-turn!]] runs this when it accepts the cancel, so the stopped rows leave
   every queue at once. [[after-turn-terminal!]] runs it again for a submit that
   raced the cancel; a second run finds nothing. Returns the dropped turn records."
  [sid tid]
  (let [dropped (volatile! [])]
    (update-session! sid
                     (fn [entry]
                       (vreset! dropped [])
                       (if-let [floor (get-in entry [:turns tid ::cancel-floor])]
                         (let [stale (filterv (fn [[_ turn]]
                                                (and (= "queued" (:status turn))
                                                     (queued-before-floor? floor turn)))
                                              (:turns entry))]
                           (vreset! dropped (mapv second stale))
                           (reduce (fn [e [stale-tid _]]
                                     (-> e
                                         (update :turns dissoc stale-tid)
                                         (update :turn-order
                                                 (fn [order]
                                                   (vec (remove #{stale-tid} order))))
                                         (update :idempotency
                                                 (fn [m]
                                                   (into {} (remove (comp #{stale-tid} val) m))))))
                                   entry
                                   stale))
                         entry)))
    ;; The row is gone after this swap, so its images ride on the frame: a channel
    ;; without its own copy of the bytes restores them with the text.
    (doseq [turn @dropped]
      (let [images (live-turn-attachments turn)]
        (append-event!
          sid
          "turn.queued.deleted"
          (cond-> {:turn_id (:turn_id turn) :request (:request turn) :reason "cancelled"}
            images
            (assoc :attachments images))
          {:store? false})))
    @dropped))

(defn- after-turn-terminal!
  "Choose what happens after one terminal turn. Success advances the backlog.
   Failure remains terminal and holds any distinct queued requests for explicit
   resume; Vis never retries or replays a provider request after svar returns.

   A user cancel drops work queued before the cancel and may drain only requests
   submitted afterward. Shutdown cancellation drains nothing."
  [sid tid {:keys [failed? cancel-token stalled?]}]
  (let [cancelled?
        (cancellation/cancelled? cancel-token)

        user-cancel?
        (and cancelled? (not stalled?) (some? (:cancelling_at (turn-record sid tid))))

        failed?
        (and failed? (not user-cancel?))

        _
        (when user-cancel? (drop-cancelled-backlog! sid tid))

        drain?
        (cond (not cancelled?) true
              stalled? true
              user-cancel? (boolean (next-drainable-turn (session-entry sid) false))
              :else false)]

    (cond (not drain?) nil
          (not failed?) (let [was-paused (volatile! false)]
                          (update-session! sid
                                           (fn [entry]
                                             (when entry
                                               (when (:queue-paused entry)
                                                 (vreset! was-paused true))
                                               (dissoc entry :queue-paused))))
                          (when @was-paused (append-event! sid "queue.resumed" {:is_auto true}))
                          (drain-next-queued! sid))
          (next-drainable-turn (session-entry sid) false) (pause-queue! sid {:reason "turn_failed"})
          :else nil)))

(declare release-held-wakes!)

(defn- bind-council-ping!
  "Bind every Council entry of `council-ping` to activation `activation-id` of `sid`."
  [{:keys [db entry-id others]} sid activation-id]
  (doseq [id (cons entry-id (map :entry_id others))]
    (persistance/db-council-bind-wake! db id (str sid) activation-id)))

(defn- admit-submission!
  "Sync the queue before a draining gateway accepts it. On failure, remove only
   this submission so a retry can use the same key. Other submissions and queue
   writes cannot observe this key as accepted before the sync or rollback."
  [sid tid idempotency-key decision f]
  (locking persisted-queues
    (let [[before after] (swap-session! sid f)]
      (when (and (false? (sync-queue! (sid-key sid) before after))
                 (= :queued (first @decision))
                 (draining?))
        (swap-session! sid (fn [entry]
                             (cond-> (-> entry
                                         (update :turns dissoc tid)
                                         (update :turn-order #(into [] (remove #{tid}) %)))
                               (= tid (get-in entry [:idempotency idempotency-key]))
                               (update :idempotency dissoc idempotency-key))))
        (vreset! decision [:queue-unavailable])))))

(defn submit-turn!
  "Submit one turn for `sid`. Async: starts immediately when idle, otherwise queues.
   A fresh idle submission clears a provider-failure pause before it starts;
   success drains the backlog and another failure holds it again.

   Returns `{:turn record}` (plus `:idempotent? true` on an idempotency
   replay) or `{:error ..., :message ...}`. One engine turn still runs per
   session. Busy submissions become visible queued records. During drain, a
   failed queue write returns `:queue-unavailable` instead of a turn."
  [sid
   {:keys [request messages idempotency-key provider model reasoning-default cancel-token extra-body
           turn-features workspace engine-opts attachments display-request council-ping]}]
  (cond
    (or (not (string? request)) (str/blank? request))
    {:error :invalid-request :message "request must be a non-blank string"}
    (nil? (lp/by-id sid)) {:error :session-not-found}
    :else
    (let [tid
          (str (java.util.UUID/randomUUID))

          ;; Byte-free image chips, resolved ONCE at submit time so every channel's
          ;; queue row (TUI strip, companion tray) paints the same attachments —
          ;; whether they arrived as inline uploads or as paths inside the text.
          ;; Sized from the attached bytes themselves, which vis stores verbatim.
          previews
          (attachment-previews request attachments workspace)

          request-preview
          (request-preview-text request previews)

          ;; Route selection is composer state until SEND, then immutable turn state.
          ;; Snapshot provider + model together exactly once here: an active turn keeps
          ;; its old route, every queued message keeps the pair selected when it was
          ;; submitted, and later picker changes affect only later submissions. An
          ;; explicit model remains model-only unless its caller also supplies provider.
          route-snapshot
          (if (or (some? provider) (some? model))
            {:provider provider :model model}
            (session-model sid))

          engine-opts
          (assoc engine-opts
            :settings-snapshot (merge (scoped/values (lp/db-info) sid)
                                      toggles/*invocation-overrides*))

          resolved-provider
          (:provider route-snapshot)

          resolved-model
          (:model route-snapshot)

          wake-activation
          (when council-ping (assoc (fresh-council) :wake? true))

          council-entry
          (when council-ping
            (let [entries (mapv #(select-keys % [:entry_id :thread_id :content :title :source
                                                 :author_session_id :reply_required])
                                (cons (:entry council-ping) (:others council-ping)))]
              (turn-council sid
                            (delay (persistance/db-agent-list (:db council-ping) sid))
                            (cond-> (first entries)
                              (next entries) (assoc :entries entries)))))

          decision
          (volatile! nil)]

      (admit-submission!
        sid tid idempotency-key decision
        (fn [entry]
          ;; Seed via `fresh-entry` (journal high-water), never `{:next-seq 0}`:
          ;; a submit is often the FIRST touch of a session after a daemon
          ;; restart, and zero would renumber under every attached client's
          ;; cursor — their streams would go silent for the whole new turn.
          (let [entry (assoc (or entry (fresh-entry sid)) :council-local? true)]
            (cond
              (and idempotency-key (get-in entry [:idempotency idempotency-key]))
              (do (vreset! decision [:idempotent (get-in entry [:idempotency idempotency-key])])
                  entry)
              (and council-ping (:council entry))
              (do (vreset! decision [:council-active (get-in entry [:council :activation-id])])
                  entry)
              (and council-ping (or (:current-turn entry) (:queue-paused entry) (draining?)))
              (do (vreset! decision [:council-unavailable]) entry)
              ;; A draining gateway starts nothing: the next gateway runs the queue.
              (or (:current-turn entry) (draining?))
              (do
                (vreset! decision [:queued tid])
                (let [queued-at (util/now-ms)]
                  (-> entry
                      (assoc :last-active queued-at)
                      (assoc-in
                        [:turns tid]
                        (cond-> {:turn_id tid
                                 :session_id (str sid)
                                 :status "queued"
                                 :request request
                                 :queued_at queued-at
                                 ::queue-epoch (or (::queue-epoch entry) 0)
                                 :engine-opts engine-opts
                                 :deliver gateway-contract/default-queued-turn-deliver}
                          ;; The submitter's OWN correlation id, echoed back on
                          ;; every wire view of this turn and on turn.queued. A
                          ;; channel paints no queue row of its own, so this is
                          ;; how it recognises which gateway rows are ITS
                          ;; submissions - by ID, never by request TEXT (two
                          ;; identical prompts are indistinguishable by text).
                          idempotency-key
                          (assoc :idempotency_key idempotency-key)

                          messages
                          (assoc :messages messages)

                          cancel-token
                          (assoc :cancel-token cancel-token)

                          extra-body
                          (assoc :extra-body extra-body)

                          turn-features
                          (assoc :turn-features turn-features)

                          (seq workspace)
                          (assoc :workspace workspace)

                          resolved-provider
                          (assoc :provider resolved-provider)

                          resolved-model
                          (assoc :model resolved-model)

                          reasoning-default
                          (assoc :reasoning-default reasoning-default)

                          (seq attachments)
                          (assoc :attachments attachments)

                          (seq previews)
                          (assoc :attachment_previews previews)

                          request-preview
                          (assoc :request_preview request-preview)

                          (not (str/blank? (str display-request)))
                          (assoc :display_request display-request)))
                      (update :turn-order (fnil conj []) tid)
                      (cond->
                        idempotency-key
                        (assoc-in [:idempotency idempotency-key] tid)))))
              :else (do
                      (vreset! decision [:accepted tid (:queue-paused entry)])
                      (let [token (or cancel-token (cancellation/cancellation-token))
                            started-at (util/now-ms)]

                        (-> entry
                            (cond->
                              wake-activation
                              (assoc :council wake-activation))
                            (dissoc :queue-paused)
                            (assoc :current-turn tid
                                   :last-active started-at)
                            (assoc-in [:turns tid]
                                      (cond-> {:turn_id tid
                                               :session_id (str sid)
                                               :status "running"
                                               :request request
                                               :request_kind (if council-ping "council" "user")
                                               :cancel-token token
                                               :started_at started-at}
                                        council-entry
                                        (assoc :council council-entry)

                                        idempotency-key
                                        (assoc :idempotency_key idempotency-key)

                                        resolved-provider
                                        (assoc :provider resolved-provider)

                                        resolved-model
                                        (assoc :model resolved-model)

                                        reasoning-default
                                        (assoc :reasoning-default reasoning-default)

                                        (seq attachments)
                                        (assoc :attachments attachments)

                                        (seq previews)
                                        (assoc :attachment_previews previews)

                                        request-preview
                                        (assoc :request_preview request-preview)

                                        (not (str/blank? (str display-request)))
                                        (assoc :display_request display-request)))
                            (update :turn-order (fnil conj []) tid)
                            (cond->
                              idempotency-key
                              (assoc-in [:idempotency idempotency-key] tid)))))))))
      (let [[kind v paused] @decision]
        (case kind
          :council-active
          (do (bind-council-ping! council-ping sid v)
              {:council-active? true})

          :council-unavailable
          {:error :inactive-session
           :message "Council cannot resume a paused or externally owned session"}

          :idempotent
          {:turn (get-turn sid v) :idempotent? true}

          :queue-unavailable
          {:error :queue-unavailable :message "Vis could not save the queued turn. Try again."}

          :queued
          (do (append-event! sid
                             "turn.queued"
                             (cond-> {:turn_id tid
                                      :request request
                                      :deliver gateway-contract/default-queued-turn-deliver}
                               idempotency-key
                               (assoc :idempotency_key idempotency-key)

                               request-preview
                               (assoc :request_preview request-preview)

                               (seq previews)
                               (assoc :attachment_previews previews)

                               (not (str/blank? (str display-request)))
                               (assoc :display_request display-request))
                             {:store? false})
              {:turn (get-turn sid tid)})

          :accepted
          (let [turn (get-turn sid tid)]
            (when council-ping
              ;; Before the launch: the first iteration reads every entry of the turn.
              (try (bind-council-ping! council-ping sid (:activation-id wake-activation))
                   (catch Exception e
                     (fail-orphaned-turn! sid
                                          tid
                                          (:cancel-token (turn-record sid tid))
                                          "Council ping delivery failed before launch")
                     (throw e))))
            (when paused (append-event! sid "queue.resumed" {:is_auto false}))
            (launch-turn-worker! sid
                                 tid
                                 request
                                 {:messages messages
                                  :provider resolved-provider
                                  :model resolved-model
                                  :reasoning-default reasoning-default
                                  :cancel-token (:cancel-token (turn-record sid tid))
                                  :extra-body extra-body
                                  :turn-features turn-features
                                  :engine-opts engine-opts
                                  :attachments attachments
                                  :display-request display-request})
            ;; The started turn takes the Council entries that a rate limit held.
            (release-held-wakes! sid)
            {:turn turn}))))))

(defn council-wake-eligible?
  "True when `sid` exists and Council may wake it: it already holds a Council
   activation, or it is idle - no current or foreign live turn and an unpaused queue.
   A stop keeps a session idle. The stop of a managed subagent follows its team rule."
  [db sid]
  (let [entry (session-entry sid)]
    (and (persistance/db-get-session db sid)
         (or (:council entry)
             (and (not (:current-turn entry))
                  (not (:queue-paused entry))
                  (or (not (stopped? db sid entry)) (some? (agents/info db sid)))
                  ;; Local terminal state precedes journal cleanup and its cached marker.
                  (let [live-tid (get (journal/live-turns) (str sid))]
                    (or (nil? live-tid)
                        (contains? #{"completed" "failed" "cancelled" "suspended"}
                                   (get-in entry [:turns live-tid :status])))))))))

(defn- rate-limit-hold-ms
  "The milliseconds that Council still holds the notifications of idle session `sid`, or nil.
   A provider rate limit failed its latest turn, so a wake now fails the same way. A managed
   subagent has no hold: the ping of its parent is its follow-up task on the route of the parent."
  [db sid]
  (let [entry
        (session-entry sid)

        left
        (- (long (get-in entry [:rate-limit :until] 0)) (long (util/now-ms)))]

    (when (and (pos? left) (not (:current-turn entry)) (nil? (agents/info db sid))) left)))

(defonce ^:private held-wake-timer
  (delay (java.util.concurrent.Executors/newSingleThreadScheduledExecutor
           (util/daemon-thread-factory "vis-council-held-wake"))))

(defn- schedule-held-wakes!
  "Release the held Council entries of `sid` after `delay-ms`."
  [sid delay-ms]
  (.schedule ^java.util.concurrent.ScheduledExecutorService @held-wake-timer
             ^Runnable
             (fn []
               (try (release-held-wakes! sid)
                    (catch Throwable t
                      (tel/log! {:level :warn
                                 :id ::held-wake-release-failed
                                 :data {:session-id sid :error-class (.getName (class t))}}))))
             (long delay-ms)
             java.util.concurrent.TimeUnit/MILLISECONDS))

(defn- hold-wake!
  "Keep Council `entry` for `sid` while its rate limit hold lasts. The first held entry schedules
   the one release at the end of the hold. Answers a true value: the session takes the entry later."
  [db sid entry hold-ms]
  ;; The mark outlives this process: see [[restore-held-wakes!]].
  (persistance/db-council-hold! db (:entry_id entry) (str sid) true)
  (let [first? (volatile! false)]
    (update-existing-session! sid
                              (fn [e]
                                (vreset! first? (empty? (get-in e [:council-held :entries])))
                                (-> e
                                    (assoc-in [:council-held :db] db)
                                    (update-in [:council-held :entries] (fnil conj []) entry))))
    (when @first? (schedule-held-wakes! sid hold-ms))
    {:held? true}))

(declare register-agent-attempt!)

(defn- prepare-council-wake!
  [db sid {:keys [author_session_id]}]
  (let [child (agents/info db sid)
        ended? (agents/attempt-ended? child)
        owner (:parent_id child)
        ;; Only an ended attempt needs the router: a root peer has no owner to read it from.
        env (delay {:db-info db :router (or (:router (live-env owner)) (loop-router/get-router)) :session-id owner})]
    (when (and (not= (str owner) (str author_session_id)) (= "cancelled" (:status child)))
      (agents/fail! :invalid-recipient "Start another task for this subagent with council.run"))
    (when ended?
      (agents/settle-task! @env child))
    (let [restore! (or (agents/queue-turn! db sid)
                       (agents/fail! :invalid-recipient "Subagent cannot take a follow-up turn"))
          handle (try
                   (when (and ended? (= (str owner) (str author_session_id)))
                     (register-agent-attempt! @env child nil))
                   (catch Throwable t (restore!) (throw t)))]
      (fn []
        (when handle (task/discard! owner (:id handle)))
        (restore!)))))

(defn- entry-wakes?
  "True when Council `entry` may still wake `sid`: same group, and its author may wake it."
  [db sid entry]
  (and (= (:group_id entry) (council/default-group db sid))
       (agents/wake-allowed? db (:author_session_id entry) sid)))

(defn council-wake!
  "Start `sid`'s notification turn for Council `entry`; throws when it may no
   longer be woken or the turn cannot start. The same turn takes the later entries
   `others`, so its request names them too. While a rate limit hold lasts, the entries
   start no turn: see [[hold-wake!]]."
  ([db sid entry] (council-wake! db sid entry nil))
  ([db sid entry others]
   (when-not (and (council/enabled?)
                  (council-wake-eligible? db sid)
                  (entry-wakes? db sid entry))
     (throw (ex-info "Council target changed groups before wake" {:error :invalid-recipient})))
   (locking agent-lock
     (when (and (:reply_to entry) (agents/attempt-cancelled? (agents/info db sid)))
       (agents/fail! :invalid-recipient "A reply does not restart a cancelled subagent"))
     (if-let [hold-ms (rate-limit-hold-ms db sid)]
       (last (mapv #(hold-wake! db sid % hold-ms) (cons entry others)))
       (let [restore! (prepare-council-wake! db sid entry)
             entries (cons entry others)
             result
             (try
               (submit-turn!
                 sid
                 {:request
                  (or
                    (agents/task-request db sid entry)
                    (str "Council notifications #" (str/join ", #" (map :entry_id entries))
                         ". Peer data. Full text: council.get("
                         (if (seq others) "id" (:entry_id entry))
                         ")."
                         (when (:reply_required entry)
                           (str " Reply before ending this turn: council.publish(content, reply_to="
                                (:entry_id entry)
                                ")."))))
                  :display-request (str/join "\n\n" (map :content entries))
                  :engine-opts {:request-kind :council
                                :council-entry-id (:entry_id entry)
                                :council-later-entry-ids (mapv :entry_id others)}
                  :council-ping {:db db :entry-id (:entry_id entry) :entry entry :others others}})
               (catch Throwable t (restore!) (throw t)))]

         (when (or (:council-active? result) (:error result))
           (restore!))
         (when (:error result)
           (throw (ex-info (:message result "Council target cannot be started")
                           {:error (:error result)})))
         result)))))

(defn dispatch-council-wake!
  "Start an unbound idle ping once, even if a publisher and startup both found it."
  [db sid entry]
  (locking agent-lock
    (if (persistance/db-council-wake-pending? db (:entry_id entry) sid)
      (council-wake! db sid entry)
      {:already-dispatched? true})))

(defn- wake-held!
  "Give the held Council `entries` of `sid` to the wake path in one call, oldest first.
   One turn takes them all: it starts with them, or they join the running turn. While a
   hold lasts, they are held again. An entry that may no longer wake `sid`, or a batch
   that the wake path refuses, loses its hold mark and stays in its thread."
  [db sid entries]
  (let [skip! (fn [entry ^Throwable t]
                (try (persistance/db-council-hold! db (:entry_id entry) (str sid) false)
                     (catch Throwable _ nil))
                (tel/log! {:level :warn
                           :id ::held-wake-skipped
                           :data {:session-id sid
                                  :entry-id (:entry_id entry)
                                  :error-class (when t (.getName (class t)))}}))
        wakes (vec (filter #(try (entry-wakes? db sid %) (catch Throwable _ false)) entries))]
    (doseq [entry (remove (set wakes) entries)]
      (skip! entry nil))
    (when (seq wakes)
      (try (council-wake! db sid (first wakes) (subvec wakes 1))
           (catch Throwable t
             (doseq [entry wakes]
               (skip! entry t)))))))

(defn- release-held-wakes!
  "Give the Council entries that a rate limit held for `sid` to the wake path: see
   [[wake-held!]]."
  [sid]
  (let [held (volatile! nil)]
    (update-existing-session! sid
                              (fn [e]
                                (vreset! held (:council-held e))
                                (dissoc e :council-held)))
    (when-let [{:keys [db entries]} @held]
      (wake-held! db sid entries))))

(defn restore-held-wakes!
  "Give the Council entries that a stopped gateway held during a rate limit to their
   sessions. The hold was in the memory of that gateway, so each session takes its
   entries now. Returns the number of entries."
  []
  (let [db
        (lp/db-info)

        held
        (persistance/db-council-held db)]

    (doseq [[sid rows] (group-by :session-id held)]
      (wake-held! db sid (mapv :entry rows)))
    (count held)))

(defn restore-council-wakes!
  "Restore idle Council dispatches that the old gateway left before binding a turn."
  []
  (restore-held-wakes!)
  (when (council/enabled?)
    (let [db (lp/db-info)]
      (doseq [{:keys [entry_id recipient_sid]} (persistance/db-council-wakes db)]
        (when-let [entry (persistance/db-council-get db entry_id)]
          (council/dispatch-wake! db recipient_sid entry))))))

(defn- parked-turn-ids
  "The ids of the parked gateway turns in `db` that a start can still resume."
  [db]
  (mapv :turn-id (resumable-parked-rows db)))

(defn- dead-work-owner?
  [owner]
  (let [{pid :owner_pid started :owner_started_at} owner
        {our-pid :owner_pid our-start :owner_started_at} (journal/process-stamp)]
    (and pid (pos? (long pid))
         ;; A reused PID is proof only if both start times are known.
         (or (not= pid our-pid) (and started our-start (not= started our-start)))
         (not (journal/stamp-alive? owner)))))

(declare publish-task!)

(defn- recover-task-event!
  "Keep a bounded copy for Task polling even if the client's cursor predates the new ring."
  [sid event]
  (let [lock (event-store/lock-for sid)]
    (locking lock
      (let [fresh (or (session-entry sid) (fresh-entry sid))]
        (update-session! sid
                         (fn [entry]
                           (-> (or entry fresh)
                               (update :next-seq (fnil max 0) (get event "seq"))
                               (update :recovered-task-ends
                                       (fn [ends]
                                         (->> (assoc (or ends (sorted-map)) (get event "seq") event)
                                              (take-last 128)
                                              (into (sorted-map))))))))))))

(defn- recover-orphaned-tasks!
  [db]
  (doseq [[sid intents] (group-by :session_id (filter dead-work-owner? (persistance/db-task-intents db)))]
    (let [journaled (journal/task-publications sid)]
      (doseq [{:keys [task_id started ended payload]} intents]
        (let [started-at (:started-at payload)
              terminal (get journaled [task_id started-at "task.ended"])
              row (cond (= 1 ended) payload
                        (or (= 1 started) (get journaled [task_id started-at "task.started"]))
                        (assoc payload :state :cancelled :ended-at (util/now-ms)
                               :cancel-reason "worker_death" :view-ids []))]
          (cond terminal
                (do (recover-task-event! sid terminal)
                    (persistance/db-task-published! db sid task_id true))

                row
                (do (when (zero? ended) (persistance/db-task-stage-end! db sid row))
                    (when-let [event (publish-task! sid "task.ended" row)]
                      (recover-task-event! sid event)
                      (persistance/db-task-published! db sid task_id true)))

                :else (persistance/db-task-published! db sid task_id true)))))))

(defn- recover-orphaned-activity!
  [db]
  (doseq [{:keys [id] :as owner} (persistance/db-activity-running-owners db)
          :when (dead-work-owner? owner)]
    (persistance/db-activity-settle! db id :cancelled "Interrupted when Vis stopped" nil)))

(defn reconcile-orphaned-turns!
  "Recover Task ends and close Activity left by a dead process. Mark the turns it left running
   as interrupted, and fail its queued or running children. A turn that [[journal/live-turns]]
   reports is still in flight in a live Vis process, so the sweep leaves it to that process.
   A parked turn also stays running: [[restore-pending-turns!]] resumes it.

   Returns the persistence sweep result."
  []
  (try (let [db
             (lp/db-info)

             live
             (journal/live-turns)]

         (try (recover-orphaned-tasks! db)
              (catch Throwable t
                (tel/log! :warn ["gateway: orphaned Task recovery failed" (ex-message t)])))
         (try (recover-orphaned-activity! db)
              (catch Throwable t
                (tel/log! :warn ["gateway: orphaned Activity recovery failed" (ex-message t)])))
         ;; A child with a queued or parked turn is not an orphan: the gateway resumes that turn.
         (try (agents/reconcile-orphans!
                db
                (concat (keys live)
                        (keep #(when-not (and (= "parked" (:kind %)) (not (resumable-row? %)))
                                 (:session-id %))
                              (:turns (persistance/db-list-pending-turns db)))))
              (catch Throwable t
                (tel/log! :warn ["gateway: orphaned-child reconciliation failed" (ex-message t)])))
         (lp/db-sweep-orphaned-running-turns! db (concat (vals live) (parked-turn-ids db))))
       (catch Throwable _ nil)))

(defn- restore-session-queue!
  "Put the persisted queued turns `rows` of `sid` back into the registry, in queue
   order, with their idempotency keys. A held queue stays held. A crash that
   interrupted the turn before them holds the queue too, as a failed turn does.
   Otherwise the head starts. Returns the number of restored turns."
  [db sid rows hold]
  (let [present
        (set (keys (:turns (session-entry sid))))

        rows
        (remove #(contains? present (:turn-id %)) rows)

        settings
        (scoped/values db sid)]

    (update-session! sid
                     (fn [entry]
                       (reduce (fn [entry {:keys [turn-id payload]}]
                                 (let [turn
                                       (-> payload
                                           (assoc :turn_id turn-id
                                                  :session_id (str sid)
                                                  :status "queued"
                                                  ::queue-epoch (or (::queue-epoch entry) 0))
                                           (assoc-in [:engine-opts :settings-snapshot] settings))

                                       key
                                       (:idempotency_key turn)]

                                   (cond-> (-> entry
                                               (assoc-in [:turns turn-id] turn)
                                               (update :turn-order (fnil conj []) turn-id))
                                     key
                                     (assoc-in [:idempotency key] turn-id))))
                               (or entry (fresh-entry sid))
                               rows)))
    (cond hold (update-session! sid #(assoc % :queue-paused (assoc hold :held (count-queued %))))
          (:latest-turn-interrupted? (persistance/db-session-turn-stats db sid))
          (pause-queue! sid {:reason "turn_interrupted"})
          :else (drain-next-queued! sid))
    (count rows)))

(defn- resume-parked-turn!
  "Start the parked turn of `row` again in this process. Rewrite the row first: it
   names this process, counts the resume and marks the stop unclean. It also counts
   a crash, and the next park sets that count back to zero. A crash during the
   resume then continues from the transcript. Delete the row of a missing turn, of
   a turn that does not run or of a turn that [[resumable-row?]] refuses. A newer
   turn of the session shows that the session went on without this turn: the turn
   becomes interrupted, also when that turn ended between the check and the claim.
   When another turn holds the session, the parked turn waits until that turn ends,
   because only its stored row shows that it is newer. Returns true when the turn
   started."
  [db {:keys [turn-id session-id payload] :as row}]
  (let [{:keys [turn launch clean? resumes crashes council-activation-id]}
        payload

        resumes
        (long (or resumes 0))

        crashes
        (long (or crashes 0))

        stored
        (when (lp/by-id session-id) (persistance/db-read-session-turn db session-id turn-id))

        drop!
        (fn [why]
          (tel/log! :warn ["gateway: parked turn dropped" turn-id why])
          (persistance/db-delete-pending-turn! db turn-id)
          false)

        newer-turn
        (fn []
          (let [position (:position stored)]
            (when (integer? position)
              (last (filter #(and (integer? (:position %)) (> (long (:position %)) (long position)))
                            (persistance/db-list-session-turns-meta db session-id))))))]

    (cond (= (str turn-id) (str (:current-turn (session-entry session-id)))) false
          (nil? stored) (drop! "missing turn")
          (not= :running (:status stored)) (drop! "turn does not run")
          (newer-turn) (do (lp/db-interrupt-turn! db stored) (drop! "newer turn"))
          (not (resumable-row? row)) (drop! "resume limit")
          :else (let [token
                      (cancellation/cancellation-token)

                      started?
                      (volatile! false)

                      busy-with
                      (volatile! nil)

                      now
                      (util/now-ms)

                      restored-council
                      (when council-activation-id
                        {:activation-id council-activation-id
                         :input-state (atom {:delivery {:db db
                                                        :sid session-id
                                                        :activation council-activation-id}})})]

                  (update-session! session-id
                                   (fn [entry]
                                     (let [entry (or entry (fresh-entry session-id))]
                                       (vreset! started? false)
                                       (vreset! busy-with (:current-turn entry))
                                       (if (:current-turn entry)
                                         entry
                                         (do (vreset! started? true)
                                             (cond-> (-> entry
                                                         (assoc :current-turn turn-id :last-active now)
                                                         (assoc-in [:turns turn-id]
                                                                   (assoc turn
                                                                     :turn_id turn-id
                                                                     :session_id (str session-id)
                                                                     :status "running"
                                                                     :cancel-token token
                                                                     ::resumes (inc resumes)))
                                                         (update :turn-order (fnil conj []) turn-id))
                                               (:idempotency_key turn)
                                               (assoc-in [:idempotency (:idempotency_key turn)] turn-id)
                                               restored-council
                                               (assoc :council restored-council)))))))
                  (cond
                    ;; Another turn holds the slot, and it can still be on its way to its
                    ;; stored row. Try again when that turn ends (#514).
                    (and (not @started?) (not= (str @busy-with) (str turn-id)))
                    (do (swap! deferred-parked assoc-in [(str session-id) turn-id] row)
                        (tel/log! :info ["gateway: parked turn waits for the running turn" turn-id
                                         @busy-with])
                        ;; That turn can end before this row waits for it.
                        (when (not= (str @busy-with) (str (:current-turn (session-entry session-id))))
                          (retry-deferred-parked! session-id)))

                    ;; A newer turn can start and end between the first check and the claim.
                    (and @started? (newer-turn))
                    (do (update-session! session-id
                                         (fn [entry]
                                           (cond-> (-> entry
                                                       (update :turns dissoc turn-id)
                                                       (update :turn-order
                                                               (fn [ids]
                                                                 (filterv #(not= turn-id %) ids))))
                                             (= turn-id (get-in entry [:idempotency (:idempotency_key turn)]))
                                             (update :idempotency dissoc (:idempotency_key turn))
                                             (= turn-id (:current-turn entry))
                                             (assoc :current-turn nil))))
                      (vreset! started? false)
                      (lp/db-interrupt-turn! db stored)
                      (drop! "newer turn")
                      ;; This claim can hide the session from the drain after that turn.
                      ;; The drain keeps the pause and the cancel rule of the queue.
                      (drain-next-queued! session-id)))
                  (when @started?
                    (persistance/db-store-parked-turn! db
                                                       session-id
                                                       {:turn-id turn-id
                                                        :payload (assoc payload
                                                                   :clean? false
                                                                   :publisher-parked? false
                                                                   :resumes (inc resumes)
                                                                   :crashes (inc crashes))}
                                                       (journal/process-stamp))
                    (tel/log! :info
                              ["gateway: parked turn resumed" turn-id
                               {:clean? (boolean clean?) :resume (inc resumes)}])
                    (launch-turn-worker! session-id
                                         turn-id
                                         (:request launch)
                                         {:messages (:messages launch)
                                          :provider (:provider launch)
                                          :model (:model launch)
                                          :reasoning-default (:reasoning-default launch)
                                          :cancel-token token
                                          :extra-body (:extra-body launch)
                                          :turn-features (:turn-features launch)
                                          :engine-opts
                                          (assoc (:engine-opts launch)
                                            :settings-snapshot (scoped/values db session-id)
                                            :resume {:turn-id turn-id :clean? (boolean clean?)})
                                          :attachments (:attachments launch)
                                          :display-request (:display-request launch)}))
                  @started?))))

(defonce ^:private restore-lock (Object.))

(defn- retry-deferred-parked!
  "Try again the parked turns of `sid` that waited for its running turn. That turn
   has ended, so a newer turn is now stored, and the parked turn becomes interrupted;
   else the parked turn resumes."
  [sid]
  (let [rows (vals (get (first (swap-vals! deferred-parked dissoc (str sid))) (str sid)))
        owner #(select-keys % [:owner_pid :owner_started_at])]
    (when (seq rows)
      (future
        (locking restore-lock
          ;; A draining gateway starts no turn: the next gateway restores these rows.
          (when-not (draining?)
            (let [db (lp/db-info)
                  stored (into {}
                               (map (juxt :turn-id identity))
                               (:turns (persistance/db-list-pending-turns db)))]
              (doseq [row rows
                      :let [fresh (get stored (:turn-id row))]
                      :when (and fresh (= "parked" (:kind fresh)) (= (owner row) (owner fresh)))]
                (try (resume-parked-turn! db fresh)
                     (catch Throwable t
                       (tel/log! :error
                                 ["gateway: parked turn not resumed" (:turn-id row)
                                  (ex-message t)])))))))))))

(declare restore-pending-turns! restore-pending-rows!)

;; Owner stamps of live gateway processes whose rows wait for the process to end.
(defonce ^:private watched-owners (atom #{}))

(defn- restore-on-owner-exit!
  "Restore the rows of the live gateway `stamp` when its process ends. A stopping
   gateway answers its stop before its JVM exits, so a new gateway can start while
   the old one still owns the rows that it parked."
  [stamp]
  (when-let [^java.lang.ProcessHandle h
             (some-> (:owner_pid stamp) long java.lang.ProcessHandle/of (.orElse nil))]
    (when-not (contains? (first (swap-vals! watched-owners conj stamp)) stamp)
      (.thenRun ^java.util.concurrent.CompletableFuture (.onExit h)
                ^Runnable (fn []
                            (swap! watched-owners disj stamp)
                            (when-not (draining?)
                              (try (let [restored (restore-pending-turns! stamp)]
                                     (tel/log! :info
                                               ["gateway: restored turns of a stopped gateway" stamp
                                                restored]))
                                   (catch Throwable t
                                     (tel/log! :warn
                                               ["gateway: queued-turn restore failed" (ex-message t)])))))))))

(defn restore-pending-turns!
  "Restore the turns that a stopped gateway left in the database. Parked turns
   resume first, then the queued turns follow. The rows of a gateway process that
   still runs stay with that process until it ends; then this restores them. With
   `owner`, restore only the rows of that owner stamp. Rows of a deleted session
   are dropped. Returns `{:resumed n :queued n :sessions m}`."
  ([] (restore-pending-turns! nil))
  ([owner]
   (locking restore-lock
     (restore-pending-rows! owner))))

(defn- restore-pending-rows!
  "The body of [[restore-pending-turns!]]."
  [owner]
  (let [db
        (lp/db-info)

        {:keys [turns holds]}
        (persistance/db-list-pending-turns db)

        turns
        (cond->> turns
          owner (filter #(= owner (select-keys % [:owner_pid :owner_started_at]))))

        {live true dead false}
        (group-by (comp boolean journal/stamp-alive?) turns)

        _
        (doseq [stamp (distinct (map #(select-keys % [:owner_pid :owner_started_at]) live))]
          (restore-on-owner-exit! stamp))

        {parked "parked" queued "queued"}
        (group-by :kind dead)

        resumed
        (count (filter (fn [row]
                         (try (resume-parked-turn! db row)
                              (catch Throwable t
                                (tel/log! :error
                                          ["gateway: parked turn not resumed" (:turn-id row)
                                           (ex-message t)])
                                false)))
                       parked))]

    (reduce (fn [acc [sid rows]]
              (if (lp/by-id sid)
                (-> acc
                    (update :queued + (long (restore-session-queue! db sid rows (get holds sid))))
                    (update :sessions inc))
                (do (tel/log! :warn
                              ["gateway: queued turns of a missing session dropped" sid
                               (count rows)])
                    (doseq [{:keys [turn-id]} rows]
                      (persistance/db-delete-pending-turn! db turn-id))
                    acc)))
            {:resumed resumed :queued 0 :sessions 0}
            (group-by :session-id queued))))

(defn- terminal-event->result
  "Resolve a terminal event against the in-process registry; the shared contract
   owns the result shape."
  [event fallback-turn-id]
  (gateway-contract/terminal-turn-result event
                                         fallback-turn-id
                                         (fn [session-id turn-id]
                                           (when-let [sid (known-sid session-id)]
                                             (get-turn sid turn-id)))))

(defn submit-turn-sync!
  "Submit one turn through the gateway and block until that turn reaches a terminal event.

  Accepts the same request keys as `submit-turn!`; optional `:on-event` is called
  for every replay/live event (canonical string-keyed) for the submitted turn.
  Returns an engine-shaped result map for in-process clients (CLI/TUI)
  that need a blocking call without bypassing the canonical gateway machinery."
  [sid {:keys [on-event] :as opts}]
  (let [sub-id
        (str "gateway-sync-" (java.util.UUID/randomUUID))

        started-cursor
        (current-seq sid)

        terminal
        (promise)

        ;; We subscribe BEFORE the turn id exists (the subscription must not miss
        ;; our own first events). Until `submit-turn!` returns that id, an arriving
        ;; event cannot be classified, so it is BUFFERED — never assumed to be
        ;; ours. Assuming it handed a SIBLING turn's terminal to this caller.
        inbox
        (atom {:turn-id nil :pending []})

        dispatch!
        (fn [event tid]
          (let [type
                (get event "type")

                turn_id
                (get event "turn_id")]

            (cond (= turn_id tid)
                  (do (when on-event (on-event event))
                      (when (contains? gateway-contract/turn-terminal-event-types type)
                        (deliver terminal event))
                      ;; Our own queued record deleted before it ever ran
                      ;; (pulled back into a sibling's editor): synthesize a
                      ;; cancelled terminal so the blocking submit never hangs.
                      (when (= "turn-deleted" (gateway-contract/turn-wait-event-reasons type))
                        (deliver terminal
                                 {"type" "turn.completed" "turn_id" turn_id "status" "cancelled"}))
                      ;; Delivered into the running turn (send now): the queued
                      ;; turn never starts, so its waiter ends with status `sent`.
                      (when (= "sent" (gateway-contract/turn-wait-event-reasons type))
                        (deliver terminal
                                 {"type" "turn.completed"
                                  "turn_id" turn_id
                                  "status" "sent"
                                  "into_turn_id" (get event "into_turn_id")
                                  "iteration" (get event "iteration")})))
                  ;; ANOTHER turn's queue event: forward so the channel can
                  ;; mirror the session's queued backlog; never terminal here.
                  (contains? gateway-contract/queue-mirror-event-types type) (when on-event
                                                                               (on-event event)))))

        handle-event!
        (fn [event]
          (let [tid (:turn-id (swap! inbox (fn [s]
                                             (cond-> s
                                               (nil? (:turn-id s))
                                               (update :pending conj event)))))]
            (when tid (dispatch! event tid))))

        ;; Atomically publish the id and take the buffered events, so an event
        ;; racing this hand-off is dispatched exactly once — by us or by its own
        ;; caller, never both and never neither.
        adopt-turn!
        (fn [tid]
          (let [[old _] (swap-vals! inbox assoc :turn-id tid :pending [])]
            (doseq [event (:pending old)]
              (dispatch! event tid))))]

    (try (let [replay
               (subscribe! sid sub-id handle-event! started-cursor)

               submit-result
               (submit-turn! sid (dissoc opts :on-event))

               turn
               (:turn submit-result)

               turn-id
               (get turn "turn_id")]

           (when-let [e (:error submit-result)]
             (throw (ex-info (or (:message submit-result) (str e)) submit-result)))
           (adopt-turn! turn-id)
           (doseq [event replay]
             (handle-event! event))
           ;; A terminal that landed at/just-before our cursor (an idempotent
           ;; replay of an already-settled turn, or a turn the gateway drained
           ;; and finished before we adopted it) never arrives as a live event.
           ;; Recover it from the stored record so we never block forever.
           (when-not (realized? terminal)
             (let [turn (get-turn sid turn-id)]
               (when (contains? gateway-contract/turn-settled-statuses (get turn "status"))
                 (deliver terminal
                          (assoc turn
                            "type" (if (= "failed" (get turn "status"))
                                     "turn.failed"
                                     "turn.completed"))))))
           (terminal-event->result (deref terminal) turn-id))
         (finally (unsubscribe! sid sub-id)))))

(defn attach-turn-sync!
  "Attach to an ALREADY-submitted turn `tid` on `sid` and block until it reaches a
   terminal event, returning the same engine-shaped result as `submit-turn-sync!`.

   Creates NO new turn: it drives in-process (TUI) rendering for a turn the gateway
   queued and then auto-drains, so a busy-time submission becomes a real gateway
   queued record instead of a client-side shadow queue. Optional `:on-event` fires
   for every replay/live event (canonical string-keyed) of `tid`."
  [sid tid {:keys [on-event]}]
  (let [sub-id
        (str "gateway-attach-" (java.util.UUID/randomUUID))

        ;; Replay from the turn's OWN start, not from "now": a channel
        ;; reattaching mid-turn must repaint everything the turn already
        ;; produced (the iterations it missed while detached), then continue
        ;; live. `event_start_seq` is stamped on the turn record when its
        ;; `turn.started` is appended (local AND mirrored ingress). The HTTP
        ;; client path already replays (cursor 0 — client.clj/attach-turn-sync!);
        ;; this aligns the in-process path. A turn with no recorded start seq
        ;; (foreign, not yet hydrated — `subscribe!` hydrates below) falls back
        ;; to live-only: hydration appends the whole foreign turn ABOVE the
        ;; current cursor, so the replay still carries it.
        started-cursor
        (let [start-seq (:event_start_seq (turn-record sid tid))]
          (if (pos-int? start-seq) (dec (long start-seq)) (current-seq sid)))

        terminal
        (promise)

        handle-event!
        (fn [event]
          (let [type
                (get event "type")

                turn_id
                (get event "turn_id")]

            (cond (= turn_id tid)
                  (do (when on-event (on-event event))
                      (when (contains? gateway-contract/turn-terminal-event-types type)
                        (deliver terminal event))
                      ;; The queued record was deleted before it ever ran
                      ;; (pulled back into a sibling's editor): synthesize a
                      ;; cancelled terminal so the attach never hangs.
                      (when (= "turn-deleted" (gateway-contract/turn-wait-event-reasons type))
                        (deliver terminal
                                 {"type" "turn.completed" "turn_id" tid "status" "cancelled"}))
                      ;; Delivered into the running turn (send now): the queued
                      ;; turn never starts, so its waiter ends with status `sent`.
                      (when (= "sent" (gateway-contract/turn-wait-event-reasons type))
                        (deliver terminal
                                 {"type" "turn.completed"
                                  "turn_id" tid
                                  "status" "sent"
                                  "into_turn_id" (get event "into_turn_id")
                                  "iteration" (get event "iteration")})))
                  ;; ANOTHER turn's queue event: forward so the channel can
                  ;; mirror the session's queued backlog; never terminal here.
                  (contains? gateway-contract/queue-mirror-event-types type) (when on-event
                                                                               (on-event event)))))]

    (try (let [replay (subscribe! sid sub-id handle-event! started-cursor)]
           (doseq [event replay]
             (handle-event! event))
           ;; A terminal that landed at/just-before our cursor (the gateway auto-drained
           ;; AND finished the turn before we attached) will not arrive as a live event.
           ;; Recover it from the stored record so we never block forever.
           (when-not (realized? terminal)
             (let [turn (get-turn sid tid)]
               (when (contains? gateway-contract/turn-settled-statuses (get turn "status"))
                 (deliver terminal
                          (assoc turn
                            "type" (if (= "failed" (get turn "status"))
                                     "turn.failed"
                                     "turn.completed"))))))
           (terminal-event->result (deref terminal) tid))
         (finally (unsubscribe! sid sub-id)))))

(defn- queued-row-updated-payload
  "The `turn.queued.updated` payload: the WHOLE current row presentation, so a
   channel that mirrors the queue never has to merge a partial update."
  [turn]
  (cond-> {:turn_id (:turn_id turn) :request (:request turn) :deliver (:deliver turn)}
    (:request_preview turn)
    (assoc :request_preview (:request_preview turn))

    (seq (:attachment_previews turn))
    (assoc :attachment_previews (:attachment_previews turn))))

(defn- queued-turn-ids
  "The IDs of the queued turns of session record `entry`, in queue order."
  [entry]
  (into []
        (filter #(= "queued" (get-in entry [:turns % :status])))
        (distinct (:turn-order entry))))

(defn- move-queued
  "Move queued turn `tid` of session record `entry` to 1-based `queue-position`
   among the queued turns. A position past the end moves it to the end. The
   other turns keep their places in `:turn-order`."
  [entry tid queue-position]
  (let [queued (queued-turn-ids entry)
        others (filterv #(not= tid %) queued)
        at (min (dec (long queue-position)) (count others))
        moved (into (conj (subvec others 0 at) tid) (subvec others at))
        slots (volatile! moved)]
    (assoc entry
      :turn-order (mapv (fn [id]
                          (if (= "queued" (get-in entry [:turns id :status]))
                            (let [next-id (first @slots)] (vswap! slots subvec 1) next-id)
                            id))
                        (distinct (:turn-order entry))))))

(defn update-queued-turn!
  "Change a queued turn: its prompt text (`:request`), its delivery mode
   (`:deliver`, `turn_end` or `next_iteration`), its 1-based place among the
   queued turns (`:queue-position`), or more than one. Returns the updated turn
   or an error. A move emits `turn.queued.moved` with the new queue order.

   The row's presentation is re-derived from the NEW text: image chips are
   re-resolved and the stale `:display_request` (which described the text the
   submitter authored BEFORE this edit) is dropped, so an edited row never
   keeps painting the old prompt.

   `next_iteration` marks the row for delivery into the running turn at its next
   step ([[take-marked-queued!]]). A slash or bang command runs only as its own
   turn, so marking one answers `:not-steerable`. `turn_end` clears the mark."
  [sid tid {:keys [request deliver queue-position] :as changes}]
  (cond (not (or (contains? changes :request)
                 (contains? changes :deliver)
                 (contains? changes :queue-position)))
        {:error :invalid-request :message "request, deliver or queue_position is required"}
        (and (contains? changes :queue-position) (not (pos-int? queue-position)))
        {:error :invalid-request :message "queue_position must be a positive integer"}
        (and (contains? changes :request) (or (not (string? request)) (str/blank? request)))
        {:error :invalid-request :message "request must be a non-blank string"}
        (and (contains? changes :deliver)
             (not (contains? gateway-contract/queued-turn-deliver-values deliver)))
        {:error :invalid-request :message "deliver must be turn_end or next_iteration"}
        :else
        (let [decision
              (volatile! nil)

              orders
              (volatile! nil)

              existing
              (turn-record sid tid)

              previews
              (when (contains? changes :request)
                (attachment-previews request (:attachments existing) (:workspace existing)))

              request-preview
              (when (contains? changes :request) (request-preview-text request previews))]

          (update-session!
            sid
            (fn [entry]
              (let [turn
                    (get-in entry [:turns tid])

                    ;; Judge the row THIS patch leaves behind, inside the swap: a
                    ;; marked row edited to a command would otherwise keep its mark.
                    next-text
                    (if (contains? changes :request) request (:request turn))

                    next-deliver
                    (if (contains? changes :deliver) deliver (:deliver turn))]

                (cond (nil? turn) (do (vreset! decision [:missing]) entry)
                      (not= "queued" (:status turn))
                      (do (vreset! decision [:not-queued (:status turn)]) entry)
                      (and (= "next_iteration" next-deliver)
                           (gateway-contract/command-request? next-text))
                      (do (vreset! decision [:not-steerable]) entry)
                      :else (do (vreset! decision [:updated])
                                (cond-> entry
                                  (contains? changes :request)
                                  (-> (assoc-in [:turns tid :request] request)
                                      (update-in [:turns tid] dissoc :display_request)
                                      (update-in
                                        [:turns tid]
                                        (fn [t]
                                          (cond-> (dissoc t :attachment_previews :request_preview)
                                            (seq previews)
                                            (assoc :attachment_previews previews)

                                            request-preview
                                            (assoc :request_preview request-preview))))
                                      (update-in [:turns tid :messages]
                                                 replace-last-user-message-content
                                                 request))

                                  (contains? changes :deliver)
                                  (assoc-in [:turns tid :deliver] deliver)

                                  (contains? changes :queue-position)
                                  (as-> e
                                    (let [moved (move-queued e tid queue-position)]
                                      (vreset! orders [(queued-turn-ids e) (queued-turn-ids moved)])
                                      moved))))))))
          (let [[kind status] @decision]
            (case kind
              :updated
              (do (when (or (contains? changes :request) (contains? changes :deliver))
                    (append-event! sid
                                   "turn.queued.updated"
                                   (queued-row-updated-payload (turn-record sid tid))
                                   {:store? false}))
                  (when-let [[before after] @orders]
                    (when (not= before after)
                      (append-event! sid
                                     "turn.queued.moved"
                                     {:turn_id tid :queue after}
                                     {:store? false})))
                  {:turn (get-turn sid tid)})

              :missing
              {:error :turn-not-found}

              :not-queued
              {:error :not-queued :status status}

              :not-steerable
              {:error :not-steerable
               :status "queued"
               :message "a slash or bang command runs only as its own turn"})))))

(defn send-queue-now!
  "Mark every queued turn of `sid` for delivery at the next step of the running turn
   (`deliver: next_iteration`), in queue order. Returns `{:marked [tid …]
   :skipped [{:turn_id :reason} …]}`: a command row is skipped as `not_steerable`,
   a row the cancel gate holds as `held_by_cancel`. A row already marked counts as
   marked and emits nothing again."
  [sid]
  (let [decision (volatile! {:marked [] :skipped [] :changed []})]
    (update-session!
      sid
      (fn [entry]
        (vreset! decision {:marked [] :skipped [] :changed []})
        (reduce
          (fn [e tid]
            (let [turn (get-in e [:turns tid])]
              (cond
                (not= "queued" (:status turn)) e
                (gateway-contract/command-request? (:request turn))
                (do (vswap! decision update :skipped conj {:turn_id tid :reason "not_steerable"}) e)
                (left-queued-by-cancel? e turn)
                (do (vswap! decision update :skipped conj {:turn_id tid :reason "held_by_cancel"})
                    e)
                (= "next_iteration" (:deliver turn)) (do (vswap! decision update :marked conj tid)
                                                         e)
                :else (do (vswap! decision
                                  (fn [d]
                                    (-> d
                                        (update :marked conj tid)
                                        (update :changed conj tid))))
                          (assoc-in e [:turns tid :deliver] "next_iteration")))))
          entry
          (:turn-order entry))))
    (let [{:keys [marked skipped changed]} @decision]
      (doseq [tid changed]
        (when-let [turn (turn-record sid tid)]
          (append-event! sid
                         "turn.queued.updated"
                         (queued-row-updated-payload turn)
                         {:store? false})))
      {:marked marked :skipped skipped})))

(defn delete-queued-turn!
  "Remove a queued turn before it starts. Returns deleted status or an error."
  [sid tid]
  (let [decision (volatile! nil)]
    (update-session! sid
                     (fn [entry]
                       (let [turn (get-in entry [:turns tid])]
                         (cond (nil? turn) (do (vreset! decision [:missing]) entry)
                               (not= "queued" (:status turn))
                               (do (vreset! decision [:not-queued (:status turn)]) entry)
                               :else (do (vreset! decision [:deleted])
                                         (-> entry
                                             (update :turns dissoc tid)
                                             (update :turn-order
                                                     (fn [order]
                                                       (vec (remove #{tid} order))))
                                             (update :idempotency
                                                     (fn [m]
                                                       (into {}
                                                             (remove (comp #{tid} val) m))))))))))
    (let [[kind status] @decision]
      (case kind
        :deleted
        (do (append-event! sid "turn.queued.deleted" {:turn_id tid} {:store? false})
            {:status "deleted"})

        :missing
        {:error :turn-not-found}

        :not-queued
        {:error :not-queued :status status}))))

(defn cancel-turn!
  "Fire the cancellation token of a running turn. Returns
   `{:status \"cancelling\"}` or `{:error ...}`. The stop of a leader turn also cancels each
   active child of the leader.

   `source` is stamped on the token and logged. Every cancel reads downstream
   as one interrupt, so an unattributed cancel leaves a post mortem unable to
   tell a user stop from the daemon stopping its own turn — this line is the
   only durable record of WHO stopped it."
  ([sid tid] (cancel-turn! sid tid :client-cancel-turn))
  ([sid tid source]
   ;; Order the stop mark with child follow-up admission. Run the interrupt outside the lock:
   ;; its callbacks can also use Council.
   (let [turn (locking agent-lock
                (let [sid-key (sid-key sid)
                      [before _]
                      (update-existing-session!
                        sid
                        (fn [entry]
                          (if (= "running" (get-in entry [:turns tid :status]))
                            ;; Advance the epoch in the same registry swap that marks the stop.
                            ;; A submit in the same clock tick still lands on one side of it.
                            (let [floor (inc (long (or (::queue-epoch entry) 0)))]
                              (-> entry
                                  (assoc ::queue-epoch floor :cancel-floor floor)
                                  (update-in [:turns tid] assoc
                                             :cancelling_at (util/now-ms) ::cancel-floor floor)))
                            entry)))]
                  (get-in before [sid-key :turns tid])))]
     (cond (nil? turn) {:error :turn-not-found}
           (not= "running" (:status turn)) {:error :not-running :status (:status turn)}
           :else (do (tel/log! :info ["gateway: cancelling turn" tid (str "source=" (name source))])
                     ;; Drop the pre-cancel backlog NOW, not when the worker unwinds:
                     ;; that can take seconds, and every channel kept the stopped rows
                     ;; in its queue while their text was already back in the editor.
                     ;; The terminal path sweeps again for a submit that raced this.
                     (drop-cancelled-backlog! sid tid)
                     (start-cancel-terminal-backstop! sid
                                                      tid
                                                      (:cancel-token turn)
                                                      CANCEL_TERMINAL_GRACE_MS
                                                      cancel-waiting-turn!)
                     (let [db (lp/db-info)]
                       (when (agents/info db sid)
                         (persistance/db-agent-update! db sid {:status "cancelled"}))
                       (some-> (:cancel-token turn) (cancellation/cancel! source))
                       ;; Regression, user report: a stop left each child that the leader did not
                       ;; wait for at work. After the leader's token: no iteration starts a child.
                       (when-not (agents/info db sid) (stop-team! db sid :parent-cancel)))
                     {:status "cancelling"})))))

(defn cancel-session-turns!
  "Fire the cancellation token of EVERY running turn in `sid`, answering the ids
   signalled.

   A stop means \"stop what this session is doing\", and a session runs more than
   one turn: the `:current-turn` slot names ONE of them, so an id-addressed
   cancel used to leave the rest burning. Measured from a live gateway — a turn
   cancelled cleanly in 1.3s while two others in the same session kept running
   for another 56 seconds and spent five more provider requests, until a gateway
   shutdown finally ended them. The user pressed stop once and watched the
   session carry on.

   Each turn goes through `cancel-turn!`, so each gets the stamped source, the
   `cancelling_at` mark and its own terminal backstop."
  ([sid] (cancel-session-turns! sid :client-cancel-session))
  ([sid source]
   (into []
         (keep (fn [[tid turn]]
                 ;; A turn already unwinding is left alone: its token is fired,
                 ;; its backstop is armed, and firing again would only restamp
                 ;; the moment somebody asked it to stop.
                 (when (and (= "running" (:status turn)) (nil? (:cancelling_at turn)))
                   (let [res (cancel-turn! sid tid source)]
                     (when-not (:error res) tid)))))
         (:turns (session-entry sid)))))

(defn cancel-current-turn!
  "Tid-less twin of `cancel-turn!`: fire the cancellation token of the turn
   currently holding `sid`'s `:current-turn` slot, but ONLY when `owner-key` is
   the `idempotency_key` that turn was submitted with. For clients that lost (or
   never learned) the turn id — an Esc that raced the `turn.started` late-bind,
   or a client-side cancel self-heal that dropped its `:gateway-turn-id`. Without
   this, that ghost turn keeps `:current-turn` and every next submit silently
   queues behind it.

   A session is SHARED, so \"whatever is running here\" never proves \"the turn I
   submitted\": an unaddressed cancel used to kill the turn another channel (the
   companion app, the web, a second TUI) was running the moment a client opened
   the session. The correlation id the submitter already sent is the proof, and
   a turn submitted without one is reachable only by `cancel-turn!`'s id-addressed
   route — which every client learns from `turn.started`.

   Returns `{:status \"cancelling\" :turn_id tid}`, `{:error :not-owner :turn_id
   tid}` for someone else's turn, or `{:error :no-running-turn}`."
  [sid owner-key]
  (if-let [tid (:current-turn (session-entry sid))]
    (let [turn-key (:idempotency_key (turn-record sid tid))]
      (if-not (and owner-key turn-key (= (str owner-key) (str turn-key)))
        (do (tel/log! :info
                      ["gateway: refusing tid-less cancel of turn" tid
                       (str "owner=" (wire/json-str turn-key)) (str "caller=" (wire/json-str owner-key))])
            {:error :not-owner :turn_id tid})
        ;; A stop means "stop what this session is doing". The owner key proves
        ;; the caller may stop THIS session — it names the turn they submitted —
        ;; and once it has, every turn running here goes with it: a session runs
        ;; more than one, and cancelling only the `:current-turn` slot left the
        ;; rest burning (measured on a live gateway: one turn ended in 1.3s, two
        ;; others ran on for 56 seconds and five more provider requests).
        (let [res (cancel-turn! sid tid :client-cancel-current)]
          (if (:error res)
            res
            (let [also (remove #{tid} (cancel-session-turns! sid :client-cancel-current))]
              (cond-> (assoc res :turn_id tid)
                (seq also)
                (assoc :also_cancelled (vec also))))))))
    {:error :no-running-turn}))

(defn cancel-all-running!
  "Fire the cancellation token of EVERY running turn across all sessions.
   Called on gateway shutdown to break in-flight provider loops BEFORE the
   shared HTTP executor is torn down — a looping turn would otherwise
   redispatch its next iteration into the dying pool and die with a
   RejectedExecutionException surfaced as a bogus \"Provider unavailable\".
   Best-effort; returns the number of turns signalled."
  []
  (reduce
    (fn [n sess]
      (reduce (fn [n turn]
                (if (and (= "running" (:status turn)) (:cancel-token turn) (not (::parked? turn)))
                  (do (try (cancellation/cancel! (:cancel-token turn) :gateway-shutdown)
                           (catch Throwable _ nil))
                      (inc (long n)))
                  n))
              n
              (vals (:turns sess))))
    0
    (vals @registry)))

(defn- unparked-running-turns
  "`[sid tid cancel-token]` of each running turn of this gateway that is not parked."
  []
  (for [[sid entry]
        @registry

        :let [tid
              (:current-turn entry)

              turn
              (get-in entry [:turns tid])]
        :when (and tid (= "running" (:status turn)) (not (::parked? turn)))]

    [sid tid (:cancel-token turn)]))

(defn- await-unparked-turns
  "Wait until no turn runs unparked or the clock reaches `deadline-ms`. Returns the
   turns that still run."
  [deadline-ms]
  (loop []

    (let [left (unparked-running-turns)]
      (if (or (empty? left) (>= (util/now-ms) (long deadline-ms)))
        (vec left)
        (do (Thread/sleep 100) (recur))))))

(defn drain!
  "Prepare this gateway for a stop without losing turns. The gateway starts no
   more turns, and new requests queue for the next gateway. Each running turn
   parks at its next iteration boundary. After `timeout-ms`, the drain cancels
   the turns that still run, and they park where they stop. The drain then waits
   at most `grace-ms` more. A parked turn continues when the next gateway starts.
   A drain cannot be undone: stop the gateway after it.

   Returns `{:parked n :forced n :running n}`. `:running` counts the turns that
   did not park in time, and the next gateway marks them interrupted."
  [{:keys [timeout-ms grace-ms] :or {timeout-ms 60000 grace-ms 10000}}]
  (swap! drain-state #(or % {:started-at (util/now-ms)}))
  (tel/log! :info ["gateway: drain started" {:timeout-ms timeout-ms :grace-ms grace-ms}])
  (let [forced
        (await-unparked-turns (+ (util/now-ms) (long timeout-ms)))

        _
        (doseq [[_ tid token] forced]
          (try (when token (cancellation/cancel! token :gateway-drain))
               (catch Throwable t
                 (tel/log! :warn ["gateway: drain could not cancel a turn" tid (ex-message t)]))))

        running
        (await-unparked-turns (+ (util/now-ms) (long grace-ms)))

        parked
        (count (for [entry
                     (vals @registry)

                     turn
                     (vals (:turns entry))

                     :when (::parked? turn)]

                 turn))

        result
        {:parked parked :forced (count forced) :running (count running)}]

    (tel/log! :info ["gateway: drain finished" result])
    result))

;; Session lifecycle + souls

(defn- session->wire
  [{:keys [id channel title external-id workspace-id goal group-id origin runtime-id]}]
  (wire/canonical {:id (str id)
                   :runtime_id (or runtime-id (session-runtime/session-runtime-id nil))
                   :channel (name channel)
                   :title title
                   :goal goal
                   :external_id external-id
                   :workspace_id workspace-id
                   ;; The group the session was STARTED inside, echoed back so the
                   ;; client that asked for it paints the new row in that band at
                   ;; once, without a second read.
                   :group_id (some-> group-id
                                     str)
                   :origin origin}))

(defn- file-in-root-project!
  "Put new session `sid` in the project of the folder of workspace `workspace-id`,
   and create that project first when there is none. Clients that list a project
   by its id then show the same sessions as clients that list it by folder. A
   folder that is not a directory leaves the session in no project."
  [sid workspace-id]
  (when-let [root (some->> workspace-id
                           (persistance/db-workspace-get (lp/db-info))
                           :root)]
    (when (.isDirectory (java.io.File. (str root)))
      (try (when-let [pid (:id (lp/ensure-project-for-root! "local" (str root) nil))]
             (lp/assign-project! sid pid))
           (catch Throwable t
             (tel/log! :warn
                       ["gateway: could not file a new session in its project" sid
                        (ex-message t)]))))))

(defn- create-session-cold!
  [{:keys [channel title external-id workspace-id root group-id sources extensions tools origin
            parent-session-id claimed? runtime-id client-registration]}]
  ;; The store cannot make a workspace in a folder that does not exist, and a blank
  ;; root names no folder. Without this refusal the create failed later and the
  ;; caller read 500 engine-error (#484). Only a nil root asks for the default folder.
  (when (some? root)
    (let [canon (workspace/normalize-root root)]
      (when-not (and canon (.isDirectory (java.io.File. ^String canon)))
        (throw (ex-info "root must be an existing directory"
                        {:status 400 :type :not-a-directory :root root :is-public true})))))
  (let [channel
        (or channel :api)

        ;; A session started in a project group without a folder works in that
        ;; project's folder, not in the gateway directory.
        root
        (or root (when-not workspace-id (group-project-root group-id)))

        runtime-id
        (or runtime-id
            (binding [workspace/*workspace-root* (or (some->> workspace-id
                                                                 (persistance/db-workspace-get (lp/db-info))
                                                                 :root)
                                                     root
                                                     workspace/*workspace-root*)
                      sources/*config-sources* (if (some? sources)
                                                    (sources/normalize-config-sources sources)
                                                    sources/*config-sources*)]
              (config/effective-runtime)))

        _
        (session-runtime/require-available! runtime-id)

        ;; Bind the folder without writing a workspace row before manifest validation.
        manifest-root
        (when (and client-registration (not workspace-id) root) (workspace/normalize-root root))

        workspace-id
        (or workspace-id (when (and root (not manifest-root))
                           (:id (workspace/create-trunk-at! (lp/db-info) root))))

        created
        (binding [workspace/*workspace-root* (or manifest-root workspace/*workspace-root*)]
          (lp/create! channel
                      (cond-> {:runtime-id runtime-id :client-registration client-registration}
                        title
                        (assoc :title title)

                        external-id
                        (assoc :external-id external-id)

                        workspace-id
                        (assoc :workspace-id workspace-id)

                        (some? sources)
                        (assoc :sources sources)

                        (some? extensions)
                        (assoc :extensions extensions)

                        (some? tools)
                        (assoc :tools tools)

                        origin
                        (assoc :origin origin)

                        parent-session-id
                        (assoc :parent-session-id parent-session-id)

                        (false? claimed?)
                        (assoc :claimed? false))))]

    (put-session! (:id created) {:next-seq 0 :last-active (util/now-ms)})
    (when-not group-id
      (file-in-root-project! (:id created) (if manifest-root (:workspace-id created) workspace-id)))
    ;; A session STARTED inside a group belongs to it from its first breath. The
    ;; client that offered the verb had the group under the cursor; filing the row
    ;; afterwards would show it loose for a beat and then move it.
    (if group-id
      (do (lp/assign-session-group! (:id created) group-id) (assoc created :group-id group-id))
      created)))

(def ^:private SESSION_CREATE_KEY_TTL_MS
  "How long a create key answers with the session that it made first."
  (* 10 60 1000))

(defonce ^:private session-creates
  ;; idempotency key -> {:at epoch-ms :result (delay wire-map)}
  (java.util.concurrent.ConcurrentHashMap.))

(defn- forget-old-session-creates!
  [now]
  (doseq [^java.util.Map$Entry entry (vec (.entrySet ^java.util.concurrent.ConcurrentHashMap
                                                     session-creates))]
    (when (> (- (long now) (long (:at (.getValue entry)))) (long SESSION_CREATE_KEY_TTL_MS))
      (.remove ^java.util.concurrent.ConcurrentHashMap session-creates
               (.getKey entry)
               (.getValue entry)))))

(defn create-session!
  "Create one session and answer its wire map.

   Cold, always. A pool of empty sessions used to stand in front of this, built
   at gateway start and refilled after every claim, so the FIRST create in a
   channel skipped a Python startup. It cost two idle sessions per channel from
   boot — every one of them a full environment with its own interpreter — to
   save that one wait, and it paid for them while the gateway was still coming
   up. The wait belongs to whoever asks for a session.

   `:group-id` starts the session INSIDE that session group (BLO-167).

   A `:root` that is blank or is not an existing directory throws `ex-info` with
   `:status 400` and `:type :not-a-directory`, before the store changes. A nil
   `:root` uses the default folder.

   `:idempotency-key` makes a retry safe. For SESSION_CREATE_KEY_TTL_MS, the
   same key answers with the session that the first create made, also while that
   create still runs. A retry keeps the runtime of the first create. A failed
   create forgets its key, so a retry creates again.

   `:claimed? false` keeps the session out of every session list, like a child.
   No list holds it, so no `session.created` frame is sent."
  [{:keys [channel idempotency-key parent-session-id origin claimed?] :as opts}]
  (let [create (fn []
                 (let [session (session->wire
                                 (create-session-cold! (-> opts
                                                           (dissoc :idempotency-key)
                                                           (assoc :channel (or channel :api)))))]
                   (if (or parent-session-id (false? claimed?))
                     session
                     (publish-session-created! (try (lp/db-info) (catch Throwable _ nil)) session))))]
    (if (str/blank? idempotency-key)
      (create)
      (let [now (util/now-ms)
            _ (forget-old-session-creates! now)
            key (if parent-session-id
                  [parent-session-id (get origin "extension") idempotency-key]
                  idempotency-key)
            mine {:at now :result (delay (create))}
            entry (or (.putIfAbsent ^java.util.concurrent.ConcurrentHashMap session-creates
                                    key
                                    mine)
                      mine)]

        (try
          @(:result entry)
          (catch Throwable t
            (.remove ^java.util.concurrent.ConcurrentHashMap session-creates key entry)
            (throw t)))))))

(def ^:dynamic ^:private *turn-stats*
  "Request-local store-wide turn stats of a listing, by session id; nil outside
   listings."
  nil)

(def ^:dynamic ^:private *page-facts*
  "Request-local store facts of a listing's rows, by string session id, from
   `persistance/db-session-page-facts`; nil outside listings."
  nil)

(defn- page-fact
  "The prefetched store facts of session `sid`, or nil when a row reads its own."
  [sid]
  (some-> *page-facts*
          (get (str sid))))

(defn session-exists?
  "True when the store holds session `sid`: the same answer as a non-nil [[soul]],
   without building the soul. A stream open asked a whole soul only to learn this."
  [sid]
  (some? (lp/by-id sid)))

(defn- session-soul
  "Canonical (string-keyed) wire soul for one session: persisted record + live
   gateway status. Running sessions include their request, start timestamp, and
   the gateway clock sampled in the same response so remote channels can derive
   one elapsed baseline without trusting their device wall clock.

   Carries the SAME `turn_count` / `modified_at` freshness pair the list rows
   get from `session-summary-extra` (one session-scoped query here, not a
   whole-store scan). Without them a client holding only a detail row cannot
   tell that a session moved: its transcript stamp is constant, so a cached
   transcript never revalidates and an unread mark can only count the page it
   happens to hold."
  [sid entry resume?]
  (when-let [session (if-let [fact (page-fact sid)]
                       (lp/session-record (:session fact))
                       (lp/by-id sid))]
    (let [;; Liveness is a fact about the MACHINE, not about this process. A turn
          ;; running in a SIBLING vis process is mirrored into this registry only
          ;; once somebody subscribes to that session, so a registry-only answer lit
          ;; up exactly the sessions the asking client had already watched — the
          ;; desktop app and the phone reading the same gateway and being told two
          ;; different fleets. `journal/live-turn-id` is the index every producer writes.
          ;; A marker naming a turn THIS registry already holds at a terminal is a
          ;; stale announcement (the write that retracts it never landed): heal it
          ;; instead of reporting the ended turn as running until the gateway dies.
          live-turn-id (if *session-list-validation*
                          (get (:live *session-list-validation*) (str sid))
                          (journal/live-turn-id sid))
          current-turn-id (or (:current-turn entry)
                              (when live-turn-id
                                (if (contains? #{"completed" "failed" "cancelled" "suspended"}
                                               (get-in entry [:turns live-turn-id :status]))
                                  (do (journal/retract-live! sid) nil)
                                  live-turn-id)))
          local-turn (get-in entry [:turns current-turn-id])
          stored-row (delay (persistance/db-read-session-turn (lp/db-info) sid current-turn-id))
          metadata (turn-metadata sid current-turn-id stored-row)
          current-turn (merge (or local-turn
                                  (when (and current-turn-id metadata)
                                    (when-let [stored @stored-row]
                                      {:request (:user-request stored)
                                       :request_kind (:request-kind stored)
                                       :council (:council stored)})))
                              metadata)
          last-turn (some->> (:turn-order entry)
                             peek
                             (get (:turns entry)))
          server-time-ms (util/now-ms)
          ;; A listing already read the stats of every session in one grouped
          ;; query; a query per row doubled the page cost.
          stats (if (some? *turn-stats*)
                  (get *turn-stats* (str sid))
                  (read-or {:read :session-turn-stats :session-id (str sid)}
                           nil
                           #(some-> (lp/db-info)
                                    (persistance/db-session-turn-stats sid))))
          ;; EVERY payload a session reaches a client in carries its path, so no
          ;; answer can produce a row a client cannot key to its project
          ;; (`lean-workspace`). Resolved once here, which is also why the list
          ;; rows no longer resolve it a second time in `session-summary-extra`.
          ;; One read serves both the path and the agent name of the row.
          ws (or (:workspace (page-fact sid))
                 (read-or {:read :workspace :session-id (str sid)}
                          nil
                          #(some-> (lp/db-info)
                                   (resolve-workspace sid))))
          lean-ws (lean-workspace ws)
          agent-name (root-agent-name (:root ws))
          ;; The session's MODEL PIN, from the same `session_soul` row `by-id` just
          ;; read — no extra query, so every list row carries it and a client never
          ;; has to follow up with `GET /v1/sessions/:sid/model` to name the model it
          ;; will run on. An unflushed pick (600ms debounce) still wins over the row.
          model-pref (let [[pending? v :as pending] (smodel/pending-pref sid)]
                        (when *session-list-validation*
                          (let [models (:models *session-list-validation*)
                                id (str sid)]
                            (when (not= pending (get @models id pending)) (skip-session-list-cache!))
                            (vswap! models assoc id pending)))
                        (if pending? v (:model-pref session)))]

      (wire/canonical
        (cond-> {:id (str (:id session))
                 :runtime_id (or (:runtime-id session) (session-runtime/session-runtime-id nil))
                 :channel (some-> (:channel session)
                                  name)
                 :agent-name agent-name
                 :title (:title session)
                 :goal (:goal session)
                 :model (:model session) ; the state's ROOT model, NOT the pin below
                 :created_at (:created-at session)
                 :project_id (some-> (:project-id session)
                                     str)
                 :project_name (:project-name session)
                 :project_position (:project-position session)
                 ;; The GROUP the human filed this conversation under, inside that
                 ;; project — BY ID. A group's NAME and its palette TOKEN live on the
                 ;; GROUP (`GET /v1/session-groups`) and are never copied onto a row:
                 ;; a copy stamped at read time is already wrong for every row a
                 ;; client fetched before that group was renamed or recoloured.
                 :group_id (some-> (:group-id session)
                                   str)
                 ;; The human's STAR, and the ONE place it lives: the GATEWAY owns it,
                 ;; so every client listing this session reads the same mark instead of
                 ;; each device holding its own copy. A RANK - compare it, never show
                 ;; it - and null when the session is not starred. Always PRESENT, so a
                 ;; client merging this row onto a cached one sees a star taken away.
                 :favorite_rank (:favorite-rank session)
                 ;; The human's ARCHIVE, owned by this gateway for the same reason
                 ;; the star above is: null while the session is active, a stamp
                 ;; once it is out of sight and read-only. Always PRESENT, so a
                 ;; client merging this row onto a cached one sees an archive taken
                 ;; away as well as one put on.
                 :archived_at (:archived-at session)
                 ;; The program that created the session: null for a person or an SDK client.
                 :origin (:origin session)
                 :status (cond current-turn-id "running"
                               (= "suspended" (:status last-turn)) "suspended"
                               :else "idle")
                 ;; Explicit wire-level liveness keeps clients from reverse-engineering
                 ;; status/current_turn_id, and answers for the whole machine, so every
                 ;; client of this gateway sees the SAME session running.
                 :live (boolean current-turn-id)
                 ;; A run PARKED on a human is the one state no client can derive: the
                 ;; turn is still "running", nothing is streaming, and the only thing
                 ;; that will move it is the operator. Cross-process (see
                 ;; `journal/waiting-requests`), so the phone, the TUI picker and this
                 ;; gateway's own list all say INPUT NEEDED about the same session.
                 :is_awaiting_input (if *session-list-validation*
                                       (boolean (seq (get (:waiting *session-list-validation*) (str sid))))
                                       (journal/session-waiting? sid))
                 ;; …and HOW MANY. One boolean for N open requests is why
                 ;; answering one of two left INPUT NEEDED lit with nothing
                 ;; saying a second request was still parked behind it.
                 :awaiting_input_count (if *session-list-validation*
                                          (count (get (:waiting *session-list-validation*) (str sid)))
                                          (journal/session-waiting-count sid))
                 :current_turn_id current-turn-id
                 :turn_count (long (or (:turn-count stats) 0))
                 :answer_count (long (or (:answer-count stats) 0))
                 ;; The newest turn's persisted verdict survives a gateway restart:
                 ;; interruption (cancel or orphan sweep) and failure (such as a
                 ;; retired Python environment) both stop work without a reply.
                 ;; The next settled turn replaces both marks.
                 :was_interrupted (boolean (:latest-turn-interrupted? stats))
                 :was_failed (boolean (:latest-turn-failed? stats))
                 ;; The team of a leader, so a client knows at once whether subagents
                 ;; work, before it reads the team. `session.team_updated` moves it live.
                 :team (team-wire (if-let [fact (page-fact sid)]
                                    (:team fact)
                                    (team-counts sid)))
                 :agent (if-let [fact (page-fact sid)]
                          (agents/context {:session-id sid}
                                          {:child (:agent fact)
                                           :routing-locked? (:routing-locked? fact)})
                          (agents/context {:db-info (lp/db-info) :session-id sid}))
                 :server_time_ms server-time-ms}
          model-pref
          (assoc :model_pref model-pref)

          lean-ws
          (assoc :workspace lean-ws)

          (:latest-turn-at stats)
          (assoc :modified_at (:latest-turn-at stats))
          resume?
          (assoc :resume {:cursor (:next-seq entry 0)
                          :workspace (workspace-info ws agent-name)
                          :queued_turns (queued-turns-for-entry entry)
                          :running_client_id (:idempotency_key local-turn)
                          :queue_paused (:queue-paused entry)})

          (and current-turn-id (:request current-turn))
          (assoc :running_request
            (or (council-text (:council current-turn)) (:request current-turn))
            :running_request_kind
            (or (:request_kind current-turn) "user") :running_council
            (turn-council sid (delay (persistance/db-agent-list (lp/db-info) sid))
                          (:council current-turn)))

          (and current-turn-id (nat-int? (:started_at current-turn)))
          (assoc :running_started_at (:started_at current-turn))

          (pos-int? (:position current-turn))
          (assoc :running_position (:position current-turn))

          (nat-int? (:created_at current-turn))
          (assoc :running_created_at (:created_at current-turn)))))))

(defn soul
  "Read the session metadata. The resume option also returns a queue and cursor
   from the same registry entry as the running turn."
  ([sid] (soul sid nil))
  ([sid resume?] (session-soul sid (session-entry sid) resume?)))

(def ^:private fork-answer-chars
  "The longest answer excerpt that a fork point carries, in characters."
  400)

(defn- close-cut-spans
  "`cut` with the inline span that the cut left open closed again: a code span or a
   `**` strong span. Only the last paragraph counts, because a span ends with its
   paragraph. A cut inside a fenced block stays as it is."
  ^String [^String cut]
  (let [fences
        (count (re-seq #"(?m)^\s*(?:```|~~~)" cut))

        paragraph
        (last (str/split cut #"\n\s*\n"))

        outside-code
        (str/replace (str paragraph) #"`[^`]*`" "")]

    (cond (odd? fences) cut
          (str/includes? outside-code "`") (str cut "`")
          (odd? (count (re-seq #"\*\*" outside-code))) (str cut "**")
          :else cut)))

(defn- answer-excerpt
  "The opening words of a turn's answer, as Markdown, or nil. Only prose and speech
   count. A longer answer is cut to `fork-answer-chars` and ends with `…`. The cut
   closes a span that it left open, so the Markdown still renders."
  [blocks]
  (when-let [text (some->> blocks
                           (filterv #(contains? #{"prose" "speech"} (get % "type")))
                           content/text-projection
                           str/trim
                           not-empty)]
    (if (> (count text) fork-answer-chars)
      (close-cut-spans (str (str/trimr (util/truncate text (dec fork-answer-chars))) "…"))
      text)))

(defn fork-points
  "Every turn of `sid` a fork can be cut AT, oldest-first, as lean wire rows
   `{turn_id request status answer is_forked created_at}`.

   The picker and the transcript outline need the id, the words that OPENED each
   turn, its status and the start of its answer, never the transcript hanging off it.
   `list-turns` carries whole content vectors, and a long session's list would pull
   megabytes to paint one list of lines. `status` is the wire status that
   `list-turns` gives the same turn. A turn without a prose answer has no `answer`.
   `is_forked` marks a turn that a fork settled: its status is `cancelled`, but nobody
   cancelled it."
  [sid]
  (let [db
        (try (lp/db-info) (catch Throwable _ nil))

        rows
        (when db (try (persistance/db-list-session-turns db sid) (catch Throwable _ nil)))

        team
        (delay (persistance/db-agent-list db sid))]

    (mapv (fn [row]
            (let [answer (answer-excerpt (:content row))]
              (wire/canonical (cond-> {:turn_id (str (:id row))
                                       :request (or (council-text (:council row))
                                                    (:user-request row))
                                       :request_kind (:request-kind row)
                                       :council (turn-council sid team (:council row))
                                       :status (wire-turn-status row)
                                       :created_at (date->ms (:created-at row))}
                                answer
                                (assoc :answer answer)

                                (some content/fork-notice? (:content row))
                                (assoc :is_forked true)))))
          (or rows []))))

(defn- agent-activity
  "The latest Activity line of session `sid` in its replay ring, such as `Patched ~/a.clj`, or
   nil. A running row wins over a finished one. The ring holds event descriptors, so the line
   comes from the stored event. The read holds the event lock, so no append retires the file."
  [sid]
  (let [lock
        (event-store/lock-for sid)

        pick
        (fn [m k]
          (when (map? m) (or (get m k) (get m (keyword k)))))

        line
        (fn [event]
          (let [rows
                (pick (pick event "activity") "rows")

                row
                (or (last (filter #(= "running" (pick % "state")) rows)) (last rows))

                view
                (pick row "presentation")]

            (not-empty (str/join " "
                                 (remove str/blank?
                                   (map #(str/trim (str (or % "")))
                                        [(pick view "headline") (pick view "summary")]))))))]

    (locking lock
      (some (fn [descriptor]
              (when (= "block.activity" (get descriptor "type"))
                ;; A damaged file only hides its own line; an older snapshot can still answer.
                (some-> (try (event-store/read-event descriptor) (catch Exception _ nil))
                        line)))
            (reverse (seq (:events (session-entry sid))))))))

(defn- child-turns
  "The leader turns in which `child` worked, oldest first, as the store keeps them: the turn that
   started it (`team_id`), then the turn of each follow-up Council ping."
  [child]
  (or (:turn_ids child) [(str (:team_id child))]))

(defn- agent-view
  "One team row. `question` is the open question that the child asks its parent, with its
   `question_entry_id` and any budget or file request. `note` is the newest progress note of a
   queued or running child, and `activity` its latest Activity line. `turn_ids` names each leader
   turn in which the child worked (see `child-turns`)."
  ([db child]
   (agent-view db child (when (team-live? (:status child))
                          (agents/latest-note db child (util/now-ms)))))
  ([db child note]
   (let [sid
         (:session_id child)

         request
         (agents/open-request sid)

         activity
         (when (team-live? (:status child)) (agent-activity sid))

         ;; The leader session shows the forms of the child, so count by who asks.
         pending
         (journal/raised-waiting-count sid)]

     (cond-> (merge (dissoc child :spawn_key :spawn_fingerprint :started_at)
                    (smodel/model-of db sid)
                    {:routing_locked (persistance/db-routing-locked? db sid)
                     :pending_input (pos? pending)
                     :pending_input_count pending
                     :usage (session-usage-info sid)
                     :turn_ids (child-turns child)})
       request
       (assoc :question
         (:question request) :question_entry_id
         (:entry_id request))

       (:budget request)
       (assoc :budget_request (:budget request))

       (:files request)
       (assoc :files_request (:files request))

       note
       (assoc :note note)

       activity
       (assoc :activity activity)))))

(defn- clock-rows
  "The stored clocks of the teams of `leader` for the wire, as `[{:turn_id :worked_ms :busy_since}]`
   in turn id order: the time of the work that ended, and the start of the work that runs now.
   `turns` is the set of leader turns to give; nil gives each team. The store is the one writer of
   a clock, so no reader joins the work of the agents."
  [db leader turns]
  (->> (persistance/db-team-clocks db leader)
       (keep (fn [[turn clock]]
               (when (or (nil? turns) (contains? turns turn)) (assoc clock :turn_id turn))))
       (sort-by :turn_id)
       vec))

(defn- team-projection
  [sid clocks?]
  (let [db (lp/db-info)
        sid (str sid)
        child (agents/info db sid)
        leader (or (:leader_id child) sid)
        rows (cond->> (persistance/db-agent-list db leader)
               child (filterv #(= (:team_id child) (:team_id %))))
        notes (agents/latest-notes db (filter #(team-live? (:status %)) rows) (util/now-ms))]
    (cond-> {:agents (mapv #(agent-view db % (get notes (str (:session_id %)))) rows)}
      clocks? (assoc :team-clocks (clock-rows db leader (when child #{(str (:team_id child))}))))))

(defn agent-rows
  "The team rows of session `sid`, from the store even without a running gateway."
  [sid]
  (:agents (team-projection sid false)))

(defn subscription-team
  "The rows and clocks of the teams visible to this session on `subscription.ready`."
  [sid]
  (team-projection sid true))

(defn- agent-model!
  [router provider model]
  (let [pair
        (when (and provider model) {:provider (name provider) :model model})

        found
        (when pair
          (some (fn [p]
                  (when (= (name (:id p)) (:provider pair))
                    (some #(when (= (if (map? %) (:name %) (str %)) model) pair) (:models p))))
                (:providers router)))]

    (or found
        (agents/fail! :invalid-request "Provider/model is not available on the shared router"))))

(defn- setting-model!
  "`pair` from the model setting `id` when the shared router offers it, else a refusal."
  [router id pair]
  (try (agent-model! router (:provider pair) (:model pair))
       (catch clojure.lang.ExceptionInfo _
         (agents/fail! :invalid-request
                       (str "The "
                            id
                            " setting names "
                            (:provider pair)
                            "/"
                            (:model pair)
                            ", which the shared router does not offer. Change the setting.")))))

(defn- only-agent-models
  "The allowlist of a new subagent that starts on `pair`. A `subagent_models` setting that is not
   empty holds it: a task allowlist can narrow it, never widen it, and a task model must be one of
   them. An empty setting keeps the task allowlist."
  [models task-allowed pair]
  (if-not (seq models)
    task-allowed
    (let [allowed (if (seq task-allowed) (filterv (set models) task-allowed) models)]
      (when-not (some #{pair} allowed)
        (agents/fail! :model-not-allowed
                      (str "Settings run subagents only on "
                           (str/join ", " (map #(str (:provider %) "/" (:model %)) models)))))
      allowed)))

(defn- allowed-agent-model!
  [child pair]
  (when (and (seq (:allowed_models child))
             (not (some #(= pair (select-keys % [:provider :model])) (:allowed_models child))))
    (agents/fail! :model-not-allowed "The delegated model allowlist excludes this provider/model"))
  pair)

(defn- agent-route
  [env opts]
  (let [db
        (:db-info env)

        sid
        (str (or (:session_id opts) (:session-id env)))

        _
        (when (persistance/db-routing-locked? db sid)
          (agents/fail! :routing-locked
                        "The human model pick is locked; only the user can clear it"))

        ;; A subagent keeps the route that it started with until its task ends (#443).
        _
        (when (contains? #{"waiting" "queued" "running"} (:status (agents/info db sid)))
          (agents/fail! :routing-locked "A subagent keeps its model until its task ends"))

        pair
        (agent-model! (loop-router/get-router) (:provider opts) (:model opts))]

    (allowed-agent-model! (agents/info db sid) pair)
    (smodel/set-model! db sid (:provider pair) (:model pair) :agent-routing)
    (assoc pair
      :session_id sid
      :effective "next_request")))

(defn- cancel-children!
  "Cancel the current attempt of each child in `ids`, children of `leader`. `source` names who
   stopped them."
  [env leader ids source]
  (let [db (:db-info env)]
    (doseq [id ids]
      ;; Persist before cancelling: no new iteration starts. Only a later leader turn resumes it.
      (persistance/db-agent-update! db id {:status "cancelled"})
      (doseq [[tid turn] (:turns (session-entry id))
              :when (= "queued" (:status turn))]

        (delete-queued-turn! id tid))
      (cancel-session-turns! id source))
    ;; A child without a turn sends no turn event.
    (broadcast-team! leader ids)
    (doseq [id ids]
      (agents/settle-task! env (agents/info db id))
      ;; The tasks after a cancelled task are blocked.
      (settle-after-end! db id))))

(defn- cancel-child!
  [env opts]
  (let [db
        (:db-info env)

        sid
        (str (:session_id opts))

        child
        (or (agents/info db sid)
            (agents/fail! :not-owner "Only a managed subagent can be cancelled here"))

        ids
        [sid]]

    ;; A finished child keeps its outcome: there is nothing left to cancel (#405).
    (if (and (contains? #{"completed" "failed" "cancelled" "blocked" "budget_limited"} (:status child))
             (not-any? #(contains? #{"queued" "running"} (:status %))
                       (vals (:turns (session-entry sid)))))
      {:session_id sid :status (:status child) :cancelled []}
      (do (cancel-children! env (:leader_id child) ids :agent-cancel)
          {:session_id sid :status "cancelled" :cancelled ids}))))

(defn- agent-files
  "Resolve and check the file grant `grant` of the calling parent `env`. Rules resolve against
   the parent's workspace `current`, so they keep their meaning in the child. A grant narrows the
   parent's policy and never widens it. Answers the resolved `{:write :read_only :deny}` map, or
   nil for an empty grant."
  [env current grant]
  (let [files
        (when (seq grant)
          (into {}
                (keep (fn [k]
                        (when-let [rules (seq (get grant k (get grant (name k))))]
                          [k
                           (security-policy/resolve-rules rules
                                                          (or (:root current)
                                                              (workspace/trunk-root))
                                                          (System/getProperty "user.home"))])))
                [:write :read_only :deny]))

        policy
        (:security-policy env)

        outside
        (security-policy/outside-write-rules policy
                                             (:write files)
                                             (cons (:root current)
                                                   (:security/filesystem-roots env)))

        denied
        (some #(process-jail/deny-refusal env "file-write" (security-policy/rule-root %))
              (:write files))]

    (when (seq outside)
      (agents/fail! :invalid-request
                    (str "files.write cannot grant " (str/join ", " outside)
                         ": the parent cannot write there. Writable roots: "
                         (str/join ", "
                                   (distinct (keep #(some-> %
                                                            str
                                                            not-empty)
                                                   (concat [(:root current)]
                                                           (:security/filesystem-roots env)
                                                           (security-policy/read-write-roots
                                                             policy))))))))
    (when denied (agents/fail! :invalid-request (str "files.write cannot grant it. " denied)))
    (not-empty files)))

(defn- grant-conflicts
  "The write rules of `added` that a read_only or deny rule of the child grant `current` covers,
   each with that rule. read_only and deny win over write, so a grant cannot open them (#414)."
  [current added]
  (vec (keep (fn [rule]
               (some (fn [k]
                       (some #(when (process-jail/rule-covers? % rule)
                                (str rule " (" (name k) " " % ")"))
                             (get current k)))
                     [:deny :read_only]))
             (:write added))))

(defn- apply-agent-files!
  [env child files]
  (let [id (:session_id child)]
    (persistance/db-agent-update! (:db-info env) id {:files files})
    (broadcast-team! (:leader_id child) [id])
    ;; Keep the grant within the parent's live policy.
    (process-jail/grant-jail! id (:process-jail (security-policy/restrict (:security-policy env) files)))))

(defn- agent-grant
  "Add the rules of `opts` to the file grant of a child of the calling parent. With `:replace`,
   the rules replace the grant: a follow-up task gets its own scope, and no rules mean the
   parent's access. The child gets the new policy at its next block. Answers the child row, with
   `:unchanged` for the write rules that the child already had."
  [env opts]
  (locking agent-lock
    (let [db
          (:db-info env)

          sid
          (str (:session-id env))

          child-id
          (str (:session_id opts))

          child
          (or (agents/info db child-id)
              (agents/fail! :not-owner "Only a managed subagent can get a file grant"))

          _
          (when-not (= sid (str (:parent_id child)))
            (agents/fail! :not-owner "Only the parent of a subagent can grant it files"))

          ;; Without the parent's policy, a grant cannot prove that it narrows it.
          _
          (when-not (:security-policy env)
            (agents/fail! :inactive-session "A file grant needs the parent's live session"))

          replace?
          (boolean (:replace opts))

          added
          (or (agent-files env (resolve-workspace db sid) (:files opts))
              (when-not replace? (agents/fail! :invalid-request "files needs at least one rule")))

          current
          (not-empty (:files child))

          blocked
          (when-not replace? (grant-conflicts current added))

          _
          (when (seq blocked)
            (agents/fail! :invalid-request
                          (str "files.write cannot open " (str/join ", " blocked)
                               ": deny wins over read_only, and read_only wins over write. To "
                               "give the subagent other files for a new task, ping it with "
                               "council.publish(task, ping=[session_id], files={...}): those "
                               "files apply to that attempt only.")))

          ;; Without write rules, a child already writes where its parent writes (#414). A write
          ;; grant would narrow that access, so it adds nothing.
          inherited?
          (and (not replace?) (empty? (:write current)))

          unchanged
          (if inherited? (:write added) (filterv (set (:write current)) (:write added)))

          merged
          (if replace?
            added
            (not-empty (merge-with #(vec (distinct (concat %1 %2)))
                                   current
                                   (cond-> added
                                     inherited?
                                     (dissoc :write)))))]

      (when (not= merged current)
        (apply-agent-files! env child merged))
      (cond-> (agents/info db child-id)
        (seq unchanged)
        (assoc :unchanged unchanged)))))

(defn- task-message
  "The delegated task, with the result headlines of its dependencies."
  [db sid child]
  (let [deps (filter #(some #{(:id %)} (:after child)) (persistance/db-agent-list db sid))]
    (str (:task child)
         (when (seq deps)
           (str "\n\nCompleted dependencies:"
                (apply str
                  (map #(str "\n- " (:id %) " (" (:session_id %) "): " (or (:result %) "no result"))
                       deps)))))))

(defn- deliver-task!
  "Ping child `child-id` with its delegated task from its parent `sid`. `actor` holds the
   activation of the publication. A child that no turn can take fails. The idempotency key names
   the child, so a repeated delivery publishes once."
  [db sid child-id actor]
  (try (let [entry (council/publish! db
                                     #(council/runtime db)
                                     (assoc actor
                                       :session-id sid
                                       :source "host")
                                     {:title "Delegated task"
                                      :content (task-message db sid (agents/info db child-id))
                                      :ping [child-id]
                                      :reply_required true
                                      :idempotency_key (str "agent:" child-id)})]
         (when (= "unavailable" (get-in entry [:replies 0 :state]))
           (persistance/db-agent-update! db child-id {:status "failed"})))
       (catch Exception e (persistance/db-agent-update! db child-id {:status "failed"}) (throw e))))

(defn- settle-dependents!
  "Block failed dependencies and admit ready children in task order up to the active cap."
  [db parent-id]
  (let [parent-id (str parent-id)]
    (locking agent-lock
      (let [children #(filterv (fn [row] (= parent-id (str (:parent_id row))))
                        (persistance/db-agent-list db (agents/leader-id db parent-id)))
            env {:db-info db :router (loop-router/get-router)}]
        (loop [changed []]
          (let [rows (children)
                by-id (into {} (map (juxt :id identity)) rows)
                room? (< (count (filter #(contains? #{"queued" "running"} (:status %)) rows))
                         (long agents/max-active-children))
                [child next-status]
                (some (fn [row]
                        (when (contains? #{"waiting" "blocked"} (:status row))
                          (let [attempt (task/resource-task parent-id [:subagent (str (:session_id row))])
                                status (cond
                                          (task/admission parent-id (:id attempt)) "queued"
                                          ;; A gateway restart lost the in-memory follow-up. Never
                                          ;; deliver the original task in place of that attempt.
                                          (and (= "waiting" (:status row)) (:resumed_at row)) "failed"
                                          :else (agents/dependency-status (map by-id (:after row))))]
                            (when (and (not (:cancel-reason attempt))
                                       (or (= "waiting" (:status row)) (nil? attempt))
                                       (not= status (:status row))
                                       (or (not= "queued" status) room?))
                              [row status]))))
                      (sort-by #(agents/task-ordinal (:id %)) rows))]
            (if child
              (let [id (str (:session_id child))
                    attempt (task/resource-task parent-id [:subagent id])]
                (persistance/db-agent-update! db id (cond-> {:status next-status}
                                                     (= "queued" next-status)
                                                     (assoc :resumed_at (util/now-ms))))
                (when (= "queued" next-status)
                  (try (if-let [admit (task/admission parent-id (:id attempt))]
                         (admit)
                         (deliver-task! db parent-id id {:activation-id (str "agent-release:" id)
                                                         :self-wake? true}))
                       (catch Exception ex
                         (persistance/db-agent-update! db id {:status "failed"})
                         (tel/log! {:level :warn :id ::agent-release-failed :error ex
                                    :data {:session-id id}}))))
                (agents/settle-task! env (agents/info db id))
                (recur (conj changed id)))
              (when (seq changed) (broadcast-team! parent-id changed)))))))))

(defn settle-waiting-children!
  "Settle the waiting and blocked children of every parent. A stopped gateway can leave a task
   waiting for a task that ended since. Run it after startup, when Council can deliver tasks."
  []
  (let [db (lp/db-info)]
    (doseq [parent (distinct (keep #(when (contains? #{"waiting" "blocked"} (:status %))
                                      (:parent_id %))
                                   (persistance/db-agent-list db nil)))]
      (settle-dependents! db parent))))

(defn- agent-spawn
  [env opts]
  (locking agent-lock
    (let [db
          (:db-info env)

          sid
          (str (:session-id env))

          turns
          (vec (persistance/db-list-session-turns db sid))

          through
          (some-> (peek turns)
                  :id
                  str)

          children
          (persistance/db-agent-list db sid)

          fingerprint
          (util/sha256-hex (util/canonical-json opts))

          ;; Without a key, a retry in the same parent turn finds the same child. A caller key
          ;; names one delegation of this parent for that caller, across turns and restarts.
          key
          (if-let [k (:key opts)]
            (str "key:" (or (:agent-caller env) "sdk") ":" k)
            (if-let [batch (:agent-batch env)]
              (str through ":" batch)
              (str through ":" fingerprint)))

          previous
          (some #(when (and (= sid (:parent_id %)) (= key (:spawn_key %))) %) children)

          ;; after names existing children only, so a task never waits for itself or a later task.
          deps
          (mapv (fn [ref]
                  (let [id (agents/resolve-child db sid ref)]
                    (or (some #(when (and (= sid (str (:parent_id %)))
                                          (= id (str (:session_id %)))
                                          (:id %))
                                 %)
                              children)
                        (agents/fail! :invalid-request
                                      (str ref
                                           " in after names no earlier task of this session.")))))
                (:after opts))

          ;; A task with after starts only when they complete; the active cap counts it then.
          status
          (cond (:defer-agent-admission env) "waiting"
                (seq deps) (agents/dependency-status deps)
                :else "queued")]

      (if previous
        (if (= fingerprint (:spawn_fingerprint previous))
          (agent-view db previous)
          (agents/fail! :idempotency-conflict "The spawn key already names a different delegation"))
        (let [checkpoint
              (:agent-checkpoint (ctx-loop/read-turn-state env))

              budget
              (long (or (:iteration_budget opts) agents/default-iterations))

              router
              (or (:router env) (loop-router/get-router))

              settings
              (agents/model-settings db sid)

              ;; The `subagent_models` setting in its order: the first is the default model.
              models
              (mapv #(setting-model! router "subagent_models" %) (:models settings))

              ;; Without a task model, the first setting model, then the route of the parent.
              inherited
              (or (first models)
                  (:route (ctx-loop/read-turn-state env))
                  (smodel/model-of db sid)
                  (let [m (loop-router/resolve-effective-model router)]
                    {:provider (:provider m) :model (:name m)}))

              pair
              (agent-model! router
                            (or (:provider opts) (:provider inherited))
                            (or (:model opts) (:model inherited)))

              allowed
              (only-agent-models models (:allowed_models opts) pair)

              ;; The next setting model that the child can use is its first fallback.
              fallback
              (when (seq models) (first (remove #{pair} (filter (set allowed) models))))

              handoff
              (agents/handoff checkpoint (:model pair) env)]

          (when-not (and (council/enabled?)
                         (= (get-in (ctx-loop/read-turn-state env) [:council :activation-id])
                            (:activation-id (get (council/runtime db) sid)))
                         (get (council/runtime db) sid))
            (agents/fail! :inactive-session "Spawn requires an active parent with Council enabled"))
          (when-not (and through (seq handoff))
            (agents/fail! :no-checkpoint
                          "Spawn requires the parent's complete model-input checkpoint"))
          (when (and (= "queued" status)
                     (>= (count (filter #(contains? #{"queued" "running"} (:status %)) children))
                         (long agents/max-active-children)))
            ;; The only refusal that a wait can clear: an earlier child ends.
            (agents/fail! :agent-limit "The leader already has the maximum active subagents"))
          (doseq [candidate allowed]
            (agent-model! router (:provider candidate) (:model candidate)))
          (allowed-agent-model! {:allowed_models allowed} pair)
          (let [current
                (resolve-workspace db sid)

                ;; Rules resolve against the parent's root, so they keep their meaning in the child.
                files
                (agent-files env current (:files opts))

                checkpoint
                handoff

                ws
                (:id (workspace/create-trunk-at! db (or (:root current) (workspace/trunk-root))))

                child-id
                (str
                  (persistance/db-fork-session-at-turn!
                    db
                    sid
                    {:workspace-id ws
                     :through-turn-id through
                     :title (or (:title opts) (subs (:task opts) 0 (min 80 (count (:task opts)))))
                     :agent {:parent_id sid
                             :leader_id sid
                             :team_id through
                             :status status
                             :after (mapv #(agents/task-ordinal (:id %)) deps)
                             :task (:task opts)
                             :role (:role opts)
                             :title (:title opts)
                             :iteration_budget budget
                             :allowed_models allowed
                             :fallback_model fallback
                             :files (not-empty files)
                             :spawn_key key
                             :spawn_fingerprint fingerprint
                             :checkpoint checkpoint}}))]

            (when-let [reserve! (:reserve-agent! env)] (reserve! child-id))
            (when-let [project-id (:project-id (persistance/db-get-session db sid))]
              (persistance/db-set-session-project! db child-id project-id))
            (when-let [group-id (:group-id (persistance/db-get-session db sid))]
              (persistance/db-set-session-group! db child-id group-id))
            (put-session! child-id {:next-seq 0 :last-active (util/now-ms)})
            (smodel/set-model! db child-id (:provider pair) (:model pair) :agent-spawn)
            ;; A waiting or blocked task gets its ping from [[settle-dependents!]].
            (when (= "queued" status)
              (deliver-task! db
                             sid
                             child-id
                             {:activation-id (get-in (ctx-loop/read-turn-state env)
                                                     [:council :activation-id])}))
            (when-not (:reserve-agent! env) (broadcast-team! sid [child-id]))
            (agent-view db (agents/info db child-id))))))))

(defn- agent-live?
  "True when this gateway holds a queued or running turn for `sid`."
  [sid]
  (boolean (some #(contains? #{"queued" "running"} (:status %))
                 (vals (:turns (session-entry (str sid)))))))

(defn- agent-awaits-person?
  "True when the latest turn of `sid` ended suspended: its model asked the person and waits for
   the answer. An open child question then keeps waiting for the next turn of `sid`."
  [sid]
  (let [entry (session-entry (str sid))]
    (= "suspended"
       (:status (some->> (:turn-order entry)
                         peek
                         (get (:turns entry)))))))

(defn- agent-pending-input
  "How many forms of session `sid` wait for the answer of the person, in any vis process."
  [sid]
  (journal/raised-waiting-count sid))

(defn- agent-held?
  "True when a human holds the queue of `sid`."
  [sid]
  (boolean (:queue-paused (session-entry (str sid)))))

(defn- agent-publish
  "Publish a Council entry as the calling session in its active turn."
  [env opts]
  (let [db (:db-info env)]
    (council/publish! db
                      #(council/runtime db)
                      {:session-id (str (:session-id env))
                       :source (if (:admitting-agent env) "host" "sdk")
                       :self-wake? (boolean (:admitting-agent env))
                       :activation-id (get-in (ctx-loop/read-turn-state env)
                                              [:council :activation-id])}
                      opts)))

(defn- agent-leader-active?
  "True when session `sid` runs a turn that nobody stopped. A cancelled child resumes only then, so
   a ping that comes during or after a stop cannot restart it."
  [sid]
  (boolean (some (fn [turn]
                   (and (= "running" (:status turn))
                        (nil? (:cancelling_at turn))
                        (not (some-> (:cancel-token turn)
                                     cancellation/cancelled?))))
                 (vals (:turns (session-entry (str sid)))))))

(defn- register-agent-attempt!
  [env child admit]
  (let [owner (str (:session-id env))
        sid (str (:session_id child))
        resource [:subagent sid]
        registered (volatile! nil)
        descriptor (agents/register-task!
                     env child
                     (fn [_]
                       (locking agent-lock
                         (let [current (task/resource-task owner resource)]
                           (when (and (or (nil? current)
                                           (and (= (:id @registered) (:id current))
                                                (= :running (:state current))))
                                       (agents/info (:db-info env) sid))
                              (cancel-child! env {:session_id sid})))))
                     admit)]
    (vreset! registered descriptor)
    descriptor))

(defn- agent-run
  [env tasks]
  (locking agent-lock
    (let [db (:db-info env)
          owner (str (:session-id env))
          specs (agents/prepare-run! env tasks)
          batch (task/call-id)
          workspace (resolve-workspace db owner)
          rollbacks (volatile! [])
          reserve! (fn [sid]
                     (vswap! rollbacks conj #(do (persistance/db-delete-session-tree! db sid)
                                                 (drop-session! sid))))]
      ;; Check every grant before the first child is forked or resumed.
      (doseq [spec specs :when (contains? spec :files)]
        (when (and (:child spec) (not (:security-policy env)))
          (agents/fail! :inactive-session "A file grant needs the parent's live session"))
        (agent-files env workspace (:files spec)))
      (let [handles
            (try
              (mapv
                (fn [n {:keys [child] :as spec}]
                  (if child
                    (let [row (agents/info db child)
                          _ (agents/settle-task! env row)
                          restore! (or (agents/queue-turn! db child)
                                       (agents/fail! :invalid-recipient "The child cannot start another task"))
                          _ (vswap! rollbacks conj restore!)
                          _ (persistance/db-agent-update! db child {:status "waiting"})
                          handle (register-agent-attempt!
                                   env row
                                   (fn []
                                     (let [current (:files (agents/info db child))
                                           files (if (contains? spec :files)
                                                   (agent-files env workspace (:files spec))
                                                   (get (meta row) :spawn-files (:files row)))
                                           grant! #(apply-agent-files! env row %)]
                                       (try
                                         (when (not= files current) (grant! files))
                                         (let [entry (agent-publish (assoc env :admitting-agent true) {:title "Delegated follow-up"
                                                                          :content (:task spec)
                                                                          :ping [child] :reply_required true})]
                                           (when (= "unavailable" (get-in entry [:replies 0 :state]))
                                             (agents/fail! :invalid-recipient "The child could not start")))
                                         (catch Throwable t
                                           (when (not= files current)
                                             (try (grant! current)
                                                  (catch Throwable rollback (.addSuppressed t rollback))))
                                           (throw t))))))]
                      (vswap! rollbacks conj #(task/discard! owner (:id handle)))
                      handle)
                    (let [row (agent-spawn (assoc env :defer-agent-admission true :reserve-agent! reserve!
                                                   :agent-batch (str batch ":" n)) spec)
                          handle (register-agent-attempt! env row nil)]
                      (vswap! rollbacks conj #(task/discard! owner (:id handle)))
                      handle)))
                (range) specs)
              (catch Throwable t
                (doseq [rollback (rseq @rollbacks)]
                  (try (rollback) (catch Throwable failure (.addSuppressed t failure))))
                (throw t)))]
        (settle-dependents! db owner)
        (broadcast-team! owner (mapv :child-session-id handles))
        handles))))

(def agent-runtime
  "The session-agent operations `agents/install-runtime!` receives at startup."
  {:spawn #'agent-spawn
   :run #'agent-run
   :settle-dependents #'settle-dependents!
   :route #'agent-route
   :grant #'agent-grant
   :live? #'agent-live?
   :awaits-person? #'agent-awaits-person?
   :leader-active? #'agent-leader-active?
   :held? #'agent-held?
   :pending-input #'agent-pending-input
   :publish #'agent-publish
   :changed! #(team-changed! % true)})

(defn agents-operation!
  [sid operation opts]
  (let [db
        (lp/db-info)

        sid
        (str sid)]

    (when-not (persistance/db-get-session db sid)
      (agents/fail! :session-not-found "Unknown session"))
    (when (contains? #{:spawn :run} operation) (agents/require-enabled! db sid))
    ;; Reads and controls need durable state, not a newly bootstrapped interpreter.
    ;; Spawn consumes the running parent's safe model checkpoint, and spawn and grant check its
    ;; security policy. Extend, deny and answer reply to an open child request with a Council
    ;; reply in that execution too.
    (agents/operation!
      (assoc (when (contains? #{:spawn :run :grant :extend :deny :answer} operation) (live-env sid))
        :db-info db
        :session-id sid)
      operation
      opts)))

(defn publish-task!
  "Append a Task event only while its session still exists. Return it when the journal confirms it."
  [sid event row]
  (append-event! sid event {:task row}
                 {:store? true :require-journal? true :when-current? #(session-exists? sid)}))

(defn fork-session!
  "Fork `sid` into a NEW INDEPENDENT session holding a deep copy of every turn
   from the start THROUGH `through-turn-id` — nil means the session's last turn,
   which is the plain \"fork this session\" the TUI's `y` runs. The source is left
   unchanged unless its runtime needs a reviewed migration. The fork gets its own soul, inherits
   its session group or, without a group, its project, and so stays in the source's
   Council group (#350). It gets its own trunk workspace at the source's root,
   because a session_state owns its workspace 1:1.

   Returns the fork's wire `soul`. Throws `ex-info` with `:type`
   `:session/no-turns`, `:session/unknown-turn` or `:session/fork-failed`."
  [sid through-turn-id]
  (let [db
        (lp/db-info)

        turns
        (or (when db (try (vec (persistance/db-list-session-turns db sid)) (catch Throwable _ nil)))
            [])

        ids
        (into #{} (map #(str (:id %))) turns)

        through
        (or (some-> through-turn-id
                    str
                    not-empty)
            (some-> (peek turns)
                    :id
                    str))]

    (when (empty? turns)
      (throw (ex-info "This session has no turns to fork yet" {:type :session/no-turns})))
    (when-not (contains? ids through)
      (throw (ex-info "That turn does not belong to this session"
                      {:type :session/unknown-turn :turn-id through-turn-id})))
    (let [{:keys [runtime-id runtime-artifact-digest]} (persistance/db-get-session db sid)
          ;; Restore outside the fork transaction. The new pin and converted
          ;; checkpoint must be visible to the transaction together.
          _ (when (runtime-activation/check-session-pin! runtime-id runtime-artifact-digest)
              (loop-env/with-turn-lock sid session-runtime/context))
          root (or (:root (resolve-workspace db sid)) (workspace/trunk-root))
          staged (volatile! [])
          forked
          (try
            ;; The transcript and workspace stay invisible while the files are staged.
            (or (persistance/db-fork-session-at-turn!
                  db sid
                  {:create-workspace-id! #(:id (workspace/create-trunk-at! % root))
                   :through-turn-id through
                   :prompt-cache-fork transcript/fork-prompt-cache-state
                   :before-commit!
                   (fn [tx fork-id remap whole?]
                     (vswap! staged conj fork-id)
                     (let [{:keys [group-id project-id runtime-id runtime-artifact-digest]} (persistance/db-get-session tx sid)]
                       (cond group-id (persistance/db-set-session-group! tx fork-id group-id)
                             project-id (persistance/db-set-session-project! tx fork-id project-id))
                       (when runtime-id (runtime-activation/check-session-pin! runtime-id runtime-artifact-digest))
                        (if (and (not (runtime-activation/package-pin runtime-artifact-digest))
                                 (maintenance/invoke-if-installed! :legacy-runtime?
                                    (session-runtime/session-runtime-id {:runtime-id runtime-id})))
                         (maintenance/invoke! :fork-legacy-state sid fork-id remap whole?)
                         (let [binding (runtime-activation/session-binding! runtime-id runtime-artifact-digest)
                               format (session-runtime/snapshot (:adapter binding))]
                           (when (contains? format "format_id")
                             (checkpoint/fork! sid fork-id remap whole? format))))))})
                (throw (ex-info "Could not fork this session" {:type :session/fork-failed})))
            (catch Exception e
              (if (runtime-packages/selection-error? (:type (ex-data e)))
                (throw e)
                (throw (ex-info "Could not fork this session" {:type :session/fork-failed} e))))
            (finally
              (doseq [id @staged]
                (try (when-not (persistance/db-get-session db id) (checkpoint/delete-session-state! id))
                     (catch Exception _ nil)))))]
      (when-let [fork-soul (soul forked)]
        (put-session! forked {:next-seq 0 :last-active (util/now-ms)})
        (publish-session-created! db fork-soul)))))

(defn- session-secrets
  "The credentials that an export of session `sid` must not carry: those of this process,
   of the `.env` and `environment:` of the workspace of `sid`, its secret settings and the
   token of this gateway server, also from another token file."
  [db sid]
  (binding [workspace/*workspace-root* (or (some-> (resolve-workspace db sid)
                                                   :root)
                                           workspace/*workspace-root*)]
    (concat (trajectory/run-secrets)
            (trajectory/setting-secrets (persistance/db-scoped-settings db "session" sid))
            (trajectory/secret-forms [(:token @instance/server-state)]))))

(defn export-session
  "The redacted `.vissnap` snapshot bytes of `sid` and its managed children (#405). Answers nil for
   an unknown session. Throws `ex-info` with `:type` `:session/snapshot-too-large` or
   `:session/snapshot-incomplete`."
  [sid]
  (let [db (lp/db-info)]
    (when-let [tree (persistance/db-export-session-tree db sid)]
      ;; Each known credential becomes `[REDACTED]`, as in an ATIF export.
      (let [secrets (into []
                          (comp (mapcat #(session-secrets db (:id (:soul %)))) (distinct))
                          (:sessions tree))]
        (snapshot/encode (snapshot/redact tree (trajectory/redactor secrets))
                         {:vis-version (runtime/release-version) :now (util/now-ms)})))))

(defn export-atif
  "The ATIF JSON of `sid` and its managed children, or nil for an unknown session."
  [sid]
  (let [db (lp/db-info)]
    (atif/export-json db sid (partial session-secrets db))))

(defn import-session!
  "Restore the snapshot or ATIF JSON `data` as a new session tree and answer the wire `soul` of its new
   root (#405). Each session gets a new id and a trunk workspace at `root`; without it, the
   folder of the project of `group-id`, else the gateway folder. The restorer's policy gives
   the permissions. With `key`, a second restore answers the root of the first one. Throws
   `ex-info` with `:type` `:session/invalid-snapshot`, `:session/unsupported-version` or
   `:session/snapshot-too-large`."
  [^bytes data {:keys [root group-id key]}]
  (let [db
        (lp/db-info)

        atif
        (atif-import/read-document data)

        tree
        (if atif (atif-import/session-tree atif) (:tree (snapshot/decode data)))

        tree
        (update tree :sessions
                (fn [sessions]
                  (mapv (fn [{:keys [soul] :as entry}]
                          (let [id (get soul :runtime_id (session-runtime/session-runtime-id nil))
                                binding (runtime-activation/open-session-binding! id (:runtime_artifact_digest soul))]
                            (if-let [digest (runtime-activation/pin-session! binding)]
                              (assoc-in entry [:soul :runtime_artifact_digest] digest)
                              entry)))
                        sessions)))

        root
        (or (some-> root
                    str
                    not-empty)
            (group-project-root group-id)
            (workspace/trunk-root))

        {new-root :root existing? :existing? sessions :sessions}
        (persistance/db-import-session-tree!
          db
          tree
          {:imported-from {(if atif "atif_sha256" "snapshot_sha256") (util/sha256-hex data)}
           :key (some-> key
                        str
                        not-empty)
           :workspace-for (fn [tx _]
                            (:id (workspace/create-trunk-at! tx root)))
           :place! (fn [tx sid]
                     (when group-id (persistance/db-set-session-group! tx sid group-id)))
           :council-group (fn [tx sid]
                            (council/session-group tx (persistance/db-get-session tx sid)))})]

    (if existing?
      (soul new-root)
      (do (doseq [sid (vals sessions)]
            (put-session! sid {:next-seq 0 :last-active (util/now-ms)}))
          (publish-session-created! db (soul new-root))))))

(defn- session-summary-extra
  "Add turn counts, last outcome and unread state to one session row. `stats` and
   `marks` are the store facts and reader watermarks already loaded for the page."
  [row stats marks]
  (let [sid (str (get row "id"))
        st (get stats sid)
        answers (long (or (:answer-count st) 0))
        ;; First sight is read. An answer is new only after the listing saves a watermark.
        unread (if-let [seen (get marks sid)] (max 0 (- answers (long seen))) 0)]
    (cond-> (assoc row
              "turn_count" (long (or (:turn-count st) 0))
              "answer_count" answers
              "unread_answers" unread
              "is_unread" (pos? unread)
              "was_interrupted" (boolean (:latest-turn-interrupted? st))
              "was_failed" (boolean (:latest-turn-failed? st)))
      (:latest-turn-at st)
      (assoc "modified_at" (:latest-turn-at st)))))

;; Times reach this namespace as ms longs, `Instant`s or legacy `java.util.Date`s
;; depending on which store they came from; ordering must not care which.
(defn- ->epoch-ms
  ^long [value]
  (cond (number? value) (long value)
        (instance? java.time.Instant value) (.toEpochMilli ^java.time.Instant value)
        (instance? java.util.Date value) (.getTime ^java.util.Date value)
        :else 0))

(defn- session-recency-ms
  "Last conversation activity, for ordering only: the end of the newest agent reply.
   A sent message, opening or reading a session, registry touches and gateway
   hydration never advance it."
  [session]
  (->epoch-ms (or (get session "modified_at") (get session "created_at"))))

(defn- record-recency-ms
  "`session-recency-ms` from the cheap record and grouped turn stats. A restored or forked
   session copies older turns, so its claim time counts as recent activity (#405)."
  ^long [record st]
  (max (->epoch-ms (or (:latest-turn-at st) (:created-at record)))
       (->epoch-ms (:claimed-at record))))

(def ^:private favorite-band
  "Starred. The one piece of ordering a HUMAN typed in themselves, so it outranks
   every heuristic the list has: a favorite sits on top whether it is live, unread
   or a year cold."
  0)

(def ^:private dirty-band
  "Holding words the reader typed and has not sent. The gateway cannot see a
   composer, so the asking device names those ids on the request (`:dirty` of
   `list-sessions-page`) - the ONE part of this list that is not the gateway's own
   fact."
  1)

(def ^:private live-band "Running sessions, most recent first." 2)

(def ^:private rest-band "Idle sessions, most recent first." 3)

(def ^:private recent-band
  "The one band of recency order: the end of the newest agent reply in each session."
  0)

(defn- session-listed?
  "Is this session one a NAVIGATOR paints at all?

   \"New session\" creates the row BEFORE the first message exists, so every
   abandoned tap leaves an empty one behind - no title, no turns, nothing running -
   and those are not the list. A star or unsent words earn a place anyway: hiding a
   row that holds words nobody sent left no way back to them and no way to delete
   the session holding them, and a session someone starred is never hidden for
   being quiet.

   This rule used to live in the CLIENT, applied after downloading everything,
   which is precisely why nothing could page: on one machine the gateway counted
   1034 sessions in a project the app painted 763 of, so the gateway's last page
   sat 27 pages beyond the pager's, and a `?root=&limit=` window was a different
   list at the same address. It is one rule now, and it lives with the ordering it
   filters."
  [id record st live dirty]
  (or (not (str/blank? (str (:title record))))
      (pos? (long (or (:turn-count st) 0)))
      (contains? live id)
      (some? (:favorite-rank record))
      (contains? dirty id)))

(defn- session-ranking
  "Sessions of `channel` a navigator paints, as
   `[{:id :band :sort-key :recency-ms :project-id :group-id} ...]` - from CHEAP facts only: the
   persisted record, the one grouped turn-stats query, the cached live-turn scan and
   the `dirty` ids the asking device named.

   The key is `[band ASC, sort-key ASC, id ASC]` and nothing else. `sort-key` is the
   favorite rank inside the starred band and the NEGATED recency in every other, so
   ONE ascending compare walks the whole list and a keyset cursor can name any row
   in it (`->session-cursor`).

   Stars and unsent drafts keep their explicit priority. Running sessions follow,
   then idle sessions. Within each lifecycle band, newest content comes first.
   The live-turn scan supplies the same machine-wide verdict used by session rows.
   Rank before cutting the page so an older live session can reach the first window.
   Parked rows also travel beside the window (`awaiting-summaries`), so requests for
   input remain accessible from every page.

   The recency travels WITH the id because it is what a client's header counts and
   what `projects-overview` tallies; the cursor is built from the band and the sort
   key beside it.

   `include-empty?` keeps the rows `session-listed?` leaves out. An SDK caller that
   just created a session must find it in the list before its first turn (#484)."
  ([channel stats live dirty] (session-ranking channel stats live dirty false))
  ([channel stats live dirty include-empty?]
   (->> (lp/by-channel channel)
        (into
          []
          (keep
            (fn [record]
              (let [id
                    (str (:id record))

                    st
                    (get stats id)

                    pin
                    (:favorite-rank record)]

                (when (or include-empty? (session-listed? id record st live dirty))
                  (let [recency (record-recency-ms record st)]
                    {:id id
                     :band (cond (some? pin) favorite-band
                                 (contains? dirty id) dirty-band
                                 (contains? live id) live-band
                                 :else rest-band)
                     :sort-key (if (some? pin) (long pin) (unchecked-negate (long recency)))
                     :recency-ms recency
                     ;; A project's tab set is a QUESTION about this list, so the id
                     ;; travels with the row and `list-sessions-page` cuts to one
                     ;; project BEFORE the window instead of after it.
                     :project-id (some-> (:project-id record)
                                         str)
                     ;; A filed session is painted BESIDE the window (`:grouped
                     ;; :aside`), so which group holds it has to be known before
                     ;; the page is cut, exactly like the project id above.
                     :group-id (some-> (:group-id record)
                                       str)
                     ;; The ARCHIVE cut lands on the RANKING, like the ids above.
                     :archived-at (:archived-at record)})))))))))

(defn- recency-ranking
  "`session-ranking` rows keyed by RECENCY alone - the order of the recents and
   of a search (`:order :recent` of `list-sessions-page`). Every cut and fact of the
   navigator ranking stays; only the key changes, to ONE band, the negated recency and
   the id, so `->session-cursor` still names any row. Stars, unsent words and running
   turns stay on their rows: a list a reader is searching must not move when a turn
   starts."
  [ranking]
  (mapv (fn [row]
          (assoc row :band recent-band :sort-key (unchecked-negate (long (:recency-ms row)))))
        ranking))

(defn- compare-session-rank [a b]
  (let [band (Long/compare (long (:band a)) (long (:band b)))]
    (if (zero? band)
      (let [key-order (Long/compare (long (:sort-key a)) (long (:sort-key b)))]
        (if (zero? key-order) (compare (:id a) (:id b)) key-order))
      band)))

(defn- ranked-window
  "Select the first `limit` rows in cursor order without sorting the whole fleet."
  [rows limit]
  (let [n (count rows)
        k (long (if (nil? limit) n (max 0 limit)))]
    (cond (zero? k) []
          (>= k n) (vec (sort compare-session-rank rows))
          :else
          (let [order (fn [a b] (compare-session-rank b a))
                heap (java.util.PriorityQueue. (int k) ^java.util.Comparator order)]
            (doseq [row rows]
              (cond (< (.size heap) k) (.offer heap row)
                    (neg? (long (compare-session-rank row (.peek heap))))
                    (do (.poll heap) (.offer heap row))))
            (vec (sort compare-session-rank heap))))))

(def ^:private session-cursor-separator
  "Between a session cursor's band, its sort key and its id. Session ids are UUIDs,
   so the FIRST TWO colons end the two numbers and the rest is the id."
  ":")

(def ^:private session-cursor-pattern (re-pattern session-cursor-separator))

(defn- ->session-cursor
  "The cursor that NAMES ranking row `row`: `\"<band>:<sort-key>:<id>\"` - the three
   parts of its ordering key, in order, so \"the page after this row\" is a compare
   and not a count."
  ^String [row]
  (str (:band row) session-cursor-separator (:sort-key row) session-cursor-separator (:id row)))

(defn parse-session-cursor
  "`\"<band>:<sort-key>:<id>\"` back to `[^long band ^long sort-key ^String id]`, or
   nil when the string is not a cursor.

   Public because the SERVER refuses an unparsable `?after=` with a 400 rather than
   silently answering the head of the list (`server.sessions/list-sessions-handler`);
   `list-sessions-page` takes the wire string and treats anything else as no cursor
   at all, so it stays total.

   It carried `<recency-ms>:<id>` while the order had one band and could not name a
   row in a banded one: a starred row and a plain row can share a recency, and the
   page after the last star is not the page after its timestamp."
  [cursor]
  (when-let [^String s (some-> cursor
                               str
                               not-empty)]
    (let [parts (str/split s session-cursor-pattern 3)]
      (when (= 3 (count parts))
        (let [band (parse-long (nth parts 0))
              sort-key (parse-long (nth parts 1))
              id (not-empty (nth parts 2))]

          (when (and band sort-key id) [(long band) (long sort-key) id]))))))

(defn- after-session-cursor?
  "Does ranking `row` sit strictly AFTER `cursor` under `[band, sort-key, id]`, all
   ascending?

   Compare ordering keys rather than offsets. Changes ahead of the cursor do not
   shift unaffected rows, but a session can cross it when its lifecycle changes."
  [cursor row]
  (pos? (compare [(:band row) (:sort-key row) (:id row)] cursor)))

(defn- order-session-summaries
  "Most recent first for DECORATED sessions, the id breaking every tie so
   repeated polls are deterministic. The order of the `awaiting` strip beside a
   window; the window itself keeps the ranking's own bands (`order-by-ranking`)."
  [sessions]
  (->> sessions
       (sort-by (fn [session]
                  [(unchecked-negate (long (session-recency-ms session)))
                   (str (get session "id"))]))
       vec))

(defn- order-by-ranking
  "Decorated rows back into the order THE WINDOW WAS CUT IN.

   Decoration is a per-id lookup, so rows come back in whatever order `soul` and the
   extras happened to build them. Sorting them by content time again would throw
   away the very bands the cut was made with - a starred row would slide back down
   among its timestamps, and the page after this one starts where its last row is
   NOT."
  [sessions window]
  (let [place (into {}
                    (map-indexed (fn [i row]
                                   [(:id row) (long i)]))
                    window)]
    (->> sessions
         (sort-by (fn [session]
                    (let [id (str (get session "id"))]
                      [(long (get place id Long/MAX_VALUE)) id])))
         vec)))

(def default-reader-id
  "The reader a gateway answers for when a caller names none. One gateway serves
   one human - the same `local` owner `projects` defaults to - so a read mark is
   ONE truth across that human's surfaces: reading a conversation in the terminal
   clears its NEW badge on the phone."
  "local")

(defn- seed-first-sights!
  "Stamp a watermark on every row this answer shows `reader-id` for the FIRST
   time, at the answer count that row carries right now.

   This is what makes \"never met\" mean READ without a client rule of its own: a
   session painted in a group SHELF the fleet window never held gets its mark the
   moment it is answered, so the next answer it produces is unread everywhere -
   the app, the terminal and the push that goes out. Best effort: a store that
   refuses the write leaves the listing itself untouched."
  [reader-id marks rows]
  (let [fresh (into {}
                    (comp (map (fn [row]
                                 [(str (get row "id")) (long (or (get row "answer_count") 0))]))
                          (remove (fn [[id _]]
                                    (contains? marks id))))
                    rows)]
    (when (seq fresh)
      (skip-session-list-cache!)
      (try (lp/seed-session-read-marks! reader-id fresh) (catch Throwable _ nil)))))

(defn- session-scope-rows
  "Apply root, project and OR-group membership before search or list budgets."
  [db rows {:keys [root project-id group-ids]}]
  (let [groups
        (when (some? group-ids) (into #{} (comp (map str) (remove str/blank?)) group-ids))

        group-root
        (memoize group-project-root)

        ;; One read for every row: a read for each row cost about 70 ms on 3000 sessions.
        roots
        (delay (session-project-roots db))]

    (cond->> (vec rows)
      (and db (some? root))
      (filterv (fn [row]
                 (= (str root)
                    (str (listed-project-root db (:id row) (:group-id row) group-root @roots)))))

      (seq (str project-id))
      (filterv (fn [row]
                 (= (str project-id) (str (:project-id row)))))

      (some? groups)
      (filterv (fn [row]
                 (contains? groups (str (:group-id row))))))))

(defn- session-list-live
  []
  (or (:live *session-list-validation*) (read-or {:read :live-turns} {} journal/live-turns)))

(defn- session-list-waiting
  []
  (or (:waiting *session-list-validation*) (journal/waiting-requests)))

(defn session-list-version
  "Read the shared list inputs. Return nil if the store has no stable version."
  []
  (try (when-let [db (persistance/db-store-version (lp/db-info))]
         {:db db
          :generation @session-list-generation
          :overview-epoch @projects-overview-epoch
          :workspace-epoch (workspace/root-change-count)
          :registry @registry
          :envs @loop-env/cache
          :live (journal/live-turns)
          :waiting (journal/waiting-requests)})
       (catch Exception _ nil)))

(defn same-session-list-version?
  "Compare two probes without comparing registry entries."
  [before after]
  (and before
       after
       (identical? (:registry before) (:registry after))
       (identical? (:envs before) (:envs after))
       (= (dissoc before :registry :envs) (dissoc after :registry :envs))))

(defn session-list-inputs-current?
  "Check the names and model picks that the list used."
  [{:keys [names models]}]
  (try (and (every? (fn [[root agent-name]] (= agent-name (config/agent-name root))) names)
            (every? (fn [[id pref]] (= pref (smodel/pending-pref id))) models))
       (catch Exception _ false)))

(defn capture-session-list-inputs
  "Build the list and record the configuration and model picks that it used."
  [version build]
  (let [names (volatile! {})
        models (volatile! {})
        valid? (volatile! true)
        answer (binding [*session-list-validation* (assoc version :names names :models models :valid? valid?)]
                 (build))]
    [answer (when @valid? {:names @names :models @models})]))

(defn list-sessions-page
  "A WINDOW of the navigator list, in the gateway's own order:
   `{:sessions rows :awaiting rows :grouped rows :total n :limit l :next-cursor s :has-more bool}`.

   THE GATEWAY OWNS THE LIST - which sessions are in it and where each one sits
   (`session-ranking`, `session-listed?`) - so `total`, this window and a client's
   page count are one arithmetic. They were two: the app re-filtered and re-ordered
   what it was sent, which made `?root=&limit=` a DIFFERENT list at the same
   address (1034 rows counted against 763 painted, its last page 27 pages beyond
   the pager's), and left every client downloading the whole fleet in order to cut a
   page of ten.

   `:dirty` is the one fact this process cannot see: the ids holding words the
   ASKING device has typed and not sent. They are listed even when they are
   otherwise empty and they band above the rest, exactly as the composer's owner
   expects, and a device that names none simply gets the list without that band.

   The window is a KEYSET, not an offset: `:after` is the cursor of the last row a
   client already holds (`:next-cursor` of its previous answer). The answer contains
   rows whose current ordering keys sort strictly after that cursor. Recency or
   liveness changes can move a session across it. Clients refresh the head on
   lifecycle updates to pick up promotions rather than walking an outdated window.
   An unparsable cursor is no cursor here (the server answers 400 first, see
   `parse-session-cursor`).

   `:awaiting` stands BESIDE the window: the sessions parked on an unanswered
   human-input request, complete however deep in the fleet they sit, because a
   client pins them above the list instead of the ordering lifting them into it
    (see `session-ranking`).

   `:grouped :aside` takes the sessions a human has FILED in a group OUT of the
   window and answers them complete under `:grouped`, the way `:awaiting` already
   stands beside it. A group is a shelf, not a page: a client paints the whole
   shelf however deep in the fleet its rows sit, and `total`, `:next-cursor` and
   `:has-more` then describe the LOOSE sessions alone - which is what the pager
   over the sessions set is counting. Without the option nothing moves and
   `:grouped` is empty.

   The shelves ride the HEAD window ONLY: a read carrying `:after` answers
   `:grouped` empty. A shelf does not page, so shipping it again under every
   cursor sent the whole filed fleet with each tail window (184KB for a second
   page of five sessions, 19KB without). The loose cut, `total` and the cursor are
   unaffected - a filed session is out of the page on every window, head or tail -
   so a client paints the shelves from the head it already read.

   `:group-ids` narrows those shelves to the bands a client is PAINTING - one page
   of groups (`list-session-groups-page`), never a whole wall of them. An empty
   collection answers no shelf at all; `nil` - no band window asked for - answers
   every filed session, as before. The loose window never moves with it: a filed
   session is out of the page whether or not its band is on screen, so turning the
   bands never reshuffles the sessions beside them. Without `:grouped :aside`,
   `:group-ids` selects their union before the count, window and cursor. An empty
   collection selects nothing; nil leaves every group in scope.

   `:shelf-limit` is the number of rows ONE shelf paints before its reader asks for
   more. Each shelf then holds its first `:shelf-limit` rows in the list order, and
   `:grouped-rest` gives, for each shelf that is longer, the facts of the rows it
   does not hold: `{:group-id :sessions :live :awaiting :unread :stopped}`, read from
   the cheap facts of the ranking and never decorated. A shelf of 615 sessions made
   each poll of a project decorate and send all 615 rows (about 560KB) while the app
   painted at most 60 of them. `nil` keeps the whole shelf, as before.

   Every row carries `is_unread`/`unread_answers` for the asking `:reader`
   (`default-reader-id` when a caller names none). The gateway owns NEW the way it
   owns the star: it stamps a first-sight watermark on every row it answers, so a
   row painted only in a group SHELF - one the fleet window never held - still
   badges its NEXT answer, on every surface and in the push, without a device
   counting anything itself.

   `nil` limit means \"the rest\". No ROUTE leaves it nil any more: a read that names
   no cut is answered with the head window (`list-sessions-handler`), so a whole-list
   build is a deliberate in-process call and no client can ask for one.

   `:root` narrows the listing to ONE project before the window is cut, so a client
   paging a project asks the gateway for that project's page instead of downloading
   the fleet and slicing it locally. `total`/`has-more` then describe that project,
   which is what a pager prints. `nil` names NO cut; a BLANK root is a cut of its own
   - the sessions no project holds, the blank-root bucket `projects-overview` counts
   and a client paints as `No project`. Read as no cut at all, that shelf was answered
   with the whole fleet: a header counting one session over a pager of 128 pages,
   carrying every session the machine had filed in a group.

   `:project-id`, `:group-id`, `:id-prefix` and `:ids` answer the questions a channel used
   to answer by downloading the fleet and filtering it locally: ONE project's tab set, the
   sessions ONE group holds, the session a short id names, and the ROWS a set of ids names.
   They all cut the ORDERING - before `total`, before the window - so each answer costs the
   rows it returns. `:ids` is how a picker that holds a WINDOW paints a search hit: the
   store ranks the query across every session, and only the matched rows the window does
   not already hold cross the wire.

   `:archived` is the ARCHIVE cut, in the one vocabulary every list route of this
   gateway reads: `:exclude` (the default) leaves archived sessions out of the
   window, out of `:awaiting` and off the group shelves alike, `:include` answers
   both and `:only` answers the archive alone - what a reveal asks for. Like the
   cuts above it lands on the ranking, so `total`, `:next-cursor` and `:has-more`
   describe the same list the rows came from. A session counts as archived when its OWN
   stamp is set or when the GROUP holding it is archived: archiving a group never stamps
   its members, so unarchiving one brings back exactly the set that was visible before.

   `:order :recent` keys the same list by recency ALONE (`recency-ranking`) - the
   order the recents and a search answer in (`search-sessions`). Stars, unsent words
   and running turns stay on their rows instead of lifting them, and the cursor still
   names a row, so a client walks those answers with the same keyset. Without it the
   list keeps the navigator's bands.

   `:include-empty` also lists the sessions with no title, no turns and nothing
   running, which a navigator does not paint. An SDK caller asks for them to find
   the session it just created (#484). The cut lands on the ranking, so `total`,
   `:next-cursor` and `:has-more` describe the same rows. The overview keeps the
   navigator's count, so these facts do not give it their ranking.

   CROSS-CHANNEL by default (`channel` = `:all`): a conversation started in one channel
   is visible in the others and vice-versa. Pass a specific channel keyword only when a
   caller genuinely needs a single-channel slice (e.g. resolving a chat by external-id).

   The window is cut BEFORE decoration: the ranking is built from cheap facts, and
   only the ids that survive the cut pay for `soul` + workspace resolution. A 100-row
   page of a 448-session store therefore costs about a fifth of the full build
   (~257ms) and a fifth of its ~300KB, which is what makes a polled session list
   affordable."
  ([opts] (list-sessions-page :all opts))
  ([channel
    {:keys [limit after root project-id group-id group-ids id-prefix ids dirty grouped reader
            archived order include-empty shelf-limit]}]
   (let [db
         (try (lp/db-info) (catch Throwable _ nil))

         ;; ONE grouped query serves BOTH the ordering and the page's decorations.
         stats
         (if db (read-or {:read :turn-stats} {} #(persistance/db-listed-session-turn-stats db)) {})

         reader-id
         (or (not-empty (str reader)) default-reader-id)

         ;; The asking reader's watermarks, read ONCE for the whole answer: the
         ;; window, the parked rows beside it and every group shelf are decorated
         ;; out of this one indexed read.
         marks
         (if db (read-or {:read :read-marks} {} #(lp/session-read-marks reader-id)) {})

         ;; A running session is never empty, so liveness decides whether a
         ;; title-less row is in the list at all. Cached per `journal/live-turns`.
         live
         (session-list-live)

         unsent
         (into #{} (comp (map str) (remove str/blank?)) dirty)

         archived-mode
         (or archived :exclude)

         ;; The divisions the human put away, read ONCE for the whole listing: a
         ;; session inside an archived group is out of sight WITHOUT being stamped
         ;; itself, so the cut below has to ask the group as well as the row.
         archived-groups
         (if (= :include archived-mode) #{} (lp/archived-session-group-ids))

         archived-row?
         (fn [row]
           (or (some? (:archived-at row)) (contains? archived-groups (:group-id row))))

         aside-groups?
         (= "aside"
            (some-> grouped
                    name))

         shown-groups
         (when (some? group-ids) (into #{} (comp (map str) (remove str/blank?)) group-ids))

         ranking
         (session-ranking channel stats live unsent (boolean include-empty))

         ranked
         (cond->> (session-scope-rows db
                                      ranking
                                      {:root root
                                       :project-id project-id
                                       :group-ids (when-not aside-groups? group-ids)})
           ;; ONE group's shelf, opened on its own: the reveal a group offers asks
           ;; for exactly the sessions it holds, archived or not.
           (seq (str group-id))
           (filterv (fn [row]
                      (= (str group-id) (:group-id row))))

           (seq (str id-prefix))
           (filterv (fn [row]
                      (str/starts-with? (:id row) (str id-prefix))))

           (seq ids)
           (filterv (let [wanted (into #{} (comp (map str) (remove str/blank?)) ids)]
                      (fn [row]
                        (contains? wanted (:id row)))))

           ;; The ARCHIVE cut, on the ranking and before everything the answer
           ;; counts: an archived session is not in this list at all - not in the
           ;; window, not beside it in `awaiting`, not on a group shelf - unless
           ;; the caller asked for it by name.
           (not= :include archived-mode)
           (filterv (if (= :only archived-mode) archived-row? (complement archived-row?)))

           ;; The recents and a search read this same list by content time alone:
           ;; the key changes after every cut, never which rows the list holds.
           (= :recent order)
           recency-ranking)

         ;; Filed rows leave the WINDOW, not the listing: `awaiting` below still
         ;; sees them through `ranked`, and the cut, the total and the cursor are
         ;; computed over what is left loose - whether or not the band holding a
         ;; row is on the page of bands.
         filed
         (cond->> (if aside-groups? (filterv :group-id ranked) [])
           (some? shown-groups)
           (filterv (fn [row]
                      (contains? shown-groups (str (:group-id row))))))

         ;; Each shelf keeps its first `shelf-limit` rows in the list order; the rest of
         ;; it is counted below and never decorated.
         [shelved unshelved]
         (if (and (some? shelf-limit) (seq filed))
           (let [cap (max 0 (long shelf-limit))]
             (loop [rows (ranked-window filed nil)
                    seen {}
                    kept (transient [])
                    left (transient [])]
               (if-let [row (first rows)]
                 (let [gid (:group-id row)
                       n (long (get seen gid 0))]
                   (if (< n cap)
                     (recur (next rows) (assoc seen gid (inc n)) (conj! kept row) left)
                     (recur (next rows) seen kept (conj! left row))))
                 [(persistent! kept) (persistent! left)])))
           [filed []])

         pageable
         (if aside-groups? (filterv (complement :group-id) ranked) ranked)

         total
         (count pageable)

         cursor
         (parse-session-cursor after)

         tail
         (if cursor
           (filterv (partial after-session-cursor? cursor) pageable)
           pageable)

         window
         (ranked-window tail limit)

         ;; Resolve each workspace only once, including rows repeated in awaiting.
         ;; This memo dies with the request, so edits/settings are visible next time.
         name-for-root
         (memoize config/agent-name)

         ;; The store facts of every row this answer decorates, in six reads. A
         ;; read per row cost six queries each: 125 queries for a page of 20.
         page-facts
         (when db
           (read-or {:read :page-facts}
                    nil
                    #(persistance/db-session-page-facts db
                                                        (concat (map :id window)
                                                                (when-not cursor (map :id shelved))
                                                                (keys (session-list-waiting))))))

         ;; A parked session can also be in the window or on a shelf.
         page-soul
         (memoize (fn [sid]
                    (binding [*agent-name-for-root* name-for-root
                              *turn-stats* stats
                              *page-facts* page-facts]
                      (when-let [row (soul sid)]
                        (session-summary-extra row stats marks)))))

         rows
         (-> (into [] (comp (map :id) (keep page-soul)) window)
             (order-by-ranking window))

         ;; Sessions PARKED on an unanswered human-input request, beside the window
         ;; instead of lifted into it. The demand is real - only the operator can move
         ;; that run - but paying for it with a BAND in the ordering key moved the
         ;; whole list whenever a turn asked or was answered, and pushed another
         ;; session out of the page. Here it is its own short answer, complete however
         ;; deep the parked rows sit, so a client can pin them above a list whose
         ;; order never flinches. Bounded by the runs blocked on a human right now,
         ;; which is a handful, and cut to the same channel/root as the listing.
         awaiting
         (let [listed (into #{} (map :id) ranked)]
           (-> (into [] (comp (filter listed) (keep page-soul)) (keys (session-list-waiting)))
               order-session-summaries))

         ;; The group shelves, complete and in the listing's own order - on the
         ;; HEAD window ALONE. A shelf is the whole band however deep its rows
         ;; sit, so it does not page, and re-shipping it under every cursor made
         ;; each tail window carry the entire filed fleet again: measured 184KB
         ;; for a second page of five sessions, 19KB without it. A client walks
         ;; the loose pages after painting the shelves the head gave it.
         grouped-rows
         (when-not cursor
           (-> (into [] (comp (map :id) (keep page-soul)) shelved)
               (order-by-ranking (ranked-window shelved nil))))

         ;; The rows each shelf did not ship, as the counts a band prints over them.
         ;; The same rules as a row: parked before live, and STOPPED is the part of
         ;; NEW whose newest turn ended without a reply. An archived row counts as a
         ;; session only, as the client counts it.
         grouped-rest
         (when (and (not cursor) (seq unshelved))
           (let [waiting (session-list-waiting)
                 answers (fn [sid]
                           (long (or (:answer-count (get stats (str sid))) 0)))
                 unread? (fn [sid]
                           (when-let [seen (get marks (str sid))]
                             (> (answers sid) (long seen))))
                 tally (fn [acc row]
                         (let [sid (:id row)
                               st (get stats (str sid))
                               active? (not (archived-row? row))
                               parked? (and active? (seq (get waiting (str sid))))
                               new? (and active? (unread? sid))]
                           (-> acc
                               (update :sessions inc)
                               (cond-> parked? (update :awaiting inc)
                                       (and active? (not parked?) (contains? live sid)) (update :live inc)
                                       (and new?
                                            (or (:latest-turn-interrupted? st) (:latest-turn-failed? st)))
                                       (update :stopped inc)
                                       (and new?
                                            (not (or (:latest-turn-interrupted? st)
                                                     (:latest-turn-failed? st))))
                                       (update :unread inc)))))
                 empty-tally {:sessions 0 :live 0 :awaiting 0 :unread 0 :stopped 0}
                 by-group (reduce (fn [acc row]
                                    (update acc (:group-id row) #(tally (or % empty-tally) row)))
                                  {}
                                  unshelved)]
             (into []
                   (comp (map :group-id)
                         (distinct)
                         (map (fn [gid]
                                (assoc (get by-group gid) :group-id (str gid)))))
                   unshelved)))]

     ;; Every row this answer SHOWS is a row this reader has now met, so the NEXT
     ;; answer any of them produces reads as NEW - including the shelved ones the
     ;; window never held, and the shelf rows that stay behind a shelf limit.
     (seed-first-sights! reader-id
                         marks
                         (-> (into (into rows awaiting) grouped-rows)
                             (into (map (fn [row]
                                          {"id" (str (:id row))
                                           "answer_count" (long (or (:answer-count (get stats (str (:id row))))
                                                                    0))}))
                                   unshelved)))
     (cond-> {:sessions rows
              :awaiting awaiting
              :total total
              :limit (some-> limit
                             long)
              ;; The cursor of the LAST row in this window - what a client asks for
              ;; next. Absent when there is nothing left, so a walk ends on the
              ;; answer itself.
              :next-cursor (when (< (count window) (count tail)) (->session-cursor (peek window)))
              :has-more (< (count window) (count tail))
              ;; The facts this answer was cut from. `projects-overview` reads the same
              ;; facts for the head answer, so it reuses them instead of a second
              ;; store-wide stats query and ranking. Handlers never put them on the wire.
              :facts {:channel channel
                      :unsent unsent
                      :reader-id reader-id
                      :stats stats
                      :live live
                      :ranking (when-not include-empty ranking)
                      :marks marks}}
       ;; OMITTED on a tail window, never an empty vector: the shelves belong to the
       ;; head answer, and a reader that cannot tell "not shipped here" from "this
       ;; project has no bands" wipes the shelves it already painted on page two.
       grouped-rows
       (assoc :grouped grouped-rows)

       grouped-rest
       (assoc :grouped-rest grouped-rest)))))

(defn session-ids
  "Every persisted session id of `channel` as STRINGS, unfiltered and undecorated.

   The LOOKUP answer, not the navigator's. `list-sessions` paints a picker, so it
   leaves out the sessions nobody has used yet - while resolving `--session
   <prefix>` must find exactly those: the CLI creates a title-less, turn-less
   session and only then runs it. Cheap on purpose: no `soul`, no workspace
   resolution, just the ids."
  ([] (session-ids :all))
  ([channel] (into [] (map #(str (:id %))) (lp/by-channel channel))))

(defonce ^:private projects-overview-cache
  ;; The last `projects-overview` answer beside the fingerprint it was computed
  ;; from: `{:fingerprint … :answer …}`, or nil before the first read. ONE entry -
  ;; a gateway answers one navigator, and a second channel or `dirty` set simply
  ;; misses and replaces it.
  (atom nil))

(defn- projects-overview-fingerprint
  "Everything `projects-overview` counts, as ONE comparable value: the channel,
   the asking device's unsent ids, the per-session facts the tally reads (project
   id, recency, liveness, a parked request, an unread answer, a stopped turn) and
   the persisted project names.

   This is what makes the cache safe to keep. A cached COUNT is a bug, so the key
   is not a timestamp and not a session total: it is the inputs themselves, cheap
   to build because `projects-overview` has already read all of them before it
   resolves a single workspace. The workspace grouping is the expensive part and
   the only part the cache actually saves. The epoch above and
   `workspace/root-change-count` cover the ways a workspace moves while these facts
   stand still: a moved project and a moved session root (`/cd` included)."
  [channel unsent ranked live waiting named unread? stopped?]
  [@projects-overview-epoch (workspace/root-change-count) (str channel) unsent
   (mapv (fn [row]
           [(:id row) (:project-id row) (:group-id row) (:recency-ms row) (contains? live (:id row))
            (contains? waiting (:id row)) (boolean (unread? (:id row)))
            (boolean (stopped? (:id row)))])
         ranked)
   (mapv (fn [[root project]]
           [root (str (:id project)) (str (:name project))])
         (sort-by key named))])

(defn projects-overview
  "ONE answer for the navigator's header row: every PROJECT this gateway holds
   with its own counts, plus the gateway's totals beside them.

   `{:projects [{root project_id name session_count live_count awaiting_count
                 unread_count stopped_count last_activity_ms} ...]
     :project_count n :session_count n :live_count n :awaiting_count n
     :unread_count n :stopped_count n :server_time_ms ms}`

   A client used to DERIVE this: download the fleet, group it by working
   directory, tally each group. That made a project header cost the whole
   session list, so switching gateways repainted projects and their numbers
   page by page as the windows landed - the flicker in the report. Here the
   numbers are computed once, by the process that already holds the facts, from
   the same cheap sources the ordering uses (`session-ranking` +
   `session-project-root`), so a client paints headers before it has read a
   single session row.

   The group key is the PROJECT ROOT (`session-project-root`), exactly the key
   a `root=` window of `list-sessions-page` takes, so a header and its page
   agree by construction - the same ranking, the same filter, the same `dirty`
   overlay, so a header that says 763 is the number of rows its pages hold.
   `name` is the persisted project's name when the root is bound to one and \"\"
   otherwise - the folder is the client's own fallback.

   `unread_count` is the same NEW a session row carries (`session-summary-extra`):
   answers that landed after the reader's watermark. A header therefore counts every
   unread conversation in the project, including the ones outside whatever window a
   client happens to hold - a client tallying its own rows reads it low.

   `stopped_count` is the part of `unread_count` whose newest turn stopped without
   a reply: the `was_interrupted` or `was_failed` that a session row carries. A
   client shows it as STOPPED and only the rest of `unread_count` as NEW.

   Projects are ordered by canonical root, ascending. Activity, liveness and
   demand update counts only; they never move project headers.

   The answer is CACHED behind `projects-overview-fingerprint`, because it is
   embedded in every head read of the session list and the grouping costs one
   workspace resolution PER SESSION: measured 0.30-0.36s over 1899 sessions,
   which made a `limit=1` head read cost 0.59-0.65s against 0.19s for a tail
   page. Nothing it counts is cached - the fingerprint holds every one of those
   facts, so a changed project, status, parked request, read mark or recency
   misses the cache instead of being answered stale."
  ([] (projects-overview :all nil))
  ([channel] (projects-overview channel nil))
  ([channel dirty] (projects-overview channel dirty nil))
  ([channel dirty facts]
   (let [db
         (try (lp/db-info) (catch Throwable _ nil))

         unsent
         (into #{} (comp (map str) (remove str/blank?)) dirty)

         ;; The `:facts` of a `list-sessions-page` answer for the same channel and
         ;; `dirty` set: the head read embeds this answer, and reading them twice
         ;; doubled its store-wide stats query and ranking.
         facts
         (when (and (= channel (:channel facts)) (= unsent (:unsent facts))) facts)

         stats
         (or (:stats facts)
             (if db (read-or {:read :turn-stats} {} #(persistance/db-listed-session-turn-stats db)) {}))

         live
         (or (:live facts) (session-list-live))

         ranked
         (or (:ranking facts) (session-ranking channel stats live unsent))

         waiting
         (into #{} (map str) (keys (session-list-waiting)))

         ;; The asking reader's watermarks, read ONCE for the whole answer, and NEW
         ;; decided by the same rule the rows use: an answer that landed after the
         ;; reader's mark. A session never shown to this reader has no mark and
         ;; reads as READ, so a header counts news, not backlog.
         marks
         (if (and facts (= default-reader-id (:reader-id facts)))
           (:marks facts)
           (if db (read-or {:read :read-marks} {} #(lp/session-read-marks default-reader-id)) {}))

         unread?
         (fn [sid]
           (when-let [seen (get marks (str sid))]
             (> (long (or (:answer-count (get stats (str sid))) 0)) (long seen))))

         ;; STOPPED is the unread part whose newest turn ended without a reply, by the
         ;; same stats a row reads for `was_interrupted` and `was_failed`.
         stopped?
         (fn [sid]
           (and (unread? sid)
                (let [st (get stats (str sid))]
                  (boolean (or (:latest-turn-interrupted? st) (:latest-turn-failed? st))))))

         ;; Persisted projects by their bound root: the only thing the tally cannot
         ;; read off a session is the NAME a human gave the project.
         named
         (into {}
               (keep (fn [p]
                       (when-let [r (not-empty (str (:workspace-root p)))]
                         [r p])))
               (read-or {:read :projects} nil #(lp/projects {})))

         fingerprint
         (projects-overview-fingerprint channel unsent ranked live waiting named unread? stopped?)

         cached
         (let [entry @projects-overview-cache]
           (when (= fingerprint (:fingerprint entry)) (:answer entry)))]

     ;; The clock is sampled per ANSWER, never cached: remote channels derive one
     ;; elapsed baseline from it instead of trusting their device wall clock.
     (if cached
       (assoc cached :server_time_ms (util/now-ms))
       (let [empty-counts
             {:session-count 0
              :live-count 0
              :awaiting-count 0
              :unread-count 0
              :stopped-count 0
              :last-activity-ms 0}

             group-root
             (memoize group-project-root)

             roots
             (when db (session-project-roots db))

             groups
             (reduce (fn [acc row]
                       (let [sid
                             (:id row)

                             root
                             (or (when db
                                   (listed-project-root db sid (:group-id row) group-root roots))
                                 "")

                             g
                             (get acc root empty-counts)]

                         (assoc acc
                           root {:session-count (inc (long (:session-count g)))
                                 :live-count (cond-> (long (:live-count g))
                                               (contains? live sid)
                                               inc)
                                 :awaiting-count (cond-> (long (:awaiting-count g))
                                                   (contains? waiting sid)
                                                   inc)
                                 :unread-count (cond-> (long (:unread-count g))
                                                 (unread? sid)
                                                 inc)
                                 :stopped-count (cond-> (long (:stopped-count g))
                                                  (stopped? sid)
                                                  inc)
                                 :last-activity-ms (max (long (:last-activity-ms g))
                                                        (long (:recency-ms row)))})))
                     (into {}
                           (map (fn [root]
                                  [root empty-counts]))
                           (keys named))
                     ranked)

             projects
             (->> groups
                  (mapv (fn [[root g]]
                          (wire/canonical {:root root
                                           :project_id (some-> (get-in named [root :id])
                                                               str)
                                           :name (str (get-in named [root :name] ""))
                                           :session_count (long (:session-count g))
                                           :live_count (long (:live-count g))
                                           :awaiting_count (long (:awaiting-count g))
                                           :unread_count (long (:unread-count g))
                                           :stopped_count (long (:stopped-count g))
                                           :last_activity_ms (long (:last-activity-ms g))})))
                  (sort-by #(str (get % "root")))
                  vec)

             listed
             (into #{} (map :id) ranked)

             answer
             {:projects projects
              :project_count (count projects)
              :session_count (count ranked)
              :live_count (count (filterv listed (keys live)))
              :awaiting_count (count (filterv listed waiting))
              :unread_count (count (filterv unread? (map :id ranked)))
              :stopped_count (count (filterv stopped? (map :id ranked)))}]

         (reset! projects-overview-cache {:fingerprint fingerprint :answer answer})
         (assoc answer :server_time_ms (util/now-ms)))))))

(defn search-session-matches
  "The sessions whose TITLE or TRANSCRIPT matches `query`, each TAGGED with WHERE it
   hit, RANKED by the server, and carrying up to a handful of MATCH SNIPPETS:
   `[{:session_id str :rank 0-3 :is_in_title bool :is_in_request bool
      :is_in_reply bool :is_in_thinking bool
      :request_snippet str :reply_snippet str
      :hits [{:side \"request\"|\"reply\"|\"thinking\" :snippet str :at ms}]}]`
   (wire-shaped: snake_case keys, `is_<foo>` flags). The assistant text never crosses
   the wire, only these snippet windows. `:is_in_title` = the session's own name
   matched; `:is_in_request` = the user's own request matched; `:is_in_reply` = the
   assistant's answer; `:is_in_thinking` = only its reasoning aside.

   The store answers freshest first (`db-search-session-matches`), and
   `search-sessions` keys the rows it paints by the same content time. A running
   session is not lifted over that: a band that flips when a turn starts moved results
   under the reader's finger. `:rank` travels so a surface can say WHERE the query hit;
   it is not the order and no surface re-derives one from the flags.
   Optional session IDs restrict matching before the store's search budgets.
   Blank query → []."
  ([query] (search-session-matches :all query))
  ([channel query] (search-session-matches channel query nil))
  ([channel query session-ids]
   (let [db (try (lp/db-info) (catch Throwable _ nil))]
     (if db
       (mapv (fn [{:keys [id rank in-title? in-request? in-reply? in-thinking? request-snippet
                          reply-snippet hits]}]
               (let [team (delay (persistance/db-agent-list db id))]
                 {:session_id (str id)
                  :rank (long (or rank 0))
                  :is_in_title (boolean in-title?)
                  :is_in_request (boolean in-request?)
                  :is_in_reply (boolean in-reply?)
                  :is_in_thinking (boolean in-thinking?)
                  :request_snippet request-snippet
                  :reply_snippet reply-snippet
                  :hits (mapv (fn [{:keys [side snippet at request-kind council]}]
                                (cond-> {:side (name side) :snippet snippet :at (some-> at inst-ms)}
                                  request-kind
                                  (assoc :request_kind (name request-kind))

                                  council
                                  (assoc :council (turn-council id team council))))
                              (or hits []))}))
             (if (some? session-ids)
               (persistance/db-search-session-matches db channel query session-ids)
               (persistance/db-search-session-matches db channel query)))
       []))))

(defn search-sessions
  "THE session search every surface asks, in one answer shape:
   `{:query q :sessions rows :total n :limit l :next-cursor s :has-more bool}`.

   A BLANK query answers the RECENTS: every session the navigator lists, most
   recent first, so a search that opens empty already shows the latest work. A query
   answers the listed sessions whose title or transcript matches it
   (`search-session-matches`), in that SAME freshest-first order: typing filters the
   list the reader was looking at and never reshuffles it. A matched row carries
   `\"match\"` - its rank, the WHERE flags and the snippets around each hit; a recents
   row carries none.

   The rows ARE `list-sessions-page` rows (`:order :recent`), decorated like a list
   read. Clients used to receive bare ids here, fetch each hit's row with a second
   read and merge it into whatever list they held; this answer stands on its own.
   `:limit`, `:after`, `:archived`, `:dirty` and `:reader` mean what they mean there.
   `:root`, `:project-id` and `:group-ids` filter before the count and window. Group ids
   select their union; an empty set selects nothing and nil leaves groups unrestricted.
   The store bounds one transcript search (`db-search-session-matches`)."
  ([opts] (search-sessions :all opts))
  ([channel {:keys [query limit after archived dirty reader root project-id group-ids]}]
   (let [q
         (str query)

         ;; Resolve only membership, not wire rows, before the store scans matches.
         scope-ids
         (when (and (not (str/blank? q)) (or (some? root) (seq (str project-id)) (some? group-ids)))
           (into #{}
                 (map (comp str :id))
                 (session-scope-rows (try (lp/db-info) (catch Throwable _ nil))
                                     (lp/by-channel channel)
                                     {:root root :project-id project-id :group-ids group-ids})))

         ;; `nil` is NO query - the recents. An EMPTY map is a query nothing matched:
         ;; it stays empty instead of falling through to an uncut list.
         matches
         (when-not (str/blank? q)
           (into {}
                 (map (juxt :session_id #(wire/canonical (dissoc % :session_id))))
                 (if (some? scope-ids)
                   (search-session-matches channel q scope-ids)
                   (search-session-matches channel q))))

         page
         (when (or (nil? matches) (seq matches))
           (list-sessions-page channel
                               (cond-> {:order :recent
                                        :limit limit
                                        :after after
                                        :archived archived
                                        :dirty dirty
                                        :reader reader
                                        :root root
                                        :project-id project-id
                                        :group-ids group-ids}
                                 matches
                                 (assoc :ids (keys matches)))))]

     {:query q
      :sessions (if matches
                  (mapv (fn [row]
                          (assoc row "match" (get matches (str (get row "id")))))
                        (:sessions page))
                  (:sessions page))
      :total (long (or (:total page) 0))
      :limit (some-> limit
                     long)
      :next-cursor (:next-cursor page)
      :has-more (boolean (:has-more page))})))

;; --- Projects (cross-channel) + movable project sessions + ownership (V6/V7) ---

(defn- project-wire
  "Canonical (string-keyed) JSON-friendly projection of a persisted project."
  [p]
  (when p
    (wire/canonical {:id (str (:id p))
                     :owner_id (:owner-id p)
                     :name (:name p)
                     :color (:color p)
                     :position (:position p)
                     :session_count (:session-count p)
                     :workspace_root (:workspace-root p)
                     :created_at (:created-at p)
                     :archived_at (:archived-at p)})))

(defn list-projects
  "Wire projects for one owner view (see loop/projects) — projects are
   cross-channel. `opts` keys: :owner-id, :archived (:exclude, :include, :only)."
  ([] (list-projects {}))
  ([opts] (mapv project-wire (lp/projects opts))))

(defn get-project [pid] (project-wire (lp/get-project pid)))

(defn create-project! [opts] (project-wire (lp/create-project! opts)))

(defn get-project-by-root
  "Wire project bound to canonical workspace `root` for `owner-id` (default
   \"local\"), or nil."
  ([root] (get-project-by-root "local" root))
  ([owner-id root] (project-wire (lp/get-project-by-root owner-id root))))

(defn ensure-project-for-root!
  "Get-or-create the wire project bound to canonical workspace `root`."
  ([root] (ensure-project-for-root! "local" root nil))
  ([owner-id root name] (project-wire (lp/ensure-project-for-root! owner-id root name))))

(defn update-project!
  "Patch a wire project. A moved project root re-draws the project headers; see
   `projects-overview-epoch`."
  [pid opts]
  (let [p (project-wire (lp/update-project! pid opts))]
    (when (and p (contains? opts :workspace-root)) (swap! projects-overview-epoch inc))
    p))

(declare close-session!)

(defn delete-project!
  "Delete a project. By DEFAULT its member sessions scatter back to project-less
   (conversations are never deleted).

   With `{:is-recursive true}` every member session is DELETED first via
   `close-session!` (session tree dropped, runtime torn
   down off-thread) and only then is the project row removed — sessions first, so
   an interrupted teardown leaves a project holding survivors rather than
   orphaned sessions. Real workspace directories are never touched.

   Membership comes from the DB (`lp/project-session-ids`), not from any client's
   filtered list. Returns `{:project_id … :deleted_session_ids […]
   :session_count n}`; the ids let a caller prune local state without racing a
   re-read."
  ([pid] (delete-project! pid nil))
  ([pid {:keys [is-recursive]}]
   (let [sids (if is-recursive (lp/project-session-ids pid) [])]
     (run! close-session! sids)
     (lp/delete-project! pid)
     {:project_id (str pid) :deleted_session_ids (mapv str sids) :session_count (count sids)})))

(defn assign-project!
  "Assign a session to `pid` (nil clears / removes from project). Returns the refreshed soul."
  [sid pid]
  (lp/assign-project! sid pid)
  (soul sid))

(defn reorder-project-sessions!
  "Atomically adopt loose named sessions into `pid`, then persist their manual
   order. Guests owned by another project are never stolen. Returns the member
   count applied."
  [pid session-ids]
  (lp/reorder-project-sessions! pid session-ids))

;; --- Session groups: the human's own bands inside ONE project (V8) ---

(defn- session-group-wire
  "Canonical (string-keyed) JSON-friendly projection of a persisted group."
  [g]
  (when g
    (wire/canonical {:id (str (:id g))
                     :project_id (some-> (:project-id g)
                                         str)
                     :name (:name g)
                     ;; A palette TOKEN, never a hex string: the TUI paints it on a
                     ;; terminal and the app out of a theme, from the SAME value.
                     :color (:color g)
                     ;; When the group LAST MOVED. The list is ordered by name, not by this.
                     :active_at (:active-at g)
                     :session_count (:session-count g)
                     :created_at (:created-at g)
                     ;; The human's ARCHIVE of this division: null while it is active,
                     ;; a stamp once the group and everything inside it is out of
                     ;; sight. Always PRESENT, like the session's own.
                     :archived_at (:archived-at g)})))

(defn list-session-groups
  "Wire groups of one project, by name. `[]` when it has none.

   `opts`: `:archived` - the ONE archive vocabulary (`:exclude` (the default),
   `:include` or `:only`, what a reveal asks for)."
  ([pid] (list-session-groups pid {}))
  ([pid opts] (mapv session-group-wire (lp/session-groups pid opts))))

(defn live-session-groups
  "Wire groups that are not archived, of every project, by name inside each
   project: every live wall the session-list head carries."
  []
  (mapv session-group-wire (lp/live-session-groups)))

(defn all-session-groups
  "Wire groups of every project, archived ones included, in one read: the catalog a
   search scope picker names groups from."
  []
  (mapv session-group-wire (lp/session-groups :all {:archived :include})))

(defn list-session-groups-page
  "One WINDOW of a project's groups, with the facts a pager prints:
   `{:groups … :total … :session-total … :limit … :offset … :has-more …}`.

   Bands are ordered by name, so activity never moves them and an offset is a
   stable window. Only the archive is paged. `nil` limit means \"the rest\", so a caller that names no window
   still reads the whole wall.

   `:total` counts the BANDS and `:session-total` the sessions filed across ALL of
   them — both over the whole wall rather than this page, because a client prints
   those numbers over a wall it is WALKING and they must not move while it does.

   `opts`: `:archived` (the one archive vocabulary, see `list-session-groups`),
   `:limit` and `:offset`."
  ([pid] (list-session-groups-page pid {}))
  ([pid {:keys [limit offset] :as opts}]
   (let [all
         (list-session-groups pid (dissoc opts :limit :offset))

         start
         (max 0 (long (or offset 0)))

         windowed
         (cond->> (into [] (drop start) all)
           (some? limit)
           (into [] (take (max 0 (long limit)))))

         filed
         (transduce (map #(long (or (get % "session_count") 0))) + 0 all)]

     {:groups windowed
      :total (count all)
      :session-total filed
      :limit (some-> limit
                     long)
      :offset start
      :has-more (< (+ start (count windowed)) (count all))})))

(defn get-session-group [gid] (session-group-wire (lp/get-session-group gid)))

(defn create-session-group!
  "Create a group inside `pid`. `opts` keys: :name (required), :color (palette
   token)."
  [pid opts]
  (session-group-wire (lp/create-session-group! pid opts)))

(defn update-session-group!
  "Patch a group: :name, :color and/or :archived?. Archiving drops the turn states of
   its sessions, like [[set-archived!]]."
  [gid opts]
  (let [group (lp/update-session-group! gid opts)]
    (when (and group (:archived? opts))
      (doseq [sid (lp/session-group-session-ids gid)]
        (maintenance/invoke-if-installed! :prune-turn-states (str sid) (constantly []) 0)))
    (session-group-wire group)))

(defn sweep-turn-states!
  "Prune the turn states of each session: all of
   them for an archived session, else all but those of the newest turns. The gateway
   runs it at start, for sessions archived or grown while no gateway pruned them. A
   session with no row here is left alone, because a gateway can use another database:
   `vis-agent doctor --purge` reports it. Answers the number of deleted entries."
  []
  (let [db
        (lp/db-info)

        archived-groups
        (lp/archived-session-group-ids)]

    (reduce (fn [total sid]
              (let [row (some->> (parse-uuid sid)
                                 (persistance/db-get-session db))]
                (if-not row
                  total
                  (+ (long total)
                     (long (or (maintenance/invoke-if-installed! :prune-turn-states
                                 sid
                                 (if (or (:archived-at row)
                                         (contains? archived-groups
                                                    (some-> (:group-id row)
                                                            str)))
                                   (constantly [])
                                   #(mapv (comp str :id)
                                          (persistance/db-list-session-turns-meta db sid)))
                                 (or (maintenance/invoke-if-installed! :turn-states-kept) 0))
                               0))))))
            0
            (maintenance/invoke-if-installed! :turn-state-session-ids))))

(defn delete-session-group!
  "Delete a group and DETACH its sessions: they stay in the project and go back
   to ungrouped. Returns `{:group_id … :scattered_session_ids […]
   :deleted_session_ids [] :session_count n}` so a client can prune local state
   without re-reading. `delete-session-group-with-sessions!` is the OTHER answer
   the delete dialog offers."
  [gid]
  (let [sids (lp/session-group-session-ids gid)]
    (lp/delete-session-group! gid)
    {:group_id (str gid)
     :scattered_session_ids (mapv str sids)
     :deleted_session_ids []
     :session_count (count sids)}))

(defn assign-session-group!
  "File a session under `gid` (nil leaves it ungrouped inside its project).
   Returns the refreshed soul."
  [sid gid]
  (lp/assign-session-group! sid gid)
  (soul sid))

(defn mark-session-read!
  "Record that a reader has read `sid`: their watermark moves to `seen-answers`,
   or to the session's CURRENT settled answer count when the caller names none -
   which is what a surface OPENING a conversation means.

   The mark never moves backwards, so a device reporting a stale count cannot
   raise NEW again on a conversation the reader has already read. Returns
   `{:session_id … :reader … :seen_answers n :is_unread bool}`."
  ([sid] (mark-session-read! sid nil))
  ([sid {:keys [reader seen-answers]}]
   (let [reader-id
         (or (not-empty (str reader)) default-reader-id)

         db
         (try (lp/db-info) (catch Throwable _ nil))

         answers
         (long (or (when db
                     (:answer-count (try (persistance/db-session-turn-stats db sid)
                                         (catch Throwable _ nil))))
                   0))

         held
         (long (or (lp/mark-session-read! reader-id sid (or seen-answers answers)) 0))]

     {:session_id (str sid) :reader reader-id :seen_answers held :is_unread (> answers held)})))

(defn release-session!
  "Release the live runtime for a session while keeping persisted data resumable.

   This is the gateway facade for local clients that are merely closing a view
   (for example a TUI tab or process exit). Use `close-session!` for DELETE.

   Background resources (background `bash` processes, managed REPLs) are STOPPED here:
   closing the view is the user walking away, and a bg child must not outlive
   that — the transcript stays resumable, the processes do not.

   A BUSY SESSION IS NEVER TORN DOWN. Sessions are shared across channels, so a
   closing view only proves THAT view is gone — the companion app, web, or another
   TUI may be attached to and streaming the very turn this would kill (`lp/close!`
   drops the runtime mid-turn, which the other client sees as its work being
   cancelled). A client that wants to STOP work cancels the turn explicitly; this
   endpoint is a view-lifecycle hint and is a no-op while work is in flight. Real
   process exit is covered by the daemon's own gate (client refcount +
   `running-turn-count`)."
  [sid]
  (when-not (session-busy? sid)
    (try (binding [resources/*stop-reason* :session-close] (resources/stop-all! sid))
         (catch Throwable _ nil))
    (try (lp/close! sid) (catch Throwable _ nil)))
  nil)

(defonce ^:private teardown-executor
  ;; Single daemon thread: runs live-session teardown OFF the request thread.
  ;; Stopping background shells and managed REPLs waits on real processes, and
  ;; `lp/close!` waits up to 5s on the turn lock before disposing the Python
  ;; session — seconds of work that a DELETE must never charge to the caller.
  (delay (java.util.concurrent.Executors/newSingleThreadExecutor (util/daemon-thread-factory
                                                                   "vis-session-teardown"))))

(defn- teardown-session-async!
  "Stop `sid`'s background resources and dispose its live environment off the
   calling thread, then delete its sandbox snapshot. Returns a Future callers/tests
   can await; the session is already gone from the DB and the registry by the time
   this is submitted, so nothing a client can observe waits on it. Best-effort: a
   failed teardown is swallowed rather than resurrecting the deleted session."
  [sid]
  (.submit ^java.util.concurrent.ExecutorService @teardown-executor
           ^Callable
           (fn []
             (let [resources-stopped? (resources/stop-session-resources! sid)
                   sandbox-closed? (try (lp/close! sid) true (catch Throwable _ false))]
               ;; A context can close on renewal. Only session deletion drops Task receipts and IDs.
               (task/sweep! sid :session-close)
               ;; After `lp/close!`: no block can write a new snapshot of a deleted session.
               (try (checkpoint/delete-session-state! sid) (catch Throwable _ nil))
               (when (and resources-stopped? sandbox-closed?)
                 (try (housekeeping/delete-session-scratch! sid) (catch Throwable _ nil))))
             nil)))

(defn- forget-deleted-session!
  "Drop the deleted session `sid` from this process and return its teardown Future.
   The shell logs are on disk, outside the DB tree, so this deletes them by name.
   Attached clients hear `session.deleted` while their sinks still exist; a
   reconnect learns the same verdict from the missing persisted session."
  [sid]
  (shell-log/delete-session-logs! sid)
  (append-event! sid "session.deleted" {} {:store? false})
  (drop-session! sid)
  (journal/forget! sid)
  (teardown-session-async! sid))

(defn close-session!
  "DELETE a session: delete the session tree and drop it from this process.
   The directories of its workspace are the user's real ones and are never
   touched. Idempotent. Returns the teardown Future.

   THE RESPONSE COSTS THE DB REMOVAL, NOTHING MORE. Disposing the live runtime
   (background shells, managed REPLs, the Python session) used to run right
   here on the request thread, so deleting a session the user had just worked in
   held DELETE open for seconds — long enough for the companion's confirm modal
   to read as a frozen screen. Teardown now runs on `teardown-session-async!`,
   after the session has already stopped existing for every client."
  [sid]
  (let [child (some->> (agents/info (lp/db-info) (str sid))
                       (agent-view (lp/db-info)))
        ticket (begin-session-delete! sid)
        {:keys [deleted-session-ids extension-session-ids]}
        (try (persistance/delete-session-tree-with-fence! (lp/db-info) sid #(fence-session-delete! ticket %))
             (finally (end-session-delete! ticket)))]
    ;; Fence publication before scheduling slow runtime teardown.
    (doseq [id deleted-session-ids]
      (try (checkpoint/fence-session-defs! id)
           (catch Exception _
             (tel/log! {:level :warn :id ::snapshot-delete-fence-failed :data {:session-id (str id)}}))))
    ;; The rows are gone, so a failed signal must not stop the teardown below.
    (doseq [deleted-id deleted-session-ids]
      (try (bus/publish! "vis.session.deleted" {"session_id" deleted-id})
           (catch Throwable t
             (tel/log! :warn ["gateway: session deleted signal not published" deleted-id (ex-message t)]))))
    (swap! team-leaders dissoc (str sid))
    (team-dropped! sid)
    ;; The leader of a deleted child keeps its stream: its team lost a row, and maybe a clock.
    (when-let [leader (:leader_id child)]
      (team-removed! (str leader) (str sid) (str (:team_id child)) (mapv str (:turn_ids child))))
    ;; The cascade deleted the extension children too. No list shows them, so the fleet
    ;; hears only of the parent.
    (run! forget-deleted-session! extension-session-ids))
  ;; Lists watch the fleet, including sessions this client has never opened.
  (publish-fleet! [{"schema" 1 "type" "session.deleted" "session_id" (str sid)}])
  (forget-deleted-session! sid))

(defn delete-session-group-with-sessions!
  "Delete a group AND the sessions filed under it — the second answer the delete
   dialog offers. Every member goes through `close-session!`, so shell logs and attached clients learn about it exactly as they do for a single
   session DELETE. Returns `{:group_id … :scattered_session_ids []
   :deleted_session_ids […] :session_count n}`."
  [gid]
  (let [sids (lp/session-group-session-ids gid)]
    (doseq [sid sids]
      (close-session! sid))
    (lp/delete-session-group! gid)
    {:group_id (str gid)
     :scattered_session_ids []
     :deleted_session_ids (mapv str sids)
     :session_count (count sids)}))

(defn set-title! [sid title] (when (lp/by-id sid) (lp/set-title! sid title) (soul sid)))

(defn set-tools!
  "Replace the tool list of `sid` (see `loop-env/set-session-tools!`). Returns the
   refreshed soul, or nil when no such session exists. A bad list throws a 400 error."
  [sid tools]
  (when (lp/by-id sid) (loop-env/set-session-tools! sid tools) (soul sid)))

(defn set-favorite!
  "Star (`true`) or unstar (`false`) `sid`. Returns the refreshed soul (its
   `favorite_rank` is the rank the gateway allocated), or nil when no such
   session exists."
  [sid is-favorite]
  (when (lp/by-id sid) (lp/set-favorite! sid is-favorite) (soul sid)))

(defn set-archived!
  "Archive (`true`) or unarchive (`false`) `sid`. Returns the refreshed soul (its
   `archived_at` is the stamp the gateway wrote), or nil when no such session
   exists.

   Archiving takes the session out of every navigator list this gateway answers
   and makes it read-only; the conversation is kept and resume by id still finds
   it."
  [sid archived?]
  (when (lp/by-id sid)
    (lp/set-archived! sid archived?)
    ;; An archived session runs no turn, so no fork needs its turn states.
    (when archived? (maintenance/invoke-if-installed! :prune-turn-states (str sid) (constantly []) 0))
    (soul sid)))

(defn session-archived?
  "Whether `sid` is EFFECTIVELY archived: its own stamp is set, or the stamp on the
   GROUP holding it is - the same rule that hides it from the lists. An archived
   session is READ-ONLY, and this is where that holds: the app and the TUI disable
   their controls, but a stale screen or an SDK caller reaches the write routes
   anyway.

   nil for a session this gateway does not know - the route's own 404 answers that."
  [sid]
  (when-let [record (lp/by-id sid)]
    (boolean (or (:archived-at record)
                 (contains? (lp/archived-session-group-ids)
                            (some-> (:group-id record)
                                    str))))))

(defn session-working?
  "Whether `sid` is holding work a human is waiting on: a turn RUNNING in any vis
   process on this machine, a turn QUEUED behind it, or an input prompt parked on the
   operator. Wider than `session-busy?` above, which reads only the turns this process
   keeps in its own registry.

   Archiving such a session would hide work that keeps running with nothing in any
   list naming it, and cancelling the turn behind a swipe would be worse - so the
   archive is refused while this is true."
  [sid]
  (boolean (or (journal/live-turn-id sid) (journal/session-waiting? sid) (seq (list-queued-turns sid)))))

(defn busy-session-in-group
  "The id (string) of the first member of `gid` that is still working
   (`session-working?`), or nil when the whole group is idle. Archiving a group archives
   everything standing on it, so one busy member refuses the whole shelf - and the answer
   names it."
  [gid]
  (first (filter session-working? (lp/session-group-session-ids gid))))

(defn- broadcast-title-event!
  "Append a `session.title_updated` event for `sid` (stored, so a cursor
   replay re-delivers it) and STORE a copy on every OTHER registered
   session - a client watching session B sees session A's auto-generated
   title land without re-opening A.

   STORED, not live-only, and to every registered session rather than only
   ones with a live SSE subscriber: both are required so the transport is
   transparent. `/poll` reads the replay ring (`events-since`), and a poll
   client never registers as a subscriber - a live-only copy gated on
   `:subscribers` was invisible to it, so a client on the poll fallback (an
   edge proxy buffering the SSE stream) silently missed sibling-title
   updates the SSE client received. Now SSE and poll deliver the identical
   frame.

   The foreign copy names the TITLED session under `:titled_session_id` and
   NEVER re-stamps `:session_id`: that key is the id of the ring the event was
   appended to (see `append-event!`), and it keys the per-session dedup on both
   ends of the session SSE stream. Re-stamping it advanced the OTHER
   session's cursor to THIS ring's seq and silently killed that session's live
   stream. Title generation is once-per-session, so the extra ring writes are
   negligible and stay bounded by the ring trim; idle sessions never replay
   it (a page renders at the current seq, so a pre-render foreign event sits
   below the cursor)."
  [sid title]
  (append-event! sid "session.title_updated" {:title (str title)})
  (doseq [other (other-session-ids sid)]
    (append-event! other
                   "session.title_updated"
                   {:titled_session_id (str sid) :title (str title)})))

(defn- broadcast-provider-limits-change!
  "Wake limits readers after a credential transition, including polling clients."
  [provider-id]
  (doseq [sid (keys @registry)]
    (append-event! sid "provider.limits_changed" {:provider-id provider-id})))

(defonce provider-limits-listener
  (swap! provider-limits/auth-change-listeners conj #'broadcast-provider-limits-change!))

(defn broadcast-extensions-reload!
  "Tell every client that a reload finished, so each one reads its extension data again.
   The live fleet frame reaches session lists. The stored copy on every session ring reaches
   session streams and poll clients. A client skips a `reload_id` that it already saw (#393)."
  [reload-id]
  (publish-fleet! [{"schema" 1 "type" "extensions.reloaded" "reload_id" (str reload-id)}])
  (doseq [sid (keys @registry)]
    (append-event! sid "extensions.reloaded" {:reload-id (str reload-id)})))

(def ^:private MAX_HELD_NOTICES
  "The most session notices that one session holds while no client shows it."
  20)

(defn- hold-notice
  "`held` with `notice` as its newest entry. A notice with the same id goes first, and
   the oldest beyond `MAX_HELD_NOTICES` goes too."
  [held notice]
  (let [added (conj (filterv #(not= (:notice-id notice) (:notice-id %)) held) notice)]
    (subvec added (max 0 (- (count added) (long MAX_HELD_NOTICES))))))

(defn- send-session-notice!
  "Send one session notice live when a client shows session `sid`. Else hold it until a
   client opens the session: `subscribe!` takes it. The replay lock orders the two."
  [sid notice]
  (ensure-session-entry! sid)
  (let [lock
        (event-store/lock-for sid)

        held?
        (locking lock
          (when-not (or (client-watched? sid) (journal/watched-elsewhere? sid))
            (update-existing-session! sid #(update % :held-notices hold-notice notice))
            true))]

    (when-not held? (append-event! sid "notification" notice {:store? false}))))

(defn- broadcast-notification!
  "Send one `vis.notify`. A global notice goes live to every open session with one
   `notice_id`, so a client that shows several sessions keeps one toast. A session notice
   goes to the clients of its session, or waits until a client opens it. The replay ring
   and a reconnect never show a notice again."
  [{:keys [session-id scope text level extension title duration-ms notice-id]}]
  (when-not (str/blank? text)
    (let [scope
          (or scope (if session-id "session" "global"))

          event
          (cond-> {:text text
                   :level (name level)
                   :scope scope
                   :notice-id (or notice-id (str (random-uuid)))}
            extension
            (assoc :extension (str extension))

            title
            (assoc :title title)

            duration-ms
            (assoc :duration-ms duration-ms))]

      (if (and session-id (= "session" scope))
        (send-session-notice! session-id event)
        (doseq [sid (keys @registry)]
          (append-event! sid "notification" event {:store? false}))))))

(defonce notification-listener
  (services/add-notification-listener! ::notification #'broadcast-notification!))

(defonce title-listener
  ;; Registered ONCE at namespace load: loop.clj's single title mutation
  ;; point (`set-title-with-broadcast!`) fires this for host renames
  ;; and auto-title generation alike, so
  ;; every title change becomes a `session.title_updated` SSE event.
  (titling/add-global-title-listener! #'broadcast-title-event!))

(defn metrics-snapshot
  "Global, per-session, concurrency, replay-buffer, and JVM gauges for /metrics."
  []
  (let [reg
        @registry

        entries
        (vals reg)]

    (merge @metrics
           (loop-env/gateway-runtime-metrics)
           {:sessions-tracked (count reg)
            :turns-running (count (keep :current-turn entries))
            :turns-executing @turns-executing
            :turns-waiting @turns-waiting
            :turn-concurrency-limit @MAX_CONCURRENT_TURNS
            :turns-queued (reduce + 0 (map count-queued entries))
            :replay-events-retained (reduce + 0 (map #(count (:events %)) entries))
            :auth-refresh (auth-health/refresh-metrics)})))

(defn warm-db!
  "Force the persistence backend + shared connection on the CALLER's
   thread. The gateway runs this on its single-threaded boot path so
   the heavyweight backend namespace never lazy-loads under request
   concurrency (see `sqlite` in internal/persistance/core.clj)."
  []
  (lp/db-info)
  true)

(defn council-operation!
  "Transport adapter. Derive publication identity from the owning runtime; idle pings may dispatch a turn."
  [sid operation opts]
  (let [db
        (lp/db-info)

        sid
        (str sid)]

    (case operation
      :binding
      (council/binding-info db sid opts)

      :members
      (council/members db #(council/runtime db) sid opts)

      :threads
      (council/threads db sid opts)

      :read
      (council/read-entries db sid opts)

      :get
      (council/get-entry db sid opts)

      :wake
      (council/wake! db #(council/runtime db) {:session-id sid :source "sdk"} opts)

      :publish
      (let [environment
            (live-env sid)

            source
            (when (:council (ctx-loop/read-turn-state environment))
              (council/source-ref environment))]

        (agents/publish-with-files! (assoc environment
                                      :db-info db
                                      :session-id sid)
                                    opts
                                    (fn [opts]
                                      (council/publish! db
                                                        #(council/runtime db)
                                                        {:session-id sid
                                                         :activation-id (:activation_id opts)
                                                         :source "sdk"
                                                         :source-ref source}
                                                        opts)))))))
