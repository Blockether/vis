(ns com.blockether.vis.tui.state
  "Re-frame-like state management for the TUI.
   Single app-db atom, pure event handlers, side effects via reg-fx."
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.app-model :as app-model]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.contract.document :as contract-document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.view :as view-spec]
            [com.blockether.vis.tui.projects :as projects]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.header-model :as vh]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.presentation :as presentation]
            [com.blockether.vis.tui.progress :as progress]
            [com.blockether.vis.tui.command-suggest :as slash]
            [com.blockether.vis.tui.composer-attachments :as composer-attachments]
            [com.blockether.vis.tui.theme :as tui-theme]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.keymap :as keymap]
            [com.blockether.vis.tui.live-view :as lv]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.virtual :as virtual]
            [com.blockether.vis.tui.voice-output :as voice-output]
            [com.blockether.vis.tui.recordings :as recordings]
            [com.blockether.vis.tui.scroll :as scroll]
            [com.blockether.vis.tui.transient :as tr]
            [com.blockether.vis.tui.workspace :as workspace]
            [taoensso.telemere :as tel])
  (:import [java.util.concurrent ExecutorService Executors ThreadFactory]))

(set! *unchecked-math* :warn-on-boxed)

;;; ── Framework ──────────────────────────────────────────────────────────────
(defonce app-db (atom nil))

;; Provider requests carry the open session, so project providers resolve (#410).
(add-watch app-db
           ::context-session
           (fn [_ _ before after]
             (let [session-id (get-in after [:session :id])]
               (when (not= (get-in before [:session :id]) session-id)
                 (vis/set-context-session! session-id)))))

(defn band-anchor
  "WHERE a MAIN-SCREEN transient sits: `{:content-top :prompt-h :chat-left :chat-cols}`,
   read off the layout the renderer published for the live frame.

   Every band on the session screen is anchored the SAME way: it sits ABOVE the
   prompt box and its attachment rail at their LIVE height (`[:layout :input-h]`),
   and it stays in the chat pane to the right of the project rail
   (`[:layout :chat-left]`), at the pane's width (`[:layout :cols]`). Zen mode
   narrows that pane to its centred column, so the band stays inside the column.

   The agent dock is ALWAYS above the band, never between the band and the
   prompt. The band covers the dock's own rows, and `:dock-h` rows directly above
   the band hold the dock instead. So `:content-top`, the first row the band may
   touch, is the first transcript row (`[:layout :messages-top]`) plus `:dock-h`.
   Read that geometry HERE and hand it to the dialog band renderer as one value.

   0-arity reads the live db; the 1-arity is pure and is what tests use."
  ([] (band-anchor @app-db))
  ([db]
   (let [dock-h (long (or (get-in db [:layout :dock-h]) 0))]
     {:content-top (+ (long (or (get-in db [:layout :messages-top]) 1)) dock-h)
      :prompt-h (or (get-in db [:layout :input-h]) tr/prompt-rows)
      :dock-h dock-h
      :chat-left (or (get-in db [:layout :chat-left]) 0)
      :chat-cols (get-in db [:layout :cols])})))

(defonce ^:private event-registry (atom {}))

(defonce ^:private fx-registry (atom {}))

;;; Render coordination
;; The render thread wakes on `:render-version`; side projections such as
;; `:set-layout` must not increment it or they create a render loop.
(defonce ^Object render-monitor
  ^{:doc
    "Monitor object the render thread .waits on. Notify-all on every
          dispatch that changes display state."}
  (Object.))

(def ^:private no-render-bump-events
  "Events that update app-db without requesting a redraw: the render thread
   itself pushing measurements back for the input thread to read — the computed
   sizes of the frame it just drew, and the geometry each live-view pane was
   painted with."
  #{:set-layout :live-view-painted})

(def ^:private always-bump-events
  "Events that MUST wake the painter even though they change nothing in the
   active view's app-db slice. `:bump-render-version` is the universal escape
   hatch — notifications, prewarm completion, the cursor blink, mouse hover,
   and the F2 reopen seed all ride it to force exactly one repaint — so it has
   to bypass the `active-view-changed?` gate below."
  #{:bump-render-version})

(defn- active-view-slice
  "The portion of app-db the ACTIVE view paints. Excludes background tab state
   (`:tab-locals`), the dirty counter (`:render-version`), and the render
   thread's published layout (`:layout`). A mutation that leaves this slice
   untouched — e.g. a turn streaming into an UNFOCUSED tab, which only rewrites
   `:tab-locals[<bg-id>]` — is invisible to the user, so it must not wake the
   painter. Without this gate a background turn forces a full active-tab repaint
   per streamed token and starves the focused tab (it can't even echo typing)."
  [db]
  (-> db
      (dissoc :tab-locals :render-version :layout :background-tasks)
      (assoc :background-task-view (get-in db [:background-tasks (str (get-in db [:session :id]))]))))

(defn- active-view-changed?
  [old-db new-db]
  (not= (active-view-slice old-db) (active-view-slice new-db)))

(defn- notify-render! [] (locking render-monitor (.notifyAll ^Object render-monitor)))

(defn reg-event-db
  "Register a pure event handler: (fn [db event-vec] new-db)"
  [id handler-fn]
  (swap! event-registry assoc id {:type :db :fn handler-fn}))

(defn reg-event-fx
  "Register an effect-producing event handler:
   (fn [db event-vec] {:db new-db :fx [[:effect-id args...]]})"
  [id handler-fn]
  (swap! event-registry assoc id {:type :fx :fn handler-fn}))

(defn reg-fx
  "Register a side-effect handler: (fn [args] ...)"
  [id handler-fn]
  (swap! fx-registry assoc id handler-fn))

(defn- bump-version [db] (update db :render-version (fnil inc 0)))

(def ^:private tab-state-keys
  "EVERY db key a tab owns privately.

   This list is the ONE definition of \"per-tab\", read by both directions of a tab
   switch: `sync-active-tab`/`tab-snapshot` park these into `[:tab-locals id]`, and
   `restore-tab` merges the target tab's snapshot back over the db root. A key that
   is written per tab but MISSING here is broken twice over — the snapshot drops it,
   and because `restore-tab` only MERGES, the value left at the root by the tab you
   just LEFT silently becomes the incoming tab's value.

   That is why the whole turn identity (`active-turn-state-keys`: the gateway turn
   id, the correlation id we minted, and the cancel stamp) has to live here. Without
   it, tab A's live turn id leaked onto tab B, so B's `turn.queued` broadcasts hit
   `live-turn-mirror?` against A's turn - queued rows appeared in, and drained from,
   the wrong session - and A's `:cancelling-at-ms` was lost, so `cancel-self-heal-due?`
   could never time the stuck cancel out and `:cancelling?` wedged input forever."
  [:session :workspace :workspace/root :title :messages :pending-attachment-words :utilization :scroll :layout :input
   :input-history :input-history-session-id :input-history-index :input-history-draft
   :slash-command-index :slash-command-hidden? :submitted-input :pending-sends :retracted-sends
   :queue-paused :queue-focus :queue-removed :queue-delete-revision
   :queue-order-revision :queue-move-echoes :queue-edit-position :pastes :paste-counter :image-counter :attachments
   :attachment-feedback :attachment-focus? :attachment-index :loading? :cancel-token :cancelling?
   :cancelling-at-ms :cancel-awaiting-client-id :gateway-turn-id :live-turn-client-id :progress
   :turn-start-ms :liveness-probed-at-ms :refused-stop-probe :attach-read :attach-not-live?
   :queue-read :queue-submits :turn-recovery :trace-read :unresolved :deferred-transcript
   :detail-expansions :mouse-selection
   :session-model-pref :human-input :human-input-queue :human-input-read :live-views :live-viewer-id
   :live-viewer-search :app-views :live-panel :pane-close-revision
   ;; Arming a voice conversation belongs to ONE conversation, so it is per-tab: the
   ;; tab you left must not keep speaking through the tab you entered.
   :voice-conversation?])

(defn- empty-tab-state
  []
  {:session nil
   :workspace nil
   :workspace/root nil
   :title nil
   :messages []
   :scroll scroll/follow
   :layout nil
   :input (input/empty-input)
   :input-history []
   :input-history-session-id nil
   :input-history-index nil
   :input-history-draft nil
   :slash-command-index 0
   :slash-command-hidden? false
   :submitted-input nil
   :utilization nil
   :pending-sends []
   :retracted-sends []
   :queue-paused nil
   :queue-focus nil
   :queue-removed nil
   :queue-delete-revision nil
   :queue-order-revision nil
   :queue-move-echoes nil
   :queue-edit-position nil
   :pastes {}
   :paste-counter 0
   :image-counter 0
   ;; Staged files and their latest admission feedback are composer state, not
   ;; transcript state. They travel with the draft when tabs switch.
   :attachments []
   :attachment-feedback []
   :attachment-focus? false
   :attachment-index 0
   :loading? false
   :cancel-token nil
   :cancelling? false
   :cancelling-at-ms nil
   :cancel-awaiting-client-id nil
   :gateway-turn-id nil
   :live-turn-client-id nil
   :progress nil
   :turn-start-ms nil
   ;; Probe stamps throttle gateway checks for each tab's turn.
   :liveness-probed-at-ms nil
   :attach-read nil
   :attach-not-live? nil
   :queue-read nil
   :queue-submits {}
   :trace-read nil
   :turn-recovery nil
   :unresolved {}
   :deferred-transcript nil
   :refused-stop-probe nil
   :detail-expansions {}
   :mouse-selection nil
   :session-model-pref nil
   ;; A human-input pause belongs to ONE session, so the dialog belongs to ONE
   ;; tab: session A's form must never take over the tab showing session B.
   :human-input nil
   :human-input-queue []
   :human-input-read nil
   ;; And so does a live view: it reports on ONE session's run, so it paints on
   ;; that session's tab and gives its rows back when the run ends.
   :live-views []
   :live-viewer-id nil
   :live-viewer-search nil
   ;; App attachments by view id: `{:view v :is-gap bool}`, with `:behind-seq` (the
   ;; newest seq that the stream named) while `:is-gap`. `v` is a summary
   ;; (`:is-summary`, no body) until the first read of the app. They never join the
   ;; live band; the app surface reads them from here.
   :app-views {}
   :live-panel nil
   :pane-close-revision nil
   ;; Stated HERE on purpose: `restore-tab` only MERGES, so a tab that never armed
   ;; would otherwise inherit the armed tab's flag from the root db.
   :voice-conversation? false})

(defn- sync-voice-conversation-status
  "Mirror the ACTIVE tab's voice arming into the header's channel-status banner.

   The banner is one line for the whole terminal while arming belongs to ONE
   conversation, so both things that can disagree - toggling the mode and switching
   tabs - come through here."
  [db]
  (if (:voice-conversation? db)
    (assoc-in db
      [:channel-status :voice/conversation]
      {:text "◉ Voice conversation" :level :info :updated-at-ms (System/currentTimeMillis)})
    (update db :channel-status dissoc :voice/conversation)))

(def ^:private empty-tab-template
  "The `empty-tab-state` value, built once: `tab-snapshot` runs on every dispatch."
  (empty-tab-state))

(defn- apply-pending-attachment-words
  "Apply completed reads to their user messages, including messages from a history page."
  [{:keys [pending-attachment-words messages] :as tab}]
  (if (seq pending-attachment-words)
    (let [pending (into {} (map (juxt :turn-id identity)) pending-attachment-words)
          applied (volatile! #{})
          messages' (mapv (fn [message]
                            (let [tid (:session-turn-id message)]
                              (if-let [{:keys [cursor rows]} (when (= :user (:role message)) (get pending tid))]
                                (do (vswap! applied conj tid)
                                    (if (>= (long cursor) (long (:attachment-words-seq message 0)))
                                      (assoc (chat/refresh-attachment-words message rows) :attachment-words-seq cursor)
                                      message))
                                message)))
                          messages)]
      (if (seq @applied)
        (assoc tab :messages messages'
          :pending-attachment-words (into [] (remove #(contains? @applied (:turn-id %))) pending-attachment-words))
        tab))
    tab))

(defn- tab-snapshot
  "The tab's own keys of `db` over the empty tab state. A key present with a nil
   value is copied as nil, like `select-keys`."
  [db]
  (persistent! (reduce (fn [m k]
                         (if-let [e (find db k)]
                           (assoc! m k (val e))
                           m))
                       (transient empty-tab-template)
                       tab-state-keys)))

(defn- current-tab-id
  [db]
  (or (:active-tab-id db) (:id (some #(when (:active? %) %) (:tabs db))) (:id (first (:tabs db)))))

(defn- composer-draft
  [tab]
  (when (or (not (str/blank? (input/input->text (:input tab)))) (seq (:attachments tab)))
    (select-keys tab [:input :pastes :paste-counter :attachments :image-counter :queue-edit-position])))

(defn- forget-session-draft
  [db sid]
  (if (contains? (:session-drafts db) sid) (update db :session-drafts dissoc sid) db))

(defn- remember-session-draft
  [db tab & [session-id]]
  (if-let [sid (not-empty (some-> (or (get-in tab [:session :id]) session-id)
                                  str))]
    (if-let [draft (composer-draft tab)]
      (assoc-in db [:session-drafts sid] draft)
      (forget-session-draft db sid))
    db))

(defn- restore-session-draft
  [db]
  ;; Never overwrite words typed while a pending view was hydrating.
  (if (composer-draft db)
    db
    (merge db
           (get-in db
                   [:session-drafts
                    (some-> db
                            :session
                            :id
                            str)]))))

(defn session-drafts
  "Unsent composer work by session id, including sessions without an open tab.
   An open view answers for its own session; a closed one keeps its saved draft."
  [db]
  (let [active-id
        (current-tab-id db)

        active-sid
        (or (get-in db [:session :id])
            (:session-id (some #(when (= active-id (:id %)) %) (:tabs db))))

        views
        (cons [active-sid db]
              (keep (fn [entry]
                      (when (not= active-id (:id entry))
                        (let [view (get-in db [:tab-locals (:id entry)])]
                          [(or (get-in view [:session :id]) (:session-id entry)) view])))
                    (:tabs db)))

        sid
        (fn [[id _]]
          (not-empty (some-> id
                             str)))

        open-ids
        (keep sid views)

        open-drafts
        (keep #(when-let [draft (composer-draft (second %))] (when-let [id (sid %)]
                                                               [id draft]))
              views)]

    (into (apply dissoc (or (:session-drafts db) {}) open-ids) open-drafts)))

(defn session-draft-ids
  "Session ids holding unsent composer work, including sessions without an open tab."
  [db]
  (set (keys (session-drafts db))))

(defn- active-tab-entry
  [db]
  (let [active-id (current-tab-id db)]
    (some #(when (= (:id %) active-id) %) (:tabs db))))

(defn- active-workspace
  [db]
  (or (:workspace db)
      (some-> (active-tab-entry db)
              :workspace)
      (when-let [root (or (:workspace/root db)
                          (some-> (active-tab-entry db)
                                  :workspace/root))]
        {"root" root})))

(defn- sync-active-tab
  [db]
  (if-let [id (current-tab-id db)]
    (-> db
        (assoc-in [:tab-locals id] (tab-snapshot db))
        (remember-session-draft db (:session-id (active-tab-entry db))))
    db))

(defn tab-session-snapshot
  "Ordered open-tab sessions + the active one, for per-place persistence.
   Returns {:active <session-id-str|nil>
            :sessions [{:id <sid> :root <project-root, absent when unknown>} …]}
   in left-to-right tab order. Each entry carries the tab's PROJECT root
   (`vh/tab-group-root`) so a restore — or any future project-level UI — can
   group tabs without resuming every session first. The active tab's session
   lives at the db root; every other tab's lives in `:tab-locals`."
  [db]
  (let [entries
        (vh/project-tabs db)

        active-id
        (current-tab-id db)

        sid
        (fn [tab-id]
          (if (= tab-id active-id)
            (some-> db
                    :session
                    :id
                    str)
            (some-> (get-in db [:tab-locals tab-id :session :id])
                    str)))]

    {:active (sid active-id)
     :sessions (vec (keep (fn [entry]
                            (when-let [s (or (sid (:id entry))
                                             ;; PENDING pre-allocated tab: no locals-bound
                                             ;; session yet — the id rides on the entry.
                                             (some-> (:session-id entry)
                                                     str))]
                              (if-let [root (vh/tab-group-root entry)]
                                {:id s :root root}
                                {:id s})))
                          entries))}))

(defn- finalize-db
  [db]
  (cond-> db
    (map? db)
    (-> apply-pending-attachment-words sync-active-tab)))

(defn dispatch
  "Dispatch an event vector, e.g. (dispatch [:send-message \"hello\"]).
   Wakes the render thread when the event changes the ACTIVE view. An event
   bumps `:render-version` and notifies the painter unless it is in
   `no-render-bump-events`, AND either it is in `always-bump-events` or it
   actually mutated the active-view slice (see `active-view-slice`). A turn
   streaming into a background tab only rewrites `:tab-locals`, so it no longer
   wakes the painter — the header tab spinner still animates on the render
   loop's own wall-clock tick."
  [[id :as event-vec]]
  (if-let [{:keys [type] :as handler} (get @event-registry id)]
    (let [allow-bump? (not (no-render-bump-events id))
          force? (contains? always-bump-events id)
          bumped? (volatile! false)
          decide-bump (fn [old-db new-db]
                        (and allow-bump? (or force? (active-view-changed? old-db new-db))))]

      (case type
        :db
        (swap! app-db (fn [db]
                        (let [db' (finalize-db ((:fn handler) db event-vec))
                              eff? (decide-bump db db')]

                          (vreset! bumped? eff?)
                          (if eff? (bump-version db') db'))))

        :fx
        (let [effects (volatile! nil)]
          ;; An FX handler still performs a state transition. Use CAS just like
          ;; :db handlers: an async gateway ACK and UI keystrokes can dispatch on
          ;; different threads, and read+reset would let the ACK overwrite every
          ;; edit committed after its stale read. `swap!` retries the pure handler
          ;; against the latest db; only the winning attempt's effects run.
          (swap! app-db (fn [old-db]
                          (let [{:keys [db fx]} ((:fn handler) old-db event-vec)]
                            (vreset! effects fx)
                            (if db
                              (let [db' (finalize-db db)
                                    eff? (decide-bump old-db db')]

                                (vreset! bumped? eff?)
                                (if eff? (bump-version db') db'))
                              (do
                                ;; Pure-effect handler (no :db): preserve the prior
                                ;; contract and leave the atom's value untouched.
                                (vreset! bumped? allow-bump?)
                                old-db)))))
          (doseq [[fx-id & args] @effects]
            (when-let [fx-fn (get @fx-registry fx-id)]
              (apply fx-fn args)))))
      (when @bumped? (notify-render!)))
    (throw (ex-info (str "No handler registered for event: " id) {:event event-vec}))))

(def ^:private settings-notification-ttl-ms 1500)

(def ^:private cancel-self-heal-timeout-ms
  "Time before we retry a cancel with no gateway result."
  8000)

(def ^:private turn-liveness-grace-ms
  "How long a turn must have been in flight before the liveness watchdog is armed.
   Give the attach stream time to deliver the terminal frame. Keep the wait short
   if the frame does not arrive."
  10000)

(def ^:private turn-liveness-probe-interval-ms
  "Minimum gap between two reconnect resync probes for one tab."
  5000)

(def ^:private stream-silence-ms
  "How long a session stream must stay silent before the liveness watchdog asks the
   gateway, and the minimum gap between two such probes. It is one gateway SSE
   heartbeat (`sse/HEARTBEAT_MS`). While events arrive, the stream itself proves
   that the turn is live, so a probe would only repeat what the stream says."
  15000)

(def ^:private pending-assistant-content
  [{"id" "pending"
    "type" "notice"
    "code" "turn_pending"
    "message" "Sending request to provider..."}])

(def ^:private pending-bash-content
  "Pending-assistant placeholder for a `!`/`!&` Bash command. It runs a
   Bash command LOCALLY with no provider round-trip, so it must never claim
   \"Sending request to provider…\". The engine flips it to `Vis is running:
   <cmd>` the instant it emits the bash-phase chunk."
  [{"id" "pending" "type" "notice" "code" "turn_pending" "message" "Running Bash command..."}])

(def ^:private pending-slash-content
  "Pending-assistant placeholder for a registered slash command (`/cd …`,
   `/voice`, …). Slash dispatch runs LOCALLY with no provider round-trip, so the
   bubble must never claim \"Sending request to provider…\". The engine flips it to
   `Vis is running: /<name>` the instant it emits the slash-phase chunk."
  [{"id" "pending" "type" "notice" "code" "turn_pending" "message" "Running command..."}])

(defn- bash-bang-command?
  "True when TEXT is a `!`/`!&` Bash command carrying a NON-blank body —
   the same rule the engine's `parse-bang` applies. A bare `!`/`!&` is ordinary
   prose (a normal LLM turn), so it is NOT a command."
  [text]
  (boolean (when (string? text)
             (let [t (str/triml text)]
               (cond (str/starts-with? t "!&") (seq (str/trim (subs t 2)))
                     (str/starts-with? t "!") (seq (str/trim (subs t 1)))
                     :else false)))))

(defn- slash-command?
  "True when TEXT is a submission for a REGISTERED slash command — it runs
   locally with NO provider call, so its settled bubble must not carry a
   model/provider footer. Mirrors the engine's `slash-text?` guard (a leading
   `/word` token with NO interior `/`, so a pasted `/var/…/shot.png` path is NOT
   a slash) AND additionally requires the root token to resolve to a registered
   slash root — an unknown `/foo` falls through to a prompt-template expansion or
   a normal LLM turn, which legitimately keeps its footer."
  [text]
  (boolean (when (string? text)
             (let [t (str/triml text)]
               (when (re-find #"^/[^\s/]+(?:\s|$)" t)
                 (let [root (-> (subs t 1)
                                (str/split #"\s+")
                                first)
                       roots (into #{}
                                   (comp (filter #(empty? (:slash/parent %)))
                                         (keep #(some-> (:slash/name %)
                                                        name)))
                                   (vis/registered-slashes))]

                   (contains? roots root)))))))

(defn- pending-assistant-for
  "Pending-assistant slot for a submission. A Bash command (`!`/`!&`) or a
   registered slash command (`/cd …`) runs LOCALLY with no provider round-trip,
   so it gets a command-flavored placeholder and the `:slash?` command marker —
   which suppresses the model/provider footer, exactly like a resumed command turn
   (`:tag :user-bash` / `:user-slash`)."
  [text]
  (cond (bash-bang-command? text) (assoc (chat/assistant-message pending-bash-content)
                                    :pending? true
                                    :slash? true
                                    :command-phase-label "Running Bash command")
        (slash-command? text) (assoc (chat/assistant-message pending-slash-content)
                                :pending? true
                                :slash? true
                                :command-phase-label "Running command")
        :else (assoc (chat/assistant-message pending-assistant-content) :pending? true)))

(defn- pending-assistant-message? [m] (and (= :assistant (:role m)) (true? (:pending? m))))

(defn- pending-assistant-index
  "Locate the optimistic assistant slot for one submit generation. Identified
   completions never fall through to a sibling generation; legacy completions
   without a client id retain the oldest-pending fallback."
  [messages client-turn-id]
  (let [messages (vec (or messages []))]
    (if client-turn-id
      (first (keep-indexed (fn [idx m]
                             (when (and (pending-assistant-message? m)
                                        (= (str client-turn-id)
                                           (some-> (:client-turn-id m)
                                                   str)))
                               idx))
                           messages))
      (first (keep-indexed (fn [idx m]
                             (when (pending-assistant-message? m) idx))
                           messages)))))

(defn- completion-response
  "Build the canonical assistant bubble shared by live, delayed and terminal
   completion paths. `trace` belongs to the completed generation, never to a
   newer turn which may already be active in the same tab."
  [answer trace wall-ms
   {:keys [model provider llm-selected llm-actual llm-fallback? llm-routing-trace iteration-count
           duration-ms tokens tokens-per-second cost confidence session-turn-id turn-position
           timestamp status client-turn-id slash]}]
  (->
    (chat/assistant-message (vec (or answer [])) (or timestamp (java.util.Date.)))
    (cond->
      session-turn-id
      (assoc :session-turn-id session-turn-id)

      (pos-int? turn-position)
      (assoc :turn-position turn-position)

      (seq trace)
      (assoc :traces (chat/drop-answered-trace-prose trace answer))

      (or duration-ms wall-ms)
      (assoc :duration-ms (or duration-ms wall-ms))

      model
      (assoc :model model)

      provider
      (assoc :provider provider)

      llm-selected
      (assoc :llm-selected llm-selected)

      llm-actual
      (assoc :llm-actual llm-actual)

      (some? llm-fallback?)
      (assoc :llm-fallback? llm-fallback?)

      (seq llm-routing-trace)
      (assoc :llm-routing-trace llm-routing-trace)

      iteration-count
      (assoc :iteration-count iteration-count)

      tokens
      (assoc :tokens tokens)

      tokens-per-second
      (assoc :tokens-per-second tokens-per-second)

      cost
      (assoc :cost cost)

      confidence
      (assoc :confidence confidence)

      status
      (assoc :status status)

      client-turn-id
      (assoc :client-turn-id client-turn-id)

      slash
      (assoc :slash? true))))

(defn- replace-pending-assistant
  "Replace only the pending assistant slot owned by this completion. An
   identified completion with no matching placeholder is a duplicate/stale
   callback and leaves the transcript untouched."
  [messages response]
  (let [messages
        (vec (or messages []))

        client-turn-id
        (:client-turn-id response)

        response
        (dissoc response :pending?)

        idx
        (pending-assistant-index messages client-turn-id)

        carry-over
        (fn [old resp]
          (cond-> (merge resp (select-keys old [:turn-position :timestamp :session-turn-id]))
            (and (not (contains? resp :slash?)) (:slash? old))
            (assoc :slash? true)

            ;; Runs filed on the PLACEHOLDER while the turn was still writing. The
            ;; settled bubble replaces that map wholesale, so without this every
            ;; run watched during the turn disappears the instant the answer lands.
            (and (empty? (:runs resp)) (seq (:runs old)))
            (assoc :runs (vec (:runs old)))))]

    (cond idx (assoc messages idx (carry-over (get messages idx) response))
          client-turn-id messages
          (and (seq messages) (= :assistant (:role (peek messages))))
          (conj (pop messages) (carry-over (peek messages) response))
          :else (conj messages response))))

(def ^:private reasoning-live-tail-reveal-chars
  "Escape hatch for the live reasoning sentence-buffer. A boundary-less run
   this long past the last sentence break is revealed anyway, so a long
   thought with no punctuation still streams instead of hiding forever."
  200)

(def ^:private reasoning-sentence-boundary-chars
  "Chars that END a sentence/clause for the live reasoning buffer. We hold a
   trailing partial back until it reaches one of these, so streamed thinking
   paints WHOLE sentences instead of a 1-2 char leading stub."
  #{\. \! \? \; \newline \。 \！ \？})

(def ^:private reasoning-boundary-trailing-chars
  "Closing punctuation kept WITH a boundary char (so `.\"` / `?)` render whole)."
  #{\" \' \) \] \} \» \’ \”})

(defn- clip-reasoning-to-sentence
  "Truncate live-streaming reasoning `s` to just after its LAST sentence/clause
   boundary, holding any trailing partial sentence back until it completes —
   this is what turns the provider's `\"I\"` → 0.5s gap → full-sentence burst
   into a clean whole-sentence reveal. Growth is monotonic (source only grows,
   the boundary index only advances), so the bubble never shrinks. If the tail
   past the last boundary exceeds `max-chars`, reveal the whole string (escape
   hatch for a long boundary-less thought)."
  [s max-chars]
  (let [s
        (str s)

        n
        (count s)]

    (if (zero? n)
      s
      (let [boundary-idx
            (loop [i (dec n)]
              (cond (neg? i) -1
                    (contains? reasoning-sentence-boundary-chars (.charAt s i)) i
                    :else (recur (dec i))))

            end
            (if (neg? (long boundary-idx))
              0
              (loop [j (inc (long boundary-idx))]
                (if (and (< j n) (contains? reasoning-boundary-trailing-chars (.charAt s j)))
                  (recur (inc j))
                  j)))]

        (if (> (- n (long end)) (long max-chars))
          s ;; long boundary-less tail → reveal everything
          (subs s 0 end))))))

(defn- entry-streaming-reasoning?
  "True while a timeline entry is STILL accumulating live reasoning and nothing
   past it (answer prose, a form, the final) has arrived. Do not buffer a
   partial attach step: show the text that the gateway kept."
  [entry]
  (and (map? entry)
       (not (:is-partial entry))
       (some? (:thinking entry))
       (not (:done? entry))
       (nil? (:final entry))
       (empty? (:forms entry))
       (str/blank? (str (:assistant-prose entry)))
       (str/blank? (str (:content-stream entry)))))

(defn- clip-live-reasoning
  "Project a live progress `timeline` for painting: sentence-buffer the reasoning
   of any entry that's still actively streaming it (see
   `entry-streaming-reasoning?`). Non-map / completed entries pass through
   untouched, so restored/final traces always show the full thinking. Only a
   real timeline VECTOR (the tracker's `as-vec`) is projected; any other shape
   passes through verbatim."
  [timeline]
  (if-not (vector? timeline)
    timeline
    (mapv (fn [entry]
            (if (entry-streaming-reasoning? entry)
              (assoc entry
                :thinking (clip-reasoning-to-sentence (:thinking entry)
                                                      reasoning-live-tail-reveal-chars))
              entry))
          timeline)))

(defn- normalize-theme-name
  [v]
  (let [s (cond (keyword? v) (name v)
                (string? v) (str/trim v)
                :else nil)]
    (keyword (if (str/blank? s) shared-theme/auto-theme-id s))))

(defn- normalize-picture-path [v] (when (string? v) (not-empty (str/trim v))))

(defn- normalize-settings
  "Coerce app-local transcript and theme preferences. A blank Zen picture path is none."
  [settings]
  (-> settings
      (update :theme-name normalize-theme-name)
      (update :zen-left-image normalize-picture-path)
      (update :zen-right-image normalize-picture-path)))

(defn- migrated-toggle-projection
  "Read runtime values used by the local settings projection."
  []
  {:reasoning-level (vis/toggle-value "reasoning_level")
   :verbosity (vis/toggle-value "verbosity")})

(def default-settings
  "Per-user terminal preferences stored by the standalone app."
  {:theme-name (keyword shared-theme/auto-theme-id)
   :show-code true
   :summarize-steps true
   :zen-mode false
   :zen-left-image nil
   :zen-right-image nil})

(defn- load-persisted-settings
  []
  (let [raw (try (vis/load-config-raw) (catch Throwable _ nil))]
    (normalize-settings (merge default-settings
                               (when (map? raw)
                                 {:theme-name (get raw "theme_name")
                                  :show-code (get raw "show_code" true)
                                  :summarize-steps (get raw "summarize_steps" true)
                                  :zen-mode (boolean (get raw "zen_mode" false))
                                  :zen-left-image (get raw "zen_left_image")
                                  :zen-right-image (get raw "zen_right_image")})))))

(defn- persist-settings!
  [settings]
  (let [{:keys [theme-name show-code summarize-steps zen-mode zen-left-image
                zen-right-image]}
        (normalize-settings settings)

        picture
        (fn [config k path]
          (if path (assoc config k path) (dissoc config k)))]

    (try (vis/update-machine-config! #(-> %
                                          (assoc "theme_name" (name theme-name)
                                                 "show_code" show-code
                                                 "summarize_steps" (boolean summarize-steps)
                                                 "zen_mode" (boolean zen-mode))
                                          (picture "zen_left_image" zen-left-image)
                                          (picture "zen_right_image" zen-right-image)))
         (catch Throwable _
           (vis/notify!
             "Terminal preferences could not be saved; changes apply only to this session."
             :level
             :warn)))))

(def terminal-background-polled?
  "True when the TUI asks the terminal for its default background again and again: a
   terminal that answers OSC 11 and sends no color scheme reports (mode 2031).
   `screen/follow-system-color-scheme!` and its poll are the only writers."
  (atom false))

(defn sync-terminal-background!
  "Give the padding of the emulator the background of the applied theme (OSC 11), and
   the cursor its text color (OSC 12).
   With the `auto` theme, give the default background back instead in tmux and on a
   terminal that the TUI asks for its background again. The color scheme comes from
   that background there, so an override hides each later change of the system."
  [theme-name]
  (try (if (and (tui-theme/follows-system? theme-name)
                (or (seq (System/getenv "TMUX")) @terminal-background-polled?))
         (do (input/reset-default-bg! @vis/tty-out) (input/reset-cursor-color! @vis/tty-out))
         (let [^com.googlecode.lanterna.TextColor$RGB c
               tui-theme/terminal-bg

               ^com.googlecode.lanterna.TextColor$RGB fg
               tui-theme/text-fg]

           (input/set-default-bg! @vis/tty-out (.getRed c) (.getGreen c) (.getBlue c))
           (input/set-cursor-color! @vis/tty-out (.getRed fg) (.getGreen fg) (.getBlue fg))))
       (catch Throwable _ nil)))

(defn- paint-theme!
  "Apply the theme of the preference `theme-name` to the next paints."
  [theme-name]
  (render/invalidate-cache!)
  (tui-theme/apply-theme! theme-name)
  ;; Refresh the emulator's padding as well as the painted cells.
  (sync-terminal-background! theme-name))

(reg-fx :apply-settings
        (fn [settings]
          (paint-theme! (:theme-name settings))
          (persist-settings! settings)))

(reg-fx :apply-system-color-scheme
        (fn [[scheme theme-name]]
          (tui-theme/set-system-color-scheme! scheme)
          ;; An explicit theme does not follow the system.
          (when (tui-theme/follows-system? theme-name) (paint-theme! theme-name))))

(defn- model-entry
  [provider model]
  (when-let [model-name (and model (vis/model-name model))]
    (when (:id provider) {:provider-id (:id provider) :model model-name})))

(defn- entries-from-providers
  "Model-cycle entries derived from a provider fleet vec, priority order.
   Shared by the LIVE `model-cycle-entries` (the C-x m handler) and the
   CACHED footer variant so the two always derive identically."
  [providers]
  (->> providers
       (mapcat (fn [provider]
                 (keep #(model-entry provider %) (:models provider))))
       vec))

(defn- model-cycle-entries-cached
  "Model choices from the renderer's nonblocking fleet snapshot.
   Keyboard actions must not wait for provider HTTP either."
  []
  (entries-from-providers (try (vis/configured-providers-cached) (catch Throwable _ nil))))

(defn- entry-index
  "Index (0-based) of the model-cycle ENTRY matching `provider`+`model`
   (both strings), or nil when nothing matches. Shared by the `:cycle-model`
   handler and the footer button so the two agree on the numbering."
  [entries provider model]
  (some (fn [[i e]]
          (when (and (= (:model e) model) (= (name (:provider-id e)) provider)) i))
        (map-indexed vector entries)))

(defn model-cycle-position
  "Live `[position total]` (1-based) of `provider`/`model` within the model
   cycle, or nil when the current model isn't one of the cycle entries. The
   footer button renders this as the `n/N` inside its `(cycle …)` hint. Runs
   on the render thread EVERY footer frame, so it derives from the cached
   fleet snapshot (`model-cycle-entries-cached`) — the entries are the same
   ones the C-x m handler steps through, so the count the button shows is
   exactly the count the cycle walks (issue #29)."
  [provider model]
  (let [entries (model-cycle-entries-cached)]
    (when-let [idx (entry-index entries provider model)]
      [(inc (long idx)) (count entries)])))

(defn- current-model-info
  []
  (when-let [router (try (vis/get-router) (catch Throwable _ nil))]
    (try (vis/resolve-effective-model router) (catch Throwable _ nil))))

(defn- session-model-pref
  [db]
  (or (:session-model-pref db)
      (when-let [sid (get-in db [:session :id])]
        (try (vis/gateway-session-model-cached sid) (catch Throwable _ nil)))))

(defn- session-model-info
  "Resolved model map for the model THIS SESSION routes to.

   `current-model-info` answers about the router's GLOBAL root model, which is
   a different model as soon as the session picked one (Ctrl+T, the web picker,
   another client). Every capability question — may this model take a reasoning
   depth, does its wire accept a verbosity — has to be asked of the model that
   will actually receive the turn, or the footer offers a knob the request drops
   and hides one the request would have honoured."
  [db]
  (when-let [router (try (vis/get-router) (catch Throwable _ nil))]
    (let [pref (session-model-pref db)]
      (try (if (or (:provider pref) (:model pref))
             (vis/resolve-model-info router (:provider pref) (:model pref))
             (vis/resolve-session-default-model router (get-in db [:session :id])))
           (catch Throwable _ nil)))))

(def ^:private ^:const max-tabs 8)

(def untitled-session-label
  "Default workspace label for a session without a title yet.

   Aliases the channel-agnostic value in `internal/channel/header` so the TUI
   and other channels all show the same placeholder. Kept exported
   here for callers (and tests) that already reach in via the state
   namespace."
  vh/untitled-session-label)

(def ^:private starting-session-label
  "Placeholder tab label shown while an optimistically-opened new session's
   environment is still building on a background worker (see
   `:open-building-tab`)."
  "Starting…")

(defn- command-submission?
  "True when `text` has the engine's command token shape: one leading slash,
   no slash inside the root token. Absolute paths remain ordinary prompts.

   Commands stay OUT of the ↑ recall ring. `/reload` used to land on top of it,
   so the next ArrowUp refilled the composer with the command instead of the
   prompt the user was reaching for — and that refill re-opened the slash
   overlay, which OWNS ArrowUp, leaving the rest of the ring unreachable."
  [text]
  (boolean (re-find #"^/[^\s/]+(?:\s|$)" (str/triml (str text)))))

(def ^:private ^:const input-history-limit 20)

(defn- bounded-input-history [texts] (vec (take-last input-history-limit texts)))

(defn- input-history-session-id
  [tab]
  (some-> tab
          :session
          :id
          str))

(defn- input-history-enabled?
  [tab]
  (let [{:keys [archived-at group-id group-archived-at]} (:session tab)]
    (not (or archived-at
             group-archived-at
             (and group-id
                  (some #(and (= (str group-id) (str (get % "id"))) (get % "archived_at"))
                        (mapcat val (get-in tab [:project-sidebar :groups]))))))))

(defn- clear-input-history
  [tab]
  (assoc tab
    :input-history []
    :input-history-session-id (input-history-session-id tab)
    :input-history-index nil
    :input-history-draft nil))

(defn- scoped-input-history
  "Discard a recall ring and its navigation draft unless they belong to this session."
  [tab]
  (if (and (= (input-history-session-id tab) (:input-history-session-id tab))
           (input-history-enabled? tab))
    tab
    (clear-input-history tab)))

(defn- saveable-command?
  "True when `text` runs a slash command whose definition declares it saveable.
   The session catalog holds the full slash texts, such as `/goal`."
  [db text]
  (let [t (str/triml (str text))]
    (boolean (some (fn [slash]
                     (and (str/starts-with? t slash)
                          (or (= (count t) (count slash))
                              (Character/isWhitespace (.charAt ^String t (count slash))))))
                   (get-in db [:slash-catalogs (input-history-session-id db) :saveable])))))

(defn- remembered-text?
  "True when `text` belongs in the recall ring: a prompt or a saveable command (#360)."
  [db text]
  (or (not (command-submission? text)) (saveable-command? db text)))

(defn- remember-input
  "Append a prompt to this session's recall ring, retaining its newest 20 entries.
   Commands that are not saveable and immediate repeats of the newest entry are not
   remembered.
   Archived sessions have no recall ring."
  [tab text]
  (let [tab (scoped-input-history tab)]
    (cond-> tab
      (and (input-history-enabled? tab) (remembered-text? tab text))
      (update :input-history
              (fn [xs]
                (let [xs (vec (or xs []))]
                  (bounded-input-history (if (= text (last xs)) xs (conj xs text)))))))))

(defn- history-user-texts
  "The newest 20 user prompts in a persisted transcript, without unsaveable commands."
  [db history]
  (->> (or history [])
       (keep (fn [message]
               (let [text (:text message)]
                 (when (and (= :user (:role message))
                            (not= :council (:request-kind message))
                            (remembered-text? db text))
                   text))))
       bounded-input-history))

(defn- hydrate-input-history
  [tab history]
  (assoc (clear-input-history tab)
    :input-history (if (input-history-enabled? tab) (history-user-texts tab history) [])))

(defn- prepend-input-history
  [tab history]
  (let [tab (scoped-input-history tab)]
    (if-not (input-history-enabled? tab)
      tab
      (let [current (vec (:input-history tab))
            combined (bounded-input-history (into (history-user-texts tab history) current))
            added (- (count combined) (count current))]

        (cond-> (assoc tab :input-history combined)
          (some? (:input-history-index tab))
          (update :input-history-index #(+ (long %) (long added))))))))

(defn- tab-number
  [entry]
  (when-let [[_ n] (some->> entry
                            :id
                            name
                            (re-matches #"tab-(\d+)"))]
    (Long/parseLong n)))

(defn- next-tab-number [entries] (inc (long (reduce max 0 (keep tab-number entries)))))

(defn- insert-tab-grouped
  "Insert a freshly minted tab entry ADJACENT to its project group: right
   after the LAST existing tab sharing its `vh/tab-group-root`. No root, or
   no open tab of that project yet → append at the end (a new group starts
   on the right). Keeping same-project tabs contiguous in `:tabs` is what
   makes the header strip, the numeric jumps (C-x N) and the cycle order all
   read as project groups — no render-time reordering anywhere."
  [entries entry]
  (let [entries
        (vec entries)

        root
        (vh/tab-group-root entry)

        last-idx
        (when root
          (->> entries
               (keep-indexed #(when (= root (vh/tab-group-root %2)) %1))
               last))]

    (if last-idx
      (vec (concat (subvec entries 0 (inc (long last-idx)))
                   [entry]
                   (subvec entries (inc (long last-idx)))))
      (conj entries entry))))

(defn- base-tab-entry
  [db]
  {:id (or (:active-tab-id db) :main)
   :project-id (:active-project-id db)
   :label (let [title (:title db)]
            (if (and (string? title) (not (str/blank? title))) title untitled-session-label))})

(defn- tabs-or-base
  [db]
  (let [entries (vec (:tabs db))]
    (if (seq entries) entries [(base-tab-entry db)])))

(defn- label-from-title
  [title fallback]
  (if (and (string? title) (not (str/blank? title))) title (or fallback untitled-session-label)))

(defn- ensure-tabs
  [db]
  (let [entries
        (tabs-or-base db)

        active-id
        (or (current-tab-id (assoc db :tabs entries)) (:id (first entries)))]

    (assoc db
      :tabs (mapv (fn [entry]
                    (cond-> (dissoc entry :active?)
                      (= (:id entry) active-id)
                      (assoc :active? true)))
                  entries)
      :active-tab-id active-id)))

(defn- restore-tab
  "Pull the per-tab locals for `workspace-id` back into the active db.

   The tab's cached `:layout` is NOT carried over. It describes the last frame
   that tab painted, which a background turn has since outgrown, and every reader
   of `:layout` (the scroll ease above all) would take it for the current
   geometry.

   Where the reader LEFT this tab is THEIRS: a tab parked above the live bottom
   (`:at`) reopens at that very row, so stepping to another workspace and back is
   not a one-way trip to the tail. Only the in-flight ease (`:pos`) is dropped, so
   the first frame PAINTS that row instead of animating toward it. A tab that was
   FOLLOWING still enters at the live tail, including for a live turn that grew
   while hidden. The tab's stale published `:layout` is dropped either way."
  [db workspace-id]
  (let [entry
        (some #(when (= (:id %) workspace-id) %) (:tabs db))

        ;; Defaults FIRST: `restore-tab` only merges, so any per-tab key absent from
        ;; the stored snapshot would otherwise keep the value the tab we are LEAVING
        ;; left at the root (a live turn id, a cancel stamp, a paused queue) and hand
        ;; it to the incoming tab. Filling from `empty-tab-state` makes the restore
        ;; total for every key in `tab-state-keys`, even for a partially seeded tab.
        locals
        (merge (empty-tab-state) (get-in db [:tab-locals workspace-id]))

        db'
        (-> (merge db locals)
            ;; A FOLLOWING tab enters at the live tail; a PARKED tab keeps the row
            ;; its reader left it on, with any in-flight ease dropped so the frame is
            ;; painted there rather than animated toward it.
            (update :scroll scroll/resettle)
            ;; And the incoming tab's published `:layout` goes with it. That map is
            ;; the geometry of the LAST frame this tab painted, and a tab that was
            ;; streaming in the background has grown taller since — while the render
            ;; loop's `:ease-scroll` fires on every tick a turn is loading, off
            ;; whatever `:layout` it finds. Kept, it pins FOLLOW's `:pos` to that old,
            ;; shorter bottom, and the next frame's real layout then ANIMATES the
            ;; whole transcript down to the true bottom — the same self-scroll a
            ;; resize used to cause. With no layout there is nothing to ease from:
            ;; the first frame lays the tail out flush and publishes the truth.
            (dissoc :layout))]

    ;; The tab ENTRY carries the workspace root reliably (set at creation). A
    ;; stale/empty tab-locals snapshot — taken before `:set-workspace` landed —
    ;; can null the denormalized top-level `:workspace/root`; backfill it from
    ;; the entry so every reader (footer, F2 context panel, `/cd` picker,
    ;; the git footer) keeps the ACTIVE session's root and never the vis process cwd.
    (-> (cond-> db'
          (and (nil? (:workspace/root db')) (:workspace/root entry))
          (assoc :workspace/root (:workspace/root entry))

          (and (nil? (:workspace db')) (:workspace entry))
          (assoc :workspace (:workspace entry)))
        sync-voice-conversation-status)))

(defn- activate-tab
  [db workspace-id]
  (-> (cond-> db
        (:active-project-id db)
        (assoc-in [:project-active-tabs (:active-project-id db)] (current-tab-id db))

        ;; A live view shows its picture only after a click. The tab that the reader
        ;; leaves closes its viewer, so a return shows the step digest again.
        (not= workspace-id (current-tab-id db))
        (dissoc :live-viewer-id :live-viewer-search))
      sync-active-tab
      (assoc :active-tab-id workspace-id
             :active-project-id (or (:project-id (some #(when (= workspace-id (:id %)) %)
                                                       (:tabs db)))
                                    (:active-project-id db)))
      (update :tabs
              (fn [entries]
                (mapv (fn [entry]
                        (cond-> (dissoc entry :active?)
                          (= (:id entry) workspace-id)
                          (-> (assoc :active? true)
                              (dissoc :unread?))))
                      entries)))
      (restore-tab workspace-id)))

(defn- update-tab
  "Apply `f` to the db as seen by tab `workspace-id`, wherever that tab lives.

   The ACTIVE tab is the db root, so `f` runs on it directly. A BACKGROUND tab
   is a `[:tab-locals id]` snapshot, and `f` needs a whole db to work on: the
   globals (`:tabs`, `:settings`, `:config`, …) come from the root, the per-tab
   half MUST come from that tab alone.

   `empty-tab-state` is therefore the base of the per-tab half, exactly as in
   `restore-tab`. Without it, a snapshot that is only PARTIALLY seeded — a
   pre-allocated project tab that has never been focused and only ever got a
   `:title` written into its locals — leaves every missing per-tab key to be
   filled by `merge db`, i.e. by the tab you are LOOKING AT. A `turn.queued`
   broadcast for that tab then parked the ACTIVE tab's `:session`, `:messages`,
   `:pending-sends` and live `:gateway-turn-id` into it, so the queue row showed
   up under the wrong session (and could be swallowed outright by
   `live-turn-mirror?` matching the borrowed live turn id)."
  [db workspace-id f]
  (let [workspace-id (or workspace-id (current-tab-id db))]
    (if (and workspace-id (not= workspace-id (current-tab-id db)))
      (update-in db
                 [:tab-locals workspace-id]
                 (fn [snapshot]
                   (tab-snapshot (apply-pending-attachment-words (f (merge db (empty-tab-state) snapshot))))))
      (f db))))

(defn- tab-session-id
  [db workspace-id]
  (or (some-> (get-in db [:tab-locals workspace-id :session :id])
              str)
      ;; A PENDING pre-allocated tab has no locals-bound session until its lazy
      ;; hydration lands — its identity rides on the tab ENTRY's `:session-id`.
      (some #(when (= (:id %) workspace-id)
               (some-> (:session-id %)
                       str))
            (:tabs db))))

(defn- activate-tab-fx
  "Focus `workspace-id` and report that its session has been read.

   Focusing a tab is what clears its local unread dot, so it is also the moment
   the session stops being new EVERYWHERE: the gateway owns that truth, and the
   companion badge and every later session list read the mark back from it."
  [db workspace-id]
  (let [db'
        (activate-tab db workspace-id)

        sid
        (tab-session-id db' workspace-id)]

    (cond-> {:db db'}
      sid
      (assoc :fx [[:mark-session-read sid]]))))

(defn- reasoning-effort-configurable?
  "True when the session's model takes a caller-chosen reasoning depth.

   svar owns the answer (`:reasoning-effort?`, stamped from the wire); an
   unresolvable router fails OPEN so a transient lookup failure never hides a
   control the user needs."
  [db]
  (let [info (session-model-info db)]
    (or (nil? info) (vis/reasoning-effort-configurable? info))))

(defn- verbosity-configurable?
  "True when the session's model's WIRE accepts `text.verbosity`.

   Also svar's answer (`:verbosity-style`), so OpenAI Codex and GitHub
   Copilot's GPT tier both get it and neither is named here. Fails CLOSED:
   with no resolved model, offering a knob almost every wire rejects would
   promise something the turn cannot deliver."
  [db]
  (boolean (some-> (session-model-info db)
                   vis/verbosity-configurable?)))

(defn thinking-summary-configurable?
  "True when the session's model can show or omit its thinking summary.

   Also svar's answer (`:thinking-display-style`): only adaptive Claude thinking
   on the Anthropic wire has the field, Copilot's Claude tier included. Z.ai GLM
   has none. Fails CLOSED, like verbosity."
  [db]
  (boolean (some-> (session-model-info db)
                   vis/thinking-display-configurable?)))

(defn codex-session?
  "True only when this session's resolved route uses the Codex OAuth provider."
  [db]
  (= :openai-codex
     (some-> (session-model-info db)
             :provider
             keyword)))

(defn init!
  "Initialize app-db from app-local preferences and the gateway toggle projection."
  []
  (let [local-settings
        (load-persisted-settings)

        settings
        (merge (migrated-toggle-projection) local-settings)]

    (tui-theme/apply-theme! (:theme-name settings))
    (reset! app-db
      {:config nil
       :session nil
       :title nil
       :messages []
       :scroll scroll/follow
       :input (input/empty-input)
       :input-history []
       :input-history-session-id nil
       :input-history-index nil
       :input-history-draft nil
       :slash-command-index 0
       :slash-command-hidden? false
       :submitted-input nil
       ;; Paste registry. Each multi-line / large
       ;; clipboard payload lands here keyed by an auto-
       ;; incrementing id; the input buffer carries a
       ;; placeholder token `[Pasted #N: ...]` instead of the
       ;; raw text. Send-time substitution uses this map
       ;; to materialise the full content before the
       ;; message reaches the agent. Cleared on send.
       :pastes {}
       :paste-counter 0
       :image-counter 0
       :attachments []
       :attachment-feedback []
       :attachment-focus? false
       :attachment-index 0
       ;; Global because every tab talks to the same gateway contract.
       :attachment-capabilities nil
       :loading? false
       :cancel-token nil
       :cancelling? false
       :progress nil
       :settings settings
       :provider-limits nil
       :channel-status {}
       :detail-expansions {}
       :tabs []
       :active-tab-id nil
       :tab-locals {}
       :session-drafts {}
       :dialog-open? false
       ;; Render thread coordination - see render-monitor docstring.
       :render-version 0
       :shutdown? false
       ;; Populated by the render thread after each frame so the
       ;; input thread's scroll handlers know how big the
       ;; messages area is right now. nil before the first paint.
       :layout nil})))

;;; ── Pure event handlers ────────────────────────────────────────────────────
(reg-event-db :set-config
              (fn [db [_ config]]
                (vis/reload-config!)
                ;; Rebuild ONLY when a router already exists — i.e. a real
                ;; mid-session config change that must reseat cached envs
                ;; (`rebuild-router!` swaps the global singleton; cached envs keep
                ;; their snapshot, so the next turn would otherwise run against
                ;; the previous model). On the INITIAL load the router is nil:
                ;; DON'T build it here — `get-router` builds it lazily on the
                ;; first turn, so OAuth token fetches (Copilot/Codex) never run
                ;; at TUI boot and a failing provider can't stall/kill startup.
                (when (and (seq (:providers config)) (vis/router-initialized?))
                  (let [r (vis/rebuild-router! config)]
                    (vis/refresh-cached-routers! r)))
                (assoc db :config config)))

(reg-event-db :set-dialog-open
              (fn [db [_ open?]]
                (assoc db :dialog-open? (boolean open?))))

(reg-event-fx :set-system-color-scheme
              ;; The terminal or the operating system reported `:light` or `:dark`.
              (fn [db [_ scheme]]
                {:db db
                 :fx [[:apply-system-color-scheme [scheme (get-in db [:settings :theme-name])]]]}))

(reg-event-fx :update-settings
              (fn [db [_ new-settings]]
                (let [local-settings (normalize-settings
                                       (merge default-settings
                                              (select-keys (:settings db) (keys default-settings))
                                              (select-keys new-settings (keys default-settings))))]
                  ;; Persist after committing: a save warning dispatches a render
                  ;; event, which would otherwise retry this update inside swap!.
                  {:db (assoc db :settings (merge (migrated-toggle-projection) local-settings))
                   :fx [[:apply-settings local-settings]]})))

(def ^:private render-neutral-toggle-ids
  "Toggle ids whose value NEVER changes a painted glyph.

   These are provider request knobs (what the next turn asks the model for),
   not view options, so busting the render caches for them is pure damage:
   `virtual/invalidate-heights!` drops every sticky height, the whole
   transcript falls back to estimates and the view visibly jumps while the
   background re-warm lands. Picking reasoning effort with Ctrl+X r must not
   repaint history. Codex speed is deliberately NOT listed: its footer chip must
   repaint immediately even though it still skips transcript-cache invalidation."
  #{"reasoning_level" "simplified_thinking_modes" "reasoning_effort" "verbosity"
    "thinking_summary"})

(reg-event-db :resync-toggle-settings
              ;; Triggered by the toggles-registry listener whenever a flip
              ;; happens (settings dialog row, programmatic vis/toggle-set-value!,
              ;; provider-side cycle event). Rebuilds the cached `:settings`
              ;; projection so the next paint sees the new runtime values.
              ;;
              ;; The optional toggle id says WHICH toggle flipped; see
              ;; `render-neutral-toggle-ids`. Omitted id = unknown flip = bust
              ;; everything, the old conservative behaviour.
              (fn [db [_ toggle-id]]
                (let [render-neutral? (contains? render-neutral-toggle-ids
                                                 (some-> toggle-id
                                                         name))]
                  ;; Registry-driven paint changes invalidate both formatted rows and
                  ;; virtual heights unless the toggle is render-neutral.
                  (when-not (or render-neutral?
                                (= "codex_fast_mode"
                                   (some-> toggle-id
                                           name)))
                    (render/invalidate-cache!)
                    (virtual/invalidate-heights!))
                  (let [settings (merge (migrated-toggle-projection)
                                        (select-keys (:settings db) (keys default-settings)))]
                    ;; The invalidate above dropped EVERY sticky height - the whole
                    ;; transcript is back on estimates. Re-warm in the background
                    ;; (same worker the startup path uses) so total-h re-settles
                    ;; while the user is still idle; without this the corrections
                    ;; land mid-scroll and jump the scrollbar thumb. Width comes
                    ;; from the last published layout; a nil layout (no frame yet)
                    ;; skips - the startup warm is still in flight then anyway.
                    (when-let [cols (and (not (or render-neutral?
                                                  (= "codex_fast_mode"
                                                     (some-> toggle-id
                                                             name))))
                                         (:cols (:layout db)))]
                      (virtual/rewarm! (:messages db)
                                       (max 1 (- (long cols) (long render/MESSAGE_SIDE_PAD)))
                                       settings
                                       {:session-id (get-in db [:session :id])
                                        :detail-expansions (:detail-expansions db)
                                        :on-warm #(dispatch [:bump-render-version])}))
                    (assoc db :settings settings)))))

(def ^:private session-setting-keys
  "App-db keys of the session setting rows that the TUI reads, by row id."
  {"reasoning_level" :reasoning-level
   "simplified_thinking_modes" :simplified-thinking-modes
   "reasoning_effort" :reasoning-effort
   "verbosity" :verbosity
   "codex_fast_mode" :codex-fast-mode
   "thinking_summary" :thinking-summary})

(def ^:private session-setting-choice-keys
  "App-db keys of the choices and the label that the reasoning picker shows, by row id."
  {"reasoning_level" [:reasoning-level-choices :reasoning-level-label]
   "reasoning_effort" [:reasoning-effort-choices :reasoning-effort-label]})

(reg-event-db :session-settings-loaded
              (fn [db [_ sid rows]]
                (assoc-in db
                  [:session-settings (str sid)]
                  (into {}
                        (mapcat
                          (fn [row]
                            (let [id
                                  (get row "id")

                                  k
                                  (session-setting-keys id)

                                  [choices-k label-k]
                                  (session-setting-choice-keys id)]

                              (cond-> []
                                k
                                (conj [k
                                        (if (= "boolean" (get row "type"))
                                          (let [enabled (get row "enabled")]
                                            (if (= id "codex_fast_mode")
                                              (if enabled :fast :normal)
                                              enabled))
                                          (some-> (get row "value")
                                                  keyword))])

                                (and choices-k (seq (get row "choices")))
                                (conj [choices-k (mapv str (get row "choices"))])

                                (and label-k (get row "label"))
                                (conj [label-k (get row "label")])))))
                        rows))))

(reg-event-fx :refresh-session-settings
              (fn [db [_ sid]]
                {:db db :fx [[:refresh-session-settings sid]]}))

(defn- session-settings
  "Settings that the next turn of the session reads: its rows over the global ones."
  [db]
  (merge (:settings db) (get-in db [:session-settings (str (get-in db [:session :id]))])))

(defn reasoning-picker
  "The reasoning picker for the session's model, or nil when that model takes no
   caller-chosen depth: `{:id setting-id :title label :items [...] :selected index}`.
   Each item is `{:label choice :value choice}`, and the current choice has a hint."
  [db]
  (when (reasoning-effort-configurable? db)
    (let [{:keys [id label choices current]} (vis/reasoning-choices (session-model-info db)
                                                                    (session-settings db))]
      (when (seq choices)
        {:id id
         :title label
         :items (mapv (fn [choice]
                        (cond-> {:label choice :value choice}
                          (= choice current)
                          (assoc :hint "current")))
                      choices)
         :selected (max 0 (.indexOf ^java.util.List choices current))}))))

(reg-event-fx :set-reasoning-choice
              (fn [db [_ id value]]
                ;; Write the setting as an effect, never inside `swap!`; its synchronous
                ;; listener dispatches again and would make CAS retries repeat the action.
                {:db db :fx [[:set-setting-value (get-in db [:session :id]) id value]]}))

(reg-event-fx :cycle-reasoning-level
              (fn [db _]
                ;; Simplified modes have three levels, so one key press steps to the next.
                ;; Effect, not an in-swap mutation - see :set-reasoning-choice.
                {:db db :fx [[:cycle-toggle (get-in db [:session :id]) "reasoning_level"]]}))

(reg-event-fx :cycle-verbosity
              (fn [db _]
                (if-not (verbosity-configurable? db)
                  {:db db}
                  ;; Effect, not an in-swap mutation - see :set-reasoning-choice.
                  {:db db :fx [[:cycle-toggle (get-in db [:session :id]) "verbosity"]]})))

(reg-event-fx :cycle-codex-speed
              (fn [db _]
                (if-not (codex-session? db)
                  {:db db}
                  {:db db :fx [[:cycle-toggle (get-in db [:session :id]) "codex_fast_mode"]]})))

(reg-event-fx :toggle-thinking-summary
              (fn [db _]
                (if-not (thinking-summary-configurable? db)
                  {:db db}
                  ;; Effect, not an in-swap mutation - see :set-reasoning-choice.
                  {:db db :fx [[:toggle-boolean (get-in db [:session :id]) "thinking_summary"]]})))

(reg-event-fx :cycle-model
              ;; Ctrl+T cycles the ACTIVE SESSION's model preference — the SAME unified,
              ;; persisted per-session choice the web picker sets and the engine routes
              ;; (was: reorder the GLOBAL config, which changed the default for every
              ;; session and wasn't per-session). The footer reads the same pref, so the
              ;; display follows. `db` reflects the current tab, so `(:session db)` is the
              ;; active session.
              (fn [db _]
                (let [sid
                      (get-in db [:session :id])

                      entries
                      (model-cycle-entries-cached)]

                  (cond (or (nil? sid) (empty? entries)) {:db db}
                        :else
                        ;; `current` is the explicit per-session preference when present;
                        ;; otherwise fall back to the default already displayed in the footer: the
                        ;; session's own default (a project `.vis/config.yml` overlay can set it), then
                        ;; the router default. A fresh session has no stored pref, and the footer shows
                        ;; that default; Ctrl+T must advance PAST that default, not "set" the same first
                        ;; entry and appear to do nothing.
                        (let [effective
                              (current-model-info)

                              current
                              (or (session-model-pref db)
                                  (vis/gateway-session-default-model-cached sid)
                                  (when effective
                                    {:provider (some-> (:provider effective)
                                                       name)
                                     :model (:name effective)}))

                              idx
                              (or (entry-index entries (:provider current) (:model current)) -1)

                              next-e
                              (nth entries (mod (inc (long idx)) (count entries)))

                              pid
                              (name (:provider-id next-e))

                              pref
                              {:provider pid :model (:model next-e)}]

                          {:db (assoc db :session-model-pref pref)
                           :fx [[:set-session-model sid pid (:model next-e)]]})))))

(reg-event-fx :set-model
              ;; Per-session model PICKER (C-x o / palette "Choose Model…"):
              ;; sets the ACTIVE SESSION's model to an EXPLICIT provider+model,
              ;; or — with both nil (the "* router default" row) — CLEARS the
              ;; per-session override. Writes the SAME persisted per-session
              ;; pref the cycle (C-x m) and the web footer picker set, so the
              ;; footer display follows. `db` reflects the current tab.
              (fn [db [_ provider model]]
                (let [sid (get-in db [:session :id])]
                  (cond (nil? sid) {:db db}
                        (and provider model)
                        {:db (assoc db :session-model-pref {:provider provider :model model})
                         :fx [[:set-session-model sid provider model]]}
                        :else {:db (dissoc db :session-model-pref)
                               :fx [[:set-session-model sid nil nil]]}))))

(reg-event-db :clear-session-model-pref
              ;; A failed asynchronous PATCH only rolls back its own choice, even if the
              ;; user has already chosen another model or switched to another tab.
              (fn [db [_ sid pref]]
                (let [rollback (fn [tab]
                                 (if (and (= (str sid) (str (get-in tab [:session :id])))
                                          (= pref (:session-model-pref tab)))
                                   (dissoc tab :session-model-pref)
                                   tab))]
                  (cond-> (rollback db)
                    (:tab-locals db)
                    (update :tab-locals #(update-vals % rollback))))))

(reg-event-db :sync-session-model
              ;; The session's model preference changed SOMEWHERE ELSE — the companion app,
              ;; another TUI process/tab, an embedded caller — and the gateway broadcast it
              ;; as `session.model_updated`. Project it onto the OWNING tab so the footer
              ;; chip follows live instead of showing this process's last local pick until a
              ;; reopen. Same one-source-of-truth the picker writes; nil provider/model means
              ;; the override was cleared, so fall back to the router default.
              (fn [db [_ workspace-id {:keys [provider model]}]]
                (update-tab db
                            workspace-id
                            (fn [w]
                              (if (and (not-empty (str provider)) (not-empty (str model)))
                                (assoc w
                                  :session-model-pref {:provider (str provider) :model (str model)})
                                (dissoc w :session-model-pref))))))

(reg-event-db :sync-agent-name
              (fn [db [_ tab-id {:keys [agent-name]}]]
                (if (and (string? agent-name) (not (str/blank? agent-name)))
                  (update-tab db tab-id #(assoc-in % [:workspace "agent_name"] agent-name))
                  db)))

(defn- sync-session-goal
  [db tab-id {:keys [session-id goal]}]
  (update-tab db
              tab-id
              (fn [tab]
                (if (and (:session tab)
                         (or (nil? session-id)
                             (= (str session-id) (str (get-in tab [:session :id])))))
                  (update-in tab [:session :goal] gateway-contract/newer-session-goal goal)
                  tab))))

(reg-event-db :sync-session-goal
              (fn [db [_ tab-id chunk]]
                (sync-session-goal db tab-id chunk)))

(reg-event-db :set-layout
              (fn [db [_ layout]]
                ;; Pushed in by the render thread; intentionally does NOT bump
                ;; render-version (see no-render-bump-events).
                (assoc db :layout layout)))

(defn- park-scroll-for-toggle
  "Pin the viewport before a disclosure toggle mutates message heights.

   Always snap the scroll intent to the row that is CURRENTLY painted. In
   FOLLOW mode this switches from bottom-pinning to the layout's top-message
   anchor, so an expanded body grows downward instead of pushing the clicked
   row up. For an already-parked scroll it also cancels any latent ease target:
   retaining `:offset` while `:pos` is on screen would keep racing the content
   upward immediately after the click. A settled parked scroll is unchanged in
   value. No-op before the first paint (no layout)."
  [db]
  (if-some [eff (get-in db [:layout :eff-scroll])]
    (assoc db :scroll (scroll/parked (long eff)))
    db))

(reg-event-db :toggle-detail
              (fn [db [_ session-id node-id explicit-expand?]]
                (let [k
                      [(str session-id) (str node-id)]

                      db
                      (park-scroll-for-toggle db)]

                  (if (some? explicit-expand?)
                    ;; Caller knows the row's CURRENT effective state (from the click
                    ;; region's `:collapsed?`) and passes the desired new expanded state.
                    ;; Store it EXPLICITLY (true/false) — required for rows whose default
                    ;; is expanded (BLOCK header, op rows): the old absent/true-only model
                    ;; could never represent "explicitly collapsed", so collapsing a
                    ;; default-expanded row was a no-op.
                    (assoc-in db [:detail-expansions k] (boolean explicit-expand?))
                    ;; Legacy 2-arg path (default-collapsed rows): absent <-> true.
                    (update db
                            :detail-expansions
                            (fn [m]
                              (let [expanded? (true? (get m k false))]
                                (if expanded? (dissoc m k) (assoc (or m {}) k true)))))))))

(defn- activity-id
  "The retained-history id of an Activity, as a string, or nil."
  [activity]
  (some-> activity
          :history
          :id
          str))

(defn- activity-history-id
  "The retained-history id of a form's Activity, as a string, or nil."
  [form]
  (activity-id (:activity form)))

(defn- update-activity-history
  "Apply `f` to the Activity of every form that shows retained history `history-id`.

   One record can be on screen in three places at once — the live progress trace,
   the trace parked on a pending bubble, and the settled message traces — so the
   window a reader paged to is written to ALL of them, never to whichever copy
   happened to paint last."
  [db history-id f]
  (let [form-fn
        (fn [form]
          (if (= history-id (activity-history-id form)) (update form :activity f) form))

        entry-fn
        (fn [entry]
          (if (seq (:forms entry)) (update entry :forms #(mapv form-fn %)) entry))

        trace-fn
        (fn [trace]
          (mapv entry-fn trace))

        message-fn
        (fn [message]
          (cond-> message
            (seq (:traces message))
            (update :traces trace-fn)

            (seq (get-in message [:terminal-pending :trace]))
            (update-in [:terminal-pending :trace] trace-fn)))]

    (cond-> db
      (seq (get-in db [:progress :iterations]))
      (update-in [:progress :iterations] trace-fn)

      (seq (:messages db))
      (update :messages #(mapv message-fn %)))))

(defn- activity-copies
  "Every Activity on screen: the live progress trace first, then the traces parked
   on pending bubbles and settled in messages. One record can appear in several."
  [db]
  (let [traces (concat [(get-in db [:progress :iterations])]
                       (mapcat (fn [message]
                                 [(:traces message) (get-in message [:terminal-pending :trace])])
                               (:messages db)))]
    (keep :activity (mapcat :forms (mapcat identity traces)))))

(defn- activity-revision
  "The revision a history names, or -1 when it names none."
  ^long [history]
  (long (or (:revision history) -1)))

(defn- complete-activity-history?
  "Whether a history holds its record from the first operation to the last."
  [history]
  (and (nil? (:next-after history)) (zero? (long (or (:after history) 0)))))

(defn- activity-operation-count
  "The operations `rows` show, counting every member of a grouped row."
  [rows]
  (reduce + 0 (map #(if (seq (:children %)) (activity-operation-count (:children %)) 1) rows)))

(defn- activity-head
  "The newest first page known for an Activity: the live snapshot held back while
   a longer read stays on screen, otherwise the rows on screen."
  [activity]
  (or (:vis.channel-tui/head activity) (select-keys activity [:rows :history])))

(defn- activity-read
  "The read a page request at `cursor` continues. A request where `head` stops
   extends the head's rows; any other cursor starts an empty read there."
  [head cursor]
  (let [history (:history head)]
    (if (and (pos? (long cursor))
             (= cursor
                (some-> (:next-after history)
                        long)))
      {:rows (vec (:rows head)) :after (long (or (:after history) 0)) :revision (:revision history)}
      {:rows [] :after cursor})))

(reg-event-fx :activity-page
              ;; The reader pressed the rule under an Activity band. NOTHING was lost when the
              ;; band was trimmed — the record still holds every operation — so ask it for the
              ;; window starting at `after` and mark that row loading. The loading row is inert,
              ;; which is also what stops a second press queueing the same fetch again.
              ;;
              ;; `revision` is the revision the band is showing: the gateway refuses a window
              ;; from a record that has moved on, and refusing is right — two revisions spliced
              ;; together are a history that never existed. `query` keeps a search alive across
              ;; the pages of its own result. An unfiltered press runs the automatic reader's
              ;; read, continuing the newest head when the cursor is where that head stops.
              (fn [db [_ session-id history-id after revision query]]
                (let [id
                      (str history-id)

                      cursor
                      (long (or after 0))

                      head
                      (some->> (activity-copies db)
                               (filter #(= id (activity-id %)))
                               first
                               activity-head)

                      fetch
                      (if (seq query)
                        {:status :loading :after cursor :query query}
                        (cond-> {:status :loading
                                 :after cursor
                                 :automatic? true
                                 :read (activity-read head cursor)}
                          revision
                          (assoc :revision revision)))]

                  (if (= (str session-id) (str (get-in db [:session :id])))
                    {:db
                     (update-activity-history db id #(assoc-in % [:vis.channel-tui/fetch id] fetch))
                     :fx [(cond-> [:load-activity-page (str session-id) id cursor revision query]
                            (not (seq query))
                            (conj true))]}
                    {:db db}))))

(defn- activity-walk
  "The automatic read an Activity still needs, or nil when its newest head is
   complete. A read that refreshes rows already shown in full is `:refresh?`."
  [activity]
  (let [head
        (activity-head activity)

        history
        (:history head)

        cursor
        (if (pos? (long (or (:after history) 0))) 0 (long (or (:next-after history) 0)))]

    (when (and (:id history) (not (complete-activity-history? history)))
      (cond-> {:status :loading :after cursor :automatic? true :read (activity-read head cursor)}
        (:vis.channel-tui/head activity)
        (assoc :refresh? true)))))

(reg-event-fx
  :load-activity-history
  ;; Transport pages bound a response, not the operations available in the TUI.
  ;; Collect each history once even when live and restored traces both contain it:
  ;; the first copy, live before restored, decides. A record with a read in flight,
  ;; a failure awaiting a press or a search is left to its reader. Reads are not
  ;; pinned to a revision, so a running record never refuses its own next page.
  (fn [db _]
    (let [sid
          (some-> db
                  :session
                  :id
                  str)

          copies
          (activity-copies db)

          busy
          (set (keep #(let [id (activity-id %)] (when (seq (get-in % [:vis.channel-tui/fetch id]))
                                                  id))
                     copies))

          walks
          (when sid
            (second (reduce (fn [[seen walks] activity]
                              (let [id (activity-id activity)]
                                (if (or (nil? id) (contains? seen id))
                                  [seen walks]
                                  [(conj seen id)
                                   (if-let [walk (when-not (busy id) (activity-walk activity))]
                                     (conj walks [id walk])
                                     walks)])))
                            [#{} []]
                            copies)))]

      {:db (reduce (fn [db [id walk]]
                     (update-activity-history db id #(assoc-in % [:vis.channel-tui/fetch id] walk)))
                   db
                   walks)
       :fx (mapv (fn [[id walk]]
                   [:load-activity-page sid id (:after walk) nil nil true])
                 walks)})))

(defn- current-activity-request?
  "Whether a reply still belongs to the read in flight. An explicit window always
   does; an automatic page only while its cursor and pinned revision are the ones
   being read."
  [activity id cursor revision automatic?]
  (let [fetch (get-in activity [:vis.channel-tui/fetch id])]
    (or (not automatic?)
        (and (:automatic? fetch)
             (= :loading (:status fetch))
             (= cursor (:after fetch))
             (= revision (:revision fetch))))))

(defn- merge-activity-rows
  "Join transport pages by receipt ID, including synthetic parents spanning pages."
  [before after]
  (let [rows
        (concat before after)

        by-id
        (group-by :id rows)]

    (mapv (fn [id]
            (let [parts
                  (get by-id id)

                  children
                  (mapcat :children parts)]

              (if (seq children)
                (let [children
                      (merge-activity-rows [] children)

                      states
                      (set (map :state children))]

                  (assoc (first parts)
                    :children children
                    :resources (vec (distinct (mapcat :resources parts)))
                    :duration-ms (reduce + 0 (keep :duration-ms children))
                    :state (some states ["failed" "running" "cancelled" "succeeded"])))
                (last parts))))
          (distinct (map :id rows)))))

(defn- retain-activity-read
  "Carry the reader's state from `before` into `after`, a newer snapshot of the
   same record. A live snapshot is only the record's first page, so it never
   replaces a longer read on screen: that read stays until the next read of the
   record is complete, and the snapshot is held as the head that read starts from.
   A search still ends when its record moves on."
  [before after]
  (let [id
        (activity-id after)

        fetch
        (get-in before [:vis.channel-tui/fetch id])

        shown
        (:history before)

        hold?
        (and (not (complete-activity-history? (:history after)))
             (or (complete-activity-history? shown)
                 (> (long (activity-operation-count (:rows before)))
                    (long (activity-operation-count (:rows after))))))]

    (if (seq (:query fetch))
      after
      (cond-> after
        (seq fetch)
        (assoc-in [:vis.channel-tui/fetch id] fetch)

        hold?
        (assoc :rows
          (:rows before) :history
          shown)

        (and hold? (> (activity-revision (:history after)) (activity-revision shown)))
        (assoc :vis.channel-tui/head (select-keys after [:rows :history]))))))

(defn- retain-activity-reads
  "Carry every Activity's reader state from trace `before` into `after`, a newer
   trace of the same turn."
  [before after]
  (let [previous
        (into {}
              (keep #(some-> (activity-id %)
                             (vector %)))
              (keep :activity (mapcat :forms before)))

        form-fn
        (fn [form]
          (if-let [old (get previous (activity-history-id form))]
            (update form :activity #(retain-activity-read old %))
            form))]

    (mapv (fn [entry]
            (if (seq (:forms entry)) (update entry :forms #(mapv form-fn %)) entry))
          after)))

(defn- commit-activity-read
  "Show a finished read in one step. A newer head that arrived while it was read
   stays held for the next read; a newer head that is complete is shown instead."
  [activity id read history]
  (let [shown
        (-> history
            (dissoc :next-after)
            (assoc :after (long (or (:after read) 0))
                   :revision (or (:revision read) (:revision history))))

        head
        (activity-head activity)

        newer?
        (> (activity-revision (:history head)) (activity-revision shown))

        complete-head?
        (and newer? (complete-activity-history? (:history head)))

        fetch
        (not-empty (dissoc (:vis.channel-tui/fetch activity) id))]

    (cond-> (-> activity
                (dissoc :vis.channel-tui/fetch :vis.channel-tui/head)
                (merge (if complete-head? head {:rows (:rows read) :history shown})))
      fetch
      (assoc :vis.channel-tui/fetch fetch)

      (and newer? (not complete-head?))
      (assoc :vis.channel-tui/head head))))

(defn- read-activity-page
  "Fold an automatic page into the read in flight and show the read once its last
   page has arrived. A page that does not continue the read marks it stale."
  [activity id projection cursor revision requested?]
  (let [fetch
        (get-in activity [:vis.channel-tui/fetch id])

        history
        (:history projection)]

    (cond (not (current-activity-request? activity id cursor revision true)) activity
          (not requested?)
          (assoc-in activity [:vis.channel-tui/fetch id] {:status :stale :after cursor})
          :else (let [read (-> (or (:read fetch) {:rows [] :after cursor})
                               (update :rows #(merge-activity-rows (vec %) (:rows projection)))
                               (update :revision #(or % (:revision history))))]
                  (if-let [next-after (:next-after history)]
                    (assoc-in activity
                      [:vis.channel-tui/fetch id]
                      (assoc fetch
                        :after (long next-after)
                        :read read))
                    (commit-activity-read activity id read history))))))

(reg-event-fx
  :activity-page-loaded
  ;; Explicit searches replace their window. Automatic reads gather their pages off
  ;; screen and show the finished read in one step: a record that keeps changing
  ;; while it runs must never make its band flicker between partial reads.
  (fn [db [_ session-id history-id projection {:keys [after query revision automatic?]}]]
    (let [id
          (str history-id)

          cursor
          (long (or after 0))

          history
          (:history projection)

          next-after
          (:next-after history)

          requested?
          (and (= id (str (:id history)))
               (= cursor (long (or (:after history) 0)))
               (or (nil? revision) (= (long revision) (long (or (:revision history) -1))))
               ;; A page that does not move the cursor forward would never end the read.
               (or (nil? next-after) (> (long next-after) cursor)))]

      (cond (not= (str session-id) (str (get-in db [:session :id]))) {:db db}
            automatic?
            (let [continued? (and requested?
                                  next-after
                                  (some #(and (= id (activity-id %))
                                              (current-activity-request? % id cursor revision true))
                                        (activity-copies db)))]
              (cond-> {:db (update-activity-history
                             db
                             id
                             #(read-activity-page % id projection cursor revision requested?))}
                continued?
                (assoc :fx
                  [[:load-activity-page (str session-id) id (long next-after) revision nil true]])))
            requested? {:db (update-activity-history
                              (park-scroll-for-toggle db)
                              id
                              (fn [activity]
                                (let [fetch (cond-> (dissoc (:vis.channel-tui/fetch activity) id)
                                              (seq query)
                                              (assoc id {:query query}))]
                                  ;; A search can finish after a newer live END snapshot.
                                  ;; Its older window must never restore running rows.
                                  (if (>= (activity-revision history)
                                          (activity-revision (:history activity)))
                                    (cond-> projection
                                      (seq fetch)
                                      (assoc :vis.channel-tui/fetch fetch))
                                    activity))))}
            :else {:db (update-activity-history db
                                                id
                                                #(assoc-in %
                                                   [:vis.channel-tui/fetch id]
                                                   (cond-> {:status :stale :after cursor}
                                                     (seq query)
                                                     (assoc :query query))))}))))

(reg-event-db
  :activity-page-failed
  ;; The window could not be fetched. Keep the rows in hand and say so on the
  ;; rule itself: the same cursor stays pressable, so a retry costs one press.
  ;; A `stale?` failure is not a retry — the record changed, so the rule offers
  ;; the only continuation that cannot lie: read it again from the first window.
  (fn [db [_ session-id history-id after stale? query {:keys [revision automatic?]}]]
    (let [id (str history-id)]
      (if (= (str session-id) (str (get-in db [:session :id])))
        (update-activity-history
          db
          id
          (fn [activity]
            (if (current-activity-request? activity id (long (or after 0)) revision automatic?)
              (assoc-in activity
                [:vis.channel-tui/fetch id]
                (cond-> {:status (if stale? :stale :failed) :after (long (or after 0))}
                  (seq query)
                  (assoc :query query)))
              activity)))
        db))))

(defn- set-detail-baseline
  "Set the bulk disclosure baseline and wipe the per-node overrides. The baseline
   is part of the render key of each bubble, so the whole transcript is cold after
   it changes: each bubble the reader scrolled to rendered in that frame, and its
   real height moved the scrollbar thumb. Warm the transcript in the background,
   as a settings change and a width change do. No published layout (no frame yet)
   skips the warm."
  [db baseline]
  (let [db (-> (park-scroll-for-toggle db)
               (assoc :detail-expansions {:vis.channel-tui/baseline baseline}))]
    (when-let [cols (:cols (:layout db))]
      (virtual/rewarm! (:messages db)
                       (max 1 (- (long cols) (long render/MESSAGE_SIDE_PAD)))
                       (or (:settings db) {})
                       {:session-id (get-in db [:session :id])
                        :detail-expansions (:detail-expansions db)
                        :on-warm #(dispatch [:bump-render-version])}))
    db))

(reg-event-db :collapse-all-details
              ;; C-x [ — collapse EVERY disclosure. Wipe per-node overrides and set the
              ;; bulk baseline; `render/detail-expanded?` reads `:baseline` when a node has
              ;; no explicit override, so a later click can still expand one item.
              (fn [db _]
                (set-detail-baseline db :collapse)))

(reg-event-db :expand-all-details
              ;; C-x ] — expand EVERY disclosure (per-node overrides wiped, baseline set).
              (fn [db _]
                (set-detail-baseline db :expand)))

(reg-event-db :toggle-all-details
              ;; C-x TAB / C-x S-TAB — Emacs global fold cycle (org `<backtab>`): if the
              ;; bulk baseline is currently expanded, collapse EVERY disclosure; otherwise
              ;; expand them all. One keystroke flips the whole transcript (per-node overrides
              ;; wiped), mirroring org-mode's buffer-wide visibility cycle.
              (fn [db _]
                (let [expanded? (= :expand
                                   (get-in db [:detail-expansions :vis.channel-tui/baseline]))]
                  (set-detail-baseline db (if expanded? :collapse :expand)))))

(reg-event-db :set-detail-labels
              ;; C-x t — vim-style jump labels. `on?` true turns the overlay ON
              ;; (the renderer stamps a letter badge on every disclosure that was
              ;; visible WHEN the mode opened and the next keypress toggles that
              ;; one); false turns it off. `labels` is the FROZEN `[label region]`
              ;; assignment captured from the frame under the cursor at open —
              ;; the painter and the input handler both read it, so a live stream
              ;; growing underneath can't reshuffle the letters or race the
              ;; keypress mid-jump. A pure flag flip — no height changes, so no
              ;; scroll parking.
              (fn [db [_ on? labels]]
                (assoc db
                  :detail-labels-active? (boolean on?)
                  :detail-labels (when on? (vec labels)))))

(reg-event-db :select-preview-mode
              (fn [db [_ session-id node-id mode]]
                (assoc-in db [:detail-expansions [(str session-id) (str node-id)]] mode)))

(reg-event-db :bump-render-version
              (fn [db [_ repaint]]
                ;; The dispatcher wakes the painter. External caches can additionally
                ;; invalidate fast paths until this version has been painted.
                (cond-> db
                  (= :full-frame repaint)
                  (update :full-frame-version (fnil inc 0)))))

(reg-event-db
  :create-tab
  (fn [db [_ opts]]
    (let [db
          (-> db
              ensure-tabs
              sync-active-tab)

          entries
          (vec (:tabs db))

          n
          (next-tab-number entries)

          id
          (keyword (str "tab-" n))

          workspace
          (:workspace opts)

          root
          (or (get workspace "root") (:workspace/root opts))

          label
          (or (:label opts) (not-empty (get workspace "label")) untitled-session-label)

          entry
          (cond-> {:id id :label label :active? true :project-id (:active-project-id db)}
            workspace
            (assoc :workspace workspace)

            root
            (assoc :workspace/root root))]

      (if (>= (count (vh/project-tabs db)) (long max-tabs))
        db
        (cond-> (-> db
                    (assoc :tabs (insert-tab-grouped (mapv #(dissoc % :active?) entries) entry)
                           :active-tab-id id)
                    (merge (empty-tab-state)))
          workspace
          (assoc :workspace workspace)

          root
          (assoc :workspace/root root))))))

(reg-event-fx :select-tab-index
              (fn [db [_ idx]]
                (let [db
                      (-> db
                          ensure-tabs
                          sync-active-tab)

                      entries
                      (vh/project-tabs db)

                      idx
                      (if (#{:next :prev} idx)
                        (when (seq entries)
                          (let [active-id
                                (or (:active-tab-id db)
                                    (:id (some #(when (:active? %) %) entries))
                                    (:id (first entries)))

                                current
                                (or (first (keep-indexed #(when (= (:id %2) active-id) %1) entries))
                                    -1)

                                delta
                                (if (= :prev idx) -1 1)]

                            (mod (+ (long current) delta) (count entries))))
                        idx)]

                  (if-let [entry (and (integer? idx) (nth entries idx nil))]
                    (activate-tab-fx db (:id entry))
                    {:db db}))))

(reg-event-fx :select-tab-by-session
              (fn [db [_ session-id]]
                (let [target-id
                      (some-> session-id
                              str)

                      db
                      (-> db
                          ensure-tabs
                          sync-active-tab)

                      entries
                      (vec (:tabs db))

                      entry
                      (when target-id
                        (some #(when (= target-id (tab-session-id db (:id %))) %) entries))]

                  (if entry (activate-tab-fx db (:id entry)) {:db db}))))

(reg-event-fx
  :close-tab
  ;; Close the tab and activate its neighbor, but retain the last tab. Release an idle
  ;; session only when no other tab, running turn or queued send still owns it.
  (fn [db [_ tab-id]]
    (let [db
          (-> db
              ensure-tabs
              sync-active-tab)

          entries
          (vec (:tabs db))

          active-id
          (current-tab-id db)

          target-id
          (or tab-id active-id)

          idx
          (first (keep-indexed #(when (= (:id %2) target-id) %1) entries))]

      (if (or (nil? idx)
              (<= (count (filter #(= (:project-id %) (:project-id (nth entries idx))) entries)) 1))
        {:db db}
        (let [;; `sync-active-tab` above snapshotted the active tab into
              ;; `:tab-locals`, so EVERY tab's session + idle state now
              ;; lives there — read the closing tab's before we drop it.
              closing-snap
              (get-in db [:tab-locals target-id])

              closing-sid
              (tab-session-id db target-id)

              closing-idle?
              (and (not (:loading? closing-snap)) (empty? (:pending-sends closing-snap)))

              ;; AUTHORED submissions that never reached the gateway
              ;; (no :turn-id — submit failed, or the session was
              ;; busy/building when the tab closed programmatically,
              ;; e.g. a project switch). Dropping :tab-locals below
              ;; destroys their ONLY copy, so hand them to the
              ;; gateway queue of record instead (:submit-orphan-sends).
              orphan-entries
              (into []
                    (comp (remove :turn-id)
                          (keep (fn [{:keys [text client-id]}]
                                  (let [t (some-> text
                                                  str)]
                                    (when-not (str/blank? t)
                                      ;; Carry the correlation id. A row still mid-round-trip
                                      ;; (`:awaiting-ack?`) has no turn id yet but may ALREADY be
                                      ;; registered with the gateway, so a bare re-submit would
                                      ;; queue the text TWICE. Re-submitting under the same
                                      ;; `idempotency_key` returns that very turn instead.
                                      {:text t :client-id client-id})))))
                    (:pending-sends closing-snap))

              remaining
              (vec (concat (subvec entries 0 idx) (subvec entries (inc (long idx)))))

              db
              (-> db
                  (remember-session-draft closing-snap closing-sid)
                  (assoc :tabs remaining)
                  (update :tab-locals dissoc target-id))

              open-elsewhere?
              (boolean (and closing-sid
                            (some #(= closing-sid (tab-session-id db (:id %))) remaining)))

              db
              (if (= target-id active-id)
                (let [neighbors
                      (vh/project-tabs db)

                      next-idx
                      (min (count (filter #(= (:active-project-id db) (:project-id %))
                                          (take idx entries)))
                           (dec (count neighbors)))

                      next-id
                      (:id (nth neighbors next-idx))]

                  (-> db
                      (assoc :active-tab-id next-id)
                      (update :tabs
                              (fn [es]
                                (mapv (fn [entry]
                                        (cond-> (dissoc entry :active?)
                                          (= (:id entry) next-id)
                                          (assoc :active? true)))
                                      es)))
                      (restore-tab next-id)))
                db)]

          {:db db
           :fx (cond-> []
                 ;; Tabs ARE the project's member sessions: an explicit close
                 ;; removes the session from the active project (it survives as a
                 ;; loose session, reachable via the navigator), unless still open in another tab.
                 (and closing-sid (not open-elsewhere?))
                 (conj [:unassign-session-project closing-sid])

                 (and closing-sid (seq orphan-entries))
                 (conj [:submit-orphan-sends closing-sid orphan-entries])

                 (and closing-sid closing-idle? (not open-elsewhere?))
                 (into [[:release-session-listener closing-sid]
                        [:release-session-runtime closing-sid]]))})))))

(reg-event-fx
  :session-deleted
  ;; A remote DELETE is not a tab close: never re-submit pending sends, release
  ;; the deleted runtime, or write project membership back to the gateway.
  (fn [before [_ session-id]]
    (let [before (cond-> before
                   (contains? (:background-tasks before) (str session-id))
                   (update :background-tasks dissoc (str session-id)))
          db
          (-> before
              ensure-tabs
              sync-active-tab)

          sid
          (str session-id)

          entries
          (vec (:tabs db))

          removed
          (filterv #(= sid (tab-session-id db (:id %))) entries)

          removed-ids
          (set (map :id removed))]

      (if (empty? removed)
        {:db (forget-session-draft before sid)}
        (let [active-removed?
              (contains? removed-ids (current-tab-id db))

              remaining
              (filterv #(not (contains? removed-ids (:id %))) entries)

              neighbor
              (when active-removed?
                (first (filter #(= (:active-project-id db) (:project-id %)) remaining)))

              fresh
              (when (and active-removed? (nil? neighbor))
                {:id (keyword (str "tab-" (next-tab-number entries)))
                 :label untitled-session-label
                 :project-id (:active-project-id db)})

              next-id
              (:id (or neighbor fresh))

              tokens
              (distinct (keep #(get-in db [:tab-locals % :cancel-token]) removed-ids))

              db
              (-> db
                  (forget-session-draft sid)
                  (assoc :tabs (if fresh (insert-tab-grouped remaining fresh) remaining))
                  (update :tab-locals #(apply dissoc % removed-ids))
                  (update :project-active-tabs #(into {} (remove (comp removed-ids val)) %)))

              db
              (if active-removed?
                (-> db
                    (assoc :active-tab-id next-id)
                    (assoc-in [:project-active-tabs (:active-project-id db)] next-id)
                    (update :tabs
                            (fn [tabs]
                              (mapv (fn [tab]
                                      (cond-> (dissoc tab :active?)
                                        (= next-id (:id tab))
                                        (-> (assoc :active? true)
                                            (dissoc :unread?))))
                                    tabs)))
                    (restore-tab next-id))
                db)

              next-sid
              (when active-removed? (tab-session-id db next-id))]

          {:db db
           :fx (into (cond-> [[:release-session-listener sid]]
                       next-sid
                       (conj [:mark-session-read next-sid]))
                     (map (fn [token]
                            [:cancel-local-turn token]))
                     tokens)})))))

(reg-event-db :session-archive-changed
              (fn [db [_ session-id archived-at]]
                (reduce (fn [db {:keys [id]}]
                          (if (= (str session-id) (tab-session-id db id))
                            (update-tab db
                                        id
                                        (fn [tab]
                                          (if (= archived-at (get-in tab [:session :archived-at]))
                                            (scoped-input-history tab)
                                            (-> tab
                                                (assoc-in [:session :archived-at] archived-at)
                                                clear-input-history))))
                            db))
                        (-> db
                            ensure-tabs
                            sync-active-tab)
                        (:tabs db))))

(reg-event-db
  :session-group-archive-changed
  (fn [db [_ group-id archived-at]]
    (let [db
          (-> db
              ensure-tabs
              sync-active-tab)

          db
          (cond-> db
            (seq (get-in db [:project-sidebar :groups]))
            (update-in [:project-sidebar :groups]
                       (fn [groups]
                         (into {}
                               (map (fn [[pid records]]
                                      [pid
                                       (mapv (fn [record]
                                               (if (= (str group-id) (str (get record "id")))
                                                 (assoc record "archived_at" archived-at)
                                                 record))
                                             records)]))
                               groups))))]

      (reduce (fn [db {:keys [id]}]
                (update-tab db
                            id
                            (fn [tab]
                              (if (= (str group-id) (str (get-in tab [:session :group-id])))
                                (if (= archived-at (get-in tab [:session :group-archived-at]))
                                  (scoped-input-history tab)
                                  (-> tab
                                      (assoc-in [:session :group-archived-at] archived-at)
                                      clear-input-history))
                                tab))))
              db
              (:tabs db)))))

(reg-event-fx
  :project-removed
  ;; The gateway has confirmed recursive deletion. Session-deleted already pruned
  ;; its exact returned IDs; keep any other local views/drafts, but detach them
  ;; from the removed project so no tab points back into it.
  (fn [before [_ pid]]
    (let [db
          (-> before
              ensure-tabs
              sync-active-tab)

          sidebar
          (:project-sidebar db)

          tabs
          (mapv (fn [tab]
                  (if (= pid (:project-id tab)) (assoc tab :project-id nil) tab))
                (:tabs db))

          fallback
          (when (= pid (:active-project-id db)) (or (first (filter :project-id tabs)) (first tabs)))

          db
          (-> db
              (assoc :tabs tabs)
              (update :project-active-tabs dissoc pid)
              (update :launch-project-id #(when (not= pid %) %))
              (assoc :project-sidebar (-> sidebar
                                          (update :items
                                                  #(filterv (fn [project]
                                                              (not= pid (str (get project "id"))))
                                                     %))
                                          (update :expanded disj pid)
                                          (assoc :index 0)
                                          (update :pages dissoc pid)
                                          (update :groups dissoc pid)
                                          (update :group-total dissoc pid)
                                          (update :selected dissoc pid)
                                          (update :selected-projects disj pid)
                                          (update :session-archived? dissoc pid)
                                          (update :group-archived? dissoc pid)
                                          (update :groups-folded? dissoc pid)
                                          (update :sessions-folded? dissoc pid)
                                          (update :group-folds dissoc pid))))]

      (if fallback (activate-tab-fx (assoc db :active-project-id nil) (:id fallback)) {:db db}))))

(reg-event-db :set-mouse-selection
              (fn [db [_ selection]]
                (assoc db :mouse-selection selection)))

(reg-event-db :clear-mouse-selection
              (fn [db _]
                (dissoc db :mouse-selection)))

(reg-event-db
  :set-provider-limits
  (fn [db [_ provider-id report]]
    (let [entry {:provider-id provider-id :report report :updated-at-ms (System/currentTimeMillis)}]
      (cond-> (assoc db
                :provider-limits entry
                :provider-limits-force? false)
        ;; Keep the LAST report per provider, not just the active
        ;; slot: cycling the per-session model (C-x c) retargets the
        ;; poller, and without this the footer would blank to
        ;; "limits: loading…" on every switch even though the gateway
        ;; still has that provider's report warm in its own 15s
        ;; cache. The footer renders the remembered rows while the
        ;; refetch is in flight.
        provider-id
        (assoc-in [:provider-limits-cache provider-id] entry)))))

(reg-event-db :clear-provider-limits
              ;; Only the ACTIVE slot goes; the per-provider cache survives so a
              ;; switch back to a known provider paints instantly.
              (fn [db _]
                (assoc db
                  :provider-limits nil
                  :provider-limits-force? false)))

;; Ask the background limits poller to refetch on its NEXT tick instead of
;; waiting out the 60s stale window — dispatched after an auth flow so the
;; footer picks up a just-authenticated provider (or fresh quota) promptly.
(reg-event-db :force-provider-limits-refresh
              (fn [db _]
                (assoc db :provider-limits-force? true)))

(reg-event-db :shutdown
              (fn [db _]
                (assoc db :shutdown? true)))

(reg-event-db
  :set-workspace
  ;; Async reads belong to the requesting session and cannot replace a newer
  ;; workspace snapshot. Direct workspace changes omit the request guard.
  (fn [db [_ ws workspace-id request]]
    (let [workspace-id
          (or workspace-id (current-tab-id db))

          current
          (if (= workspace-id (current-tab-id db)) db (get-in db [:tab-locals workspace-id]))]

      (if (or (not (get ws "root"))
              (and request
                   (not= request
                         {:session-id (get-in current [:session :id])
                          :workspace (:workspace current)})))
        db
        (update-tab db
                    workspace-id
                    (fn [d]
                      (assoc d
                        :workspace ws
                        :workspace/root (get ws "root"))))))))

(defn refresh-workspace!
  "Refresh the requesting tab from the gateway without overwriting a newer fact.
   Compare against the displayed snapshot, not the poller's previous response, so
   stale hydration can be repaired. Gateway IO runs on the calling worker."
  ([]
   (let [db @app-db]
     (refresh-workspace! (current-tab-id db) (get-in db [:session :id]))))
  ([workspace-id session-id]
   (let [db
         @app-db

         workspace-id
         (or workspace-id (current-tab-id db))

         current
         (if (= workspace-id (current-tab-id db)) db (get-in db [:tab-locals workspace-id]))

         before
         (:workspace current)]

     (when (and session-id (= session-id (get-in current [:session :id])))
       (when-let [ws (vis/gateway-session-workspace session-id)]
         (when (and (get ws "root") (not= ws before))
           (dispatch [:set-workspace ws workspace-id
                      {:session-id session-id :workspace before}])))))))

(def ^:private active-turn-state-keys
  [:loading? :cancelling? :cancelling-at-ms :progress :turn-start-ms :cancel-token :gateway-turn-id
   :live-turn-client-id :liveness-probed-at-ms :refused-stop-probe])

(defn- session-running?
  [session]
  (or (= "running" (:status session)) (some? (:current-turn-id session))))

(defn- park-live-trace
  "Stash the iterations the user already WATCHED onto the pending assistant
   placeholder, so clearing `:progress` never erases them.

   `:message-received` reads exactly this slot (`[:terminal-pending :trace]`) when a
   synthetic cancellation carries no trace of its own — the same slot the gateway
   terminal path fills. Without the park, the force-cancel (second Esc), the stuck-
   cancel self-heal and the cancel ACK all ran `clear-active-turn-state` FIRST, the
   worker's `:cancelled` result then carried no trace, and the whole visible
   run (every tool call already executed) was dropped from the transcript instead of
   being kept for the user to read."
  [db]
  (let [messages
        (vec (:messages db))

        idx
        (pending-assistant-index messages (:live-turn-client-id db))

        trace
        (not-empty (vec (get-in db [:progress :iterations])))]

    (if (and idx trace (empty? (get-in messages [idx :terminal-pending :trace])))
      (assoc db :messages (assoc-in messages [idx :terminal-pending :trace] trace))
      db)))

(defn- clear-active-turn-state
  "Settle this tab's in-flight turn state. ALWAYS parks the live trace first:
   `:progress` is the only home of the iterations painted live, so every path
   that stops a turn — the gateway terminal, a cancel, the not-running
   reconcile, the next turn starting — would otherwise drop everything the user
   watched the moment the turn ended (issue #61). Parking is idempotent and
   writes only onto a still-pending placeholder that has no trace yet.

   Settling also RE-PINS the viewport: the live bubble is about to be replaced by
   the taller final one, and a FOLLOW reader left holding the old tail row would
   ease down to the new bottom — the end-of-turn self-scroll. `scroll/settle`
   locks follow to the exact bottom and leaves a parked `:at` reader alone."
  [db]
  (assoc (park-live-trace db)
    :scroll (scroll/settle (:scroll db))
    :loading? false
    :cancelling? false
    :progress nil
    :turn-start-ms nil
    :cancel-token nil
    :gateway-turn-id nil
    :live-turn-client-id nil
    :cancelling-at-ms nil
    :liveness-probed-at-ms nil
    :refused-stop-probe nil))

(defn- reconcile-in-flight-state
  [next-db previous-db session]
  (if (session-running? session)
    (merge next-db (select-keys previous-db active-turn-state-keys))
    (clear-active-turn-state next-db)))

(reg-event-fx
  :init-session
  (fn [db [_ session history workspace]]
    {:db (-> db
             sync-active-tab
             ensure-tabs
             (assoc :session session
                    ;; The session's current gateway workspace record, JSON-keyed: "root"
                    ;; is the active filesystem root.
                    :workspace workspace
                    :title nil
                    ;; This tab is being REBOUND to another session, so the
                    ;; previous session's optimistic model pick must not survive:
                    ;; `session-model-pref` prefers this key over the gateway
                    ;; value, so a leftover pinned the footer chip (and the codex
                    ;; verbosity gating) to the OLD session's model until restart.
                    ;; nil = re-read the new session's real preference.
                    :session-model-pref nil
                    :messages (or history [])
                    :scroll scroll/follow
                    :input (input/empty-input)
                    :queue-edit-position nil
                    :queue-move-echoes nil
                    :submitted-input nil
                    :pastes {}
                    :paste-counter 0
                    :image-counter 0
                    :attachments []
                    :attachment-feedback []
                    :attachment-focus? false
                    :attachment-index 0
                    :detail-expansions {})
             (hydrate-input-history history)
             restore-session-draft
             (reconcile-in-flight-state db session))
     :fx [[:refresh-session-settings (:id session)]]}))

(reg-event-fx
  :open-session-tab
  ;; Open or focus the session without resetting another tab. A pending project tab is
  ;; bound in place on first hydration.
  (fn [db [_ session history workspace background?]]
    (let [sid
          (some-> session
                  :id
                  str)

          ;; Snapshot the active tab before changing focus.
          db
          (-> db
              ensure-tabs
              sync-active-tab)

          entries
          (vec (:tabs db))

          existing
          (when sid (some #(when (= sid (tab-session-id db (:id %))) %) entries))

          ;; Seed the context cache from the latest persisted snapshot only; merging old
          ;; snapshots can resurrect retired tasks.
          ctx-panel
          nil

          seed-ctx
          (fn [d]
            (cond-> d
              ctx-panel
              (assoc-in [:ctx-by-session (:id session)] ctx-panel)))]

      (cond (and existing (:pending? existing))
            (let [tab-id
                  (:id existing)

                  db'
                  (-> db
                      (update :tabs
                              (fn [es]
                                (mapv (fn [e]
                                        (if (= (:id e) tab-id)
                                          (cond-> (dissoc e :pending?)
                                            workspace
                                            (assoc :workspace workspace)

                                            (get workspace "root")
                                            (assoc :workspace/root (get workspace "root")))
                                          e))
                                      es)))
                      (update-tab tab-id
                                  (fn [w]
                                    (-> w
                                        (assoc :session session
                                               :workspace workspace
                                               :workspace/root (get workspace "root")
                                               :title nil
                                               ;; Same reason as :init-session — a
                                               ;; bound tab shows THIS session's model.
                                               :session-model-pref nil
                                               :messages (or history []))
                                        (hydrate-input-history history)
                                        restore-session-draft
                                        clear-active-turn-state)))
                      (cond->
                        (not background?)
                        (activate-tab tab-id))
                      seed-ctx)

                  tab-view
                  (if (= tab-id (current-tab-id db')) db' (get-in db' [:tab-locals tab-id]))]

              {:db db'
               :fx (cond-> []
                     (and sid (not background?))
                     (conj [:mark-session-read sid])

                     (seq (:pending-sends tab-view))
                     (conj [:dispatch [:drain-pending tab-id]]))})
            existing
            ;; Already open — just focus that tab; its view state
            ;; (messages, scroll, in-flight turn) lives in :tab-locals.
            (let [db (update-tab
                       db
                       (:id existing)
                       (fn [tab]
                         (-> (cond-> tab
                               (and (contains? session :group-id)
                                    (not= (:group-id session) (get-in tab [:session :group-id])))
                               (update :session dissoc :group-archived-at))
                             (update :session merge (select-keys session [:archived-at :group-id]))
                             scoped-input-history)))]
              (cond-> {:db (seed-ctx (if background? db (activate-tab db (:id existing))))}
                (and sid (not background?))
                (assoc :fx [[:mark-session-read sid]])))
            :else
            (let [n
                  (next-tab-number entries)

                  id
                  (keyword (str "tab-" n))

                  label
                  (or (not-empty (get workspace "label")) untitled-session-label)

                  entry
                  (cond-> {:id id :label label :active? true :project-id (:active-project-id db)}
                    workspace
                    (assoc :workspace workspace)

                    (get workspace "root")
                    (assoc :workspace/root (get workspace "root")))

                  db'
                  (-> db
                      (assoc :tabs (insert-tab-grouped (mapv #(dissoc % :active?) entries) entry)
                             :active-tab-id id)
                      ;; Make the new tab the live root state (a fresh session view);
                      ;; finalize-db snapshots this back into the tab's locals.
                      (merge (empty-tab-state))
                      (assoc :session session
                             :workspace workspace
                             :workspace/root (get workspace "root")
                             :title nil
                             :messages (or history []))
                      (hydrate-input-history history)
                      restore-session-draft)]

              {:db (seed-ctx db')})))))

(defn- building-tab-db
  "Create the optimistic loading tab used while a session runtime is built.
   `replace-tabs?` is only for application bootstrap: the synthetic base tab is
   not a real user tab and must not survive beside the startup session."
  [db build-id replace-tabs?]
  (let [db
        (if replace-tabs?
          (assoc db
            :tabs []
            :active-tab-id nil
            :tab-locals {})
          (-> db
              ensure-tabs
              sync-active-tab))

        entries
        (vec (:tabs db))

        n
        (next-tab-number entries)

        id
        (keyword (str "tab-" n))

        entry
        {:id id
         :label starting-session-label
         :active? true
         :build-id build-id
         :project-id (:active-project-id db)}]

    (-> db
        (assoc :tabs (conj (mapv #(dissoc % :active?) entries) entry)
               :active-tab-id id)
        (merge (empty-tab-state))
        (assoc :title nil
               :loading? true
               :progress {:iterations []}
               :turn-start-ms (System/currentTimeMillis)))))

(reg-event-db :init-building-tab
              ;; Bootstrap has only a synthetic base tab. Replace it so the first real frame
              ;; contains exactly the one session the startup worker will bind.
              (fn [db [_ build-id]]
                (building-tab-db db build-id true)))

(reg-event-db :open-building-tab
              ;; Optimistic NEW tab for a session whose cold env/runtime is still being built
              ;; on a background worker. Existing user tabs remain open.
              (fn [db [_ build-id]]
                (building-tab-db db build-id false)))

(reg-event-fx
  :bind-built-session
  ;; The background build for an optimistic `:open-building-tab` finished. Find
  ;; the tab tagged with `build-id`, bind the freshly built `session` (+ its
  ;; `history`/`workspace`) into that tab's state, clear the loading flag, and
  ;; drain anything the user queued while it built. If the tab was closed in the
  ;; meantime, close the now-orphan session instead of leaking it.
  (fn [db [_ build-id session history workspace]]
    (let [db
          (-> db
              ensure-tabs
              sync-active-tab)

          entries
          (vec (:tabs db))

          entry
          (some #(when (= build-id (:build-id %)) %) entries)]

      (if-not entry
        {:db db :fx [[:gateway-close-session (:id session)]]}
        (let [tab-id
              (:id entry)

              entries'
              (mapv (fn [e]
                      (if (= (:id e) tab-id)
                        (cond-> (-> e
                                    (dissoc :build-id)
                                    (assoc :label (or (not-empty (get workspace "label"))
                                                      (when (not= starting-session-label (:label e))
                                                        (not-empty (:label e)))
                                                      untitled-session-label)))
                          workspace
                          (assoc :workspace workspace)

                          (get workspace "root")
                          (assoc :workspace/root (get workspace "root"))

                          ;; The project the session was filed in, which can differ
                          ;; from the project that was active when the tab opened.
                          (:project-id session)
                          (assoc :project-id (:project-id session)))
                        e))
                    entries)

              ;; The tab was minted at the END (no workspace known
              ;; yet). Now that its project root is bound, RELOCATE
              ;; it next to its group so the strip stays grouped.
              entries'
              (let [entry'
                    (some #(when (= (:id %) tab-id) %) entries')

                    without
                    (vec (remove #(= (:id %) tab-id) entries'))]

                (insert-tab-grouped without entry'))

              db
              (cond-> (assoc db :tabs entries')
                (and (:project-id session) (= tab-id (current-tab-id db)))
                (-> (assoc :active-project-id (:project-id session))
                    (assoc-in [:project-active-tabs (:project-id session)] tab-id)))

              db
              (update-tab db
                          tab-id
                          (fn [w]
                            (-> w
                                (assoc :session session
                                       :workspace workspace
                                       :workspace/root (get workspace "root")
                                       :messages (or history [])
                                       :title nil)
                                (hydrate-input-history history)
                                clear-active-turn-state)))

              tab-view
              (if (= tab-id (current-tab-id db)) db (get-in db [:tab-locals tab-id]))

              pending?
              (seq (:pending-sends tab-view))]

          {:db db
           :fx (cond-> []
                 pending?
                 (conj [:dispatch [:drain-pending tab-id]]))})))))

(defn- preallocate-project-tabs
  [db specs]
  (reduce (fn [db {:keys [session-id label root project-id]}]
            (let [sid
                  (some-> session-id
                          str)

                  entries
                  (vec (:tabs db))

                  existing
                  (when sid (some #(when (= sid (tab-session-id db (:id %))) %) entries))]

              (cond (nil? sid) db
                    existing
                    (update db
                            :tabs
                            (fn [tabs]
                              (mapv #(if (= (:id existing) (:id %))
                                       (assoc % :project-id (or project-id (:active-project-id db)))
                                       %)
                                    tabs)))
                    :else (let [id
                                (keyword (str "tab-" (next-tab-number entries)))

                                entry
                                (cond-> {:id id
                                         :label (or (not-empty label) untitled-session-label)
                                         :session-id sid
                                         :pending? true
                                         :project-id (or project-id (:active-project-id db))}
                                  root
                                  (assoc :workspace/root root))]

                            (-> db
                                (assoc :tabs (insert-tab-grouped entries entry))
                                (assoc-in [:tab-locals id]
                                          (merge (empty-tab-state)
                                                 (get-in db [:session-drafts sid]))))))))
          (-> db
              ensure-tabs
              sync-active-tab)
          specs))

(reg-event-db :preallocate-project-tabs
              (fn [db [_ specs]]
                (preallocate-project-tabs db specs)))

(reg-event-db :init-project
              (fn [db [_ pid]]
                (-> db
                    (assoc :launch-project-id pid)
                    (update :active-project-id #(or % pid))
                    (update :tabs
                            #(mapv (fn [entry]
                                     (assoc entry :project-id (or (:project-id entry) pid)))
                                   %)))))

(reg-event-db :project-sidebar
              ;; One area holds the keyboard: a sidebar that takes the focus takes it
              ;; from the side panel.
              (fn [db [_ changes]]
                (cond-> (update db :project-sidebar merge changes)
                  (and (:focused? changes) (:live-panel db))
                  (assoc-in [:live-panel :focused?] false))))

(reg-event-db
  :project-search-open
  (fn [db _]
    (let [sidebar (:project-sidebar db)]
      (if (:search sidebar)
        db
        (assoc db
          :project-sidebar
          (assoc sidebar
            :search
            {:text "" :cursor 0 :matches [] :rows [] :offset 0 :return-index (:index sidebar)}
            :index 0
            :adding nil
            :focused? true))))))

(reg-event-db :project-search-change
              (fn [db [_ field request-id]]
                (-> db
                    (assoc-in [:project-sidebar :search]
                              (merge (get-in db [:project-sidebar :search])
                                     field
                                     {:request-id request-id
                                      :matches []
                                      :rows []
                                      :offset 0
                                      :has-more? false
                                      :loading? (not (str/blank? (:text field)))
                                      :error nil}))
                    (assoc-in [:project-sidebar :index] 0))))

(reg-event-db :project-search-loaded
              (fn [db [_ request-id matches rows offset page-size has-more?]]
                (if (= request-id (get-in db [:project-sidebar :search :request-id]))
                  (update-in db
                             [:project-sidebar :search]
                             merge
                             {:matches matches
                              :rows rows
                              :offset offset
                              :page-size page-size
                              :has-more? has-more?
                              :loading? false
                              :error nil})
                  db)))

(reg-event-db :project-search-failed
              (fn [db [_ request-id message]]
                (if (= request-id (get-in db [:project-sidebar :search :request-id]))
                  (update-in db [:project-sidebar :search] merge {:loading? false :error message})
                  db)))

(reg-event-db :project-search-page
              (fn [db [_ request-id offset]]
                (-> db
                    (update-in [:project-sidebar :search]
                               merge
                               {:request-id request-id :offset offset :loading? true :error nil})
                    (assoc-in [:project-sidebar :index] 0))))

(reg-event-db :project-search-close
              (fn [db _]
                (let [index (get-in db [:project-sidebar :search :return-index])]
                  (-> db
                      (assoc-in [:project-sidebar :search] nil)
                      (assoc-in [:project-sidebar :index] (or index 0))))))

(reg-event-db :project-session-select-toggle
              (fn [db [_ pid sid]]
                (update-in db
                           [:project-sidebar :selected pid]
                           (fn [selected]
                             ((if (contains? selected sid) disj conj) (or selected #{}) sid)))))

(reg-event-db :project-select-toggle
              (fn [db [_ pid]]
                (update-in db
                           [:project-sidebar :selected-projects]
                           (fn [selected]
                             ((if (contains? selected pid) disj conj) (or selected #{}) pid)))))

(reg-event-db :project-sessions-moved
              (fn [db [_ pid succeeded]]
                (update-in db [:project-sidebar :selected pid] #(apply disj (or % #{}) succeeded))))

(reg-event-db :project-session-archive-toggle
              (fn [db [_ pid]]
                (-> db
                    (update-in [:project-sidebar :session-archived? pid] not)
                    ;; Hidden selections must not move sessions from the other archive view.
                    (assoc-in [:project-sidebar :selected pid] #{})
                    ;; A cursor belongs to one archive cut. Invalidate the in-flight
                    ;; request and start the other view at its own first page.
                    (update-in [:project-sidebar :pages pid]
                               #(assoc %
                                  :request-id nil
                                  :after nil
                                  :history []
                                  :sessions []
                                  :grouped []
                                  :awaiting []
                                  :current nil
                                  :has-more false
                                  :next-cursor nil
                                  :error nil)))))

(reg-event-db :project-group-archive-toggle
              (fn [db [_ pid]]
                (-> db
                    (update-in [:project-sidebar :group-archived? pid] not)
                    ;; Selection and a group page belong to the old archive view.
                    (assoc-in [:project-sidebar :selected pid] #{})
                    (assoc-in [:project-sidebar :groups pid] [])
                    (assoc-in [:project-sidebar :group-total pid] 0)
                    (update-in [:project-sidebar :pages pid]
                               #(assoc %
                                  :request-id nil
                                  :group-offset 0
                                  :grouped []
                                  :error nil)))))

(reg-event-db
  :project-page-request
  (fn [db [_ pid request-id focus-index automatic? draft-ids]]
    (cond-> (update-in db
                       [:project-sidebar :pages pid]
                       #(cond-> (assoc %
                                  :error nil
                                  :request-id request-id) (not automatic?) (assoc :loading? true)
                          (and (some? draft-ids) (not= (set (:dirty %)) draft-ids)) (assoc :after
                                                                                      nil :history
                                                                                      [])
                          (some? draft-ids) (assoc :dirty draft-ids)))
      (some? focus-index)
      (assoc-in [:project-sidebar :index] focus-index))))

(reg-event-db
  :project-page-loaded
  (fn [db [_ pid request-id page group-page focus-index automatic?]]
    (if (= request-id (get-in db [:project-sidebar :pages pid :request-id]))
      (let [next-page
            (merge (get-in db [:project-sidebar :pages pid]) page {:loading? false :error nil})

            changes
            {:pages (assoc (get-in db [:project-sidebar :pages]) pid next-page)
             :groups (assoc (get-in db [:project-sidebar :groups]) pid (:groups group-page))
             :group-total (assoc (get-in db [:project-sidebar :group-total])
                            pid (:total group-page))}

            next-index
            (if automatic?
              (when-not (get-in db [:project-sidebar :search]) (projects/focused-index db changes))
              focus-index)]

        (cond-> (update db :project-sidebar merge changes)
          (some? next-index)
          (assoc-in [:project-sidebar :index] next-index)))
      db)))

(defn patch-session-rows
  "Apply `f` to the row of session `sid` in every row list of `page`. When `f`
   returns nil, the row leaves the page. Other rows stay as they are."
  [page sid f]
  (let [sid
        (str sid)

        step
        #(if (= sid (str (get % "id"))) (f %) %)]

    (cond-> page
      (seq (:sessions page))
      (update :sessions #(into [] (keep step) %))

      (seq (:grouped page))
      (update :grouped #(into [] (keep step) %))

      (seq (:awaiting page))
      (update :awaiting #(into [] (keep step) %))

      (map? (:current page))
      (update :current step))))

(defn status-row-patch
  "The row change that a fleet `session.status` frame states, as a row function.
   It copies only the fields that the frame carries."
  [frame]
  (fn [row]
    (cond-> row
      (contains? frame "is_live")
      (assoc "live" (boolean (get frame "is_live")))

      (contains? frame "is_awaiting_input")
      (assoc "is_awaiting_input" (boolean (get frame "is_awaiting_input")))

      (contains? frame "awaiting_input_count")
      (assoc "awaiting_input_count" (get frame "awaiting_input_count")))))

(defn session-page-ids
  "Ids of the loaded sidebar pages that show session `sid`."
  [db sid]
  (let [sid
        (str sid)

        shows?
        (fn [rows]
          (some #(= sid (str (get % "id"))) rows))]

    (into #{}
          (keep (fn [[pid page]]
                  (when (or (shows? (:sessions page))
                            (shows? (:grouped page))
                            (shows? (:awaiting page))
                            (= sid (str (get (:current page) "id"))))
                    pid)))
          (get-in db [:project-sidebar :pages]))))

(defn- patch-sidebar-rows
  [db sid f]
  (cond-> db
    (map? (get-in db [:project-sidebar :pages]))
    (update-in [:project-sidebar :pages] update-vals #(patch-session-rows % sid f))))

;; A rename shows at once in every loaded page, without a gateway read.
(reg-event-db :project-session-retitled
              (fn [db [_ sid title]]
                (patch-sidebar-rows db sid #(assoc % "title" title))))

;; A fleet `session.status` frame changes the row in place, without a gateway read.
(reg-event-db :project-session-status
              (fn [db [_ sid frame]]
                (patch-sidebar-rows db sid (status-row-patch frame))))

;; A fleet `session.deleted` frame removes the row from every loaded page.
(reg-event-db :project-session-removed
              (fn [db [_ sid]]
                (patch-sidebar-rows db sid (constantly nil))))

(reg-event-db :project-page-failed
              (fn [db [_ pid request-id focus-index]]
                (if (= request-id (get-in db [:project-sidebar :pages pid :request-id]))
                  (cond-> (update-in db
                                     [:project-sidebar :pages pid]
                                     assoc
                                     :loading? false
                                     :error "Load failed")
                    (some? focus-index)
                    (assoc-in [:project-sidebar :index] focus-index))
                  db)))

(reg-event-db :project-page-turn
              (fn [db [_ pid direction]]
                (let [path
                      [:project-sidebar :pages pid]

                      page
                      (get-in db path)

                      history
                      (vec (:history page))]

                  (case direction
                    :next
                    (if-let [cursor (:next-cursor page)]
                      (assoc-in db
                        path
                        (assoc page
                          :history (conj history (:after page))
                          :after cursor))
                      db)

                    :previous
                    (if (seq history)
                      (assoc-in db
                        path
                        (assoc page
                          :history (pop history)
                          :after (peek history)))
                      db)

                    db))))

(def archived-groups-page-size
  "How many archived groups one sidebar page holds. Live groups are never paged: a group
  gathers sessions, so every live group stays on screen. Only the archive, which keeps
  growing, steps through pages. The Companion app pages its archive by the same size."
  15)

(defn shelf-limit
  "The shelf depth one project read asks the gateway for: the deepest shelf the reader
  opened in project `pid`, never less than `projects/group-shelf-rows`."
  [db pid]
  (reduce max
          (long projects/group-shelf-rows)
          (map long (vals (get-in db [:project-sidebar :shelf-limits pid])))))

(reg-event-db :project-shelf-more
              (fn [db [_ pid gid]]
                (update-in db [:project-sidebar :shelf-limits pid gid]
                           #(+ (long (or % projects/group-shelf-rows))
                               (long projects/group-shelf-rows)))))

(reg-event-db :project-group-turn
              (fn [db [_ pid direction]]
                (if-not (true? (get-in db [:project-sidebar :group-archived? pid]))
                  ;; Live groups are never paged, so there is no page to turn.
                  db
                  (let [path
                        [:project-sidebar :pages pid :group-offset]

                        offset
                        (long (or (get-in db path) 0))

                        size
                        (long archived-groups-page-size)

                        total
                        (long (or (get-in db [:project-sidebar :group-total pid]) 0))

                        next-offset
                        (case direction
                          :previous
                          (max 0 (- offset size))

                          :next
                          (if (< (+ offset size) total) (+ offset size) offset)

                          offset)]

                    (assoc-in db path next-offset)))))

(reg-event-fx :select-project
              ;; Switching is ONLY a view change: no close, cancel, release or queue effects.
              (fn [db [_ pid specs build-id]]
                (let [db
                      (preallocate-project-tabs db specs)

                      tabs
                      (filterv #(= pid (:project-id %)) (:tabs db))

                      remembered
                      (get-in db [:project-active-tabs pid])

                      target
                      (or (when (= pid (:active-project-id db))
                            (some #(when (= (current-tab-id db) (:id %)) %) tabs))
                          (some #(when (= remembered (:id %)) %) tabs)
                          (first tabs))

                      db
                      (-> db
                          (assoc-in [:project-active-tabs (:active-project-id db)]
                                    (current-tab-id db))
                          (assoc-in [:project-sidebar :opening] nil))]

                  (if target
                    (activate-tab-fx db (:id target))
                    {:db (building-tab-db (assoc db :active-project-id pid) build-id false)}))))

(reg-event-db :order-project-tabs
              ;; Re-seat the tabs bound to a PROJECT so the strip reads in the
              ;; gateway's stored `project_position` order (`session-ids`). Only the
              ;; slots those tabs already occupy are rewritten, so tabs of another
              ;; project — and unbound/building ones — never move. Focus follows the
              ;; tab ENTRY, not its index, so re-seating never switches session.
              ;;
              ;; Startup mints the eagerly-resumed tab BEFORE the member list is
              ;; known, so without this the strip is "startup tab first, rest in
              ;; stored order" and the follow-up persist rewrites `project_position`
              ;; to match — rotating the tab order by one on EVERY relaunch.
              (fn [db [_ session-ids]]
                (let [entries
                      (vec (:tabs db))

                      rank
                      (into {}
                            (map-indexed (fn [i sid]
                                           [(str sid) i]))
                            (distinct (map str session-ids)))

                      sid-of
                      (fn [entry]
                        (some-> (tab-session-id db (:id entry))
                                str))

                      member?
                      (fn [entry]
                        (contains? rank (sid-of entry)))

                      slots
                      (vec (keep-indexed (fn [i entry]
                                           (when (member? entry) i))
                                         entries))

                      ordered
                      (vec (sort-by (comp rank sid-of) (filterv member? entries)))]

                  (if (< (count slots) 2)
                    db
                    (assoc db
                      :tabs (reduce (fn [es [i entry]]
                                      (assoc es i entry))
                                    entries
                                    (map vector slots ordered)))))))

(reg-event-db :mark-tab-loading
              ;; Flip a tab's `:loading?` while its PENDING transcript hydrates on a
              ;; worker (screen.clj's hydrate-pending-tab!): the spinner shows and any
              ;; Enter queues into `:pending-sends` (`:send-message` enqueues when
              ;; `:loading?`) instead of hitting a nil session. Mirrors
              ;; `:open-building-tab`'s loading shape; the `:open-session-tab` pending
              ;; bind (or `:tab-hydration-failed`) clears it.
              (fn [db [_ tab-id on?]]
                (update-tab db
                            tab-id
                            (fn [w]
                              (if on?
                                (assoc w
                                  :loading? true
                                  :progress (or (:progress w) {:iterations []})
                                  :turn-start-ms (or (:turn-start-ms w) (System/currentTimeMillis)))
                                (clear-active-turn-state w))))))

(reg-event-db :tab-hydration-failed
              ;; The lazy transcript load for a PENDING tab failed (session deleted
              ;; elsewhere / gateway hiccup). Drop the pending marker + session binding
              ;; so the input loop doesn't retry forever, leaving a plain empty tab the
              ;; user can close.
              (fn [db [_ tab-id]]
                (-> db
                    (update :tabs
                            (fn [es]
                              (mapv #(if (= (:id %) tab-id) (dissoc % :pending? :session-id) %)
                                    es)))
                    (update-tab tab-id clear-active-turn-state))))

(reg-event-db :title-loading
              ;; Host auto-title generation started (true) or ended (false). Drives the
              ;; header spinner on the active tab's title. `:set-title` also clears it so
              ;; the spinner stops the instant a real title lands.
              (fn [db [_ loading?]]
                (assoc db :title-loading? (boolean loading?))))

(reg-event-db :toggle-help
              ;; Flip the Ctrl+H / F1 keyboard-shortcut overlay. Pure render flag —
              ;; `components/help-overlay!` paints it when `:help-open?` is set.
              (fn [db _]
                (-> db
                    (update :help-open? not)
                    (assoc :tasks-open? false
                           :help-scroll 0))))

(reg-event-db :toggle-tasks
              ;; F2 context panel REMOVED — this is an inert no-op kept only so the
              ;; (now-unreachable) input-dispatch sites in screen.clj don't throw on an
              ;; unregistered event. `:tasks-open?` is never set, so nothing paints.
              (fn [db _]
                db))

(reg-event-db :close-overlays
              ;; Force every render-flag overlay shut. Dispatched before opening a
              ;; modal dialog (e.g. F4 resources) so only ONE dialog is ever on
              ;; screen — the F2 context / F1 help panels can't bleed around the
              ;; modal box.
              (fn [db _]
                (assoc db
                  :help-open? false
                  :tasks-open? false
                  :help-scroll 0)))

(reg-event-db :ctx-scroll-by
              ;; Scroll the F2 context panel by `delta` rows, clamped to [0, the last
              ;; paint's :ctx-scroll-max]. Callers bump :render-version separately so the
              ;; otherwise-still overlay repaints.
              (fn [db [_ delta]]
                (let [maxs
                      (long (or (:ctx-scroll-max db) 0))

                      cur
                      (long (or (:ctx-scroll db) 0))]

                  (assoc db :ctx-scroll (max 0 (min maxs (+ cur (long delta))))))))

(reg-event-db :toggle-fact-files
              ;; Fold/unfold the file list under a fact's `◈ N files` meta row in
              ;; the F2 context panel. `:expanded-facts` is a set of fact keys
              ;; (as strings); clicking the glyph flips membership. Callers bump
              ;; :render-version separately so the otherwise-still overlay repaints.
              (fn [db [_ fact-key]]
                (let [k
                      (str fact-key)

                      cur
                      (set (:expanded-facts db))]

                  (assoc db :expanded-facts (if (contains? cur k) (disj cur k) (conj cur k))))))

(reg-event-db :set-ctx-scroll-max
              ;; Record the F2 panel's max scroll offset (computed during paint) so the
              ;; scroll event can clamp. Pure assoc — does NOT bump render-version.
              (fn [db [_ maxs]]
                (assoc db :ctx-scroll-max (long (or maxs 0)))))

(reg-event-db :help-scroll-by
              ;; Scroll the F1 help overlay by `delta` rows, clamped to [0, the last
              ;; paint's :help-scroll-max]. Mirrors :ctx-scroll-by; callers bump
              ;; :render-version separately so the otherwise-still overlay repaints.
              (fn [db [_ delta]]
                (let [maxs
                      (long (or (:help-scroll-max db) 0))

                      cur
                      (long (or (:help-scroll db) 0))]

                  (assoc db :help-scroll (max 0 (min maxs (+ cur (long delta))))))))

(reg-event-db :set-help-scroll-max
              ;; Record the F1 help overlay's max scroll offset (computed during paint)
              ;; so the scroll event can clamp. Pure assoc — does NOT bump render-version.
              (fn [db [_ maxs]]
                (assoc db :help-scroll-max (long (or maxs 0)))))

(reg-event-db :set-ctx-panel
              ;; F2 context panel REMOVED — inert no-op (kept so the turn-runner's
              ;; dispatch sites don't throw on an unregistered event). No cache.
              (fn [db _]
                db))

(defn tab-id-for-session
  "Resolve a session-id string to its tab id. The active tab's session lives
   at the db root; background tabs' sessions live in `:tab-locals`."
  [db session-id]
  (when-let [sid (some-> session-id
                         str)]
    (let [active-id (current-tab-id db)]
      (or (when (= sid
                   (some-> db
                           :session
                           :id
                           str))
            active-id)
          (some #(when (= sid (tab-session-id db (:id %))) (:id %)) (:tabs db))))))

(reg-event-db :set-title
              ;; `title` lands on a specific tab. With no `arg` we target the active tab
              ;; (legacy callers). With a session-id `arg` — what the title listener now
              ;; passes for EVERY session, focused or not — we resolve the owning tab and
              ;; relabel it directly, so a background session's title updates live without
              ;; the user opening the tab. An unresolvable arg is a no-op.
              (fn [db [_ title arg]]
                (let [active-id
                      (current-tab-id db)

                      target-id
                      (if arg (tab-id-for-session db arg) active-id)]

                  (cond-> db
                    (= target-id active-id)
                    (assoc :title
                      title :title-loading?
                      false)

                    (and target-id (not= target-id active-id))
                    (assoc-in [:tab-locals target-id :title] title)

                    target-id
                    (update :tabs
                            (fn [entries]
                              (mapv (fn [entry]
                                      (cond-> entry
                                        (= (:id entry) target-id)
                                        (assoc :label (label-from-title title (:label entry)))))
                                    entries)))))))

(reg-event-db
  :update-input
  (fn [db [_ new-input]]
    ;; A subagent session has no prompt: its leader gives it work.
    (if (keymap/subagent-session? db)
      db
      ;; `:slash-command-hidden?` means "this buffer is not the user
      ;; typing a slash": a tab-completed command, or a line RECALLED
      ;; from the ↑ ring. Editing keeps it shut while the line is still
      ;; a slash — the palette would only be in the way — and leaving
      ;; slash-land (or `:reset-input`) arms it again.
      (let [text
            (input/input->text new-input)

            kept
            (filterv (fn [{:keys [image-number]}]
                       (or (nil? image-number)
                           (str/includes? text (input/image-reference image-number))))
              (:attachments db))

            ;; An unchanged vector stays identical, so a keystroke keeps the
            ;; cheap input-only frame.
            attachments
            (if (and (vector? (:attachments db)) (= (count kept) (count (:attachments db))))
              (:attachments db)
              kept)]

        (cond-> (assoc db
                  :input new-input
                  :attachments attachments
                  :attachment-index (min (long (or (:attachment-index db) 0))
                                         (max 0 (dec (count attachments))))
                  :attachment-focus? (boolean (and (:attachment-focus? db) (seq attachments))))
          (and (nil? (:input-history-index db)) (str/blank? text) (empty? attachments))
          (dissoc :queue-edit-position)

          (not-any? :image-number attachments)
          (assoc :image-counter 0)

          (not (str/starts-with? (str/triml text) "/"))
          (assoc :slash-command-hidden? false))))))

(reg-event-db :set-attachment-capabilities
              (fn [db [_ capabilities]]
                (assoc db :attachment-capabilities capabilities)))

(reg-event-db
  :apply-attachment-intake
  (fn [db [_ result]]
    (let [{:keys [attachments counter tokens]}
          (reduce (fn [{:keys [counter] :as result} attachment]
                    (if (and (str/starts-with? (or (:media-type attachment) "") "image/")
                             (nil? (:image-number attachment)))
                      (let [number (inc (long counter))]
                        (-> result
                            (assoc :counter number)
                            (update :attachments conj (assoc attachment :image-number number))
                            (update :tokens conj (input/image-reference number))))
                      (update result :attachments conj attachment)))
                  {:attachments []
                   :counter (reduce max
                                    (long (or (:image-counter db) 0))
                                    (input/image-reference-numbers (input/input->text (:input db))))
                   :tokens []}
                  (:attachments result))

          last-index
          (max 0 (dec (count attachments)))]

      (cond-> (assoc db
                :attachments attachments
                :image-counter counter
                :attachment-feedback (vec (:rejected result))
                :attachment-index (min (long (or (:attachment-index db) 0)) last-index)
                :attachment-focus? (boolean (and (:attachment-focus? db) (seq attachments))))
        (seq tokens)
        (update :input #(input/paste-text (or % (input/empty-input)) (str/join " " tokens)))))))

(reg-event-db :focus-attachments
              (fn [db _]
                (cond-> db
                  (seq (:attachments db))
                  (assoc :attachment-focus?
                    true :attachment-index
                    (min (long (or (:attachment-index db) 0)) (dec (count (:attachments db))))))))

(reg-event-db :blur-attachments
              (fn [db _]
                (assoc db :attachment-focus? false)))

(reg-event-db
  :move-attachment-focus
  (fn [db [_ delta]]
    (let [n (count (:attachments db))]
      (if (pos? n)
        (assoc db :attachment-index (mod (+ (long (or (:attachment-index db) 0)) (long delta)) n))
        db))))

(reg-event-db :remove-attachment
              (fn [db [_ attachment-id]]
                (let [attachment
                      (first (filter #(= attachment-id (:id %)) (:attachments db)))

                      attachments
                      (composer-attachments/remove-attachment (:attachments db) attachment-id)

                      last-index
                      (max 0 (dec (count attachments)))

                      new-input
                      (if-let [number (:image-number attachment)]
                        (input/remove-input-token (:input db) (input/image-reference number))
                        (:input db))]

                  (cond-> (assoc db
                            :input new-input
                            :attachments attachments
                            :attachment-index (min (long (or (:attachment-index db) 0)) last-index)
                            :attachment-focus? (boolean (and (:attachment-focus? db)
                                                             (seq attachments))))
                    (and (:queue-edit-position db)
                         (nil? (:input-history-index db))
                         (empty? attachments)
                         (str/blank? (input/input->text new-input)))
                    (dissoc :queue-edit-position)

                    (not-any? :image-number attachments)
                    (assoc :image-counter 0)))))

(reg-event-db :hide-slash-command-suggestions
              (fn [db _]
                (assoc db :slash-command-hidden? true)))

(reg-event-db :move-slash-command-selection
              (fn [db [_ delta total]]
                (assoc db
                  :slash-command-index (slash/move-index (:slash-command-index db) delta total))))

(defn- text->input-state
  [text]
  (let [lines
        (vec (or (seq (str/split (or text "") #"\n" -1)) [""]))

        crow
        (dec (count lines))

        ccol
        (count (nth lines crow))]

    {:lines lines :crow crow :ccol ccol}))

(defn- append-input-text
  [current text]
  (let [current-text
        (input/input->text current)

        next-text
        (or text "")]

    (cond (str/blank? current-text) next-text
          (str/blank? next-text) current-text
          :else (str current-text "\n" next-text))))

(defn- apply-external-input
  [workspace op text]
  (let [current
        (:input workspace)

        next
        (case op
          :replace
          (text->input-state text)

          :append
          (text->input-state (append-input-text current text))

          :insert
          (input/paste-text current (or text ""))

          current)]

    (assoc workspace
      :input next
      :input-history-index nil
      :input-history-draft nil
      :slash-command-index 0
      :slash-command-hidden? false)))

(reg-event-fx :external-input
              (fn [db [_ op text workspace-id source]]
                (let [db'
                      (update-tab db workspace-id #(apply-external-input % op text))

                      active-id
                      (current-tab-id db')

                      ;; An ARMED conversation SENDS what it just heard. Making the human reach for
                      ;; Enter after speaking is exactly the ceremony the mode exists to remove.
                      ;;
                      ;; Only the ACTIVE tab auto-submits, so the tab's state IS the db root here:
                      ;; `:reset-input` clears the root, and submitting a BACKGROUND tab would fire
                      ;; its text while leaving the words sitting in its editor.
                      submit?
                      (boolean (and (= :voice/input source)
                                    (= active-id (or workspace-id active-id))
                                    (:voice-conversation? db')
                                    (:session db')
                                    ;; Same rule as Enter: a turn being cancelled takes no new intent.
                                    (not (:cancelling? db'))
                                    (not (str/blank? (input/input->text (:input db'))))))]

                  (cond-> {:db db'}
                    submit?
                    (assoc :fx
                      [[:dispatch
                        [(if (:loading? db') :enqueue-message :send-message)
                         (input/input->text (:input db')) active-id {:reset-input? true}]]])))))

(reg-event-db
  :channel-status-set
  (fn [db [_ id status]]
    (assoc-in db [:channel-status id] (assoc status :updated-at-ms (System/currentTimeMillis)))))

(reg-event-db :channel-status-clear
              (fn [db [_ id]]
                (update db :channel-status dissoc id)))

(reg-event-db :channel-status-clear-if-until
              (fn [db [_ id until]]
                (if (= until (get-in db [:channel-status id :until]))
                  (update db :channel-status dissoc id)
                  db)))

(reg-event-fx :toggle-voice-conversation
              ;; The voice MODE, not a setting. `speech` used to be a machine-wide feature toggle,
              ;; which could never answer the only question anyone asks - should THIS conversation
              ;; talk back - and left the TUI with no way to hold one at all.
              (fn [db _]
                (let [armed? (not (:voice-conversation? db))]
                  {:db (sync-voice-conversation-status (assoc db :voice-conversation? armed?))
                   :fx (cond-> [[:notify
                                 (if armed?
                                   "Voice conversation on - answers are spoken here"
                                   "Voice conversation off") :info settings-notification-ttl-ms]]
                         ;; Disarming SILENCES: the answer already playing is part of the
                         ;; conversation being ended, not a recording to sit through.
                         (not armed?)
                         (conj [:stop-speaking]))})))

(defn- session-target-tab
  "The tab a surface raised for session `sid` is allowed to appear on.

   A human-input request PARKS EXACTLY ONE SESSION and a live view REPORTS ON
   exactly one, so each is shown on that session's tab and on no other.
   `:not-here` means the session belongs to a tab this terminal is not showing —
   another tab's daemon run, or a session open somewhere else entirely — and the
   surface is dropped rather than dumped on whatever tab the operator happened to
   be looking at. One that names no session at all was built locally (raised
   before a session was bound) and stays on the current tab.

   The ACTIVE tab is matched against the db root's own `:session` rather than
   through `tab-id-for-session`, because a terminal showing a single session has
   no `:tabs` entry to resolve an id to."
  [db sid]
  (let [sid
        (some-> sid
                str
                str/trim
                not-empty)

        root-sid
        (some-> db
                :session
                :id
                str
                not-empty)]

    (cond (nil? sid) (current-tab-id db)
          (= sid root-sid) (current-tab-id db)
          :else (or (tab-id-for-session db sid) :not-here))))

(def background-settle-ms
  "A call that the block waits for shows only after this long, so a quick Bash command never blinks in."
  3000)

(defn background-rows
  "Background work: a detached Task at once, a waited-for call after `background-settle-ms`.
   The agent dock shows the subagents."
  [rows now]
  (filterv #(and (not= "subagent" (get % "kind"))
                 (or (true? (get % "detached"))
                     (when-let [start (get % "started_at")]
                       (>= (- (long now) (long start)) (long background-settle-ms)))))
           rows))

(defn background-task-cancelling?
  "True after a stop request for `row`, from this client or from another one."
  [pending row]
  (boolean (or (contains? pending (get row "id")) (get row "cancel_reason"))))

(defn background-task-dock
  "The background work of the active session: the rows it shows, and the running subagents
   that stop all also stops. Nil when it shows no row, and in a subagent session: the leader
   owns the work of its subagents."
  ([db] (background-task-dock db (System/currentTimeMillis)))
  ([db now]
   (let [sid (str (get-in db [:session :id]))
         {:keys [rows pending]} (get-in db [:background-tasks sid])
         shown (background-rows rows now)]
     (when (and (seq shown) (not= "subagent" (get-in db [:session :agent :role])))
       {:sid sid :rows shown :count (count shown)
        :agents (filterv #(= "subagent" (get % "kind")) rows)
        :pending (or pending #{})
        :live-view-ids (set (map lv/view-id (:live-views db)))}))))

(defn- apply-background-task-event
  [held {:keys [task seq event-type]}]
  (if (and held (integer? seq) (> (long seq) (long (or (:seq held) -1))))
    (let [rows (:rows held)
          id (get task "id")
          running? (= "running" (get task "state"))
          index (first (keep-indexed #(when (= id (get %2 "id")) %1) rows))
          next-rows (cond
                      (or (= "task.ended" event-type) (not running?))
                      (filterv #(not= id (get % "id")) rows)
                      (some? index) (assoc rows index task)
                      :else (conj rows task))]
      (cond-> (assoc held :seq seq :rows next-rows)
        (not running?) (update :pending disj id)))
    held))

(reg-event-db :sync-background-tasks
              (fn [db [_ sid {:keys [tasks task-seq task seq] :as chunk}]]
                (let [path [:background-tasks (str sid)]
                      held (get-in db path)
                      for-session? #(= (str sid) (get % "session_id"))
                      changes (:awaiting-detail held)]
                  (cond
                    (= :not-here (session-target-tab db sid)) db
                    (vector? tasks)
                    (if (and (nil? changes) (< (long (or task-seq -1)) (long (or (:seq held) -1))))
                      db
                      (let [rows (filterv #(and (for-session? %) (= "running" (get % "state"))) tasks)
                            snapshot (assoc (dissoc held :pending :awaiting-detail)
                                       :rows rows :seq (or task-seq -1))]
                        (assoc-in db path (reduce apply-background-task-event snapshot
                                                  (sort-by :seq (vals changes))))))
                    (and (integer? seq) (for-session? task))
                    (let [state (apply-background-task-event held chunk)]
                      (if (some? state)
                        (assoc-in db path (cond-> state
                                           (and changes (not= state held))
                                           (assoc-in [:awaiting-detail (get task "id")] chunk)))
                        db))
                    :else db))))

(reg-event-fx :stop-all-background
              (fn [db [_ sid]]
                (let [{:keys [rows agents pending] active-sid :sid} (background-task-dock db)
                      targets (remove #(background-task-cancelling? pending %) (concat rows agents))]
                  (if (= sid active-sid)
                    {:db (update-in db [:background-tasks sid :pending] (fnil into #{}) (map #(get % "id") targets))
                     :fx (mapv #(vector :gateway-cancel-background-task sid (get % "id") (get % "name") %) targets)}
                    {:db db}))))

(reg-event-fx :cancel-background-task
              (fn [db [_ sid id]]
                (let [{:keys [rows pending] active-sid :sid} (background-task-dock db)
                      row (some #(when (= id (get % "id")) %) rows)]
                  (if (and row (= sid active-sid) (not (background-task-cancelling? pending row)))
                    {:db (update-in db [:background-tasks sid :pending] (fnil conj #{}) id)
                     :fx [[:gateway-cancel-background-task sid id (get row "name") row]]}
                    {:db db}))))

(reg-event-fx :background-task-cancel-reply
              (fn [db [_ sid id name {:keys [outcome before row] :as result}]]
                (let [path [:background-tasks sid]
                      held (get-in db path)
                      idx (first (keep-indexed #(when (= id (get %2 "id")) %1) (:rows held)))
                      current (get (:rows held) idx)]
                  (if (or (nil? idx) (= :accepted outcome))
                    {:db db}
                    (let [rows (if (and (= current before) (contains? result :row))
                                 (if (= "running" (get row "state"))
                                   (assoc (:rows held) idx row)
                                   (filterv #(not= id (get % "id")) (:rows held)))
                                 (:rows held))]
                      (cond-> {:db (assoc-in db path
                                            (-> held (assoc :rows rows) (update :pending disj id)))}
                        (and (= :failed outcome) (not (get current "cancel_reason")))
                        (assoc :fx [[:notify (str "Could not cancel " name) :warn 3000]])))))))

(defn- task-cancel-refused
  [sid id before]
  (let [result {:outcome :refused :before before}]
    (try (assoc result :row (vis/get-task sid id))
         (catch Exception _ result))))

(reg-fx :gateway-cancel-background-task
        (fn [sid id name before]
          (vis/worker-future "tui-cancel-background-task"
                             #(let [result (try (if (true? (get (vis/cancel-task! sid id) "requested"))
                                                  {:outcome :accepted}
                                                  (task-cancel-refused sid id before))
                                                (catch Exception e
                                                  (if (= "task-not-found" (get-in (ex-data e) [:body "error" "type"]))
                                                    {:outcome :refused :before before :row nil}
                                                    {:outcome :failed})))]
                                (dispatch [:background-task-cancel-reply sid id name result])))))

(defn- human-input-target-tab
  "The tab `form` is allowed to appear on — [[session-target-tab]] for `watched-sid`,
   the session whose stream delivered the form, else for the session of the request.
   The leader receives a Council child's form, so the leader's tab shows it."
  [db form watched-sid]
  (session-target-tab db (or watched-sid (get-in form [:request :session-id]))))

(defn- open-human-input
  "Install `form` in ONE tab's db half. IDEMPOTENT BY REQUEST ID: one request
   reaches a tab twice whenever the run parks in THIS process — once on the
   in-process `:tui` channel bus, once as the gateway's `view.open`
   session event (which is the only route when the run parks in the serve
   daemon). Opening the same form twice would leave a zombie behind the
   answered one."
  [db form]
  (let [rid
        (get-in form [:request :id])

        same?
        #(and rid (= rid (get-in % [:request :id])))]

    (cond (same? (:human-input db)) db
          (some same? (:human-input-queue db)) db
          (:human-input db) (update db :human-input-queue (fnil conj []) form)
          :else (assoc db :human-input form))))

(defn- note-human-input-change
  [db request-id op]
  (if (:human-input-read db) (assoc-in db [:human-input-read :changes request-id] op) db))

(reg-event-db :human-input-open
              (fn [db [_ form watched-sid]]
                (let [target (human-input-target-tab db form watched-sid)]
                  (if (= :not-here target)
                    db
                    (update-tab db
                                target
                                #(-> %
                                     (open-human-input form)
                                     (note-human-input-change (get-in form [:request :id])
                                                              :open)))))))

(reg-event-db
  :human-input-read
  (fn [db [_ sid token]]
    (let [target (session-target-tab db sid)]
      (if (= :not-here target)
        db
        (update-tab db target #(assoc % :human-input-read {:token token :changes {}}))))))

(defn- reconcile-human-input
  [{:keys [human-input human-input-queue human-input-read] :as db} token forms]
  (if-not (= token (:token human-input-read))
    db
    (let [db (assoc db :human-input-read nil)]
      (if (nil? forms)
        db
        (let [request-id #(get-in % [:request :id])
              held (into [] (remove nil?) (cons human-input human-input-queue))
              by-id (into {} (map (juxt request-id identity)) held)
              changes (:changes human-input-read)
              listed-ids (into #{} (map request-id) forms)
              pending (into (into []
                                  (comp (remove #(= :close (changes (request-id %))))
                                        (map #(get by-id (request-id %) %)))
                                  forms)
                            (filter #(let [id (request-id %)] (and (= :open (changes id))
                                                                   (not (listed-ids id)))))
                            held)]

          (assoc db
            :human-input (first pending)
            :human-input-queue (vec (rest pending))))))))

(reg-event-db
  :human-input-read-result
  (fn [db [_ sid token forms]]
    (let [target (session-target-tab db sid)]
      (if (= :not-here target) db (update-tab db target #(reconcile-human-input % token forms))))))

(reg-event-db :human-input-form
              (fn [db [_ form watched-sid]]
                (let [target (human-input-target-tab db form watched-sid)]
                  (if (= :not-here target)
                    db
                    (update-tab db
                                target
                                #(if (= (get-in form [:request :id])
                                        (get-in % [:human-input :request :id]))
                                   (assoc % :human-input form)
                                   %))))))

(defn- close-human-input
  "Drop `request-id` from ONE tab's db half, promoting the next queued form."
  [db request-id]
  (let [front-id
        (get-in db [:human-input :request :id])

        db
        (note-human-input-change db (or request-id front-id) :close)

        queue
        (:human-input-queue db)]

    (if (or (nil? request-id) (= request-id front-id))
      (assoc db
        :human-input (first queue)
        :human-input-queue (vec (rest queue)))
      (assoc db
        :human-input-queue (into [] (remove #(= request-id (get-in % [:request :id]))) queue)))))

(reg-event-db :human-input-close
              (fn [db [_ request-id]]
                ;; A settle reaches every surface, and the form it settles may be
                ;; parked on a BACKGROUND tab, so a close is looked for in every
                ;; tab. An UNADDRESSED close (nil id) still means "the dialog in
                ;; front of me" and touches the active tab alone.
                (let [db (close-human-input db request-id)]
                  (if request-id
                    (reduce (fn [acc tab-id]
                              (update-tab acc tab-id #(close-human-input % request-id)))
                            db
                            (remove #(= % (current-tab-id db)) (map :id (:tabs db))))
                    db))))

;;; ── Live views ──────────────────────────────────────────────────────────────
;;
;; A live view is the form's twin and its opposite: the form PARKS the run and
;; owns the keyboard until it is answered, the view REPORTS while the run keeps
;; going and takes nothing from the composer but the wheel. Its pane model is
;; `live-view`'s, and every transition below is one of that namespace's pure
;; functions applied INSIDE the `swap!` — patches land on the channel thread
;; while the human scrolls on the input thread, so a read-modify-write outside
;; the atom would silently drop rows.

(defn- across-tabs
  "Apply `f` to EVERY tab's db half — the active one at the db root, each
   background one through its snapshot.

   A live view is addressed by view id alone: the patch that grows it and the
   close that ends it arrive on the channel with no idea which tab mounted it,
   and the tab that did may not be the one in front."
  [db f]
  (reduce (fn [acc tab-id]
            (update-tab acc tab-id f))
          (f db)
          (remove #(= % (current-tab-id db)) (map :id (:tabs db)))))

(defn- update-live-pane
  "Apply `f` to the pane `view-id` names, wherever it is mounted. A view id that
   matches nothing is left alone: a close still arrives for a view this terminal
   never mounted (another tab's daemon run, a session opened elsewhere)."
  [db view-id f]
  (across-tabs db
               (fn [w]
                 (cond-> w
                   (some #(= view-id (lv/view-id %)) (:live-views w))
                   (update :live-views
                           (fn [panes]
                             (mapv #(if (= view-id (lv/view-id %)) (f %) %) panes)))))))

(defn- upsert-run-row
  "Place one transcript receipt on the assistant message that owns its form.

   File the row when a view opens so it survives turn completion. A later close
   updates that same message even when another turn has started."
  [workspace pane]
  (let [messages
        (vec (:messages workspace))

        row
        (lv/run-row pane)

        idx
        (or (first (keep-indexed (fn [i message]
                                   (when (some #(= (:view-id row) (:view-id %)) (:runs message)) i))
                                 messages))
            (last (keep-indexed (fn [i message]
                                  (when (= :assistant (:role message)) i))
                                messages)))]

    (if-not idx
      workspace
      (assoc workspace
        :messages (update-in messages
                             [idx :runs]
                             (fn [runs]
                               (let [runs (vec (or runs []))]
                                 (if (some #(= (:view-id row) (:view-id %)) runs)
                                   (mapv #(if (= (:view-id row) (:view-id %)) row %) runs)
                                   (conj runs row)))))))))

(defn- mount-app-view
  "Keep app attachment `view` for the app surface, one copy for each view id. A
   newer copy wins. The owner state of the last `view.open` always wins: a restart
   marks the app stale, and an adopting open makes it live again. A summary
   (`:is-summary`: the app without its body) never replaces a body. At the seq of
   the held copy it gives the state of the app and the copy keeps its body. A newer
   summary gives the state too, and the copy keeps its body and its seq. A newer
   summary, or a summary with no held body, marks the app for a read."
  [workspace view]
  (update-in
    workspace
    [:app-views (:id view)]
    (fn [held]
      (let [held-seq
            (long (or (get-in held [:view :seq]) 0))

            seq
            (long (or (:seq view) 0))

            behind
            (long (or (:behind-seq held) 0))

            owner-state
            #(cond-> (dissoc % :is-stale :is-reconnectable) (:is-stale view) (assoc :is-stale true)
               (:is-reconnectable view) (assoc :is-reconnectable true))

            with-body
            #(merge (dissoc view :is-summary) (select-keys (:view held) %))]

        (cond (and held (> held-seq seq)) (update held :view owner-state)
              ;; A frame that came during the read can be newer than the copy that was read.
              (not (:is-summary view)) (if (< seq behind)
                                         {:view view :is-gap true :behind-seq behind}
                                         {:view view :is-gap false})
              (or (nil? held) (get-in held [:view :is-summary]))
              {:view view :is-gap true :behind-seq (max seq behind)}
              (= held-seq seq) (assoc held :view (with-body view-spec/live-summary-omitted-keys))
              :else (assoc held
                      :view (with-body (conj (vec view-spec/live-summary-omitted-keys) :seq))
                      :is-gap true
                      :behind-seq (max seq behind)))))))

(defn- behind-app-view
  "Mark held app `view-id` for a read when its copy is behind `seq`."
  [workspace view-id seq]
  (let [newest
        (long (or seq 0))

        held
        (get-in workspace [:app-views view-id])]

    (if (and held (< (long (or (get-in held [:view :seq]) 0)) newest))
      (assoc-in workspace
        [:app-views view-id]
        (assoc held
          :is-gap true
          :behind-seq (max newest (long (or (:behind-seq held) 0)))))
      workspace)))

(defn- patch-app-view
  "Apply a contiguous frame to a held app or mark the copy for a read."
  [workspace patch first-seq]
  (if-let [{:keys [view is-gap]} (get-in workspace [:app-views (:view-id patch)])]
    (case (lv/patch-position view first-seq (:seq patch))
      :held
      workspace

      :next
      (if (or is-gap (:is-summary view))
        (behind-app-view workspace (:view-id patch) (:seq patch))
        (try (assoc-in workspace
               [:app-views (:view-id patch) :view]
               (:view (lv/patched (lv/opened view) patch)))
             (catch clojure.lang.ExceptionInfo _
               (behind-app-view workspace (:view-id patch) (:seq patch)))))

      :read
      (behind-app-view workspace (:view-id patch) (:seq patch)))
    workspace))

(defn- close-app-view
  "Mark app `view-id` closed in every tab that holds it. It stays readable."
  [db view-id]
  (across-tabs db
               (fn [w]
                 (cond-> w
                   (get-in w [:app-views view-id])
                   (assoc-in [:app-views view-id :view :is-closed] true)))))

(defn- mount-live-pane
  [workspace view]
  (if (some #(= (:id view) (lv/view-id %)) (:live-views workspace))
    workspace
    (let [pane (lv/opened view)]
      ;; Only an inline view files a transcript receipt; a panel view lives beside it.
      (cond-> (update workspace :live-views (fnil conj []) pane)
        (= :inline (lv/placement pane))
        (upsert-run-row pane)))))

(reg-event-db :live-view-open
              ;; Owner matching happens during rendering, after Activity rows can arrive.
              ;; Never infer ownership from the most recently executing form.
              (fn [db [_ view]]
                (let [target (session-target-tab db (:session-id view))]
                  (cond (= :not-here target) db
                        (= :attachment (:placement view))
                        (update-tab db target #(mount-app-view % view))
                        :else (update-tab db target #(mount-live-pane % view))))))

(defn- retain-live-dialog-state
  [{:keys [view dialog-state] :as pane}]
  (if dialog-state
    (let [state (lv/retain-dialog-dismissals view dialog-state)]
      (if (= (:dialog-id state) (:id (lv/open-dialog view state)))
        (assoc pane :dialog-state state)
        (if (seq (:closed-dialogs state))
          (assoc pane :dialog-state (select-keys state [:closed-dialogs]))
          (dissoc pane :dialog-state))))
    pane))

(defn- patch-live-pane
  [pane patch first-seq]
  (let [behind (fn []
                 (assoc pane
                   :is-gap true
                   :behind-seq (max (long (or (:behind-seq pane) 0)) (long (:seq patch)))))]
    (if (lv/settled? pane)
      pane
      (case (lv/patch-position (:view pane) first-seq (:seq patch))
        :held
        pane

        :read
        (behind)

        :next
        (if (:is-gap pane)
          (behind)
          (try (retain-live-dialog-state (lv/patched pane patch))
                (catch clojure.lang.ExceptionInfo _ (behind))))))))

(reg-event-db :live-dialog-state
              (fn [db [_ view-id dialog-state]]
                (update-live-pane db view-id
                                  #(retain-live-dialog-state (assoc % :dialog-state dialog-state)))))

(reg-event-db :live-view-patch
              (fn [db [_ patch first-seq]]
                (update-live-pane (across-tabs db #(patch-app-view % patch first-seq))
                                  (:view-id patch)
                                  #(patch-live-pane % patch first-seq))))

(defn- load-live-pane
  [pane view]
  (if (or (lv/settled? pane)
          (< (long (:seq view)) (long (get-in pane [:view :seq] 0))))
    pane
    (retain-live-dialog-state
      (cond-> (assoc pane :view view)
        (>= (long (:seq view)) (long (or (:behind-seq pane) 0)))
        (dissoc :is-gap :behind-seq)))))

(reg-event-db :live-pane-loaded
              (fn [db [_ view]]
                (update-live-pane db (:id view) #(load-live-pane % view))))

(reg-event-db :app-view-behind
              ;; An elided `view.patch`: the gateway left out a large patch of an app.
              (fn [db [_ view-id last-seq]]
                (across-tabs db #(behind-app-view % view-id last-seq))))

(reg-event-db :live-view-close
              ;; The verdict is the RUN's answer, not the pane's: the extension reads
              ;; it, the record keeps it, and the band gives its BODY back to the
              ;; transcript the moment the view ends.
              ;;
              ;; What the view leaves behind is a ROW OF THE TRANSCRIPT — one per run,
              ;; in the turn that watched it, exactly where an artifact of that turn
              ;; is read. Nothing is retired: a second finished run erasing the first
              ;; is what made a watched log unreachable, and the band keeping one line
              ;; forever is what made a finished run look like it was still going.
              (fn [db [_ view-id result session-id]]
                (across-tabs (close-app-view db view-id)
                             (fn [w]
                               ;; A close reaches a tab TWICE whenever the view was opened in
                               ;; this process — the in-process bus and the journalled session
                               ;; event — and settling a second time would file the run's
                               ;; transcript row twice.
                               (if-let [pane (first (filter #(and (= view-id (lv/view-id %))
                                                                  (not (lv/settled? %)))
                                                            (:live-views w)))]
                                 (if (= :inline (lv/placement pane))
                                   (let [settled (lv/settled pane result)]
                                     (-> w
                                         (update :live-views
                                                 (fn [panes]
                                                   (mapv #(if (= view-id (lv/view-id %)) settled %)
                                                         panes)))
                                         (upsert-run-row settled)))
                                   ;; A closed panel view leaves the panel: it has no receipt.
                                   (-> w
                                       (update :pane-close-revision (fnil inc 0))
                                       (update :live-views
                                               (fn [panes]
                                                 (filterv #(not= view-id (lv/view-id %)) panes)))))
                                 ;; The close can arrive while a view read is in progress.
                                 (cond-> w
                                   (and session-id (= (str session-id) (str (get-in w [:session :id]))))
                                   (update :pane-close-revision (fnil inc 0))))))))

(reg-event-db :app-view-loaded
              ;; A full read of one app view, after a seq gap or an action ack.
              (fn [db [_ view]]
                (let [target (session-target-tab db (:session-id view))]
                  (if (= :not-here target) db (update-tab db target #(mount-app-view % view))))))

(defn- on-global-apps
  "Apply `f` to the global apps held as a workspace: `{:app-views {view-id {:view v}}}`.
   Global apps belong to no session and no tab, so they live at the db root."
  [db f & args]
  (assoc db :global-apps (:app-views (apply f {:app-views (:global-apps db)} args))))

(reg-event-db :global-apps-loaded
              ;; A read of `GET /v1/apps`: each app without its body. The fleet stream gives live changes only,
              ;; so the read replaces the held list: an app that the list does
              ;; not name is gone. A held body stays, as [[mount-app-view]] says.
              (fn [db [_ views]]
                (let [ids (into #{} (map #(str (:id %))) views)]
                  (-> db
                      (update :global-apps #(select-keys % ids))
                      (on-global-apps (fn [w]
                                        (reduce mount-app-view w views)))))))

(reg-event-db :global-app-open
              ;; A `view.open` fleet frame, or a full read of one global app.
              (fn [db [_ view]]
                (on-global-apps db mount-app-view view)))

(reg-event-db :global-app-patch
              (fn [db [_ patch first-seq]]
                (on-global-apps db patch-app-view patch first-seq)))

(reg-event-db :global-app-behind
              (fn [db [_ view-id last-seq]]
                (on-global-apps db behind-app-view view-id last-seq)))

(reg-event-db :global-app-close
              (fn [db [_ view-id]]
                (cond-> db
                  (get-in db [:global-apps view-id])
                  (assoc-in [:global-apps view-id :view :is-closed] true))))

(reg-event-db :live-view-reopen
              ;; Opening a viewer never changes the transcript or the running pane.
              (fn [db [_ view-id]]
                (assoc db
                  :live-viewer-id view-id
                  :live-viewer-search nil)))

(reg-event-db :live-viewer-close
              (fn [db _]
                (dissoc db :live-viewer-id :live-viewer-search)))

(reg-event-db :live-panel-focus
              ;; C-x V: open the panel with the focus, then move the focus between the
              ;; panel and the transcript.
              (fn [db _]
                (let [{:keys [open? focused? app]}
                      (:live-panel db)

                      ;; An app pane gives the slot back to the views with the focus.
                      focused?
                      (or (some? app) (not (and open? focused?)))]

                  (cond-> (update db
                                  :live-panel
                                  #(-> %
                                       (dissoc :app)
                                       (assoc :open? true
                                              :focused? focused?)))
                    (and focused? (:project-sidebar db))
                    (assoc-in [:project-sidebar :focused?] false)))))

(reg-event-db :live-panel-toggle-open
              (fn [db _]
                (let [open? (not (get-in db [:live-panel :open?]))]
                  (cond-> (update db :live-panel assoc :open? open? :focused? open?)
                    (and open? (:project-sidebar db))
                    (assoc-in [:project-sidebar :focused?] false)))))

(reg-event-db :app-pane-open
              ;; C-x b o: show session app `view-id` in the side panel slot, with the focus.
              ;; An app that cannot connect does not open.
              (fn [db [_ session-id view-id]]
                (if-not (app-model/openable? (get-in db [:app-views view-id :view]))
                  db
                  (cond-> (update db
                                  :live-panel assoc
                                  :open? true
                                  :focused? true
                                  :app {:session-id session-id :view-id view-id})
                    (:project-sidebar db)
                    (assoc-in [:project-sidebar :focused?] false)))))

(reg-event-db :app-reveal
              ;; A press of a node with `reveals`: a later press replaces an earlier one.
              (fn [db [_ reveal]]
                (assoc db :app-reveal reveal)))

(reg-event-db :app-reveal-clear
              ;; Clear only the reveal that settled, so a newer press stays.
              (fn [db [_ reveal]]
                (cond-> db
                  (= reveal (:app-reveal db))
                  (dissoc :app-reveal))))

(reg-event-db :app-pane-close
              (fn [db _]
                (update db
                        :live-panel
                        #(-> %
                             (dissoc :app)
                             (assoc :open? false
                                    :focused? false)))))

(reg-event-db :focus-area
              ;; Tab and Shift+Tab move the keyboard between the open areas: `:sidebar`,
              ;; `:chat` or `:panel`. This event sets both focus flags together.
              (fn [db [_ area]]
                (cond-> db
                  (:project-sidebar db)
                  (update :project-sidebar assoc
                          :focused? (= :sidebar area)
                          :adding (when (= :sidebar area) (get-in db [:project-sidebar :adding])))

                  (:live-panel db)
                  (assoc-in [:live-panel :focused?] (= :panel area)))))

(reg-event-db :live-panel-close
              (fn [db _]
                (update db
                        :live-panel
                        #(-> %
                             (dissoc :app)
                             (assoc :open? false
                                    :focused? false)))))

(reg-event-db :live-panel-select
              (fn [db [_ view-id]]
                (assoc-in db [:live-panel :selected] view-id)))

(reg-event-db :live-panel-fold
              (fn [db [_ view-id folded?]]
                (update-in db [:live-panel :folded] (fnil (if folded? conj disj) #{}) view-id)))

(reg-event-db :live-panel-tab
              (fn [db [_ tab]]
                (update db :live-panel assoc :tab tab :selected nil)))

(reg-event-db :live-view-search-open
              (fn [db [_ view-id node-id]]
                (assoc db
                  :live-viewer-id view-id
                  :live-viewer-search (lv/log-search-opened node-id))))

(reg-event-db :live-view-search-close
              (fn [db _]
                (dissoc db :live-viewer-search)))

(reg-event-db :live-view-search-key
              (fn [db [_ key]]
                (cond-> db
                  (:live-viewer-search db)
                  (update :live-viewer-search lv/log-search-typed key))))

(reg-event-db :live-view-search-request
              (fn [db [_ request-id]]
                (cond-> db
                  (:live-viewer-search db)
                  (update :live-viewer-search lv/log-search-requested request-id))))

(reg-event-db :live-view-search-result
              (fn [db [_ request-id result]]
                (across-tabs
                  db
                  (fn [workspace]
                    (cond-> workspace
                      (:live-viewer-search workspace)
                      (update :live-viewer-search lv/log-search-loaded request-id result))))))

(reg-event-db :live-view-log-fill
              ;; One read of the record, in flight. Its id fences out a page that lands
              ;; after a newer read, a clear or a tab switch.
              (fn [db [_ view-id node-id request-id]]
                (update-live-pane db view-id #(lv/log-fill-requested % node-id request-id))))

(reg-event-db :live-view-log-filled
              ;; Earlier output, read back and painted IN FRONT of the window the
              ;; producer holds hot. Nobody asked for it: a log is read, not counted.
              (fn [db [_ view-id request-id result]]
                (update-live-pane db view-id #(lv/log-filled % request-id result))))

(reg-event-db :live-record-open
              (fn [db [_ session-id pane]]
                (let [target (session-target-tab db session-id)]
                  (if (= :not-here target)
                    db
                    (update-tab db
                                target
                                (fn [workspace]
                                  (update (assoc workspace
                                            :live-viewer-id (lv/view-id pane)
                                            :live-viewer-search nil)
                                          :live-views
                                          (fn [panes]
                                            (conj (filterv #(not= (lv/view-id pane) (lv/view-id %))
                                                    panes)
                                                  (dissoc pane :is-reopened))))))))))

(reg-event-db :live-view-minimize
              ;; Presentation only: fold one running view to a compact status row. Its
              ;; patches keep landing and the engine is not told.
              (fn [db [_ view-id]]
                (update-live-pane db view-id lv/minimized)))

(reg-event-db :live-view-restore
              (fn [db [_ view-id]]
                (update-live-pane db view-id lv/restored)))

(reg-event-db :live-view-scroll
              (fn [db [_ view-id delta]]
                (if (and (= view-id (:live-viewer-id db)) (:live-viewer-search db))
                  (update db :live-viewer-search lv/scrolled (long delta))
                  (update-live-pane db view-id #(lv/scrolled % (long delta))))))

(reg-event-db :live-view-expand
              (fn [db [_ view-id node-id]]
                (update-live-pane db view-id #(lv/expanded % node-id))))

(reg-event-db :live-view-painted
              ;; Pushed back by the render thread with what the frame measured, the
              ;; way `:set-layout` is — and like it, deliberately NOT a redraw request.
              (fn [db [_ view-id geometry]]
                (if (:is-log-search geometry)
                  (cond-> db
                    (and (= view-id (:live-viewer-id db)) (:live-viewer-search db))
                    (update :live-viewer-search lv/painted geometry))
                  (update-live-pane db view-id #(lv/painted % geometry)))))

(reg-event-db :live-view-arm
              ;; Escape ARMS the stop instead of firing it: the band takes one row
              ;; for the comment, and the interrupt leaves this terminal only when
              ;; the human presses Enter — so their words travel WITH the stop
              ;; instead of arriving after the run has already resumed.
              (fn [db [_ view-id]]
                (update-live-pane db view-id lv/armed)))

(reg-event-db :live-view-note
              ;; One keystroke of that comment. The pane is the ONLY place the note
              ;; lives until it is sent: typing stops nothing, and Escape drops the
              ;; note with the stop — `live-view/typed` decides which, so the rule
              ;; lives beside the painter that shows the line.
              (fn [db [_ view-id pane]]
                (update-live-pane db view-id (constantly pane))))

(defn- composer-pristine?
  "True when no work authored after submission occupies the composer."
  [db]
  (and (input/input-empty? (:input db)) (empty? (:attachments db))))

(defn- restore-editor-only
  "Restore a submitted composer after a failed turn unless the user already
   started newer work while the turn settled."
  [db {:keys [text pastes paste-counter image-counter attachments]}]
  (cond-> (dissoc db :submitted-input)
    (composer-pristine? db)
    (assoc :input
      (text->input-state text) :input-history-index
      nil :input-history-draft
      nil :slash-command-index
      0 :slash-command-hidden?
      false :pastes
      (or pastes {}) :paste-counter
      (or paste-counter 0) :image-counter
      (or image-counter 0) :attachments
      (vec (or attachments [])))))

(declare edit-queued)

(reg-event-fx
  :history-up
  (fn [db _]
    (let [db
          (scoped-input-history db)

          history
          (vec (or (:input-history db) []))

          cur-idx
          (:input-history-index db)

          draft
          (:input-history-draft db)

          input-text
          (input/input->text (:input db))

          pending
          (vec (or (:pending-sends db) []))]

      (cond
        ;; Empty box + something queued → pull the last row
        ;; back for editing, popping it off the
        ;; queue (its paste snapshot rides along). Also drops the real
        ;; gateway queued record so it never auto-drains behind our back.
        (and (nil? cur-idx) (str/blank? input-text) (seq pending))
        (edit-queued db [(dec (count pending))] "Nothing is queued")
        (empty? history) {:db db}
        :else (let [new-idx
                    (if (nil? cur-idx) (dec (count history)) (max 0 (dec (long cur-idx))))

                    draft
                    (if (nil? cur-idx) input-text draft)]

                {:db (assoc db
                       :input-history-index new-idx
                       :input-history-draft draft
                       ;; A RECALLED line never pops the slash overlay open. It
                       ;; would cover the composer and OWN the next ArrowUp, so
                       ;; one `/reload` in the ring stranded the user there; the
                       ;; first keystroke on top of it re-arms the overlay.
                       :slash-command-hidden? true
                       :input (text->input-state (nth history new-idx)))})))))

(reg-event-db :history-down
              (fn [db _]
                (let [db
                      (scoped-input-history db)

                      history
                      (vec (or (:input-history db) []))

                      cur-idx
                      (:input-history-index db)

                      draft
                      (:input-history-draft db)]

                  (cond (nil? cur-idx) db
                        (< (long cur-idx) (dec (count history)))
                        (let [new-idx (inc (long cur-idx))]
                          (assoc db
                            :input-history-index new-idx
                            :slash-command-hidden? true
                            :input (text->input-state (nth history new-idx))))
                        ;; Back on the user's OWN draft: their typing, so the
                        ;; overlay is armed again.
                        :else (assoc db
                                :input-history-index nil
                                :input-history-draft nil
                                :slash-command-hidden? false
                                :input (text->input-state (or draft "")))))))

(reg-event-db :reset-input
              (fn [db _]
                (assoc db
                  :input (input/empty-input)
                  :queue-edit-position nil
                  :input-history-index nil
                  :input-history-draft nil
                  :slash-command-index 0
                  :slash-command-hidden? false
                  ;; The submitted snapshot already owns these attachments. Anything
                  ;; staged later while its turn runs is independent composer state.
                  :attachments []
                  :attachment-focus? false
                  :attachment-index 0
                  ;; A new empty input has no placeholder tokens, so the paste
                  ;; registry is dead state. Clearing it here keeps memory
                  ;; bounded across long sessions - every send + every history
                  ;; reset drops orphans.
                  :pastes {}
                  :paste-counter 0
                  :image-counter 0)))

(reg-event-db :add-paste
              ;; Stashes a clipboard payload in the registry, returns the new
              ;; id (Integer) via a side-channel atom that the screen loop reads
              ;; right after dispatch - see `:paste-counter` increment below.
              (fn [db [_ content image]]
                (let [next-id (inc (long (or (:paste-counter db) 0)))]
                  (-> db
                      (assoc :paste-counter next-id)
                      (assoc-in [:pastes next-id]
                                (cond-> {:id next-id :content content}
                                  image
                                  (assoc :image image)))))))

(reg-event-db :remove-paste
              ;; Drop a single paste entry by id. Used when the user backspaces
              ;; over the closing `]` of a placeholder - the screen loop deletes
              ;; the token from the input buffer AND drops the matching content
              ;; here so memory tracks what the user can still see.
              (fn [db [_ id]]
                (if (some #(= (str id) (second %))
                          (re-seq input/placeholder-regex (input/input->text (:input db))))
                  db
                  (update db :pastes dissoc id))))

;; Message scrolling
;; `:scroll` is the sole tagged state; transitions replace it atomically. Debug logs
;; expose accidental `:at` to `:follow` re-arming.
(defn- scroll-snapshot [sc] {:mode (str (:mode sc)) :offset (long (or (:offset sc) 0))})

(defn- scroll-pre! [db] (scroll-snapshot (:scroll db)))

(defn- log-scroll!
  [label pre post extra]
  (let [rearmed? (and (= "at" (:mode pre)) (= "follow" (:mode post)))]
    (tel/log! {:level :debug
               :id ::scroll-transition
               :data (merge {:event label :pre pre :post post :rearm? rearmed?} extra)
               :msg (str "scroll-transition "
                         label
                         " pre="
                         (:mode pre)
                         "@"
                         (:offset pre)
                         " post="
                         (:mode post)
                         "@"
                         (:offset post)
                         (when rearmed? " [re-armed FOLLOW]"))})))

(reg-event-db :set-scroll
              ;; Search jump / `:scroll-to-message` resolution: snap-park at an exact
              ;; row (already clamped by the painter). No ease - the jump is the point.
              (fn [db [_ offset]]
                (let [pre
                      (scroll-pre! db)

                      sc
                      (scroll/parked offset)]

                  (log-scroll! :set-scroll pre (scroll-snapshot sc) {:offset offset})
                  (assoc db :scroll sc))))

(reg-event-db :scroll-to-bottom
              ;; Emacs C-l recenter: drop back to FOLLOW (stick to the newest
              ;; content). The repaint is the caller's `:bump-render-version`.
              (fn [db _]
                (let [pre
                      (scroll-pre! db)

                      sc
                      scroll/follow]

                  (log-scroll! :scroll-to-bottom pre (scroll-snapshot sc) {})
                  (assoc db :scroll sc))))

(def ^:private ^:const history-margin-screens
  "Screens of loaded transcript the loader keeps above a reader who scrolls up.
   One page takes 0.1 s to 0.3 s to fetch and measure. A margin of one screen let
   a fast wheel reach row 0 before the page landed, and the view stopped there."
  4)

(def ^:private ^:const history-owed-screens
  "Screens of scroll-up a reader at row 0 keeps while the older page loads."
  2)

(defn- older-history-request
  "Effect vector for the lazy scroll-up loader, or nil.

   The session opened on its NEWEST turns only (`chat/resume-tail-turns`), so
   the top of `:messages` is not the top of the session. Once a reader who
   scrolled up comes within `history-margin-screens` of that top, or waits there
   for more (`scroll/owed?`), and the cursor says older turns exist, ask for ONE
   page. `:history-loading?` (set by the caller) is the in-flight latch, so a
   fast wheel-up cannot queue a dozen identical fetches."
  [db sc ^long max-s ^long inner-h]
  (let [session
        (:session db)

        cursor
        (:history-cursor session)]

    (when (and (:id session)
               (:has-more cursor)
               (not (:history-loading? session))
               (scroll/scrolled-up? sc)
               (or (scroll/owed? sc)
                   (<= (scroll/desired sc max-s) (* history-margin-screens (max 1 inner-h)))))
      [:load-older-history (:id session) (long (or (:offset cursor) 0))])))

(defn- older-turns?
  "True when the session has turns above the first loaded message."
  [db]
  (boolean (get-in db [:session :history-cursor :has-more])))

(reg-event-fx
  :scroll-to-top
  ;; Emacs M-< (beginning-of-buffer): park at the very top. The layout
  ;; clamps the offset, so row 0 is the first LOADED message — which, in a
  ;; lazily paged session, still has older turns above it. `scroll/top` keeps
  ;; the intent, and `:prepend-history` asks for page after page until the
  ;; first turn of the session is on screen.
  (fn [db _]
    (let [pre
          (scroll-pre! db)

          sc
          (scroll/top (older-turns? db))

          load
          (older-history-request db sc 0 1)

          db'
          (assoc db :scroll sc)]

      (log-scroll! :scroll-to-top pre (scroll-snapshot sc) {})
      (if load {:db (assoc-in db' [:session :history-loading?] true) :fx [load]} {:db db'}))))

(reg-event-db :reanchor-scroll
              ;; Scroll-anchoring write-back from the render thread. `anchored` is the
              ;; corrected absolute on-screen row; `delta` is how far content ABOVE the
              ;; anchor changed height as off-screen estimates resolved. Shift the
              ;; concrete fields so the anchored message stays visually put (no lurch).
              ;; FOLLOW-at-bottom feeds nil to the layout and never dispatches this.
              (fn [db [_ anchored delta]]
                (assoc db
                  :scroll (scroll/reanchor (:scroll db) (long anchored) (long (or delta 0))))))

(reg-event-db :older-history-loading
              ;; Latch for the lazy scroll-up loader: ONE in-flight fetch per tab, so
              ;; a fast wheel-up cannot queue a dozen identical page requests. Scoped
              ;; by session id — a tab switch mid-fetch must not flip the wrong tab's
              ;; flag. A fetch that ended with no page (`loading?` false) also ends
              ;; the wait of the scroll-up rows that it was to pay.
              (fn [db [_ session-id loading?]]
                (if (= (str session-id) (str (get-in db [:session :id])))
                  (cond-> (assoc-in db [:session :history-loading?] (boolean loading?))
                    (and (not loading?) (scroll/owed? (:scroll db)))
                    (update :scroll scroll/settle-owed))
                  db)))

(declare prove-transcript)

(defn- history-insert-shift
  [db older heights]
  (let [held (into #{} (keep :session-turn-id) (:messages db))]
    (transduce (comp (keep :session-turn-id) (remove held) (distinct) (map #(get heights % 0)))
               + 0 older)))

(reg-event-fx
  :prepend-history
  ;; An OLDER page of the transcript landed (the session opened on its
  ;; newest turns only). Keep the order from the gateway. Shift the viewport
  ;; by the measured height of new rows, not by the full page.
  ;;
  ;; A reader who is still near the new top, or who waits there, gets the
  ;; next page at once: the loader does not wait for another key.
  ;;
  ;; Dropped when the tab has moved on to another session: the fetch is
  ;; async and its result is only ever valid for the session it was for.
  (fn [db [_ session-id page shift]]
    (if-not (= (str session-id) (str (get-in db [:session :id])))
      {:db db}
      (let [older
            (vec (:messages page))

            older-ids
            (into #{} (keep :session-turn-id) older)

            shift
            (long (if (map? shift) (history-insert-shift db older shift) (or shift 0)))

            has-more?
            (boolean (:has-more page))

            sc
            (cond-> (scroll/shift-prepended (:scroll db) shift)
              (not has-more?)
              scroll/settle-owed)

            db'
            (-> db
                (update :messages #(into older (remove (comp older-ids :session-turn-id)) %))
                (prove-transcript older)
                ;; Keep the newest 20 prompts and preserve the selected entry.
                (prepend-input-history older)
                (update :session assoc
                        :history-loading? false
                        :history-cursor
                        {:offset (:offset page) :total (:total page) :has-more has-more?})
                (assoc :scroll sc)
                (cond->
                  (:total-h (:layout db))
                  (update-in [:layout :total-h] + shift)

                  (:eff-scroll (:layout db))
                  (update-in [:layout :eff-scroll] + shift)

                  (seq (get-in db [:layout :row-anchors]))
                  (update-in [:layout :row-anchors]
                             (fn [anchors]
                               (mapv #(update % :row + shift) anchors)))))

            inner-h
            (long (or (get-in db [:layout :inner-h]) 1))

            ;; Before the first paint there is no height to clamp to.
            max-s
            (if-some [total-h (get-in db' [:layout :total-h])]
              (max 0 (- (long total-h) inner-h))
              Long/MAX_VALUE)

            load
            (older-history-request db' sc max-s inner-h)]

        (if load {:db (assoc-in db' [:session :history-loading?] true) :fx [load]} {:db db'})))))

(reg-event-db :ease-scroll
              ;; Render-loop pulse: advance the on-screen position one ease-out step
              ;; toward where the current intent WANTS it (bottom in FOLLOW, the parked
              ;; offset in AT). This single event subsumes the old tick-scroll-anim +
              ;; follow-bottom-animated + follow-bottom-if-near trio: in FOLLOW the
              ;; desired row simply IS the growing bottom, so streamed content eases in
              ;; for free, and a user parked above (mode :at) is never yanked because
              ;; their desired row is fixed.
              (fn [db [_ total-h inner-h]]
                (let [max-s
                      (max 0 (- (long total-h) (long inner-h)))

                      pre
                      (scroll-pre! db)

                      cur
                      (:scroll db)

                      sc
                      (scroll/ease cur max-s)

                      post
                      (scroll-snapshot sc)]

                  ;; `:ease-scroll` fires ~per-render-frame; only log when the
                  ;; committed mode/offset actually changed (else it spams
                  ;; settled zeros every frame).
                  (when (or (not= (:mode pre) (:mode post)) (not= (:offset pre) (:offset post)))
                    (log-scroll! :ease-scroll pre post {:max-s max-s}))
                  ;; Preserve object identity when easing makes no semantic change; partial-frame
                  ;; detection relies on unchanged values remaining identical.
                  (if (= sc cur) db (assoc db :scroll sc)))))

(reg-event-db :terminal-resized
              ;; The terminal changed size. Every bubble re-wraps, so the transcript's
              ;; total height — and the bottom row a FOLLOW view is pinned to — jumps in
              ;; ONE step. Left alone, the next `:ease-scroll` ticks walk the on-screen
              ;; `:pos` from the OLD bottom to the new one: the whole turn appears to
              ;; scroll by itself for a second after every resize, worst of all while a
              ;; turn is streaming. Land the view on the new geometry instead of
              ;; animating to it (see `scroll/resettle`); the resize frame is a full
              ;; repaint anyway.
              (fn [db _]
                (let [sc (scroll/resettle (:scroll db))]
                  (if (= sc (:scroll db)) db (assoc db :scroll sc)))))

;; ── In-session search ──────────────────────────────────────────────────────
;; The render side already exists (paint-search-hits! highlights bubbles whose
;; index is in `:search :hits`, and reads `:active?`/`:query`). These events are
;; the missing CONTROLLER: compute hits over the message buffer and park scroll
;; on the current match. `:hits` is a vec of MESSAGE INDICES (the shape the
;; painter consumes); navigation cycles `:index` over it and snaps the view to
;; that message's row via the same `scroll/parked` jump as `:set-scroll`.
(defn- search-hits
  "Search `messages` for `query`. Returns {:hits [msg-indices] :total n}:
   :hits are indices of messages containing the query (the shape the painter
   and scroll consume), :total counts occurrences in each message. For a Council
   turn, search the note when present, or the full entry text. `case?` true = case-sensitive;
   default is case-insensitive. Blank query -> no hits."
  [messages query case?]
  (let [needle
        (if case? (str query) (clojure.string/lower-case (str query)))

        n-len
        (count needle)]

    (if (clojure.string/blank? needle)
      {:hits [] :total 0}
      (let [counts (keep-indexed (fn [i m]
                                   (let [council (:council m)
                                         hay (cond-> (str (or (get council "note")
                                                             (presentation/council-content council)
                                                             (:text m)))
                                               (not case?) str/lower-case)
                                         c (loop [from 0
                                                  n 0]
                                             (let [pos (.indexOf ^String hay ^String needle (int from))]
                                               (if (neg? pos) n (recur (+ pos n-len) (inc n)))))]
                                     (when (pos? (long c)) [i c])))
                                 messages)]
        {:hits (mapv first counts) :total (long (reduce + 0 (map second counts)))}))))

(defn- scroll-to-hit
  "Park scroll at the row of hit `index` (mod into `hits`). Painter clamps the
   row, so no max-scroll math is needed here. No-op when there are no hits."
  [db hits index]
  (if (seq hits)
    (let [msg-idx
          (nth hits (mod (long index) (count hits)))

          offsets
          (vec (:offsets (:layout db)))

          row
          (long (or (get offsets msg-idx) 0))]

      (assoc db :scroll (scroll/parked row)))
    db))

(reg-event-db :search-open
              ;; Activate the in-session find bar (empty query). One overlay at a
              ;; time — shut the F2/help panels.
              (fn [db _]
                (assoc db
                  :search {:active? true :query "" :hits [] :index 0 :case? false :total 0}
                  :help-open? false
                  :tasks-open? false)))

(reg-event-db
  :search-set-query
  ;; Incremental: recompute hits for the full new query, reset to the
  ;; first match, and snap to it.
  (fn [db [_ query]]
    (let [case?
          (boolean (get-in db [:search :case?]))

          {:keys [hits total]}
          (search-hits (:messages db) query case?)]

      (-> db
          (assoc :search
                 {:active? true :query (str query) :hits hits :index 0 :case? case? :total total})
          (scroll-to-hit hits 0)))))

(reg-event-db :search-next
              (fn [db _]
                (let [{:keys [hits index]} (:search db)]
                  (if (seq hits)
                    (let [i (mod (inc (long (or index 0))) (count hits))]
                      (-> db
                          (assoc-in [:search :index] i)
                          (scroll-to-hit hits i)))
                    db))))

(reg-event-db :search-prev
              (fn [db _]
                (let [{:keys [hits index]} (:search db)]
                  (if (seq hits)
                    (let [i (mod (dec (long (or index 0))) (count hits))]
                      (-> db
                          (assoc-in [:search :index] i)
                          (scroll-to-hit hits i)))
                    db))))

(reg-event-db
  :search-toggle-case
  ;; Flip case sensitivity (Alt+C / the find-bar Aa chip), recompute
  ;; hits for the current query, and snap back to the first match.
  (fn [db _]
    (let [{:keys [query case?]}
          (:search db)

          case?
          (not case?)

          {:keys [hits total]}
          (search-hits (:messages db) query case?)]

      (-> db
          (assoc :search
                 {:active? true :query (str query) :hits hits :index 0 :case? case? :total total})
          (scroll-to-hit hits 0)))))

(reg-event-db :search-clear
              (fn [db _]
                (assoc db
                  :search {:active? false :query "" :hits [] :index 0 :case? false :total 0})))

(reg-event-db :scroll-to-message
              ;; In-session search lands here after the user picks a hit. The painter doesn't
              ;; get told an exact :messages-scroll Y value
              ;; (which it would need to compute heights for); instead it sees
              ;; `:scroll-to-message-pending` and re-resolves the scroll target
              ;; on the next frame, then clears the pending field. One-shot.
              (fn [db [_ msg-idx]]
                (cond-> db
                  (and (integer? msg-idx) (>= (long msg-idx) 0))
                  ;; The resolution dispatches `:set-scroll`, which parks (mode :at) on
                  ;; the hit. Parking IS the scroll-up intent now, so streaming follow
                  ;; hands off automatically until the user scrolls back to the bottom.
                  (assoc :scroll-to-message-pending msg-idx))))

(reg-event-db :scroll-to-message-resolved
              ;; Painter calls this after consuming `:scroll-to-message-pending`
              ;; so the same hit doesn't re-scroll on every redraw.
              (fn [db _]
                (dissoc db :scroll-to-message-pending)))

(reg-event-fx
  :scroll-up
  ;; Wheel / arrow / PageUp: park `amount` rows above the current row and
  ;; ease there. Scrolling up is always a deliberate read-history intent
  ;; (mode :at), so the streaming follow hands off automatically — and it
  ;; is the ONE gesture that can run out of loaded history, so it also
  ;; drives the older-page fetch.
  (fn [db [_ amount total-h inner-h]]
    (let [max-s
          (max 0 (- (long total-h) (long inner-h)))

          pre
          (scroll-pre! db)

          sc
          (scroll/up (:scroll db)
                     (long amount)
                     max-s
                     (if (older-turns? db) (* history-owed-screens (long inner-h)) 0))

          load
          (older-history-request db sc max-s (long inner-h))

          db'
          (assoc db :scroll sc)]

      (log-scroll! :scroll-up pre (scroll-snapshot sc) {:amount amount :max-s max-s})
      (if load {:db (assoc-in db' [:session :history-loading?] true) :fx [load]} {:db db'}))))

(reg-event-db :scroll-down
              ;; Wheel / arrow / PageDown: ease `amount` rows down; reaching the
              ;; bottom re-arms FOLLOW.
              (fn [db [_ amount total-h inner-h]]
                (let [max-s
                      (max 0 (- (long total-h) (long inner-h)))

                      pre
                      (scroll-pre! db)

                      sc
                      (scroll/down (:scroll db) (long amount) max-s)]

                  (log-scroll! :scroll-down pre (scroll-snapshot sc) {:amount amount :max-s max-s})
                  (assoc db :scroll sc))))

(reg-event-db :scrollbar-to
              ;; Lanterna has already mapped pointer geometry to an exact offset.
              ;; This application seam only preserves FOLLOW-at-bottom semantics.
              (fn [db [_ offset max-s]]
                (assoc db :scroll (scroll/to-y (long offset) (long max-s)))))

(defonce ^:private process-submission-id (str (java.util.UUID/randomUUID)))

(defn- submission-prefix
  "Prefix every correlation id this PROCESS+TAB mints carries. Ownership of a
   mirrored queue row is therefore derivable from the id the gateway echoes back,
   with no local bookkeeping to drift out of sync."
  [workspace-id]
  (str "tui:" process-submission-id "/" (when workspace-id (name workspace-id)) ":"))

(defn- mint-client-id
  "Correlation id sent to the gateway as the `idempotency_key` for one submission.
   It encodes THIS process + tab, so `our-submission?` can decide ownership of a
   mirrored row from gateway truth alone - no local bookkeeping that could drift,
   and it still works for a backlog snapshot seeded on re-attach."
  [workspace-id]
  (str (submission-prefix workspace-id) (java.util.UUID/randomUUID)))

(defn- our-submission?
  "True when the gateway's echoed correlation id was minted by THIS tab. The ONE
   ownership rule: a cancel may pull only OUR queued text into THIS composer,
   never a sibling channel's (or another tab's) queued message."
  [workspace-id client-id]
  (boolean (and client-id
                (string? client-id)
                (str/starts-with? client-id (submission-prefix workspace-id)))))

(defn- db-for-tab
  [db workspace-id]
  (if (= workspace-id (current-tab-id db))
    db
    ;; Defaults FIRST — see `restore-tab`. Merging a partial snapshot straight
    ;; over the root would show the ACTIVE tab's turn/queue state as if it
    ;; belonged to `workspace-id`, and queued sends would drain into it.
    (merge db (empty-tab-state) (get-in db [:tab-locals workspace-id]))))

(def ^:private retracted-sends-limit
  "How many retracted correlation ids a tab remembers. The record is KEPT after the
   enqueue ack acts on it: the gateway also broadcasts `turn.queued` for that same
   submission, and a consumed id would let the broadcast mirror it right back."
  32)

(defn- mark-retracted
  "Remember, on tab state `w`, the correlation ids of `entries` the user just took
   back BEFORE the gateway told us their turn id.

   A row WITH a turn id is deleted server-side on the spot (`:gateway-delete-queued`).
   A row still `:awaiting-ack?` cannot be: its record has no id yet — it is being
   minted inside the open POST. Dropping such a row locally used to leave the turn
   queued server-side, so a cancelled message ran anyway with nothing on screen that
   ever said it would. The id recorded here is what the enqueue ack checks so it can
   delete the turn the moment the gateway names it."
  [w entries]
  (let [ids (into [] (comp (remove :turn-id) (keep :client-id)) entries)]
    (if (empty? ids)
      w
      (update w
              :retracted-sends
              (fn [prev]
                (vec (take-last retracted-sends-limit (into (vec (or prev [])) ids))))))))

(defn- submission-retracted?
  "True when tab `workspace-id` recorded `client-id` as retracted while its submission
   was still in flight.

   Positive evidence only — never inferred from a missing row. A row can also vanish
   because its TAB closed, and that path deliberately re-submits the text under the
   same idempotency key (`:submit-orphan-sends`): deleting the turn there would
   destroy a message the user still wants."
  [db workspace-id client-id]
  (boolean (and client-id
                (map? db)
                (some #(= client-id %) (:retracted-sends (db-for-tab db workspace-id))))))

(def ^:private duplicate-submit-window-ms
  "Window in which an IDENTICAL submission is treated as the SAME keypress, not as a
   second message. Long enough for key repeat and for a terminal that delivers CR and
   LF, far shorter than a human retyping (or history-recalling) the same line."
  750)

(defn- bare-draft
  "`source-db` without the draft pastes and attachments when `opts` has
   `:is-bare`: a C-x key binding sends its command text alone, and the draft stays."
  [source-db opts]
  (cond-> source-db
    (:is-bare opts)
    (assoc :pastes
      nil :attachments
      [] :queue-edit-position
      nil)))

(defn- with-input-reset
  "`fx` plus the editor reset when `opts` has `:reset-input?`. Only the event that
   takes a submission clears the editor: a refused submission keeps its text."
  [fx opts]
  (cond-> (vec fx)
    (:reset-input? opts)
    (conj [:dispatch [:reset-input]])))

(defn- insert-queue-row
  [rows index row]
  (into (conj (subvec rows 0 index) row) (subvec rows index)))

(defn- enqueue-message-result
  [db workspace-id text & [opts]]
  (let [workspace-id
        (or workspace-id (current-tab-id db))

        source-db
        (bare-draft (db-for-tab db workspace-id) opts)

        pastes
        (:pastes source-db)

        attachments
        (vec (or (:attachments source-db) []))

        session
        (:session source-db)

        pending
        (vec (:pending-sends source-db))

        edit-position
        (when-not (:input-history-index source-db) (:queue-edit-position source-db))

        insert-at
        (if edit-position (min (dec (long edit-position)) (count pending)) (count pending))

        last-row
        (peek pending)

        ;; Reject only a machine-fast duplicate of the last in-flight submission. Slower
        ;; identical prompts are deliberate user input and must remain visible.
        dup?
        (and (nil? edit-position) (= text (:text last-row))
             (or (boolean (:awaiting-ack? last-row))
                 (let [t (:queued-at-ms last-row)]
                   ;; A NEGATIVE age is not "just now": the row may carry the GATEWAY's clock
                   ;; (a mirrored backlog row does) or the local clock may have stepped back.
                   ;; Reading that as inside the window swallowed every deliberate repeat
                   ;; until the two clocks agreed again.
                   (boolean (and (number? t)
                                 (let [age (- (System/currentTimeMillis) (long t))]
                                   (and (<= 0 age) (< age (long duplicate-submit-window-ms)))))))))]

    (cond
      ;; The user asked to STOP the current turn (`:cancelling?`). A submission in
      ;; that window is a FRESH intent, not queue fodder — never park it behind the
      ;; turn being torn down. Parking it here flashed the message into the queue
      ;; and, if the terminal event raced as a normal completion instead of a
      ;; cancel, auto-drained/sent it. The submit path keeps the text in the editor
      ;; instead, so the user re-sends it cleanly once the cancel settles.
      (:cancelling? source-db) {:db db}
      ;; The same keypress, not a second message. SAY so: the editor clears, so a
      ;; silent drop is indistinguishable from a swallowed message.
      dup? {:db db
            :fx (with-input-reset [[:notify "Already queued — duplicate keypress ignored" :info
                                    1200]]
                                  opts)}
      :else
      (let [preview-text
            (input/collapse-paste-placeholders text pastes)

            [agent-text workspace]
            (if session
              (let [ws (active-workspace source-db)]
                [(binding [workspace/*workspace-root* (workspace/workspace-root ws)]
                   (input/expand-file-mentions (input/expand-paste-placeholders text pastes))) ws])
              [nil nil])

            client-id
            (mint-client-id workspace-id)

            ;; A submission bound for the gateway needs a session AND expanded text.
            gateway?
            (boolean (and session agent-text))

            entry
            (cond-> {:text text
                     :preview-text preview-text
                     :agent-text agent-text
                     :client-id client-id
                     :mine? true
                     :pastes pastes
                     :paste-counter (:paste-counter source-db)
                     :image-counter (:image-counter source-db)
                     :attachments attachments
                     :queued-at-ms (System/currentTimeMillis)}
              ;; Registered with the gateway but NOT acked yet. The row is on screen from
              ;; this instant, so `:drain-pending` must not ALSO send it locally: the ack
              ;; binds the gateway turn id into this very row, a failure flips it to
              ;; `:unsent?`, and either way the flag is gone once the round-trip ends.
              gateway?
              (assoc :awaiting-ack? true))

            gw-fx
            (when gateway?
              [[:gateway-enqueue workspace-id session
                (cond-> entry
                  edit-position
                  ;; Earlier in-flight submissions reach the gateway first on the FIFO lane.
                  (assoc :queue-position
                    (inc (count (filter #(or (:turn-id %) (:awaiting-ack? %))
                                        (subvec pending 0 insert-at))))))
                nil nil {} workspace]])]

        {:db (update-tab db
                         workspace-id
                         (fn [w]
                           (-> w
                               ;; PAINT THE QUEUE ROW NOW, on Enter, before the network.
                               ;; The gateway stays the queue of RECORD, but a submission
                               ;; the user cannot SEE is the bug this exists to prevent:
                               ;; the message looked swallowed, so it was typed again and
                               ;; the gateway registered it twice. The row is never
                               ;; duplicated, because gateway truth reconciles INTO it —
                               ;; matched by `:client-id`, the correlation id we send as
                               ;; the idempotency key — in the one `:sync-queued-turn`
                               ;; writer (this enqueue's ack or the `turn.queued`
                               ;; broadcast, whichever lands first).
                               (update :pending-sends
                                       (fn [q]
                                         (insert-queue-row (vec q) insert-at entry)))
                               (cond-> (not (:is-bare opts)) (dissoc :queue-edit-position))
                               (remember-input text))))
         ;; The QUEUED row shows the message at once, so the queue adds no toast.
         :fx (with-input-reset gw-fx opts)}))))

(reg-event-fx
  :send-message
  ;; `text` is the input-buffer string - it may carry two shorthand surfaces:
  ;;
  ;;   1. `[Pasted #N: ...]` tokens for large clipboard payloads. These
  ;;      are expanded for BOTH the visible transcript and the agent.
  ;;   2. `@path/to/file` mentions inserted by the file picker. Those
  ;;      stay concise in the visible transcript, but expand into
  ;;      a short read-now directive for the AGENT; the model picks
  ;;      the right tool (`cat`, `z/symbols`, etc.) itself.
  ;;
  ;; `opts` `{:is-bare true}` sends `text` without the draft pastes and attachments;
  ;; `{:reset-input? true}` clears the editor once the text is taken.
  (fn [db [_ text workspace-id opts]]
    (let [workspace-id
          (or workspace-id (current-tab-id db))

          source-db
          (bare-draft (db-for-tab db workspace-id) opts)

          pastes
          (:pastes source-db)

          attachments
          (vec (or (:attachments source-db) []))

          full-text
          (input/expand-paste-placeholders text pastes)

          preview-text
          (input/collapse-paste-placeholders text pastes)]

      (cond (or (:loading? source-db)
                (and (:queue-edit-position source-db)
                     (nil? (:input-history-index source-db))
                     (some :turn-id (:pending-sends source-db))))
            (enqueue-message-result db workspace-id text opts)
            (nil? (:session source-db)) {:db db}
            :else
            (let [workspace
                  (active-workspace source-db)

                  agent-text
                  (binding [workspace/*workspace-root* (workspace/workspace-root workspace)]
                    (input/expand-file-mentions full-text))

                  token
                  (vis/cancellation-token)

                  extra-body
                  nil

                  turn-features
                  {}

                  reasoning-level
                  nil

                  client-turn-id
                  (str (java.util.UUID/randomUUID))

                  visible-preview-text
                  (chat/user-request-with-staged-attachments preview-text attachments)

                  staged-recordings
                  (recordings/staged-recordings attachments)]

              {:db (update-tab
                     db
                     workspace-id
                     (fn [w]
                       (-> w
                           (update :messages
                                   conj
                                   (cond-> (assoc (chat/user-message visible-preview-text)
                                             :client-turn-id client-turn-id)
                                     (seq staged-recordings)
                                     (assoc :recordings staged-recordings)))
                           (update :messages
                                   conj
                                   (assoc (pending-assistant-for text)
                                     :client-turn-id client-turn-id
                                     :awaiting-turn-id? true))
                           (remember-input full-text)
                           (cond-> (not (:is-bare opts)) (dissoc :queue-edit-position))
                           ;; Sending re-pins to the bottom: one atomic FOLLOW
                           ;; reset replaces the whole `:scroll` value, so no
                           ;; in-flight animation target can dangle and flash the
                           ;; view to the top of the freshly-appended message.
                           (assoc :scroll scroll/follow
                                  :loading? true
                                  :cancel-token token
                                  :cancelling? false
                                  ;; Do NOT clear `:cancel-awaiting-client-id` here. A rapid
                                  ;; cancel/resubmit must retain the old submit's identity until
                                  ;; its delayed turn.started either arrives or is proven absent.
                                  :progress {:iterations []}
                                  :turn-start-ms (System/currentTimeMillis)
                                  ;; Identity of the turn this tab launched DIRECTLY: the
                                  ;; correlation id we sent as the gateway idempotency key. A
                                  ;; queue event echoing OUR OWN submit back (the gateway was
                                  ;; still tearing down a just-cancelled turn and parked it) is
                                  ;; recognised by that id — never by request text — instead of
                                  ;; being painted as a second "Queued" row.
                                  :live-turn-client-id client-turn-id
                                  ;; A bare send never refills the editor on a failure:
                                  ;; the draft there is the human's own text.
                                  :submitted-input {:text text
                                                    :pastes (:pastes source-db)
                                                    :paste-counter (:paste-counter source-db)
                                                    :image-counter (:image-counter source-db)
                                                    :attachments attachments
                                                    :is-bare (boolean (:is-bare opts))}
                                  :input-history-index nil
                                  :input-history-draft nil
                                  :slash-command-index 0
                                  :slash-command-hidden? false))))
               ;; `agent-text` (LLM-facing, with `@path` expanded into a
               ;; `[Attached File: ...]` directive) drives the model.
               ;; `preview-text` (un-expanded `@path` token, plus a fenced
               ;; head+tail peek of each paste) is the user's collapsed line -
               ;; flowed in as `display-text` so it lands in the persisted
               ;; `user_request` column. Without the split,
               ;; reopening a session re-rendered the verbose attachment
               ;; directive in the user bubble.
               :fx (with-input-reset [[:session-turn workspace-id (:session source-db) agent-text
                                       token reasoning-level extra-body turn-features workspace
                                       client-turn-id preview-text attachments]]
                                     opts)})))))

(reg-event-fx :enqueue-message
              ;; Capture a user submission while a previous turn is still processing.
              ;; Queue lives on that workspace/session and drains after the
              ;; in-flight turn commits. No provider call happens from this handler.
              (fn [db [_ text workspace-id opts]]
                (enqueue-message-result db workspace-id text opts)))

(reg-event-db :stage-queued-locally
              ;; FAILURE PATH ONLY: the gateway enqueue never landed, so nothing on the
              ;; server backs this row. The row is ALREADY on screen (Enter painted it),
              ;; so flip THAT row — found by correlation id — to `:unsent?` so the strip
              ;; says so instead of implying the server has it, and clear
              ;; `:awaiting-ack?` so the local drain may send it. Rows without a turn id
              ;; are the only ones this channel owns outright; every row that HAS one is
              ;; written and removed by the gateway. Appends only when the row is gone
              ;; (cleared meanwhile), because a submission must never vanish silently.
              (fn [db [_ workspace-id entry]]
                (let [wid
                      (or workspace-id (current-tab-id db))

                      client-id
                      (:client-id entry)

                      staged
                      (-> entry
                          (assoc :mine? true
                                 :unsent? true)
                          (dissoc :awaiting-ack?))

                      same?
                      (fn [e]
                        (boolean (and client-id (= client-id (:client-id e)))))]

                  (if (submission-retracted? db wid client-id)
                    ;; The user took this submission back while the enqueue POST was still open, and
                    ;; the POST then FAILED. Nothing was ever registered server-side, so there is
                    ;; nothing to keep: the text is already back in the editor (or deliberately
                    ;; dropped). Staging it here resurrected a cancelled message as an `△ unsent`
                    ;; row that the local drain went on to SEND.
                    db
                    (update-tab db
                                wid
                                (fn [w]
                                  (update w
                                          :pending-sends
                                          (fn [q]
                                            (let [q (vec (or q []))]
                                              (if (some same? q)
                                                (mapv (fn [e]
                                                        ;; `dissoc` AFTER the merge: the flag
                                                        ;; lives on the ROW, so a `staged`
                                                        ;; that merely lacks it leaves it set
                                                        ;; and `:drain-pending` skips this
                                                        ;; head forever — an "unsent" row that
                                                        ;; can never be sent, with the whole
                                                        ;; tab queue stuck behind it.
                                                        (if (same? e)
                                                          (dissoc (merge e staged) :awaiting-ack?)
                                                          e))
                                                      q)
                                                (conj q staged)))))))))))

(defn- stamp-turn-messages
  "Keep canonical turn metadata on its user/assistant pair, never a newer submission."
  [workspace {:keys [turn-id turn-position created-at-ms]}]
  (let [messages
        (vec (:messages workspace))

        pending-index
        (when (= turn-id (:gateway-turn-id workspace))
          (pending-assistant-index messages (:live-turn-client-id workspace)))

        client-id
        (when pending-index (:client-turn-id (nth messages pending-index)))

        metadata
        (cond-> {:session-turn-id turn-id}
          (pos-int? turn-position)
          (assoc :turn-position turn-position)

          (nat-int? created-at-ms)
          (assoc :timestamp (java.util.Date. (long created-at-ms))))]

    (if (and turn-id (seq messages))
      (assoc workspace
        :messages (mapv (fn [message]
                          (if (or (= turn-id (:session-turn-id message))
                                  (and client-id (= client-id (:client-turn-id message))))
                            (merge message metadata)
                            message))
                        messages))
      workspace)))

(reg-event-db
  :sync-turn-metadata
  (fn [db [_ workspace-id metadata]]
    (let [workspace-id (or workspace-id (current-tab-id db))]
      (if workspace-id (update-tab db workspace-id #(stamp-turn-messages % metadata)) db))))

(reg-event-fx
  :refresh-turn-attachment-words
  (fn [db [_ sid {:keys [turn-id seq]}]]
    (when (and turn-id (tab-id-for-session db sid))
      {:fx [[:read-turn-attachment-words sid turn-id seq]]})))

(reg-event-db
  :apply-turn-attachment-words
  (fn [db [_ sid tid cursor rows]]
    (if-let [tab-id (tab-id-for-session db sid)]
      (update-tab db tab-id
                  (fn [tab]
                    (let [cursor (long (or cursor 0))
                          pending (:pending-attachment-words tab)
                          previous (some #(when (= tid (:turn-id %)) %) pending)]
                      (if (> (long (:cursor previous 0)) cursor)
                        tab
                        (->> (conj (into [] (remove #(= tid (:turn-id %))) pending)
                                   {:turn-id tid :cursor cursor :rows rows})
                             (take-last 16)
                             (vec)
                             (assoc tab :pending-attachment-words))))))
      db)))

(reg-event-fx
  :sync-turn-clock
  ;; The gateway's `turn.started` carries the canonical run clock, turn id,
  ;; AND the submitter's idempotency key (`:client-id`). Correlation matters:
  ;; after a quick Esc + resend, the old POST can start late while the new POST
  ;; waits behind it. Never bind that old ghost to the new optimistic turn.
  (fn [db [_ workspace-id {:keys [started-at-ms server-at-ms turn-id client-id]}]]
    (let [workspace-id
          (or workspace-id (current-tab-id db))

          ;; Convert the gateway clock into this process's wall-clock domain using
          ;; the event's gateway-sampled elapsed value.
          local-started-at-ms
          (when (nat-int? started-at-ms)
            (if (nat-int? server-at-ms)
              (- (System/currentTimeMillis) (max 0 (- (long server-at-ms) (long started-at-ms))))
              started-at-ms))]

      (if-not workspace-id
        {:db db}
        (let [target
              (db-for-tab db workspace-id)

              cancel-client-id
              (:cancel-awaiting-client-id target)

              live-client-id
              (:live-turn-client-id target)

              ;; Older gateways omitted the correlation id. Event order still makes
              ;; the first start after an armed cancel the old submit, so preserve the
              ;; pre-upgrade safety fallback for that one case.
              awaiting-cancel?
              (boolean
                (and turn-id cancel-client-id (or (nil? client-id) (= client-id cancel-client-id))))

              matching-live-start?
              (boolean (or (= client-id live-client-id cancel-client-id)
                           (and (not awaiting-cancel?)
                                (or (nil? live-client-id)
                                    (= client-id live-client-id)
                                    (and turn-id (some #(and (= live-client-id (:client-turn-id %))
                                                             (= turn-id (:session-turn-id %)))
                                                       (:messages target)))
                                    (and (nil? client-id) (nil? cancel-client-id))))))

              ;; If the new submit starts first, FIFO ordering proves the cancelled
              ;; POST never reached the gateway; retire its otherwise-stale marker.
              cancel-resolved?
              (or awaiting-cancel?
                  (and cancel-client-id live-client-id (= client-id live-client-id)))

              sid
              (get-in target [:session :id])

              db'
              (update-tab
                db
                workspace-id
                (fn [w]
                  (cond-> w
                    cancel-resolved?
                    (dissoc :cancel-awaiting-client-id)

                    (and matching-live-start? (:loading? w) (nat-int? local-started-at-ms))
                    (assoc :turn-start-ms local-started-at-ms)

                    (and matching-live-start? (:loading? w) turn-id (nil? (:gateway-turn-id w)))
                    (assoc :gateway-turn-id turn-id)

                    (and matching-live-start? (:loading? w) turn-id)
                    (stamp-turn-messages {:turn-id turn-id}))))]

          (cond-> {:db db'}
            (and awaiting-cancel? sid)
            (assoc :fx [[:gateway-cancel-turn sid turn-id]])))))))

(def ^:private terminal-result-grace-ms
  "Let the submit worker deliver its result before settling the placeholder."
  500)

(defn- terminal-status
  [status]
  (keyword (or (some-> status
                       name)
               "completed")))

(defn- terminal-content
  "Content blocks for a turn the INDEPENDENT terminal path had to settle.

   A failed turn carries the gateway's OWN error blocks (`turn.failed` ships the
   settled content), and those ARE the styled provider card — rate-limited,
   auth, transport. Fabricating \"Turn failed.\" instead is exactly how a
   rate-limited turn painted a bare `ERROR: turn failed` row, or showed BOTH
   that row and the real card depending on which copy landed first."
  [{:keys [status turn-id content trace]}]
  (let [blocks (vec (filter map? content))]
    (if (seq blocks)
      blocks
      ;; A COMPLETED turn already streamed its answer. End-of-iteration
      ;; commentary lands in `:assistant-prose`; a cross-channel final answer can
      ;; still be the provider `:content-stream` when no local form parsed it.
      ;; Both are answer prose, never reasoning. Painting "Turn completed." over
      ;; either loses the reply the user just watched stream.
      (let [prose (when (= :completed (terminal-status status))
                    (->> trace
                         (keep #(some-> (or (:assistant-prose %)
                                            (when (empty? (:forms %)) (:content-stream %)))
                                        str
                                        str/trim
                                        not-empty))
                         last))]
        (if prose
          [{"id" (str "terminal-" (or turn-id (java.util.UUID/randomUUID)))
            "type" "prose"
            "markdown" prose}]
          (let [[type code message] (case (terminal-status status)
                                      :cancelled
                                      ["notice" "turn_cancelled" "Cancelled by user."]

                                      :failed
                                      ["error" "turn_failed" "Turn failed."]

                                      ["notice" "turn_completed" "Turn completed."])]
            [{"id" (str "terminal-" (or turn-id (java.util.UUID/randomUUID)))
              "type" type
              "code" code
              "message" message}]))))))

(reg-fx :log-turn-terminal
        (fn [data]
          (tel/log!
            {:level :info :id ::turn-terminal :data data :msg "TUI received turn terminal"})))

(reg-event-fx :sync-turn-terminal
              ;; Stop the spinner now. The stored result settles this placeholder.
              (fn [db [_ workspace-id chunk]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      target
                      (when workspace-id (db-for-tab db workspace-id))

                      gateway-turn-id
                      (:gateway-turn-id target)

                      live-client-id
                      (:live-turn-client-id target)

                      turn-id
                      (:turn-id chunk)

                      client-id
                      (:client-id chunk)

                      matching-turn?
                      (or (and turn-id gateway-turn-id (= (str turn-id) (str gateway-turn-id)))
                          (and client-id live-client-id (= (str client-id) (str live-client-id))))

                      idx
                      (when matching-turn?
                         (pending-assistant-index (:messages target) (or live-client-id client-id)))

                      terminal
                      (assoc chunk
                        :status (terminal-status (:status chunk))
                        :trace (vec (or (get-in target [:progress :iterations]) [])))

                      accepted?
                      (boolean (and workspace-id (:loading? target) matching-turn?))

                      diagnostic
                      [:log-turn-terminal
                       {:tab-id workspace-id
                        :session-id (get-in target [:session :id])
                        :matching-turn? (boolean matching-turn?)
                        :accepted? accepted?
                        :loading-before? (boolean (:loading? target))
                        :loading-after? (boolean (and (:loading? target) (not accepted?)))}]]

                  (if-not accepted?
                    {:db db :fx [diagnostic]}
                    {:db (update-tab db
                                     workspace-id
                                     (fn [workspace]
                                       (cond-> (clear-active-turn-state workspace)
                                         idx
                                         (assoc-in [:messages idx :terminal-pending] terminal))))
                     :fx (cond-> [diagnostic]
                           idx
                           (conj [:settle-turn-terminal-later workspace-id (get-in target [:session :id]) terminal]))}))))

(declare prove-iterations)

(reg-event-fx
  :settle-turn-terminal
  (fn [db [_ workspace-id marker content resolved]]
    (let [terminal (cond-> (merge marker resolved) (seq content) (assoc :content content))
          workspace-id
          (or workspace-id (current-tab-id db))

          target
          (when workspace-id (db-for-tab db workspace-id))

          messages
          (vec (or (:messages target) []))

          idx
          (first (keep-indexed (fn [idx message]
                                 (when (and (pending-assistant-message? message)
                                            (= marker (:terminal-pending message)))
                                   idx))
                               messages))

          canonical (or (:trace resolved) (not-empty (:traces (get messages idx))))
          trace (or canonical (:trace terminal))
          options
          (merge (select-keys (get messages idx) [:turn-position :timestamp :session-turn-id])
                 (select-keys resolved [:model :provider :duration-ms :tokens :cost :iteration-count])
                 {:client-turn-id (or (:client-turn-id (get messages idx)) (:client-id terminal))
                  :status (terminal-status (:status terminal))
                  :request-kind (:request-kind terminal)
                  :subagent (:subagent terminal)
                  :terminal-sync? true
                  :terminal-trace canonical
                  :terminal-trace-full? (:trace-complete? resolved)
                  :slash-turn? (:slash-turn? resolved)})]

      (cond (nil? idx) {:db db}
            ;; A resend started during the grace period. Settle only the old bubble;
            ;; never clear the new generation's spinner/editor/cancellation state.
            (:loading? target) {:db (update-tab db
                                                workspace-id
                                                (fn [workspace]
                                                  (-> workspace
                                                      (assoc :messages (assoc (vec (:messages workspace))
                                                                         idx (completion-response
                                                                               (terminal-content terminal) trace nil options))
                                                             :scroll (scroll/settle (:scroll workspace)))
                                                      (prove-iterations (:turn-id terminal) canonical
                                                                        (:trace-complete? resolved)))))}
            :else {:db db
                   :fx [[:dispatch
                         [:message-received workspace-id (terminal-content terminal) options]]]}))))

(reg-event-db :sync-queue-paused
              ;; Mirror the gateway's queue.paused / queue.resumed signal into the
              ;; tab so the Queued strip shows the provider-failure hold. The chunk
              ;; carries `:queue-paused` (a map while paused, nil once resumed).
              (fn [db [_ workspace-id chunk]]
                (let [workspace-id (or workspace-id (current-tab-id db))]
                  (if-not workspace-id
                    db
                    (update-tab db
                                workspace-id
                                (fn [w]
                                  (assoc w :queue-paused (:queue-paused chunk))))))))

(defn- same-submission?
  "True when local queue-mirror entry `e` and a gateway queued turn are the SAME
   submission. THE one identity rule for the mirror, and it is ID-ONLY:

     1. gateway `turn-id` - carried by every row the gateway has already
        acknowledged (enqueue ack, `turn.queued` broadcast, attach snapshot);
     2. `client-id` - the correlation id this tab minted and sent as the gateway
        `idempotency_key`. THE handle for the row Enter paints BEFORE the
        network, which has no turn id until the round-trip answers, and for the
        window where only one side knows that id.

   Request TEXT is deliberately NOT a fallback: two identical prompts are
   indistinguishable by text, so matching on it is exactly how a queued turn got
   suppressed (or duplicated) behind an unrelated one."
  [e turn-id client-id]
  (boolean (or (and turn-id (:turn-id e) (= turn-id (:turn-id e)))
               (and client-id (:client-id e) (= client-id (:client-id e))))))

(defn- live-turn-mirror?
  "True when gateway turn `turn-id` (correlation `client-id`) is THIS tab's LIVE
   turn, so it must never be mirrored as a \"Queued\" row.

   THE one rule, shared by every queue mirror writer - the live `:queue-sync`
   event (`:sync-queued-turn`) and the `:queued-turns` snapshot seeded on attach.
   Two writers with two rules is exactly how a running turn reappeared as queued
   (\"sent AND queued at the same time\"): whichever path saw a stale snapshot won.

   Same ID-ONLY order as `same-submission?`: gateway turn id, then the correlation
   id we sent as the idempotency key. No text heuristic."
  [w turn-id client-id]
  (boolean (or (and turn-id (= turn-id (:gateway-turn-id w)))
               (and client-id (= client-id (:live-turn-client-id w))))))

(defn- merge-image-references
  "Rebase only incoming colliding references when queued messages return to one editor."
  [draft entries]
  (reduce
    (fn [{:keys [attachments counter reserved] :as merged} entry]
      (let [result
            (reduce (fn [{:keys [attachments counter] :as result} attachment]
                      (let [existing
                            (first (filter #(= (:id attachment) (:id %)) attachments))

                            old-number
                            (:image-number attachment)

                            used
                            (into reserved (keep :image-number attachments))

                            number
                            (when old-number
                              (or
                                (:image-number existing)
                                (if (contains? used old-number) (inc (long counter)) old-number)))]

                        (cond-> result
                          (nil? existing)
                          (update :attachments
                                  conj
                                  (cond-> attachment
                                    number
                                    (assoc :image-number number)))

                          number
                          (assoc :counter (max (long counter) (long number)))

                          old-number
                          (assoc-in [:renames (input/image-reference old-number)]
                            (input/image-reference number)))))
                    {:attachments attachments :counter counter :renames {}}
                    (:attachments entry))

            text
            (str/replace (or (:text entry) "") #"\[IMAGE #\d+\]" #(get (:renames result) % %))]

        (assoc merged
          :attachments (:attachments result)
          :counter (max (long (:counter result)) (long (or (:image-counter entry) 0)))
          :texts (conj (:texts merged) text))))
    (let [reserved (into (input/image-reference-numbers (input/input->text (:input draft)))
                         (mapcat (fn [entry]
                                   (remove (set (keep :image-number (:attachments entry)))
                                     (input/image-reference-numbers (:text entry)))))
                         entries)]
      {:attachments (vec (:attachments draft))
       :counter (reduce max (long (or (:image-counter draft) 0)) reserved)
       :reserved reserved
       :texts []})
    entries))

(defn- restore-entries-to-input
  "Append queued submissions `entries` in queue order to tab `w`'s composer.

   A DRAFT, never a send: text, paste registries and staged attachment ownership
   return together. Stable content ids deduplicate files while preserving order."
  [w entries]
  (let [entries (vec (remove nil? entries))]
    (if (empty? entries)
      w
      (let [cur-text (input/input->text (:input w))
            images (merge-image-references w entries)
            texts (into (if (str/blank? cur-text) [] [cur-text]) (:texts images))
            combined (str/join "\n\n" (remove str/blank? texts))
            merged-pastes (reduce merge (or (:pastes w) {}) (map :pastes entries))
            merged-counter (apply max (or (:paste-counter w) 0) (map #(or (:paste-counter %) 0) entries))
            attachments (:attachments images)]

        (assoc w
          :input (text->input-state combined)
          :pastes merged-pastes
          :paste-counter merged-counter
          :image-counter (:counter images)
          :attachments attachments
          :input-history-index nil
          :input-history-draft nil)))))

(defn- apply-queue-order
  "Order the rows named by the gateway without moving or adding other rows."
  [tab turn-ids]
  (let [rows (:pending-sends tab)
        rank (zipmap turn-ids (range))
        listed? #(contains? rank (:turn-id %))
        ordered (sort-by (comp rank :turn-id) (filter listed? rows))
        selected (render/queued-row-key (get rows (get-in tab [:queue-focus :index])))
        pending (loop [rows (seq rows) ordered (seq ordered) result []]
                  (if-let [row (first rows)]
                    (if (listed? row)
                      (recur (next rows) (next ordered) (conj result (first ordered)))
                      (recur (next rows) ordered (conj result row)))
                    result))
        index (when selected
                (first (keep-indexed #(when (= selected (render/queued-row-key %2)) %1) pending)))]
    (cond-> (-> tab
                (assoc :pending-sends pending)
                (update :queue-order-revision (fnil inc 0)))
      (some? index) (assoc-in [:queue-focus :index] index))))

(reg-event-db :reconcile-queue-move
              (fn [db [_ workspace-id sid revision turn-ids]]
                (let [tab (db-for-tab db workspace-id)]
                  (if (and (= sid (get-in tab [:session :id]))
                           (= revision (:queue-order-revision tab)))
                    (update-tab db workspace-id #(-> %
                                                     (dissoc :queue-move-echoes)
                                                     (apply-queue-order turn-ids)))
                    db))))

(defn- settled-turn?
  [tab turn-id]
  (boolean (some #(= turn-id (chat/settled-turn-id %)) (some-> (:messages tab) rseq))))

(reg-event-db :queue-submit-flight
              (fn [db [_ tab-id sid client-id started?]]
                (let [tab (db-for-tab db tab-id)]
                  (if (and client-id (= sid (get-in tab [:session :id])))
                    (update-tab db tab-id #(if started?
                                             (assoc-in % [:queue-submits client-id] {})
                                             (update % :queue-submits dissoc client-id)))
                    db))))

(defn- note-queue-binding
  [tab turn-id client-id]
  (if (and turn-id (contains? (:queue-submits tab) client-id))
    (assoc-in tab [:queue-submits client-id :bound] turn-id)
    tab))

(defn- note-queue-removal
  [tab turn-id client-id]
  (let [flights (:queue-submits tab)
        client-id (if (contains? flights client-id)
                    client-id
                    (some (fn [[key flight]] (when (= turn-id (:bound flight)) key)) flights))]
    (cond
      client-id (update-in tab [:queue-submits client-id :removed] (fnil conj #{}) turn-id)
      ;; A deletion can precede the first binding. Only open submits keep it.
      (and turn-id (seq flights))
      (update tab :queue-submits update-vals #(update % :removed (fnil conj #{}) turn-id))
      :else tab)))

(reg-event-fx
  :sync-queued-turn
  ;; Reconcile queue mirrors by gateway turn ID. Adds are idempotent, updates rewrite
  ;; text, moves change order, and deletes remove rows. Live or retracted turns cannot return
  ;; on late events.
  (fn [db
       [_ workspace-id
        {:keys [op turn-id client-id text preview-text reason deliver attachments queue]
         mine-hint? :mine?
         :as chunk}]]
    (let [workspace-id (or workspace-id (current-tab-id db))]
      (cond (not (and workspace-id turn-id)) {:db db}
            (and (:reply-sid chunk)
                 (not= (:reply-sid chunk) (get-in (db-for-tab db workspace-id) [:session :id]))) {:db db}
            (and (:reply-sid chunk)
                 (contains? (get-in (db-for-tab db workspace-id) [:queue-submits client-id :removed]) turn-id))
            {:db (update-tab db workspace-id
                             #(update % :pending-sends
                                      (fn [rows] (filterv (fn [row] (or (:turn-id row) (not= client-id (:client-id row)))) rows))))}
            (and (contains? #{:add :update} op)
                 (settled-turn? (db-for-tab db workspace-id) turn-id)) {:db db}
            ;; Each local move waits for its own echo. During a quick burst, the echo of an
            ;; earlier step must not pull the row back. Any other order is the gateway truth.
            (= :move op)
            {:db (update-tab db
                             workspace-id
                             (fn [tab]
                               (let [[echo & more] (:queue-move-echoes tab)]
                                 (if (and echo (= echo (filterv (set echo) queue)))
                                   (assoc tab :queue-move-echoes (vec more))
                                   (-> tab
                                       (dissoc :queue-move-echoes)
                                       (apply-queue-order queue))))))}
            (and (contains? #{:add :update} op) (submission-retracted? db workspace-id client-id))
            {:db (update-tab db
                             workspace-id
                             (fn [w]
                               (update w
                                       :pending-sends
                                       (fn [q]
                                         (vec (remove #(same-submission? % turn-id client-id)
                                                (vec (or q []))))))))
             :fx [[:gateway-retract-queued (:id (:session (db-for-tab db workspace-id))) turn-id]]}
            :else
            {:db (update-tab
                   db
                   workspace-id
                   (fn [w]
                     (let [;; OURS when the correlation id the gateway echoed back was
                           ;; minted by THIS tab, or when a caller that already knows the
                           ;; provenance says so (the delete reconcile re-writing a row it
                           ;; just removed).
                           mine? (boolean (or mine-hint? (our-submission? workspace-id client-id)))
                           row (cond-> {:text text
                                        :preview-text (or preview-text text)
                                        :turn-id turn-id
                                        :queued-at-ms (System/currentTimeMillis)}
                                 client-id
                                 (assoc :client-id client-id)

                                 ;; `next_iteration` = marked for the running turn's next step.
                                 deliver
                                 (assoc :deliver deliver)

                                 mine?
                                 (assoc :mine? true))
                           live? (live-turn-mirror? w turn-id client-id)
                           ;; The row Enter already painted for THIS submission, found by the
                           ;; correlation id we sent as the idempotency key — the only handle that
                           ;; exists before the gateway turn id does. Gateway truth is merged INTO
                           ;; it, which is what keeps one submission at exactly one row.
                           mirrored (first (filter #(same-submission? % turn-id client-id)
                                                   (:pending-sends w)))
                           ;; Cancellation restores every dropped queued prompt to its session tab.
                           ;; Ordinary deletes and drains restore nothing, preventing duplicates.
                           restore?
                           (and (= op :delete) (= reason "cancelled") (some? mirrored) (not live?))
                           w' (update
                                (cond-> w
                                  (and (#{:add :update} op) (not live?))
                                  (note-queue-binding turn-id (or client-id (:client-id mirrored)))
                                  (= :delete op) (update :queue-delete-revision (fnil inc 0))
                                  (and (= :delete op) (not (:local-reply? chunk)))
                                  (note-queue-removal turn-id (or (:client-id mirrored) client-id)))
                                :pending-sends
                                (fn [q]
                                  (let [q (vec (or q []))
                                        same? #(same-submission? % turn-id client-id)
                                        mirrored? (boolean (some same? q))]

                                    (if live?
                                      (vec (remove same? q))
                                      (case op
                                        :add
                                        ;; Bind gateway truth into the row the user has been
                                        ;; looking at since Enter — never append a second one.
                                        (if mirrored?
                                          (mapv (fn [e]
                                                  (if (same? e)
                                                    (-> (merge e
                                                               (into {}
                                                                     (filter (comp some? val)
                                                                             (dissoc row
                                                                               :queued-at-ms))))
                                                        (dissoc :awaiting-ack? :unsent?))
                                                    e))
                                                q)
                                          (conj q row))

                                        :update
                                        (if mirrored?
                                          (mapv (fn [e]
                                                  (if (same? e)
                                                    (cond-> (assoc e
                                                              :text text
                                                              :preview-text (or preview-text text)
                                                              :agent-text text)
                                                      (contains? chunk :deliver)
                                                      (assoc :deliver deliver))
                                                    e))
                                                q)
                                          (conj q row))

                                        :delete
                                        (vec (remove same? q))

                                        q)))))]

                       (cond-> w'
                         restore?
                         ;; The row's own staged files win; a row mirrored from another
                         ;; channel has none, so it takes the bytes the frame carried.
                         (restore-entries-to-input [(cond-> mirrored
                                                      (str/blank? (:text mirrored))
                                                      (assoc :text text)

                                                      (and (empty? (:attachments mirrored))
                                                           (seq attachments))
                                                      (assoc :attachments attachments))])))))}))))

(reg-event-fx :clear-pending-sends
              ;; Explicit user action - escape hatch when the queued items are no
              ;; longer wanted. Cancelling the in-flight turn must NOT auto-drop
              ;; them; that would reintroduce silent loss. Also removes the matching
              ;; gateway queued records so they never auto-drain server-side.
              (fn [db _]
                (let [tab-id
                      (current-tab-id db)

                      sid
                      (get-in db [:session :id])

                      pending
                      (vec (:pending-sends (db-for-tab db tab-id)))]

                  {:db (update-tab db
                                   tab-id
                                   (fn [w]
                                     (-> (mark-retracted w pending)
                                         (assoc :pending-sends []))))
                   :fx (into []
                             (keep (fn [e]
                                     (when-let [tid (:turn-id e)]
                                       [:gateway-delete-queued sid tid tab-id e])))
                             pending)})))

(defn- take-queued
  "Take the queued rows at 0-based `idxs` out of tab `tab-id`, in queue order:
   `{:db :entries :fx}`. A row leaves the screen at once and its gateway record by
   `:gateway-delete-queued`. A row without a turn id yet is retracted for its enqueue ack.
   `f` gets the tab after the removal and the taken entries."
  [db tab-id idxs f]
  (let [sid
        (get-in (db-for-tab db tab-id) [:session :id])

        pending
        (vec (:pending-sends (db-for-tab db tab-id)))

        idxs
        (into (sorted-set) (filter #(< -1 (long %) (count pending))) idxs)

        entries
        (mapv pending idxs)]

    {:entries entries
     :position (when-let [index (first idxs)] (inc (long index)))
     :db (update-tab db
                     tab-id
                     (fn [w]
                       (->
                         (mark-retracted w entries)
                         (assoc :pending-sends
                                (into [] (keep-indexed #(when-not (contains? idxs %1) %2)) pending))
                         (f entries))))
     :fx (into []
               (keep #(when (and sid (:turn-id %))
                        [:gateway-delete-queued sid (:turn-id %) tab-id %]))
               entries)}))

(defn- edit-queued
  "Put queued rows `idxs` (0-based, in queue order) of the current tab back in the composer,
   below the draft and in queue order. Notifies `missing` when no row is there."
  [db idxs missing]
  (let [{:keys [db entries fx position]}
        (take-queued db (current-tab-id db) idxs restore-entries-to-input)]
    (if (empty? entries)
      {:db db :fx [[:notify missing :info 1500]]}
      ;; Like an ArrowUp recall: the slash overlay stays shut until the text changes.
      {:db (assoc db
             :slash-command-index 0
             :slash-command-hidden? true
             :queue-edit-position (min (long (or (:queue-edit-position db) position))
                                       (long position)))
       ;; `true`: the rows came back to the editor, so their images come too.
       :fx (mapv #(conj % true) fx)})))

(defn- last-queued-index [db] (dec (count (:pending-sends (db-for-tab db (current-tab-id db))))))

;; Put queued row `n` (1-based; nil for the last row) back in the composer.
(reg-event-fx :queue-edit-nth
              (fn [db [_ n]]
                (edit-queued db
                             [(if n (dec (long n)) (last-queued-index db))]
                             (if (and n (not (neg? (long (last-queued-index db)))))
                               (str "No queued message " n)
                               "Nothing is queued"))))

;; ── C-x e: queue focus ─────────────────────────────────────────────────────

(def ^:private ^:const queue-undo-ms
  "How long `u` can bring back the rows that Delete removed in queue focus."
  8000)

(defn queue-undo-open?
  "Whether `u` can still bring back the rows that queue focus removed, at `now-ms`."
  [db now-ms]
  (boolean (when-let [until (get-in db [:queue-removed :until-ms])]
             (< (long now-ms) (long until)))))

(defn- focus-idxs
  "The rows that a queue focus verb acts on: the marked rows, else the selected row."
  [db]
  (let [pending
        (vec (:pending-sends db))

        {:keys [index marked]}
        (:queue-focus db)

        picked
        (into [] (keep-indexed #(when (contains? marked (render/queued-row-key %2)) %1)) pending)]

    (if (seq picked) picked (if (get pending index) [index] []))))

(reg-event-fx :queue-focus
              ;; C-x q e: the keys act on the Queued block until Esc. The last row, next to
              ;; the prompt, is selected first.
              (fn [db _]
                (if (empty? (:pending-sends db))
                  {:db db :fx [[:notify "Nothing is queued" :info 1500]]}
                  {:db (assoc db
                         :queue-focus {:index (dec (count (:pending-sends db))) :marked #{}})})))

(reg-event-db :queue-blur
              (fn [db _]
                (assoc db :queue-focus nil)))

(reg-event-db :queue-focus-move
              (fn [db [_ delta]]
                (let [n (count (:pending-sends db))]
                  (cond-> db
                    (and (:queue-focus db) (pos? n))
                    (update-in [:queue-focus :index]
                               #(max 0 (min (dec n) (+ (long (or % 0)) (long delta)))))))))

(reg-event-fx :queue-focus-reorder
              (fn [db [_ delta]]
                (let [rows (vec (:pending-sends db))
                      tid (:turn-id (get rows (get-in db [:queue-focus :index])))
                      order (into [] (keep :turn-id) rows)
                      index (first (keep-indexed #(when (= tid %2) %1) order))
                      target (when index (+ (long index) (long delta)))
                      sid (get-in db [:session :id])]
                  (if (and sid tid target (< -1 (long target) (count order)))
                    {:db (-> db
                             (apply-queue-order (assoc order index (get order target) target tid))
                             (update :queue-move-echoes (fnil conj [])
                                     (assoc order index (get order target) target tid)))
                     :fx [[:gateway-move-queued sid tid (inc (long target)) (current-tab-id db) order
                           (inc (long (or (:queue-order-revision db) 0)))]]}
                    {:db db}))))

(reg-event-db :queue-focus-select
              (fn [db [_ n]]
                (cond-> db
                  (and (:queue-focus db) (<= 1 (long n) (count (:pending-sends db))))
                  (assoc-in [:queue-focus :index] (dec (long n))))))

(reg-event-db :queue-focus-mark
              (fn [db _]
                (if-let [row (get (vec (:pending-sends db)) (get-in db [:queue-focus :index]))]
                  (update-in db
                             [:queue-focus :marked]
                             (fn [marked]
                               (let [k (render/queued-row-key row)
                                     marked (or marked #{})]

                                 (if (contains? marked k) (disj marked k) (conj marked k)))))
                  db)))

(reg-event-fx :queue-focus-edit
              ;; Enter: the marked rows, else the selected row, go back to the composer as one
              ;; draft, oldest first. The focus ends, so the person can edit at once.
              (fn [db _]
                (edit-queued (assoc db :queue-focus nil) (focus-idxs db) "Nothing is queued")))

(reg-event-fx
  :queue-focus-deliver
  ;; s / l: send the rows at the running turn's next step, or take that back.
  ;; A command or a row that the gateway did not accept yet cannot move.
  (fn [db [_ deliver]]
    (let [rows (filterv render/markable-queued-row?
                 (map (vec (:pending-sends db)) (focus-idxs db)))]
      (if (empty? rows)
        {:db db :fx [[:notify "Only a message that the gateway accepted can move" :info 1500]]}
        {:db (assoc-in db [:queue-focus :marked] #{})
         :fx (mapv #(vector :dispatch [:queue-send-now nil (:turn-id %) deliver]) rows)}))))

(reg-event-fx
  :queue-focus-remove
  ;; Delete: remove the rows from the queue. `u` brings them back for a short time.
  (fn [db _]
    (let [tab-id
          (current-tab-id db)

          {:keys [db entries fx]}
          (take-queued db
                       tab-id
                       (focus-idxs db)
                       (fn [w _]
                         w))

          n
          (count entries)]

      (if (zero? n)
        {:db db}
        {:db (-> db
                 (assoc :queue-removed {:entries entries
                                        :until-ms (+ (System/currentTimeMillis)
                                                     (long queue-undo-ms))})
                 (assoc-in [:queue-focus :marked] #{})
                 (update-in [:queue-focus :index]
                            #(max 0 (min (long (or % 0)) (dec (count (:pending-sends db)))))))
         :fx (conj fx
                   [:notify (str "Removed " n " queued message" (when (> n 1) "s") " · u undo")
                    :info 3000])}))))

(reg-event-fx :queue-focus-undo
              ;; u: queue the removed rows again, at the end of the queue and in their order.
              ;; Each one is a new submission with a new client id, so no retraction hides it.
              (fn [db _]
                (if-not (queue-undo-open? db (System/currentTimeMillis))
                  {:db db :fx [[:notify "Nothing to undo" :info 1500]]}
                  (let [tab-id
                        (current-tab-id db)

                        session
                        (:session db)

                        workspace
                        (when session (active-workspace db))

                        entries
                        (mapv (fn [e]
                                (-> e
                                    (select-keys [:text :preview-text :agent-text :pastes
                                                  :paste-counter :image-counter :attachments])
                                    (assoc :client-id (mint-client-id tab-id)
                                           :mine? true
                                           :queued-at-ms (System/currentTimeMillis))
                                    (update :agent-text #(or % (:text e)))
                                    (cond->
                                      session
                                      (assoc :awaiting-ack? true))))
                              (get-in db [:queue-removed :entries]))]

                    {:db (-> db
                             (assoc :queue-removed nil)
                             (update :pending-sends #(into (vec (or % [])) entries))
                             (cond->
                               (:queue-focus db)
                               (assoc-in [:queue-focus :index]
                                 (+ (count (:pending-sends db)) (dec (count entries))))))
                     :fx (if session
                           (mapv #(vector :gateway-enqueue tab-id session % nil nil {} workspace)
                                 entries)
                           [])}))))

(defn- set-queued-deliver
  "Write the delivery mode of ONE mirrored queue row: `next_iteration` (marked for
   the running turn's next step) or `turn_end` (the default). Used for the fast
   local echo of a `→` press and for the roll-back when the gateway refused it.
   Gateway truth still arrives through `:sync-queued-turn` (`turn.queued.updated`)."
  [db workspace-id turn-id deliver]
  (if-not (and workspace-id turn-id)
    db
    (update-tab
      db
      workspace-id
      (fn [w]
        (update w
                :pending-sends
                (fn [q]
                  (mapv (fn [e]
                          (if (= (str (:turn-id e)) (str turn-id)) (assoc e :deliver deliver) e))
                        (vec (or q [])))))))))

(reg-event-db :set-queued-deliver
              (fn [db [_ workspace-id turn-id deliver]]
                (set-queued-deliver db (or workspace-id (current-tab-id db)) turn-id deliver)))

(reg-event-fx :queue-send-now
              ;; `→` on ONE queue row. `next_iteration` sends the message into the
              ;; running turn at its next step; `turn_end` takes the mark back. The row
              ;; is echoed locally at once; `:gateway-mark-queued` rolls it back when the
              ;; gateway refuses.
              (fn [db [_ workspace-id turn-id deliver]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      tab
                      (db-for-tab db workspace-id)

                      sid
                      (:id (:session tab))

                      row
                      (some #(when (= (str (:turn-id %)) (str turn-id)) %) (:pending-sends tab))]

                  (if-not (and sid row (render/markable-queued-row? row))
                    {:db db}
                    {:db (set-queued-deliver db workspace-id turn-id deliver)
                     :fx [[:gateway-mark-queued sid turn-id deliver workspace-id]]}))))

(reg-event-fx :queue-send-nth
              ;; C-x 1-9: press the ` Send ` / ` Unsend ` button of queue row `n`
              ;; (1-based, top row first). A row without a button does nothing.
              (fn [db [_ workspace-id n]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      row
                      (get (vec (:pending-sends (db-for-tab db workspace-id))) (dec (long n)))]

                  (if-not (and row (render/markable-queued-row? row))
                    {:db db}
                    {:fx [[:dispatch
                           [:queue-send-now workspace-id (:turn-id row)
                            (if (render/marked-queued-row? row)
                              gateway-contract/default-queued-turn-deliver
                              gateway-contract/queued-turn-deliver-next-iteration)]]]}))))

(reg-event-fx
  :queue-send-all-now
  ;; `→ Send now` on the queue header: mark EVERY markable row for the next
  ;; step, in queue order. Commands and local-only rows stay as they are.
  (fn [db [_ workspace-id]]
    (let [workspace-id
          (or workspace-id (current-tab-id db))

          tab
          (db-for-tab db workspace-id)

          sid
          (:id (:session tab))

          rows
          (filterv #(and (render/markable-queued-row? %) (not (render/marked-queued-row? %)))
            (:pending-sends tab))]

      (if-not (and sid (seq rows))
        {:db db}
        {:db (reduce (fn [db row]
                       (set-queued-deliver db
                                           workspace-id
                                           (:turn-id row)
                                           gateway-contract/queued-turn-deliver-next-iteration))
                     db
                     rows)
         :fx [[:gateway-send-queue-now sid workspace-id (mapv :turn-id rows)]]}))))

(reg-event-fx :drain-pending
              ;; Pop one queued submission for `workspace-id`. When it carries a
              ;; gateway turn id the gateway already (auto-)started it, so ATTACH and
              ;; render its result instead of submitting again. Without a gateway id
              ;; (submit failed) fall back to a fresh local `:send-message`.
              (fn [db [_ workspace-id]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      source-db
                      (db-for-tab db workspace-id)

                      q
                      (vec (or (:pending-sends source-db) []))

                      head
                      (first q)]

                  (cond (or (nil? head)
                            ;; The head is still mid-round-trip to the gateway
                            ;; (`:awaiting-ack?`). Sending it locally now would submit the
                            ;; same text TWICE — once from here, once as the queued turn
                            ;; the ack is about to confirm. The ack binds a turn id (the
                            ;; gateway owns the send from then on), and the failure path
                            ;; marks the row `:unsent?` and nudges this drain again.
                            (:awaiting-ack? head)
                            ;; Held does not mean started. Attaching here would keep
                            ;; the tab busy forever behind a turn the gateway paused.
                            (:queue-paused source-db)
                            ;; A turn is ALREADY streaming into this tab (e.g. the
                            ;; persistent event listener attached a sibling-started turn
                            ;; first): draining now would double-attach the same turn.
                            ;; The queue pops again on the NEXT terminal.
                            (:loading? source-db))
                        {:db db}
                        (:turn-id head)
                        {:db db :fx [[:drain-idle-queue (get-in source-db [:session :id])]]}
                        :else {:db (update-tab db
                                               workspace-id
                                               (fn [w]
                                                 (assoc w
                                                   :pending-sends (vec (rest q))
                                                   :pastes (or (:pastes head) {})
                                                   :paste-counter (or (:paste-counter head) 0)
                                                   :image-counter (or (:image-counter head) 0)
                                                   :attachments (vec (or (:attachments head) [])))))
                               :fx [[:dispatch [:send-message (:text head) workspace-id]]]}))))

(reg-event-fx
  :attach-running-turn
  ;; Attach once to an already-running turn, seeded with its canonical gateway start
  ;; time, then stream it into the owning tab.
  (fn [db [_ workspace-id session]]
    (let [workspace-id
          (or workspace-id (current-tab-id db))

          sid
          (:id session)

          tid
          (:current-turn-id session)

          ;; FIRST mirror the gateway's queued backlog (queued from
          ;; ANY channel — chat/resume-session :queued-turns) into
          ;; this tab's local queue, dedup'd by gateway turn id.
          ;; Runs even when nothing is running: a cancel leaves the
          ;; backlog queued server-side, and resume must surface it
          ;; instead of silently dropping it.
          db
          (if-let [qs (and workspace-id (seq (:queued-turns session)))]
            (update-tab
              db
              workspace-id
              (fn [w]
                (update w
                        :pending-sends
                        (fn [q]
                          (let [q (vec (or q []))]
                            (into q
                                  (keep
                                    (fn [{:keys [turn-id client-id text preview-text queued-at-ms
                                                 deliver]}]
                                      (when-not (or (some #(same-submission? % turn-id client-id) q)
                                                    (live-turn-mirror? w turn-id client-id))
                                        (cond-> {:text text
                                                 ;; Gateway-derived row text (image paths already
                                                 ;; chipped); falls back to the raw request.
                                                 :preview-text (or preview-text text)
                                                 :turn-id turn-id
                                                 :queued-at-ms (or queued-at-ms
                                                                   (System/currentTimeMillis))}
                                          client-id
                                          (assoc :client-id client-id)

                                          deliver
                                          (assoc :deliver deliver)

                                          ;; Re-attach (tab reopen / project switch) seeds the
                                          ;; backlog from the gateway snapshot: ownership comes
                                          ;; from the SAME echoed id, so a cancel still knows
                                          ;; which rows may return to this composer.
                                          (our-submission? workspace-id client-id)
                                          (assoc :mine? true)))))
                                  qs))))))
            db)

          target
          (db-for-tab db workspace-id)]

      (if-not (and workspace-id
                   sid
                   tid
                   (session-running? session)
                   (not (:loading? target))
                   (not (:gateway-turn-id target)))
        ;; Not attaching a live turn here. But if the session is IDLE with a
        ;; server-side queued backlog (left queued by a cancel, or submitted
        ;; from another channel while we were away) and this tab isn't already
        ;; busy, kick the queue into motion so it starts RIGHT AWAY on
        ;; open/resume instead of sitting there. The daemon starts the head
        ;; turn and emits turn.started, which our event subscription turns into
        ;; :sibling-turn-started -> :attach-running-turn (which paints it).
        (if (and workspace-id
                 sid
                 (not (session-running? session))
                 (seq (:queued-turns session))
                 (not (:loading? target))
                 (not (:gateway-turn-id target)))
          {:db db :fx [[:drain-idle-queue sid]]}
          {:db db})
        (let [token
              (vis/cancellation-token)

              client-turn-id
              (str (java.util.UUID/randomUUID))

              request-text
              (or (:running-request session) "")]

          {:db (update-tab
                 db
                 workspace-id
                 (fn [w]
                   (-> w
                       (update :messages
                               conj
                               (assoc (chat/user-message request-text)
                                 :client-turn-id client-turn-id
                                 :session-turn-id tid
                                 :request-kind (:running-request-kind session)
                                 :council (:running-council session)))
                       (update :messages
                               conj
                               (assoc (pending-assistant-for request-text)
                                 :client-turn-id client-turn-id))
                       ;; The turn we are ATTACHING as running must not
                       ;; ALSO linger as a "Queued" row: the backlog mirror
                       ;; above (and any in-flight :sync-queued-turn :add)
                       ;; may have seeded `tid` from a snapshot taken while it
                       ;; was still queued. Strip it so it paints once — as
                       ;; the live turn — not a second time under Queued.
                       (update :pending-sends
                               (fn [q]
                                 (vec (remove #(same-submission? % tid (:running-client-id session))
                                        (or q [])))))
                       (assoc :scroll scroll/follow
                              :loading? true
                              :cancel-token token
                              :gateway-turn-id tid
                              :live-turn-client-id client-turn-id
                              :cancelling? false
                              :progress {:iterations []}
                              :turn-start-ms (or (:running-started-at session)
                                                 (System/currentTimeMillis))
                              :input-history-index nil
                              :input-history-draft nil)
                       (stamp-turn-messages {:turn-id tid
                                             :turn-position (:running-position session)
                                             :created-at-ms (:running-created-at session)}))))
           })))))

(reg-event-fx :sibling-turn-started
              ;; A turn STARTED on this session from a SIBLING channel (another TUI, the
              ;; web) while this tab sat idle — delivered by the tab's persistent event
              ;; subscription (chat/subscribe-session-events!), which is the only way an
              ;; idle tab hears about it. Synthesize the running-session shape
              ;; :attach-running-turn expects and hand off; its guards plus ours (already
              ;; loading / already attached) make this a no-op for the tab that started
              ;; or drained onto the turn itself.
              (fn [db [_ workspace-id {:keys [turn-id request request-kind council started-at-ms]}]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      target
                      (db-for-tab db workspace-id)

                      session
                      (:session target)

                      ;; Already OUR live turn — the drain/attach machinery owns it.
                      ours?
                      (boolean (and turn-id (= turn-id (:gateway-turn-id target))))

                      ;; BUSY tab: a turn is still streaming here — typically the very turn
                      ;; whose terminal the gateway used to DRAIN this one. Dropping the start
                      ;; lost the message outright: `turn.queued.drained` (delivered on the
                      ;; same subscription, always before our local completion lands) has
                      ;; already removed the mirrored queue row, so `:drain-pending` finds
                      ;; nothing and cannot show the new turn. Defer the start until
                      ;; `:message-received` settles the tab.
                      busy?
                      (boolean (or (:loading? target) (:gateway-turn-id target)))]

                  (cond (or (nil? workspace-id) (nil? session) (nil? turn-id) ours?
                            (settled-turn? target turn-id)) {:db db}
                        busy? {:db (update-tab db
                                               workspace-id
                                               #(assoc %
                                                  :deferred-sibling-start
                                                  {:turn-id turn-id
                                                   :request request
                                                   :request-kind request-kind
                                                   :council council
                                                   :started-at-ms started-at-ms}))}
                        :else {:db (update-tab db workspace-id #(dissoc % :deferred-sibling-start))
                               :fx [[:dispatch
                                     [:attach-running-turn workspace-id
                                      (assoc session
                                        :status "running"
                                        :current-turn-id turn-id
                                        :running-request request
                                        :running-request-kind request-kind
                                        :running-council council
                                        :running-started-at started-at-ms)]]]}))))

(reg-event-fx :restore-pending-to-input
              ;; A user cancel with a queued backlog must NOT auto-send the next message.
              ;; Pull every queued (not-yet-started) submission back into the editor —
              ;; appended after whatever the cancelled prompt already restored — and delete
              ;; the matching gateway queued records so nothing drains server-side.
              (fn [db [_ workspace-id]]
                (let [workspace-id
                      (or workspace-id (current-tab-id db))

                      source-db
                      (db-for-tab db workspace-id)

                      pending
                      (vec (or (:pending-sends source-db) []))

                      ;; Restore only prompts submitted by this tab; gateway broadcasts remain the
                      ;; source of truth for removing all queue mirrors.
                      mine
                      (vec (filter :mine? pending))

                      mirrors
                      (vec (remove :mine? pending))

                      sid
                      (get-in source-db [:session :id])]

                  (if (empty? mine)
                    {:db db}
                    {:db (update-tab db
                                     workspace-id
                                     (fn [w]
                                       (-> (restore-entries-to-input w mine)
                                           (mark-retracted mine)
                                           (assoc :pending-sends mirrors))))
                     :fx (into [[:notify "Queue restored to input — not sent" :info 2000]]
                               (keep (fn [e]
                                       (when-let [tid (:turn-id e)]
                                         [:gateway-delete-queued sid tid workspace-id e])))
                               mine)}))))

(defn- gateway-cancel-turn-or-current!
  "Cancel the gateway turn, retrying transient transport failures.

   With a known `tid`, use the id-addressed route; otherwise name the turn by
   `owner-key` — the correlation id THIS tab sent as the submission's
   `idempotency_key` — on `cancel-current`, for the Esc-before-`turn.started`
   race. With NEITHER, nothing of ours is running: the session is shared, so a
   blind `cancel-current` would stop whatever another channel (the companion
   app, the web, a second TUI) is running, and we send nothing at all.

   HTTP errors are semantic responses and are returned immediately. Discovery,
   connection, and other transport failures are retried because dropping one
   cancel leaves the provider running and makes the user's next request queue
   behind the supposedly cancelled turn."
  [sid tid owner-key]
  (when (and sid (or tid owner-key))
    (loop [attempt 1]
      (let [outcome (try {:response (if tid
                                      (vis/gateway-cancel-turn! sid tid)
                                      (vis/gateway-cancel-current-turn! sid owner-key))}
                         (catch clojure.lang.ExceptionInfo e
                           (let [data (ex-data e)]
                             (if (:http-status data)
                               {:response {:error (keyword (or (get-in data ["error" "type"]) "gateway-error"))
                                           :http-status (:http-status data)}}
                               {:transport-error e})))
                         (catch Throwable t {:transport-error t}))]
        (cond (contains? outcome :response) (:response outcome)
              (>= (long attempt) 3) {:error :gateway-unreachable}
              :else (do (Thread/sleep (* 200 (long attempt))) (recur (inc (long attempt)))))))))

(def ^:private gateway-terminal-cancel-errors
  "Gateway cancel errors that mean the server turn is ALREADY gone/terminal —
   safe to clear local cancelling state immediately (no completion event will
   ever arrive)."
  #{:turn-not-found :not-running :no-running-turn})

(reg-event-fx :cancel-turn
              ;; `:loading?` is only THIS tab's BELIEF about the session. The daemon is the
              ;; authority: a dropped terminal event, an SSE gap across a reconnect, or a turn
              ;; started from another channel all leave work running that this tab is not
              ;; painting. This handler used to return `{:db db}` in that case — no gateway
              ;; call, no message, nothing — so a human could press cancel for ten minutes and
              ;; never send one request nor hear one word back. A cancel that was ASKED FOR must
              ;; never vanish: when this tab has nothing of its own to stop, ask the gateway what
              ;; the session is really running and cancel that turn BY ITS OWN ID. A cancel shows
              ;; only in the transcript; it shows no notification.
              (fn [db _]
                (cond
                  ;; A person stops a subagent only through its leader: that stop also stops the children.
                  (keymap/subagent-session? db) {:db db}
                  (not (:loading? db)) (if-let [sid (get-in db [:session :id])]
                                         {:db db :fx [[:cancel-detached-turn sid]]}
                                         {:db db})
                  (:cancelling? db) {:db db}
                  :else (let [sid
                              (get-in db [:session :id])

                              tid
                              (:gateway-turn-id db)

                              cancel-client-id
                              (when-not tid (:live-turn-client-id db))

                              token
                              (:cancel-token db)

                              cancel-key
                              (System/currentTimeMillis)

                              db'
                              (cond-> (assoc db :cancelling? true :cancelling-at-ms cancel-key)
                                cancel-client-id
                                (assoc :cancel-awaiting-client-id cancel-client-id))]

                          ;; Esc must never wait for gateway discovery, HTTP, or the daemon's durable
                          ;; cancel stamp. Commit the visible state first, synchronously fire the LOCAL
                          ;; token next, and send the server cancel on its own daemon thread. The old
                          ;; inline HTTP call could block the Lanterna input loop for its full 30s timeout,
                          ;; delaying the local interrupt and making the TUI look disconnected.
                          {:db db'
                           :fx [[:cancel-local-turn token]
                                [:gateway-cancel-active sid tid cancel-key
                                 (:live-turn-client-id db) (current-tab-id db)]]}))))

(defn- settle-cancelled-turn
  "Settle a cancelled turn with the trace already shown in the tab."
  [db]
  (let [settled (dissoc (clear-active-turn-state db) :submitted-input)
        idx (pending-assistant-index (:messages settled) (:live-turn-client-id db))]
    (if (some? idx)
      (let [message (get-in settled [:messages idx])]
        (update settled :messages replace-pending-assistant
                (completion-response
                  (terminal-content {:status :cancelled :turn-id (:gateway-turn-id db)})
                  (get-in message [:terminal-pending :trace])
                  nil
                  {:status :cancelled :client-turn-id (:client-turn-id message)})))
      settled)))

(def ^:private turn-cancel-success-statuses
  (set (get-in (contract-document/schema-document "gateway") ["$defs" "turn_cancel_success" "properties" "status" "enum"])))

(reg-event-fx :gateway-cancel-result
              (fn [db [_ cancel-key result target-id]]
                (let [tab-id (or target-id (current-tab-id db))
                      tab (db-for-tab db tab-id)]
                  (if-not (and cancel-key (:cancelling? tab) (= cancel-key (:cancelling-at-ms tab)))
                    {:db db}
                    (cond
                      (or (false? (get result "accepted"))
                          (contains? gateway-terminal-cancel-errors (:error result)))
                      (let [tid (or (:gateway-turn-id tab) (get result "turn_id"))
                            client-id (:live-turn-client-id tab)
                            now (System/currentTimeMillis)]
                        {:db (update-tab db tab-id #(assoc % :cancelling? false :cancelling-at-ms nil
                                                           :refused-stop-probe {:tid tid :client-id client-id :at now}))
                         :fx [[:probe-turn-liveness tab-id (get-in tab [:session :id]) tid client-id]]})

                      (and (not (:http-status result)) (not (:error result))
                           (turn-cancel-success-statuses (or (get result "status") (:status result))))
                      {:db (update-tab db tab-id settle-cancelled-turn)
                       :fx (cond-> []
                             (some :mine? (:pending-sends tab))
                             (conj [:dispatch [:restore-pending-to-input tab-id]]))}

                      :else {:db db})))))

(reg-event-fx :cancel-tab-turn
              ;; Best-effort SERVER-side cancel for the turn running in `tab-id`'s session —
              ;; fired by the close-busy-tab prompt's "Cancel the turn and close" choice
              ;; (screen/close-tab-with-prompt!). The tab is about to CLOSE, so no local
              ;; cancelling state is armed (there will be no tab left to clear or self-heal);
              ;; reaching the daemon is the whole point. Reads the tab's session + gateway
              ;; turn id from `:tab-locals` (`sync-active-tab` snapshots the ACTIVE tab there
              ;; too), and `gateway-cancel-turn-or-current!` falls back to the tid-less
              ;; `cancel-current` when the turn id never bound.
              (fn [db [_ tab-id]]
                (let [db
                      (-> db
                          ensure-tabs
                          sync-active-tab)

                      target-id
                      (or tab-id (current-tab-id db))

                      snap
                      (get-in db [:tab-locals target-id])

                      sid
                      (some-> snap
                              :session
                              :id)

                      tid
                      (:gateway-turn-id snap)]

                  {:db db
                   :fx (cond-> []
                         sid
                         (conj [:gateway-cancel-active sid tid nil
                                (:live-turn-client-id snap)]))})))

(reg-event-fx :cancel-self-heal-tick
              (fn [db [_ now-ms]]
                (let [now (or now-ms (System/currentTimeMillis))
                      since (:cancelling-at-ms db)]
                  (if (and (:cancelling? db) since
                           (>= (- (long now) (long since)) (long cancel-self-heal-timeout-ms)))
                    {:db (assoc db :cancelling-at-ms now)
                     :fx [[:gateway-cancel-active (get-in db [:session :id]) (:gateway-turn-id db)
                           now (:live-turn-client-id db) (current-tab-id db)]]}
                    {:db db}))))

(defn- loading-tab-ids
  "Ids of every tab with a turn in flight — the ACTIVE tab (db root) plus each
   loading `:tab-locals` snapshot."
  [db]
  (let [active (current-tab-id db)]
    (cond-> (vec (keep (fn [[tab-id snap]]
                         (when (and (not= tab-id active) (:loading? snap)) tab-id))
                       (:tab-locals db)))
      (:loading? db)
      (conj active))))

(defn- turn-liveness-probe-due?
  "True when a tab's in-flight turn has outlived `turn-liveness-grace-ms`, its
   session stream delivered nothing for `stream-silence-ms` (`seen-ms` is the last
   event, or nil), and it was not probed within `stream-silence-ms`. A pending
   cancel is skipped — `:cancel-self-heal-tick` already owns that path."
  [tab now-ms seen-ms]
  (let [now
        (long now-ms)

        start
        (long (or (:turn-start-ms tab) now))]

    (boolean (and (:loading? tab)
                  (:gateway-turn-id tab)
                  (not (:cancelling? tab))
                  (>= (- now start) (long turn-liveness-grace-ms))
                  (>= (- now (max start (long (or seen-ms 0)))) (long stream-silence-ms))
                  (>= (- now (long (or (:liveness-probed-at-ms tab) 0)))
                      (long stream-silence-ms))))))

(reg-event-fx
  :turn-liveness-tick
  ;; Settle missed completions when a tab goes quiet.
  (fn [db [_ now-ms]]
    (let [now (long (or now-ms (System/currentTimeMillis)))]
      (reduce (fn [{:keys [db fx] :as acc} tab-id]
                (let [tab (db-for-tab db tab-id)
                      sid (get-in tab [:session :id])
                      {:keys [tid client-id at]} (:refused-stop-probe tab)
                      probe-tid (or (:gateway-turn-id tab) tid)]
                  (cond
                    (and sid at (or probe-tid client-id) (not (:cancelling? tab))
                         (>= (- now (long at)) (long turn-liveness-probe-interval-ms)))
                    {:db (update-tab db tab-id #(assoc-in % [:refused-stop-probe :at] now))
                     :fx (conj (or fx []) [:probe-turn-liveness tab-id sid probe-tid client-id])}

                    (and sid (nil? at) (turn-liveness-probe-due? tab now (vis/session-stream-seen-ms sid)))
                    {:db (update-tab db tab-id #(assoc % :liveness-probed-at-ms now))
                     :fx (conj (or fx []) [:probe-turn-liveness tab-id sid
                                           (:gateway-turn-id tab) (:live-turn-client-id tab)])}

                    :else acc)))
              {:db db}
              (loading-tab-ids db)))))

(reg-event-db :history-media-loaded
              (fn [db [_ sid before after]]
                (if-let [tab-id (tab-id-for-session db sid)]
                  (update-tab db tab-id
                              (fn [tab]
                                (update tab :messages
                                        (fn [messages]
                                          (mapv #(if (= % before) after %) messages)))))
                  db)))

(defn- session-tab?
  [tab sid]
  (and sid (= (str sid) (str (get-in tab [:session :id])))))

(declare prove-turn)

(defn- full-trace?
  [rows iteration-count]
  (and (seq rows) (not-any? :is-partial rows)
       (or (nil? iteration-count) (>= (count rows) (long iteration-count)))))

(defn- prove-transcript
  [tab messages]
  (reduce (fn [tab message]
            (if-let [tid (chat/settled-turn-id message)]
              (let [rows (:traces message)]
                (-> tab (prove-turn tid :settled)
                    (prove-iterations tid rows (full-trace? rows (:iteration-count message)))))
              tab))
          tab messages))

(defn- bind-direct-pair
  [tab client-id tid]
  (update tab :messages
          (fn [messages]
            (mapv #(cond-> % (= client-id (:client-turn-id %)) (assoc :session-turn-id tid)) messages))))

(defn- merge-transcript-messages
  [tab messages]
  (let [deferred (:deferred-transcript tab)
        fresh (into #{} (keep :session-turn-id) messages)
        messages (if (seq deferred)
                   (into (vec (remove #(fresh (:session-turn-id %)) deferred)) messages)
                   messages)
        pending (some #(when (and (pending-assistant-message? %) (:awaiting-turn-id? %)
                                (nil? (:session-turn-id %))) %)
                      (:messages tab))
        client-id (:client-turn-id pending)
        tid (when client-id
              (some #(when (= client-id (:client-turn-id %)) (:session-turn-id %)) messages))
        settled (into {} (keep #(when-let [id (chat/settled-turn-id %)] [id %])) messages)
        tab (cond-> tab tid (bind-direct-pair client-id tid))
        tab (prove-transcript tab messages)
        tab (update tab :messages
                    (fn [rows]
                      (mapv (fn [row]
                              (if-let [stored (and (pending-assistant-message? row) (settled (:session-turn-id row)))]
                                (cond-> (assoc row :stored-result? true)
                                  (seq (:traces stored)) (assoc :traces (:traces stored)))
                                row)) rows)))]
    (if (and pending (not tid) (some #(and (= :user (:role %)) (not (:client-turn-id %))) messages))
      ;; Do not paint a second copy of an unbound local prompt.
      (assoc tab :deferred-transcript messages)
      (let [owned (into (if-let [tid (:gateway-turn-id tab)] #{tid} #{})
                        (comp (filter pending-assistant-message?) (keep :session-turn-id))
                        (:messages tab))
            incoming (remove #(contains? owned (:session-turn-id %)) messages)
            ids (into #{} (keep :session-turn-id) incoming)
            tab (dissoc tab :deferred-transcript)]
        (if (empty? ids)
          tab
          (let [[older tail] (split-with #(not (contains? ids (:session-turn-id %))) (:messages tab))]
            (assoc tab :messages (into (into (vec older) incoming)
                                       (remove #(contains? ids (:session-turn-id %)) tail)))))))))

(defn- merge-deferred-transcript
  [tab]
  (if-some [messages (:deferred-transcript tab)]
    (merge-transcript-messages (dissoc tab :deferred-transcript) messages)
    tab))

(reg-event-db :merge-transcript-tail
              (fn [db [_ tab-id sid messages token]]
                (let [tab (db-for-tab db tab-id)]
                  (if (and (session-tab? tab sid)
                           (identical? token (get-in tab [:attach-read :token])))
                    (update-tab db tab-id #(merge-transcript-messages % messages))
                    db))))

(reg-event-db :merge-deferred-transcript
              (fn [db [_ tab-id sid]]
                (if (session-tab? (db-for-tab db tab-id) sid)
                  (update-tab db tab-id merge-deferred-transcript)
                  db)))

(defn any-background-loading?
  "True when a non-active tab has a turn in flight."
  [db]
  (let [active (current-tab-id db)]
    (boolean (some (fn [[tab-id snap]]
                     (and (not= tab-id active) (:loading? snap)))
                   (:tab-locals db)))))

(defn- show-stream-progress
  [tab]
  (let [{:keys [stream-timeline previous-iterations iterations truncated-iteration]} (:progress tab)
        rows (into (vec previous-iterations) (progress/timeline-rows stream-timeline))
        rows (if truncated-iteration
               (let [position (dec (long truncated-iteration))]
                 (if (some #(= position (:position %)) rows)
                   (mapv #(cond-> % (= position (:position %)) (assoc :is-partial true)) rows)
                   (->> (conj rows {:position position :iteration truncated-iteration :is-partial true})
                        (sort-by :position) vec)))
               rows)]
    (assoc-in tab [:progress :iterations] (retain-activity-reads iterations (clip-live-reasoning rows)))))

(reg-event-db :note-truncated-iteration
              (fn [db [_ tab-id tid iteration]]
                (update-tab db tab-id
                            (fn [tab]
                              (let [iteration (or iteration (some-> tab :progress :stream-timeline last key) 1)]
                                (if (and (:loading? tab) (= tid (:gateway-turn-id tab)))
                                  (-> tab (assoc-in [:progress :truncated-iteration] iteration)
                                      show-stream-progress)
                                  tab))))))

(defn- stored-turn-seen?
  [tab tid]
  (or (settled-turn? tab tid)
      (some #(or (and (:stored-result? %) (= tid (:session-turn-id %)))
                 (and (= tid (get-in % [:terminal-pending :turn-id]))
                      (get-in % [:terminal-pending :status])))
            (:messages tab))))

(defn- turn-seen?
  [tab tid]
  (or (= tid (:gateway-turn-id tab)) (stored-turn-seen? tab tid)))

(defn- queue-event?
  [{:keys [event-type]}]
  (or (str/starts-with? (str event-type) "turn.queued") (#{"queue.paused" "queue.resumed"} event-type)))

(defn- start-event?
  [{:keys [event-type]}]
  (or (= :accepted event-type) (= "turn.started" event-type)))

(defn- terminal-event?
  [{:keys [event-type]}]
  (contains? gateway-contract/turn-terminal-event-types event-type))

(defn- note-unresolved
  [tab key entry]
  (let [unresolved (:unresolved tab)]
    (if (contains? unresolved key)
      tab
      (let [tries (if (start-event? entry)
                    (transduce (comp (filter #(and (start-event? %) (= (:turn-id entry) (:turn-id %))))
                                     (map #(:tries % 0)))
                               max 0 (vals unresolved))
                    0)]
        (assoc-in tab [:unresolved key] (cond-> entry (pos? (long tries)) (assoc :tries tries)))))))

(defn- can-recover-start?
  [entry]
  (and (start-event? entry) (< (long (:tries entry 0)) 2)))

(defn- start-recovery-needed?
  [{:keys [turn-recovery unresolved]}]
  (or (some #(contains? unresolved %) (:keys turn-recovery))
      (some can-recover-start? (vals unresolved))))

(defn- clear-unresolved
  [tab proof?]
  (if-let [unresolved (not-empty (:unresolved tab))]
    (let [tab (assoc tab :unresolved (into {} (remove (comp proof? val)) unresolved))]
      (cond-> tab (not (start-recovery-needed? tab)) (dissoc :turn-recovery)))
    tab))

(defn- prove-turn
  [tab tid proof]
  (if tid
    (clear-unresolved tab
                      #(and (= tid (:turn-id %))
                            (case proof
                              :queued (or (= :accepted (:event-type %))
                                          (#{"turn.queued" "turn.queued.updated"} (:event-type %)))
                              :started (start-event? %)
                              :settled (or (start-event? %) (terminal-event? %)))))
    tab))

(defn- stream-elision-of?
  [tid entry]
  (and (= tid (:turn-id entry))
       (contains? gateway-contract/turn-stream-event-types (:event-type entry))))

(defn- prove-iterations
  [tab tid rows & [full?]]
  (if (and tid (seq rows) (seq (:unresolved tab)))
    (let [iterations (into #{} (comp (remove :is-partial)
                                    (keep #(when-some [position (:position %)] (inc (long position))))) rows)]
      (clear-unresolved tab #(and (stream-elision-of? tid %)
                                (if (nil? (:iteration %)) full? (contains? iterations (:iteration %))))))
    tab))

(defn- snapshot-covers?
  [epoch seq {frame-seq :seq frame-epoch :epoch}]
  (and (number? frame-seq) (number? seq)
       (or (not= epoch frame-epoch) (<= (long frame-seq) (long seq)))))

(defn- held-transcript-turn?
  [tab tid]
  (and tid (some #(and (= tid (:session-turn-id %)) (= :assistant (:role %))) (:messages tab))))

(defn- replace-stored-answer
  [tab stored]
  (let [tid (chat/settled-turn-id stored)]
    (if (held-transcript-turn? tab tid)
      (-> tab
          ;; Keep the prompt and the transcript slot. A point read can lack the
          ;; media and trace that the transcript page already supplied.
          (update :messages
                  (fn [rows]
                    (mapv (fn [row]
                            (if (and (= tid (:session-turn-id row)) (= :assistant (:role row)))
                              (let [before (or (not-empty (:traces row)) (get-in row [:terminal-pending :trace]))
                                    trace (if (seq (:traces stored))
                                            (retain-activity-reads before (:traces stored))
                                            before)]
                                (cond-> (if (and (pending-assistant-message? row) (not (:terminal-pending row)))
                                          (assoc row :stored-result? true)
                                          (merge stored (select-keys row [:client-turn-id :turn-position :timestamp])))
                                  (seq trace) (assoc :traces trace)))
                              row))
                          rows)))
          (prove-transcript [stored]))
      tab)))

(defn cold-recovery-turns
  "Find start marks the cold snapshot did not satisfy. Read only held turns."
  [tab-id sid token epoch seq]
  (let [tab (db-for-tab @app-db tab-id)]
    (when (and (session-tab? tab sid) (identical? token (get-in tab [:attach-read :token])))
      (into #{} (keep (fn [{:keys [turn-id event-type] :as entry}]
                        (when (and (start-event? entry)
                                   (or (= :accepted event-type) (snapshot-covers? epoch seq entry))
                                   (held-transcript-turn? tab turn-id))
                          turn-id)))
            (vals (:unresolved tab))))))

(reg-event-db :cold-stored-start-loaded
              (fn [db [_ tab-id sid token tid messages]]
                (let [tab (db-for-tab db tab-id)]
                  (if (and (session-tab? tab sid) (identical? token (get-in tab [:attach-read :token]))
                           (some #(and (= tid (:turn-id %)) (start-event? %)) (vals (:unresolved tab))))
                    (if-let [stored (some #(when (= tid (chat/settled-turn-id %)) %) messages)]
                      (update-tab db tab-id #(replace-stored-answer % stored))
                      db)
                    db))))

(def ^:private trace-batch-turn-limit 4)
(def ^:private trace-read-attempt-limit 3)

(defn- settled-proof-entry?
  [tab epoch snapshot-seq {:keys [turn-id] :as entry}]
  (and turn-id (not= turn-id (:gateway-turn-id tab))
       (or (stream-elision-of? turn-id entry) (terminal-event? entry))
       (snapshot-covers? epoch snapshot-seq entry)))

(defn- stored-proof-entry?
  [tab epoch snapshot-seq entry]
  (and (settled-proof-entry? tab epoch snapshot-seq entry)
       (held-transcript-turn? tab (:turn-id entry))))

(defn- trace-read-entry?
  [tab {:keys [epoch seq explicit?]} entry]
  (and (or explicit? (not (:parked? entry)))
       (stored-proof-entry? tab epoch seq entry)))

(defn- trace-batch-turns
  [tab request]
  (->> (vals (:unresolved tab))
       (filter #(and (trace-read-entry? tab request %)
                     (< (long (:trace-tries % 0)) (long trace-read-attempt-limit))))
       (sort-by (juxt #(:trace-tries % 0) :seq :turn-id))
       (map :turn-id)
       distinct
       (take trace-batch-turn-limit)))

(reg-event-db :begin-stream-trace-read
              (fn [db [_ tab-id sid token epoch snapshot-seq explicit? claim]]
                (let [tab (db-for-tab db tab-id)
                      request {:epoch epoch :seq snapshot-seq :explicit? explicit?}]
                  (if (and (session-tab? tab sid)
                           (or (nil? token) (identical? token (get-in tab [:attach-read :token])))
                           (seq (trace-batch-turns tab request)))
                    (update-tab db tab-id #(if (:trace-read %)
                                             (assoc-in % [:trace-read :next] request)
                                             (assoc % :trace-read (assoc request :claim claim))))
                    db))))

(reg-event-db :advance-stream-trace-read
              (fn [db [_ tab-id sid claim]]
                (let [tab (db-for-tab db tab-id)
                      read (:trace-read tab)]
                  (if (and (session-tab? tab sid) (identical? claim (:claim read)))
                    (update-tab db tab-id #(assoc % :trace-read (some-> (:next read) (assoc :claim claim))))
                    db))))

(reg-event-db :try-stream-trace-read
              (fn [db [_ tab-id sid tid claim]]
                (let [tab (db-for-tab db tab-id)
                      request (:trace-read tab)]
                  (if (and (session-tab? tab sid) (identical? claim (get-in tab [:trace-read :claim])))
                    (update-tab db tab-id
                                #(update % :unresolved update-vals
                                         (fn [entry]
                                           (cond-> entry
                                             (and (= tid (:turn-id entry)) (trace-read-entry? tab request entry))
                                             (update :trace-tries (fnil inc 0))))))
                    db))))

(reg-event-db :merge-stream-trace-read
              (fn [db [_ tab-id sid tid claim messages]]
                (let [tab (db-for-tab db tab-id)
                      stored (some #(when (= tid (chat/settled-turn-id %)) %) messages)]
                  (if (and (session-tab? tab sid) (identical? claim (get-in tab [:trace-read :claim]))
                           (not= tid (:gateway-turn-id tab))
                           stored
                           (some (fn [entry]
                                   (and (= tid (:turn-id entry))
                                        (or (terminal-event? entry)
                                            (and (stream-elision-of? tid entry)
                                                 (full-trace? (:traces stored) (:iteration-count stored))))))
                                 (vals (:unresolved tab))))
                    (update-tab db tab-id #(replace-stored-answer % stored))
                    db))))

(defn- read-stream-trace
  [sid tid needed]
  (try
    (when (seq (needed))
      (let [row (vis/gateway-get-turn sid tid)]
        (when (and (= tid (get row "turn_id"))
                   (gateway-contract/turn-settled-statuses (get row "status")))
          (let [entries (needed)
                terminal? (some terminal-event? entries)
                rows (when (some (partial stream-elision-of? tid) entries)
                       (try (vis/gateway-turn-trace sid tid) (catch Exception _ nil)))
                n (long (or (get row "iteration_count") (count rows)))
                full? (and (seq rows) (= (range 1 (inc n)) (map #(get % "position") rows)))]
            (when (or full? terminal?)
              (chat/stored-terminal-messages (assoc row "iterations" (when full? rows))))))))
    (catch Exception _ nil)))

(defn read-cold-stream-traces!
  "Read at most eight stored resources per batch, with one trailing batch queued."
  [tab-id sid token epoch snapshot-seq explicit?]
  (let [claim (Object.)
        current #(let [tab (db-for-tab @app-db tab-id)
                       read (:trace-read tab)]
                   (when (and (session-tab? tab sid) (identical? claim (:claim read))) tab))]
    (dispatch [:begin-stream-trace-read tab-id sid token epoch snapshot-seq explicit? claim])
    (loop []
      (when-let [tab (current)]
        (let [request (:trace-read tab)
              needed (fn [tid]
                       (when-let [tab (current)]
                         (filter #(and (= tid (:turn-id %)) (trace-read-entry? tab request %))
                                 (vals (:unresolved tab)))))]
          (try
            (doseq [tid (trace-batch-turns tab request) :when (clojure.core/seq (needed tid))]
              (dispatch [:try-stream-trace-read tab-id sid tid claim])
              (when-let [messages (read-stream-trace sid tid #(needed tid))]
                (dispatch [:merge-stream-trace-read tab-id sid tid claim messages])))
            (finally (dispatch [:advance-stream-trace-read tab-id sid claim]))))
        (recur)))))

(defn unresolved-elision?
  "True when a tab has not recovered an elided frame."
  [sid]
  (let [db @app-db]
    (when-let [tab-id (tab-id-for-session db sid)]
      (boolean (some (comp some? :seq) (vals (:unresolved (db-for-tab db tab-id))))))))

(defn resume-blocked-by-elision?
  "Check for an elision that can still get proof from a cold snapshot."
  [sid]
  (let [db @app-db]
    (when-let [tab-id (tab-id-for-session db sid)]
      (boolean (some #(and (:seq %) (not (:parked? %))) (vals (:unresolved (db-for-tab db tab-id))))))))

(reg-event-db :note-attach-elision
              (fn [db [_ tab-id sid {:keys [seq turn-id] :as entry}]]
                (let [tab (db-for-tab db tab-id)
                      epoch (get-in db [:background-tasks (str sid) :epoch])]
                  (if (and (number? seq) (session-tab? tab sid)
                           (not (and turn-id
                                     (or (start-event? entry) (terminal-event? entry))
                                     (stored-turn-seen? tab turn-id))))
                    (update-tab db tab-id #(note-unresolved % [epoch seq] (assoc entry :epoch epoch)))
                    db))))

(reg-event-db :attach-queue-proof
              (fn [db [_ tab-id sid {:keys [op turn-id]}]]
                (if (session-tab? (db-for-tab db tab-id) sid)
                  (update-tab db tab-id
                              #(case op
                                 (:add :update) (prove-turn % turn-id :queued)
                                 :pause (clear-unresolved % (comp #{"queue.paused" "queue.resumed"} :event-type))
                                 :move (clear-unresolved % (comp #{"turn.queued.moved"} :event-type))
                                 :delete (clear-unresolved % (fn [entry]
                                                               (and (queue-event? entry) (= turn-id (:turn-id entry)))))
                                 %))
                  db)))

(reg-event-db :attach-turn-proof
              (fn [db [_ tab-id sid tid proof]]
                (let [tab (db-for-tab db tab-id)]
                  (if (session-tab? tab sid)
                    (case proof
                      :live-terminal (if (stored-turn-seen? tab tid)
                                       (update-tab db tab-id #(prove-turn % tid :settled)) db)
                      (update-tab db tab-id #(prove-turn % tid proof)))
                    db))))

(defn- covered-view-elision?
  [view-id seq entry]
  (and (= view-id (:view-id entry)) (str/starts-with? (str (:event-type entry)) "view.")
       (or (nil? seq) (<= (long (:seq entry)) (long seq)))))

(defn elided-view-pending?
  "True when the tab still needs the view body."
  [tab-id sid view-id seq]
  (let [tab (db-for-tab @app-db tab-id)]
    (and (session-tab? tab sid) (some #(covered-view-elision? view-id seq %) (vals (:unresolved tab))))))

(reg-event-fx :read-attach-elided-view
              (fn [_ [_ tab-id sid view-id seq]]
                {:fx [[:read-attach-elided-view tab-id sid view-id seq]]}))

(reg-event-db :attach-view-proof
              (fn [db [_ tab-id sid view-id seq]]
                (if (session-tab? (db-for-tab db tab-id) sid)
                  (update-tab db tab-id #(clear-unresolved % (partial covered-view-elision? view-id seq)))
                  db)))

(defn- start-recovery-keys
  [tab]
  (into #{} (keep (fn [[key entry]] (when (can-recover-start? entry) key))) (:unresolved tab)))

(defn- begin-turn-recovery
  [db tab-id sid tab retry?]
  (when-let [keys (not-empty (start-recovery-keys tab))]
    (let [token (Object.)
          needed? (fn [] (let [tab (db-for-tab @app-db tab-id)]
                           (and (session-tab? tab sid)
                                (identical? token (get-in tab [:turn-recovery :token]))
                                (start-recovery-needed? tab))))]
      {:db (update-tab db tab-id
                       (constantly (reduce #(update-in %1 [:unresolved %2 :tries] (fnil inc 0))
                                           (assoc tab :turn-recovery {:token token :keys keys}) keys)))
       :fx [[(if retry? :retry-tab-attach :refresh-tab-attach) sid token needed?]]})))

(reg-event-fx :check-accepted-turn
              (fn [db [_ tab-id sid tid]]
                (let [tab (db-for-tab db tab-id)]
                  (when (and tid (session-tab? tab sid) (not (:turn-recovery tab))
                             (some #(and (start-event? %) (= tid (:turn-id %))) (vals (:unresolved tab))))
                    (begin-turn-recovery db tab-id sid tab false)))))

(reg-event-fx :finish-turn-recovery
              (fn [db [_ tab-id sid token]]
                (let [tab (db-for-tab db tab-id)]
                  (when (and token (session-tab? tab sid) (identical? token (get-in tab [:turn-recovery :token])))
                    (let [tab (dissoc tab :turn-recovery)]
                      (or (begin-turn-recovery db tab-id sid tab true)
                          {:db (update-tab db tab-id (constantly tab))}))))))

(reg-fx :refresh-tab-attach vis/refresh-tab-attach!)

(def ^:private turn-recovery-retry-ms 250)

(reg-fx :retry-tab-attach
        (fn [sid token needed?]
          (vis/worker-future "tui-retry-turn-attach"
                             #(do (Thread/sleep (long turn-recovery-retry-ms))
                                  (when (needed?) (vis/refresh-tab-attach! sid token needed?))))))

(def ^:private turn-frame-grace-ms
  "Give the start frame time to arrive after a submit or queue drain."
  500)

(reg-fx :check-accepted-turn-later
        (fn [tab-id sid tid]
          (vis/worker-future "tui-accepted-turn"
                             #(do (Thread/sleep (long turn-frame-grace-ms))
                                  (dispatch [:check-accepted-turn tab-id sid tid])))))

(defn- expect-turn-frame
  [tab tid queued?]
  (if (or (turn-seen? tab tid) (and queued? (some #(= tid (:turn-id %)) (:pending-sends tab))))
    tab
    (note-unresolved tab tid {:event-type :accepted :turn-id tid})))

(reg-event-fx :expect-turn-frame
              (fn [db [_ tab-id sid tid queued?]]
                (when (and tid (session-tab? (db-for-tab db tab-id) sid))
                  {:db (update-tab db tab-id #(expect-turn-frame % tid queued?))
                   :fx [[:check-accepted-turn-later tab-id sid tid]]})))

(reg-event-fx :direct-turn-accepted
              (fn [db [_ tab-id sid key turn]]
                (let [tab (db-for-tab db tab-id)
                      tid (get turn "turn_id")]
                  (when (and key tid (= sid (get-in tab [:session :id]))
                             (pending-assistant-index (:messages tab) key))
                    {:db (update-tab db tab-id
                                     #(-> %
                                          (bind-direct-pair key tid)
                                          merge-deferred-transcript
                                          (expect-turn-frame tid (= "queued" (get turn "status")))))
                     :fx [[:check-accepted-turn-later tab-id sid tid]]}))))

(reg-event-db :direct-turn-stored
              (fn [db [_ tab-id sid key tid]]
                (let [tab (db-for-tab db tab-id)]
                  (let [idx (when (and tid key (= sid (get-in tab [:session :id])))
                              (pending-assistant-index (:messages tab) key))]
                    (if (and idx (= tid (get-in tab [:messages idx :session-turn-id])))
                      (update-tab db tab-id #(-> %
                                                   (assoc-in [:messages idx :stored-result?] true)
                                                   (prove-turn tid :settled)))
                      db)))))

(defn- unresolved-terminal?
  [tab tid]
  (some #(and (terminal-event? %) (= tid (:turn-id %))) (vals (:unresolved tab))))

(defn- elided-terminal-read-needed?
  [tab sid tid]
  (and (session-tab? tab sid) (held-transcript-turn? tab tid) (unresolved-terminal? tab tid)))

(reg-event-fx :check-attached-turn-result
              (fn [db [_ tab-id sid tid]]
                (when (elided-terminal-read-needed? (db-for-tab db tab-id) sid tid)
                  {:fx [[:read-elided-terminal tab-id sid tid]]})))

(reg-event-db :elided-terminal-loaded
              (fn [db [_ tab-id sid tid messages]]
                (let [tab (db-for-tab db tab-id)]
                  (if (elided-terminal-read-needed? tab sid tid)
                    (if-let [stored (some #(when (= tid (chat/settled-turn-id %)) %) messages)]
                      (update-tab db tab-id #(replace-stored-answer % stored))
                      db)
                    db))))

(defn- apply-stream-chunk
  [tab-id {:keys [tab fx] :as result} {:keys [stream-turn-id phase iteration] :as chunk}]
  (let [progress (:progress tab)]
    (cond
      (not (and (:loading? tab) stream-turn-id (= stream-turn-id (:gateway-turn-id tab))
                (or (nil? iteration) (>= (long iteration) (long (:step-floor progress 1))))))
      result

      (= :extension-readiness phase)
      (assoc-in result [:tab :progress :extension-wait] (:extension-wait chunk))

      :else
      (let [partial (:truncated-iteration progress)
            before (:earlier-before progress)
            ended? (#{:iteration-final :iteration-error} phase)
            read-partial? (and partial iteration (not (:partial-reading? progress))
                               (or (> (long iteration) (long partial)) (and (= iteration partial) ended?)))
            read-earlier? (and before ended? (not (:earlier-reading? progress)))
            sid (get-in tab [:session :id])]
        {:tab (cond-> (-> tab
                          (update-in [:progress :stream-timeline]
                                     #(progress/reduce-chunk (or % (sorted-map)) chunk))
                          (update :progress dissoc :extension-wait))
                read-partial? (assoc-in [:progress :partial-reading?] true)
                read-earlier? (assoc-in [:progress :earlier-reading?] true))
         :paint? true
         :fx (cond-> fx
               read-partial? (conj [:read-earlier-iterations tab-id sid stream-turn-id
                                    (inc (long partial)) partial])
               read-earlier? (conj [:read-earlier-iterations tab-id sid stream-turn-id before]))}))))

(reg-event-fx :stream-progress
              (fn [db [_ tab-id chunk-or-batch]]
                (let [old-tab (db-for-tab db tab-id)
                      chunks (if (vector? chunk-or-batch) chunk-or-batch [chunk-or-batch])
                      {:keys [tab paint? fx]}
                      (reduce (partial apply-stream-chunk tab-id) {:tab old-tab :fx []} chunks)]
                  {:db (if (or paint? (not (identical? old-tab tab)))
                         (update-tab db tab-id (constantly (cond-> tab paint? show-stream-progress)))
                         db)
                   :fx fx})))

(defn- apply-attach-event
  [{:keys [db fx]} [id :as event]]
  (let [{:keys [type] handler :fn} (get @event-registry id)]
    (case type
      :db {:db (handler db event) :fx fx}
      :fx (let [{next-db :db next-fx :fx} (handler db event)]
            (reduce (fn [acc [effect arg :as entry]]
                      (if (= :dispatch effect)
                        (apply-attach-event acc arg)
                        (update acc :fx conj entry)))
                    {:db (or next-db db) :fx fx} next-fx)))))

(defn- begin-cold-reads
  [tab token current?]
  (-> tab
      (cond-> (:queue-read tab) (assoc-in [:queue-read :superseded?] true))
      (assoc :attach-read {:token token :current? current?}
             :human-input nil :human-input-queue [] :human-input-read {:token token :changes {}}
             :queue-paused nil :queue-move-echoes [])
      (update :pending-sends #(filterv (complement :turn-id) %))
      (update :live-views #(filterv lv/settled? %))
      (update :app-views #(into {} (filter (fn [[_ app]] (get-in app [:view :is-closed]))) %))))

(defn- displace-turn
  [db tab-id turn-id]
  (let [tab (db-for-tab db tab-id)
        client-id (:live-turn-client-id tab)
        tid (:gateway-turn-id tab)
        idx (pending-assistant-index (:messages tab) client-id)]
    (if (or (not (:loading? tab)) (= tid turn-id) (and (nil? tid) (nil? turn-id)))
      {:db db :fx []}
      (let [marker {:turn-id tid :client-id client-id :trace (get-in tab [:progress :iterations])}]
        {:db (update-tab db tab-id
                         #(cond-> (clear-active-turn-state %)
                            (and tid idx) (assoc-in [:messages idx :terminal-pending] marker)))
         :fx (if (and tid idx)
               [[:settle-displaced-turn tab-id (get-in tab [:session :id]) marker]] [])}))))

(defn- earlier-iterations
  [rows iteration]
  (filterv #(< (long (or (:position %) 0)) (dec (long iteration))) rows))

(defn- attach-seed-message?
  [message turn-id seed]
  (and (= :user (:role message)) (= turn-id (:session-turn-id message)) (= seed (:text message))))

(reg-event-fx
  :session-attached
  (fn [db [_ tab-id sid {:keys [turn reset? epoch current-reset?]} token missed-events]]
    (if-not (= (str sid) (str (get-in (db-for-tab db tab-id) [:session :id])))
      {:db db}
      (let [db (update-tab db tab-id #(dissoc % :attach-not-live?))
            db (update-in db [:background-tasks (str sid)]
                          (fn [tasks]
                            (cond-> (assoc tasks :epoch epoch :awaiting-detail {})
                              (not= epoch (:epoch tasks)) (assoc :seq -1 :rows []))))
            {:keys [db fx]} (if reset?
                             {:db (update-tab db tab-id #(begin-cold-reads % token current-reset?)) :fx []}
                             (reduce apply-attach-event {:db db :fx []} missed-events))
            {:keys [id start metadata timeline open-iteration extension-wait truncated? stream-proof]} turn
            clock (if start
                    (apply-attach-event {:db (update-tab db tab-id #(prove-turn % id :started)) :fx fx}
                                        [:sync-turn-clock tab-id start])
                    {:db db :fx fx})
            fx (:fx clock)
            displaced (displace-turn (:db clock) tab-id id)
            db (:db displaced)
            old-tab (db-for-tab db tab-id)
            attach? (and id (not (settled-turn? old-tab id)))
            result (if attach?
                     (apply-attach-event {:db db :fx []} [:sibling-turn-started tab-id (assoc start :turn-id id)])
                     {:db db})
            tab (db-for-tab (:db result) tab-id)
            seed (or (:request start) "")
            read-request? (and start truncated? (some #(attach-seed-message? % id seed) (:messages tab)))
            previous (when (and attach? (= id (:gateway-turn-id old-tab)))
                       (earlier-iterations (remove :is-partial (get-in old-tab [:progress :iterations]))
                                           open-iteration))
            before (when (and attach? (> (dec (long open-iteration)) (count previous))) open-iteration)]
        (if-not (and attach? (= id (:gateway-turn-id tab)))
          {:db (:db result) :fx (into fx (:fx displaced))}
          {:db (update-tab (:db result) tab-id
                           #(-> %
                                (assoc :progress {:stream-timeline timeline
                                                  :iterations (get-in % [:progress :iterations])
                                                  :previous-iterations previous
                                                  :step-floor open-iteration
                                                  :earlier-before before
                                                  :earlier-reading? (some? before)
                                                  :extension-wait extension-wait
                                                  :truncated-iteration (when truncated? open-iteration)})
                                (dissoc :deferred-sibling-start)
                                (stamp-turn-messages metadata)
                                (cond-> (not truncated?)
                                  (clear-unresolved (fn [entry]
                                                      (and (= epoch (:epoch entry))
                                                           (contains? stream-proof [(:seq entry) (:event-type entry) id])
                                                           (or (nil? (:turn-id entry)) (= id (:turn-id entry)))))))
                                show-stream-progress))
           :fx (cond-> (into (into fx (:fx displaced)) (:fx result))
                 (some? before)
                 (conj [:read-earlier-iterations tab-id sid id before])

                 read-request?
                 (conj [:read-attach-request tab-id sid id seed]))})))))

(reg-event-db :attach-request-loaded
              (fn [db [_ tab-id sid tid seed fields]]
                (if (= (str sid) (str (get-in (db-for-tab db tab-id) [:session :id])))
                  (update-tab db tab-id
                              (fn [tab]
                                (update tab :messages
                                        (fn [messages]
                                          (mapv (fn [message]
                                                  (if (attach-seed-message? message tid seed)
                                                    (-> message
                                                        (merge fields)
                                                        (assoc-in [:content 0 "markdown"] (:text fields)))
                                                    message))
                                                messages)))))
                  db)))

(reg-event-db :earlier-iterations-loaded
              (fn [db [_ tab-id sid tid before rows partial]]
                (let [tab (db-for-tab db tab-id)]
                  (if (and (= (str sid) (str (get-in tab [:session :id])))
                           (= tid (:gateway-turn-id tab))
                           (or (nil? partial) (= partial (get-in tab [:progress :truncated-iteration]))))
                    (update-tab db tab-id
                                (fn [tab]
                                  (let [by-position (fn [rows] (map (juxt :position identity) rows))
                                        old (get-in tab [:progress :previous-iterations])
                                        rows (earlier-iterations rows before)
                                        rows (if partial (filterv #(= (:position %) (dec (long partial))) rows) rows)
                                        prior (into (sorted-map)
                                                    (concat (by-position rows) (by-position old)))
                                        complete? (and partial (contains? prior (dec (long partial))))]
                                    (cond-> (-> tab
                                                (prove-iterations tid rows)
                                                (assoc-in [:progress :previous-iterations] (vec (vals prior)))
                                                (update :progress dissoc (if partial :partial-reading? :earlier-reading?)))
                                      (and (not partial) (= before (get-in tab [:progress :earlier-before]))
                                           (>= (count prior) (dec (long before))))
                                      (update :progress dissoc :earlier-before)
                                      complete? (update :progress dissoc :truncated-iteration)
                                      complete? (update-in [:progress :stream-timeline] dissoc partial)
                                      true show-stream-progress))))
                    db))))

(reg-event-db :attach-read-change
              (fn [db [_ tab-id path value]]
                (update-tab db tab-id
                            #(cond-> % (and (:attach-read %) (= :views (first path)))
                               (assoc-in (into [:attach-read] path) value)
                               (and (:queue-read %) (#{:queue :queue-order :pause-changed?} (first path)))
                               (assoc-in (into [:queue-read] path) value)))))

(defn- cold-queue-row
  [row]
  {:turn-id (get row "turn_id") :client-id (get row "idempotency_key")
   :text (get row "request") :preview-text (or (get row "request_preview") (get row "request"))
   :queued-at-ms (get row "queued_at") :deliver (get row "deliver")})

(defn- merge-queue-read
  [db tab-id tab read queue]
  (let [held (:pending-sends tab)
        rows (into []
                   (comp (map cold-queue-row)
                         (remove #(or (= :delete (get-in read [:queue (:turn-id %) :op]))
                                      (settled-turn? tab (:turn-id %))
                                      (live-turn-mirror? tab (:turn-id %) (:client-id %))
                                      (submission-retracted? db tab-id (:client-id %))))
                         (map (fn [{:keys [turn-id client-id] :as row}]
                                (let [live (some #(when (same-submission? % turn-id client-id) %) held)
                                      change (get-in read [:queue turn-id])
                                      have (if change (merge row (into {} (filter (comp some? val)) live))
                                               (merge live row))]
                                  (cond-> have
                                    (contains? change :deliver) (assoc :deliver (:deliver change))
                                    (our-submission? tab-id client-id) (assoc :mine? true))))))
                   (get queue "turns"))
        gateway-ids (into #{} (keep #(get % "turn_id")) (get queue "turns"))
        absent? (fn [id] (and (not (gateway-ids id))
                              (not (contains? (:queue read) id))
                              (not (some #{id} (:queue-order read)))))
        removed (into {} (filter (comp absent? key)) (:bound read))
        current (remove (fn [{:keys [turn-id client-id]}]
                          (or (contains? removed turn-id)
                              (some #(same-submission? % turn-id client-id) rows))) held)
        pause (some-> (get queue "queue_paused") wire/->engine)
        tab (reduce (fn [tab {:keys [turn-id client-id]}] (note-queue-binding tab turn-id client-id)) tab rows)
        tab (reduce (fn [tab id] (if (absent? id) (note-queue-removal tab id nil) tab)) tab (:deleted read))
        tab (cond-> (assoc (reduce-kv note-queue-removal tab removed) :pending-sends (into rows current))
              (:queue-order read) (apply-queue-order (:queue-order read))
              (not (:pause-changed? read)) (assoc :queue-paused pause))]
    {:tab tab
     :fx (when (and (not (:queue-paused tab)) (not (:loading? tab)) (seq rows))
           [[:drain-idle-queue (get-in tab [:session :id])]])}))

(defn- cold-read-current?
  [tab token]
  (let [read (:attach-read tab)]
    (and token (identical? token (:token read))
         (if-let [current? (:current? read)] (current?) true))))

(defn- queue-recovery-keys
  [tab]
  (into #{} (keep (fn [[key entry]] (when (queue-event? entry) key))) (:unresolved tab)))

(defn- begin-queue-read
  [tab tab-id sid {:keys [reset-token] :as request}]
  (let [keys (queue-recovery-keys tab)]
    (when (if reset-token (identical? reset-token (get-in tab [:attach-read :token])) (seq keys))
      (let [token (Object.)
            ;; Do not treat rows bound after the read starts as absent.
            bound (when (or reset-token
                             (some #(str/starts-with? (get-in tab [:unresolved % :event-type]) "turn.queued") keys))
                    (into (into {} (keep (fn [[key {:keys [bound]}]] (when bound [bound key]))) (:queue-submits tab))
                          (keep (fn [{:keys [turn-id client-id]}] (when turn-id [turn-id client-id])))
                          (:pending-sends tab)))]
        {:tab (assoc tab :queue-read
                     (assoc request :token token :keys keys :bound bound
                            :deleted (into #{} (keep (fn [key]
                                                      (let [{:keys [event-type turn-id]} (get-in tab [:unresolved key])]
                                                        (when (= "turn.queued.deleted" event-type) turn-id)))) keys)))
         :fx [:read-session-queue tab-id sid token]}))))

(reg-event-fx :request-queue-read
              (fn [db [_ tab-id sid reset-token after!]]
                (let [tab (db-for-tab db tab-id)
                      request {:reset-token reset-token :after! after!}]
                  (when (and (= sid (str (get-in tab [:session :id])))
                             (if reset-token (identical? reset-token (get-in tab [:attach-read :token]))
                                 (seq (queue-recovery-keys tab))))
                    (if-let [read (:queue-read tab)]
                      {:db (update-tab db tab-id #(assoc-in % [:queue-read :next]
                                                           (if reset-token request (or (:next read) request))))}
                      (let [{:keys [tab fx]} (begin-queue-read tab tab-id sid request)]
                        {:db (update-tab db tab-id (constantly tab)) :fx [fx]}))))))

(reg-event-fx :session-queue-loaded
              (fn [db [_ tab-id sid token queue]]
                (let [tab (db-for-tab db tab-id)
                      {:keys [next after! superseded? keys reset-token] :as read} (:queue-read tab)]
                  (when (and (= sid (str (get-in tab [:session :id]))) (identical? token (:token read)))
                    (let [current? (and (sequential? (get queue "turns")) (not superseded?)
                                         (or (not reset-token) (cold-read-current? tab reset-token)))
                          {:keys [tab fx]} (if current? (merge-queue-read db tab-id tab read queue) {:tab tab})
                          tab (if current?
                                (let [mirrored (into #{} (keep :turn-id) (:pending-sends tab))]
                                  (clear-unresolved tab #(or (and (= :accepted (:event-type %))
                                                                   (mirrored (:turn-id %)))
                                                              (and (queue-event? %)
                                                                   (contains? keys [(:epoch %) (:seq %)])))))
                                tab)
                          again (when next (begin-queue-read tab tab-id sid next))]
                      {:db (update-tab db tab-id (constantly (or (:tab again) (assoc tab :queue-read nil))))
                       :fx (cond-> (vec fx)
                             again (conj (:fx again))
                             after! (conj [:after-queue-read after! (boolean current?)]))})))))

(reg-fx :read-session-queue
        (fn [tab-id sid token]
          (vis/worker-future "tui-read-queue"
                             #(let [tab (db-for-tab @app-db tab-id)
                                    read (:queue-read tab)
                                    queue (when (and (= sid (str (get-in tab [:session :id])))
                                                     (identical? token (:token read)) (not (:superseded? read))
                                                     (if-let [reset-token (:reset-token read)] (cold-read-current? tab reset-token)
                                                          (seq (queue-recovery-keys tab))))
                                            (try (vis/queued-turns sid) (catch Exception _ nil)))]
                                (dispatch [:session-queue-loaded tab-id sid token queue])))))

(reg-fx :after-queue-read (fn [after! ok?] (after! ok?)))

(reg-event-db :cold-views-loaded
              (fn [db [_ tab-id token views]]
                (update-tab db tab-id
                            (fn [tab]
                              (let [read (:attach-read tab)]
                                (if-not (identical? token (:token read))
                                  tab
                                  (reduce (fn [tab {:keys [id placement seq] :as view}]
                                            (let [change (get-in read [:views id])
                                                  held (some #(when (= id (lv/view-id %)) %) (:live-views tab))]
                                              (cond (= :closed change) tab
                                                    (= :attachment placement)
                                                    (cond-> (mount-app-view tab view)
                                                      (number? change) (behind-app-view id change))
                                                    held (update tab :live-views
                                                                 #(mapv (fn [pane] (if (= id (lv/view-id pane))
                                                                                    (load-live-pane pane view) pane)) %))
                                                    :else (cond-> (mount-live-pane tab view)
                                                            (and (number? change) (> change seq))
                                                            (update :live-views (fn [panes]
                                                                                  (mapv #(cond-> % (= id (lv/view-id %))
                                                                                           (assoc :is-gap true :behind-seq change))
                                                                                        panes)))))))
                                          tab views)))))))

(defn cold-attach-current?
  "Check that the cold reads still belong to this tab generation."
  [tab-id token]
  (cold-read-current? (db-for-tab @app-db tab-id) token))

(defn- drop-cold-reads
  [tab]
  (if-let [token (get-in tab [:attach-read :token])]
    (cond-> (assoc tab :attach-read nil)
      (identical? token (get-in tab [:human-input-read :token]))
      (assoc :human-input-read nil)

      (identical? token (get-in tab [:queue-read :reset-token]))
      (assoc-in [:queue-read :superseded?] true))
    tab))

(reg-event-db :abort-cold-reads
              (fn [db [_ tab-id sid]]
                (if (session-tab? (db-for-tab db tab-id) sid)
                  (update-tab db tab-id #(assoc (drop-cold-reads %) :attach-not-live? true))
                  db)))

(reg-event-db :finish-cold-reads
              (fn [db [_ tab-id token epoch seq complete?]]
                (update-tab db tab-id
                            (fn [tab]
                              (if (identical? token (get-in tab [:attach-read :token]))
                                (cond-> (drop-cold-reads tab)
                                  complete?
                                  (as-> tab (-> tab
                                                (clear-unresolved
                                                  #(and (snapshot-covers? epoch seq %)
                                                        (cond
                                                          (start-event? %) false
                                                          (or (terminal-event? %)
                                                              (stream-elision-of? (:turn-id %) %))
                                                          (and (settled-proof-entry? tab epoch seq %)
                                                               (not (held-transcript-turn? tab (:turn-id %))))
                                                          :else true)))
                                                (update :unresolved update-vals
                                                        #(cond-> % (stored-proof-entry? tab epoch seq %)
                                                           (assoc :parked? true))))))
                                tab)))))

(defn- settled-trace
  "Keep the canonical trace when it proves an elision or carries at least as
   much of the turn as the live trace.

   The refresh exists to swap live rows for durable ones (attachment descriptors),
   never to SHRINK the turn. A terminal event names the turn by the gateway's own id,
   and a turn submitted from another channel has no persisted row under that id - the
   trace endpoint answers nothing, `[]` is truthy, and preferring it erased every
   iteration the human had just watched the instant the answer landed. Only a restart,
   which reads the persisted transcript, brought them back.

   Activity reads finished on the live trace carry over too: the canonical trace
   holds only each record's first page, and the band must not shrink back to it."
  [canonical live prove?]
  (let [weigh
        (fn [trace]
          (let [rows (vec (or trace []))]
            [(count rows) (reduce + 0 (map #(count (:forms %)) rows))]))

        [canonical-iterations canonical-forms]
        (weigh canonical)

        [live-iterations live-forms]
        (weigh live)]

    (if (and (pos? (long canonical-iterations))
             (or prove? (and (>= (long canonical-iterations) (long live-iterations))
                             (>= (long canonical-forms) (long live-forms)))))
      (not-empty (retain-activity-reads live canonical))
      (not-empty (vec live)))))

(reg-event-fx
  :message-received
  (fn [db [_ a b c :as event]]
    (let [[event-workspace-id answer
           {:keys [status utilization client-turn-id terminal-trace terminal-trace-full? slash-turn? local-cancel?]
            :as completion}]
          (if (= 4 (count event)) [a b c] [(current-tab-id db) a b])

          workspace-id
          (or event-workspace-id (current-tab-id db))

          target
          (db-for-tab db workspace-id)

          matching-pending-index
          (when client-turn-id (pending-assistant-index (:messages target) client-turn-id))

          prove-trace? (and terminal-trace-full?
                            (some (partial stream-elision-of? (:session-turn-id completion)) (vals (:unresolved target))))

          request-message
          (last (filter #(and (= :user (:role %))
                              (or (nil? client-turn-id) (= client-turn-id (:client-turn-id %))))
                        (:messages target)))

          human-answer?
          (and (not= :council (or (:request-kind completion) (:request-kind request-message)))
               (not (:subagent completion))
               (not= "subagent" (get-in target [:session :agent :role])))

          skip-identified-completion?
          (boolean (or local-cancel? (and client-turn-id (nil? matching-pending-index))))

          stale-generation?
          (boolean (and matching-pending-index
                        (:live-turn-client-id target)
                        (not= (str client-turn-id) (str (:live-turn-client-id target)))))

          drain?
          (volatile! false)

          restore-pending?
          (volatile! false)

          db'
          (update-tab
            db
            workspace-id
            (fn [workspace]
              (cond
                skip-identified-completion? workspace
                stale-generation? (assoc workspace
                                    :messages (replace-pending-assistant
                                                (:messages workspace)
                                                ;; A NEWER turn already owns the tab, so this
                                                ;; generation's `:progress` is gone. Settle it with
                                                ;; the trace parked on its own placeholder (issue
                                                ;; #61) — otherwise starting the next turn wipes
                                                ;; every iteration the user watched on this one.
                                                (completion-response
                                                  answer
                                                  (when-not slash-turn?
                                                    (let [pending (get (vec (:messages workspace)) matching-pending-index)]
                                                      (settled-trace terminal-trace
                                                                     (or (not-empty (:traces pending))
                                                                         (get-in pending [:terminal-pending :trace]))
                                                                     prove-trace?)))
                                                  nil
                                                  completion))
                                    :scroll (scroll/settle (:scroll workspace)))
                :else
                (let [trace
                      ;; When the attach stream delivers the terminal frame,
                      ;; `:sync-turn-terminal` clears `:progress` before the
                      ;; result read returns the full answer. The live
                      ;; trace it snapshotted survives on the placeholder; without
                      ;; this fallback every iteration the user watched LIVE is
                      ;; dropped and only the final answer stays on screen.
                      ;; A slash turn's answer is its result; it keeps no step (Vis #363).
                      (when-not slash-turn?
                        (settled-trace terminal-trace
                                       (or (not-empty (vec (get-in workspace [:progress :iterations])))
                                           (let [ms (vec (:messages workspace))
                                                 pending (get ms (pending-assistant-index ms client-turn-id))]
                                             (or (not-empty (:traces pending))
                                                 (get-in pending [:terminal-pending :trace]))))
                                       prove-trace?))

                      cancelled?
                      (= :cancelled status)

                      ;; A provider-failure terminal (overloaded/rate-limited, retries
                      ;; exhausted, etc.). The failed turn is never auto-replayed, so
                      ;; the humane recovery is to hand its prompt BACK to the composer
                      ;; — one Enter re-sends it — instead of dropping the text and
                      ;; leaving the user to retype what they just wrote.
                      failed?
                      (= :failed status)

                      start
                      (:turn-start-ms workspace)

                      wall-ms
                      (when start (- (System/currentTimeMillis) (long start)))

                      content
                      (vec (or answer []))

                      response
                      (completion-response content trace wall-ms completion)

                      messages'
                      (replace-pending-assistant (:messages workspace) response)

                      still-pending?
                      (boolean (some pending-assistant-message? messages'))

                      workspace'
                      (cond-> (assoc workspace
                                ;; A final result replaces the live placeholder atomically.
                                ;; Settle the view ON that new height rather than easing
                                ;; toward it, which ended every turn in a visible reflow.
                                :messages messages'
                                :utilization utilization
                                :scroll (scroll/settle (:scroll workspace))
                                :loading? still-pending?
                                :cancelling? false
                                :cancelling-at-ms nil)
                        (not still-pending?) clear-active-turn-state)

                      ;; A FAILURE keeps its error bubble (the provider card the user
                      ;; needs to read) AND refills the editor from the snapshot, so
                      ;; "overloaded, retry" is one Enter away — the failed turn is never
                      ;; auto-replayed, so this refill IS the retry. A CANCEL never
                      ;; refills: Esc means stop, so the prompt stays in the transcript
                      ;; (one ArrowUp away in the input history) and the editor keeps
                      ;; whatever the user typed since.
                      ws-final
                      (if (and (:submitted-input workspace)
                               (not (get-in workspace [:submitted-input :is-bare]))
                               failed?)
                        (restore-editor-only workspace' (:submitted-input workspace))
                        (cond-> workspace'
                          (not still-pending?)
                          (dissoc :submitted-input)))]

                  (when (and (not (:loading? ws-final))
                             (seq (:pending-sends ws-final)))
                    ;; Only success drains. Failure may arrive before queue.paused:
                    ;; leave the backlog visible and the composer free to retry.
                    ;; Cancellation restores authored requests instead.
                    (cond cancelled? (when (some :mine? (:pending-sends ws-final))
                                       (vreset! restore-pending? true))
                          (not failed?) (vreset! drain? true)))
                  ws-final))))

          ;; A turn the GATEWAY started for this session while this tab was busy
          ;; (normally the queued message it drained on THIS turn's terminal),
          ;; parked by `:sibling-turn-started`. Its mirrored queue row is already
          ;; gone (`turn.queued.drained`), so without the deferred start the user's
          ;; message never appears anywhere. A drain scheduled below wins the race
          ;; and simply re-parks it for the next terminal.
          deferred
          (let [w (db-for-tab db' workspace-id)]
            (when-not (:loading? w) (:deferred-sibling-start w)))

          db'
          (cond-> db'
            (and (seq terminal-trace) (not skip-identified-completion?) (not slash-turn?))
            (update-tab workspace-id #(prove-iterations % (:session-turn-id completion) terminal-trace terminal-trace-full?))

            deferred
            (update-tab workspace-id #(dissoc % :deferred-sibling-start)))

          ;; The reader is LOOKING at this tab, so its answer is read the moment it
          ;; lands. `db-for-tab` is the only reliable read of that session: the ACTIVE
          ;; tab lives at the db root, not in its `:tab-locals` snapshot.
          read-sid
          (when (and (not local-cancel?) (= workspace-id (current-tab-id db)))
            (some-> (:session (db-for-tab db' workspace-id))
                    :id
                    str))]

      {:db (cond-> db'
             ;; Persistent unread dot: a BACKGROUND tab that just FINISHED a
             ;; turn (same gate as the bell) lights a dot that stays until the
             ;; user focuses it (cleared in `activate-tab`).
             (and human-answer?
                  (not skip-identified-completion?)
                  (not= workspace-id (current-tab-id db))
                  (not= :cancelled status))
             (update :tabs
                     (fn [entries]
                       (mapv (fn [entry]
                               (cond-> entry
                                 (= (:id entry) workspace-id)
                                 (assoc :unread? true)))
                             entries))))
       :fx (cond-> []
             ;; The tab in FOCUS is read as it answers: the gateway owns the unread
             ;; truth, so without this the session the reader is watching would stay
             ;; new on every other surface until they switched tabs.
             read-sid
             (conj [:mark-session-read read-sid])

             ;; This is the whole mode: the tab you ARMED answers out loud. A
             ;; cancelled or failed turn stays silent - that text is a verdict for the
             ;; eye, not an answer to what was asked.
             (and (:voice-conversation? (db-for-tab db' workspace-id))
                  human-answer?
                  (not skip-identified-completion?)
                  (not (#{:cancelled :failed} status))
                  (not (str/blank? (str answer))))
             (conj [:speak-reply answer])

             @drain?
             (conj [:dispatch [:drain-pending workspace-id]])

             @restore-pending?
             (conj [:dispatch [:restore-pending-to-input workspace-id]])

             deferred
             (conj [:dispatch [:sibling-turn-started workspace-id deferred]]))})))

;;; ── Side effects ───────────────────────────────────────────────────────────

(reg-fx :dispatch
        (fn [event]
          (dispatch event)))

(reg-fx :read-turn-attachment-words
        (fn [sid tid cursor]
          (vis/worker-future "tui-recording-words"
                             #(when-let [rows (try (seq (vis/gateway-turn-attachments sid tid true))
                                                  (catch Exception _ nil))]
                                (dispatch [:apply-turn-attachment-words sid tid cursor
                                           (mapv (fn [row]
                                                   (select-keys row ["source" "filename" "media_type" "transcription"]))
                                                 rows)])))))

(reg-fx :read-attach-request
        (fn [tab-id sid tid seed]
          (vis/worker-future "tui-attach-request"
                             #(when-let [row (try (vis/gateway-get-turn sid tid)
                                                 (catch Exception _ nil))]
                                (let [request (or (get row "display_request") (get row "request") seed)
                                      attachments (try (vis/gateway-turn-attachments sid tid)
                                                       (catch Exception _ nil))
                                      fields (cond-> (chat/stored-request-fields tid request attachments)
                                               (get row "request_kind")
                                               (assoc :request-kind (keyword (get row "request_kind")))

                                               (contains? row "council")
                                               (assoc :council (get row "council")))]
                                  (dispatch [:attach-request-loaded tab-id sid tid seed fields]))))))

(reg-fx :read-earlier-iterations
        (fn [tab-id sid tid before & [partial]]
          (vis/worker-future "tui-earlier-iterations"
                             #(let [rows (try (some-> (vis/gateway-turn-trace sid tid)
                                                      (chat/iteration-rows->trace false))
                                               (catch Exception _ nil))]
                                (dispatch [:earlier-iterations-loaded tab-id sid tid before rows partial])))))

(defn- stored-terminal-details
  [sid tid]
  (try (let [row (vis/gateway-get-turn sid tid)
             rows (try (vis/gateway-turn-trace sid tid) (catch Exception _ nil))
             slash? (chat/slash-turn-rows? rows)
             trace (when (seq rows) (chat/iteration-rows->trace rows (boolean (seq (get row "content")))))]
         (cond-> {:status (get row "status")
                  :content (not-empty (get row "content"))
                  :model (get row "model") :provider (get row "provider")
                  :duration-ms (get row "duration_ms") :tokens (get row "tokens")
                  :cost (get row "cost") :iteration-count (get row "iteration_count")
                  :slash-turn? slash?}
           (seq trace) (assoc :trace trace
                              :trace-complete? (and (gateway-contract/turn-settled-statuses (get row "status"))
                                                    (full-trace? trace (get row "iteration_count"))))))
       (catch Exception _ nil)))

(reg-fx :settle-displaced-turn
        (fn [tab-id sid marker]
          (vis/worker-future "tui-turn-result"
                             #(let [result (stored-terminal-details sid (:turn-id marker))]
                                (dispatch [:settle-turn-terminal tab-id marker nil result])))))

(reg-fx :settle-turn-terminal-later
        (fn [workspace-id sid terminal]
          (vis/worker-future
            "vis-tui-terminal-result"
            #(do (Thread/sleep (long terminal-result-grace-ms))
                 (when (some (fn [message] (= terminal (:terminal-pending message)))
                             (:messages (db-for-tab @app-db workspace-id)))
                   (let [result (some-> (stored-terminal-details sid (:turn-id terminal))
                                        (dissoc :status)
                                        (cond-> (seq (:content terminal)) (dissoc :content)))]
                     (dispatch [:settle-turn-terminal workspace-id terminal nil result])
                     (try (refresh-workspace! workspace-id sid) (catch Exception _ nil))))))))

(reg-fx :notify
        (fn [text level ttl-ms]
          (vis/notify! text :level level :ttl-ms ttl-ms)))

;; Synthesis belongs to the gateway; only playback touches this TUI process.
(reg-fx :speak-reply
        (fn [text]
          (try (voice-output/speak! (:active-tab-id @app-db) text)
               (catch Throwable t
                 (tel/log! {:level :error :id ::voice-speak-failed :data {:ex t}})
                 (vis/notify! (str "Voice cannot speak: " (or (ex-message t) (str t)))
                              :level :error
                              :ttl-ms settings-notification-ttl-ms)))))

(reg-fx :stop-speaking
        (fn []
          (try (voice-output/stop!) (catch Throwable _ nil))))

;; Every gateway call in this section is a BLOCKING HTTP round-trip, and
;; `dispatch` runs effects on the thread that dispatched — for a submission that
;; is the TUI's INPUT thread. Inline, one unreachable daemon froze the editor for
;; the whole `ensure-gateway!` respawn wait plus the request timeout: keys
;; ignored, nothing on screen, no way to tell a slow send from a dead one. One
;; FIFO thread fixes both halves at once — the input thread never waits on the
;; network, and queue mutations still reach the daemon in the order they were
;; typed (an add and its delete must not invert).
(def ^:private gateway-queue-executor
  (delay (java.util.concurrent.Executors/newSingleThreadExecutor
           (reify
             java.util.concurrent.ThreadFactory
               (newThread [_ r]
                 (doto (Thread. ^Runnable r "vis-tui-gateway-queue") (.setDaemon true)))))))

(defn- gateway-queue-io!
  "Run `f` on the single FIFO gateway-queue thread. Returns its Future so a
   caller (or a test) can await the round-trip; the TUI never does."
  [f]
  (.submit ^ExecutorService @gateway-queue-executor ^Runnable f))

(defn- refresh-session-settings!
  [sid]
  (when sid
    (let [target
          {:scope "session" :target-id (str sid)}

          catalog
          (vis/gateway-settings :tui target)

          ;; Older daemons may still list Codex speed in Settings.
          rows
          (letfn [(flat [rows] (mapcat #(cons % (flat (get % "children"))) rows))]
            (flat (mapcat #(get % "toggles") (get catalog "groups"))))

          speed
          (when-not (some #(= "codex_fast_mode" (get % "id")) rows)
            (try (vis/setting "codex_fast_mode" target)
                 (catch clojure.lang.ExceptionInfo e
                   (when-not (= 404 (:http-status (ex-data e))) (throw e)))))

          ;; Only the gateway sets simplified thinking modes, so the session catalog
          ;; omits it and every session reads the global row. A session row from an
          ;; older gateway comes later and wins.
          global
          (try [(vis/setting "simplified_thinking_modes")] (catch Exception _ nil))]

      (dispatch [:session-settings-loaded sid (concat global rows (when speed [speed]))]))))

(reg-fx :refresh-session-settings
        (fn [sid]
          (when sid
            (gateway-queue-io!
              #(try (refresh-session-settings! sid)
                    (catch Exception e
                      (vis/notify! (str "Settings unavailable: " (ex-message e)) :level :warn)))))))

(defn- change-session-setting!
  ;; The footer chip shows the new value, so a change adds no toast, and a failure only logs.
  ([sid id action] (change-session-setting! sid id action nil))
  ([sid id action value]
   (when sid
     (gateway-queue-io! #(try (let [target {:scope "session" :target-id (str sid)}]
                                (if (some? value)
                                  (vis/change-setting! id action target value)
                                  (vis/change-setting! id action target))
                                (refresh-session-settings! sid))
                              (catch Exception e
                                (tel/log! {:level :error
                                           :id ::session-setting-change-failed
                                           :error e
                                           :data {:session-id (str sid) :setting id}})))))))

(reg-fx :cycle-toggle
        (fn [sid id]
          (change-session-setting! sid id "cycle")))

(reg-fx :set-setting-value
        (fn [sid id value]
          (change-session-setting! sid id "value" value)))

(reg-fx :toggle-boolean
        (fn [sid id]
          (change-session-setting! sid id "toggle")))

;; Persist the active session's model preference to the shared, channel-neutral
;; store. The engine reads it on the next turn (router-for-model) and the web
;; rail shows the same value — one source of truth across channels.
(reg-fx
  :set-session-model
  (fn [sid provider model]
    ;; A pick the GATEWAY refuses (a provider this gateway does not serve,
    ;; e.g. after a `/reload` dropped it) answers 400 — log it instead
    ;; of letting the throw escape into the event loop.
    (gateway-queue-io!
      (fn []
        (try (vis/gateway-set-session-model! sid provider model)
             (catch Throwable t
               ;; The optimistic `:session-model-pref` was already written by the
               ;; dispatching event. Roll it back, or the chip keeps claiming a
               ;; model this session will never route through.
               (tel/log!
                 {:level :error :id ::model-switch-failed :error t :data {:session-id (str sid)}})
               (dispatch [:clear-session-model-pref sid
                          (when (and provider model) {:provider provider :model model})])))
        ;; The background limits poller no longer resolves the active provider on
        ;; every 1s tick (issue #31); nudge it to re-resolve on its next tick so a
        ;; per-session model switch reflects in the footer's usage row promptly.
        (dispatch [:force-provider-limits-refresh])))))

(reg-fx :bell
        ;; Write a raw BEL (0x07) to the terminal. BEL doesn't move the cursor, so
        ;; interleaving it with Lanterna's output is safe; the terminal turns it
        ;; into an audible/visible bell per the user's terminal settings.
        (fn []
          (try (when-let [^java.io.OutputStream out @vis/tty-out]
                 (.write out 7)
                 (.flush out))
               (catch Throwable _ nil))))

(reg-fx
  :session-turn
  (fn [workspace-id session text token reasoning-level extra-body turn-features workspace
       client-turn-id & [display-text attachments]]
    (let [fut
          (vis/worker-future
            "vis-tui-turn"
            (fn []
              (try
                (let [sid (:id session)
                      inline-attachments (composer-attachments/inline-payloads attachments)
                      result (chat/turn! session
                                         text
                                         {:idempotency-key client-turn-id
                                          :reasoning-default reasoning-level
                                          :extra-body extra-body
                                          :turn-features turn-features
                                          :workspace workspace
                                          :display-text display-text
                                          :attachments inline-attachments
                                          :on-accepted #(dispatch [:direct-turn-accepted workspace-id sid client-turn-id %])})
                      ;; The progress stream carries stdout but not durable attachment
                      ;; descriptors. Refresh this one completed turn so the live receipt
                      ;; and a later restored receipt render from the same canonical rows.
                      ;; A slash turn's rows give an empty trace and no step (Vis #363).
                      terminal-rows (when-let [turn-id (get result "session_turn_id")]
                                      (dispatch [:direct-turn-stored workspace-id sid client-turn-id turn-id])
                                      (try (vis/gateway-turn-trace sid turn-id)
                                           (catch Throwable _ nil)))
                      slash-turn? (chat/slash-turn-rows? terminal-rows)
                      terminal-trace (when terminal-rows
                                       (try (chat/iteration-rows->trace
                                              terminal-rows
                                              (boolean (seq (get result "content"))))
                                            (catch Throwable _ nil)))
                      full? (and (gateway-contract/turn-settled-statuses (get result "status"))
                                 (full-trace? terminal-trace (get result "iteration_count")))]

                  (if (get result "error")
                    (dispatch [:message-received workspace-id (chat/error-content result)
                               {:client-turn-id client-turn-id
                                :status :failed
                                :session-turn-id (get result "session_turn_id")
                                :slash-turn? slash-turn?
                                :terminal-trace terminal-trace
                                :terminal-trace-full? full?}])
                    (do (dispatch
                          [:message-received workspace-id (chat/completion-content result)
                           ;; Field-by-field pick from the canonical string-keyed
                           ;; gateway result into the TUI's internal message map —
                           ;; never a blanket re-keying of wire data.
                           {:model (get result "model")
                            :provider (get result "provider")
                            :llm-selected (get result "llm_selected")
                            :llm-actual (get result "llm_actual")
                            :llm-fallback? (get result "is_llm_fallback")
                            :llm-routing-trace (get result "llm_routing_trace")
                            :iteration-count (get result "iteration_count")
                            :duration-ms (get result "duration_ms")
                            :tokens-per-second (get result "tokens_per_second")
                            :tokens (get result "tokens")
                            :cost (get result "cost")
                            :confidence (get result "confidence")
                            :session-turn-id (get result "session_turn_id")
                            :local-cancel? (get result "is_local_cancel")
                            :status (case (get result "status")
                                      "needs_input"
                                      :needs-input

                                      "cancelled"
                                      :cancelled

                                      ;; The queued turn was sent into the running turn
                                      ;; (send now); it never runs on its own.
                                      "sent"
                                      :sent

                                      nil)
                            :utilization (get result "utilization")
                            :slash (get result "slash")
                            :client-turn-id client-turn-id
                            :slash-turn? slash-turn?
                            :terminal-trace terminal-trace
                            :terminal-trace-full? full?}])
                        ;; A turn may have changed the session's workspace (`/cd <path>`).
                        ;; Re-sync so header/footer reflect it. The gateway ws
                        ;; fact already carries the server-resolved :git status,
                        ;; so re-dispatch it — no client-side git walk here.
                        (try (refresh-workspace! workspace-id (:id session))
                             (catch Throwable _ nil))
                        ;; W3: refresh the F2 context panel's snapshot from the
                        ;; just-completed turn's ctx (tasks + facts). One DB read
                        ;; at turn end (NOT per-paint); the overlay renders from
                        ;; this cache.
                        (try (when-let [sid (:id session)]
                               (dispatch [:set-ctx-panel sid {}]))
                             (catch Throwable _ nil)))))
                (catch Throwable t
                  (let [cancelled? (vis/cancellation? t)
                        message (if cancelled?
                                  "Cancelled by user."
                                  (vis/format-error (or (ex-message t) (str t))))
                        block {"id" (str (java.util.UUID/randomUUID))
                               "type" (if cancelled? "notice" "error")
                               "code" (if cancelled? "turn_cancelled" "turn_failed")
                               "message" message}]
                    (dispatch [:message-received workspace-id [block]
                               {:client-turn-id client-turn-id
                                :local-cancel? cancelled?
                                :status (if cancelled? :cancelled :failed)}])))
                (finally (dispatch [:merge-deferred-transcript workspace-id (:id session)])))))]
      (vis/cancellation-set-future! token fut))))

;; ── Gateway queue I/O ──────────────────────────────────────────────────────
;;

(def ^:private gateway-cancel-executor
  ;; Cancellation must bypass the FIFO submission lane: that lane may itself be
  ;; waiting on the request we need to abort. A cached daemon pool also prevents
  ;; one unreachable gateway (30s HTTP timeout) from delaying a later Esc.
  (delay (Executors/newCachedThreadPool (reify
                                          ThreadFactory
                                            (newThread [_ r]
                                              (doto (Thread. ^Runnable r "vis-tui-gateway-cancel")
                                                (.setDaemon true)))))))

(defn- gateway-cancel-io! [f] (.submit ^ExecutorService @gateway-cancel-executor ^Runnable f))

(def ^:private gateway-queue-attempts
  "Total submit attempts before a queued submission falls back to a local row."
  3)

(def ^:private gateway-queue-retry-ms 400)

(defn- submit-queued-turn!
  "Submit `opts` for `sid`, retrying a TRANSPORT failure. Repeating is safe by
   construction, not by hope: `:idempotency-key` is the gateway's dedup key, so a
   resubmit whose first response was lost returns THE SAME turn (HTTP 200)
   instead of queueing a second one. That is what carries a submission across the
   seconds a killed daemon needs to respawn. Throws the last failure once the
   attempts are spent — the caller then stages the text locally."
  [sid opts]
  (loop [attempt 1]
    (let [res (try {:ok (vis/gateway-submit-turn! sid opts)} (catch Throwable t {:err t}))]
      (cond (contains? res :ok) (:ok res)
            (>= (long attempt) (long gateway-queue-attempts)) (throw (:err res))
            :else (do (Thread/sleep (* (long attempt) (long gateway-queue-retry-ms)))
                      (recur (inc (long attempt))))))))

(defn- retract-queued-turn!
  "Take back gateway turn `tid`, a submission THIS tab registered and the user then
   retracted before the gateway named it.

   Deletes the queued record. When that record is no longer queued — the gateway drained
   it into a RUNNING turn in the window between the retraction and this call — deleting
   cannot help, so the turn is CANCELLED instead: a message the user took back must never
   run to completion. A 404 means it is already gone and needs neither.

   Blocking; every caller is already on a gateway IO lane."
  [sid tid]
  (when (and sid tid)
    (let [deleted? (try (= "deleted" (get (vis/gateway-delete-queued-turn! sid tid) "status"))
                        (catch Throwable t (= 404 (:http-status (ex-data t)))))]
      (when-not deleted? (try (vis/gateway-cancel-turn! sid tid) (catch Throwable _ nil))))))

(defn- move-queued-on-gateway!
  "Set the queue position. If the gateway refuses it, read the current order."
  [sid tid position workspace-id previous-order previous-revision]
  (try (vis/gateway-move-queued-turn! sid tid position)
       (catch Throwable t
         (let [revision (:queue-order-revision (db-for-tab @app-db workspace-id))
               order (try (some->> (get (vis/queued-turns sid) "turns")
                                   (mapv #(get % "turn_id")))
                          (catch Throwable _ nil))]
           (if order
             (dispatch [:reconcile-queue-move workspace-id sid revision order])
             (dispatch [:reconcile-queue-move workspace-id sid previous-revision previous-order]))
           (try (vis/notify! (str "Could not move the queued message: " (ex-message t))
                             :level :warn :ttl-ms 3000)
                (catch Throwable _ nil))))))

(reg-fx :gateway-move-queued
        (fn [sid tid position workspace-id previous-order revision]
          (gateway-queue-io!
            (fn [] (move-queued-on-gateway! sid tid position workspace-id previous-order revision)))))

(reg-fx
  :gateway-enqueue
  ;; Register a busy-time submission as a REAL gateway queued turn (the ONE queue
  ;; of record) and paint the row from the ACK, through the same
  ;; `:sync-queued-turn` writer the `turn.queued` broadcast feeds and keyed by the
  ;; same gateway turn id — so whichever lands first wins and the other is a
  ;; no-op. Nothing is invented locally: if the gateway STARTED the turn instead
  ;; of queueing it (the session went idle in the round-trip) there is no queued
  ;; row at all and the attach machinery renders it as the live turn. Only a
  ;; submission that never reached the queue is staged locally, so no text is lost.
  ;; Runs on the FIFO queue thread (see above): pressing Enter is never blocked by
  ;; the network.
  (fn [workspace-id session entry reasoning-level extra-body turn-features workspace]
    (let [sid
          (:id session)

          client-id
          (:client-id entry)

          agent-text
          (:agent-text entry)

          ;; The COLLAPSED copy: paste/image tokens still folded into their
          ;; `vis-paste`/`vis-image` fences. Sent so the queued record — and the
          ;; `turn.started` frame each client uses — carries what the user
          ;; wrote, not the expanded agent text whose image path is a raw
          ;; `/var/folders/…/clipboard-….png`.
          display-text
          (let [p (:preview-text entry)]
            (when (and p (not= p agent-text)) p))

          ;; RESCUE: the submission never reached the queue of record. Keep the
          ;; text as a local row (marked `:unsent?`, so the strip says so rather
          ;; than implying the server has it) and nudge the drain — the turn we
          ;; queued BEHIND may well have finished while this round-trip was
          ;; failing, and its terminal (the only other thing that pops the queue)
          ;; has already passed. `:drain-pending` is a no-op while still busy.
          stage!
          (fn []
            (dispatch [:stage-queued-locally workspace-id entry])
            (try (dispatch [:drain-pending workspace-id]) (catch Throwable _ nil)))

          ;; RETRACTION. A submission can be taken back while this POST is still open: a
          ;; cancel pulls the row into the editor (`:restore-pending-to-input`) and
          ;; `:clear-pending-sends` drops it. Neither can delete a gateway record whose turn
          ;; id is still being minted inside this very request, so both RECORD the
          ;; correlation id (`mark-retracted`). A turn the gateway QUEUED is retracted by the
          ;; one `:sync-queued-turn` writer, which this ack feeds; only a turn it already
          ;; STARTED needs this closure, because that path never offers the row to the writer.
          retracted?
          (fn []
            (submission-retracted? @app-db workspace-id client-id))]

      (if-not sid
        ;; Nowhere to register it. NEVER leave the row `:awaiting-ack?`: that head
        ;; blocks `:drain-pending` forever and wedges the whole tab queue behind a
        ;; row that says "Queued" and never sends. Stage it locally instead.
        (stage!)
        (gateway-queue-io!
          (fn []
            (dispatch [:queue-submit-flight workspace-id sid client-id true])
            (try
              (let [inline-attachments
                    (composer-attachments/inline-payloads (:attachments entry))

                    res
                    (submit-queued-turn! sid
                                         (cond-> {:request agent-text
                                                  ;; The gateway echoes this back on
                                                  ;; turn.queued and every wire view of the
                                                  ;; turn: the ONE key that tells us the row
                                                  ;; it broadcasts is our own submission —
                                                  ;; and the key that makes the retry above
                                                  ;; idempotent.
                                                  :idempotency-key client-id}
                                           reasoning-level
                                           (assoc :reasoning-default reasoning-level)

                                           extra-body
                                           (assoc :extra-body extra-body)

                                           (seq turn-features)
                                           (assoc :turn-features turn-features)

                                           display-text
                                           (assoc :display-request display-text)

                                           (seq inline-attachments)
                                           (assoc :attachments inline-attachments)

                                           (seq workspace)
                                           (assoc :workspace workspace)))

                    turn
                    (:turn res)

                    tid
                    (get turn "turn_id")]

                (cond (and tid (= "queued" (get turn "status")))
                      ;; Straight through the ONE writer, retracted or not: that writer
                      ;; refuses to mirror a submission the user took back and retracts
                      ;; the gateway record instead, so this ack and the `turn.queued`
                      ;; broadcast racing it obey the SAME single rule. Enforcing it here
                      ;; as well would still leave the broadcast free to resurrect the row.
                      (do
                        (dispatch [:sync-queued-turn workspace-id
                                   {:op :add
                                    :turn-id tid
                                    :client-id client-id
                                    :reply-sid sid
                                    :text (or (get turn "request") agent-text)
                                    :preview-text (or (get turn "request_preview")
                                                      display-text
                                                      (get turn "request")
                                                      agent-text)}])
                        (when-let [position (:queue-position entry)]
                          (let [tab (db-for-tab @app-db workspace-id)
                                order (into [] (keep :turn-id) (:pending-sends tab))]
                            (when (and (= sid (get-in tab [:session :id]))
                                       (some #{tid} order))
                              (move-queued-on-gateway! sid tid position workspace-id
                                                       (conj (filterv #(not= tid %) order) tid)
                                                       (:queue-order-revision tab))))))
                      ;; Accepted but already RUNNING (the session went idle
                      ;; inside the round-trip): there is no queue row to keep.
                      ;; Drop the optimistic row through the ONE writer — the
                      ;; attach machinery paints it as the live turn instead.
                      tid (do
                            ;; A retraction can no longer be served by deleting a queued
                            ;; record here — this turn is off the queue and already running.
                            ;; Stop means stop: cancel it, or the message the user took back
                            ;; runs to completion anyway with nothing that ever said it would.
                            (when (retracted?) (retract-queued-turn! sid tid))
                            (dispatch [:sync-queued-turn workspace-id
                                       {:op :delete :turn-id tid :client-id client-id :local-reply? true}])
                            (when-not (retracted?)
                              (dispatch [:expect-turn-frame workspace-id sid tid false])))
                      :else (stage!)))
              (catch Throwable t
                (stage!)
                (try (vis/notify! (str "Queueing failed — kept locally: "
                                       (or (ex-message t) (str t)))
                                  :level :warn
                                  :ttl-ms 3000)
                     (catch Throwable _ nil)))
              (finally (dispatch [:queue-submit-flight workspace-id sid client-id false])))))))))

(reg-fx :gateway-delete-queued
        ;; Drop a gateway queued record. The local row is removed by the caller as a
        ;; fast echo, so this RECONCILES against gateway truth: when the delete never
        ;; landed (transport failure, or the daemon rejecting it while the record
        ;; still sits in the queue) the row is written back through the one
        ;; `:sync-queued-turn` writer — otherwise the turn would still auto-drain
        ;; server-side with nothing on screen to say so. A 404 (already gone) and a
        ;; 409 (already started — the attach machinery paints it) stay removed.
        ;; `pull?`: the row came back into the editor. A row mirrored from another
        ;; channel has no staged files, so its images are read from the gateway BEFORE
        ;; the delete, which drops the gateway's only copy.
        (fn [sid tid workspace-id entry & [pull?]]
          (when (and sid tid)
            (gateway-queue-io!
              (fn []
                (let [images
                      (when (and pull? (empty? (:attachments entry)))
                        (try (into []
                                   (keep composer-attachments/staged-from-wire)
                                   (vis/gateway-turn-attachments sid tid))
                             (catch Throwable t
                               (tel/log! {:level :warn
                                          :id ::queued-attachments-fetch-failed
                                          :data {:sid sid :turn-id tid :error (ex-message t)}
                                          :msg "Could not read the images of a queued row"})
                               nil)))

                      failed?
                      (try (not= "deleted" (get (vis/gateway-delete-queued-turn! sid tid) "status"))
                           (catch Throwable t
                             (not (contains? #{404 409} (:http-status (ex-data t))))))]

                  (cond (and failed? workspace-id) (dispatch [:sync-queued-turn workspace-id
                                                              {:op :add
                                                               :turn-id tid
                                                               :text (:text entry)
                                                               :preview-text (:preview-text entry)
                                                               :client-id (:client-id entry)
                                                               :mine? (:mine? entry)}])
                        (and workspace-id (seq images)) (dispatch [:add-pulled-attachments
                                                                   workspace-id images]))))))))

(reg-event-db :add-pulled-attachments
              ;; The staged files of a queued row that came back into the editor without
              ;; them. Its text already names them, under the numbers they keep here.
              (fn [db [_ workspace-id images]]
                (update-tab db
                            workspace-id
                            (fn [w]
                              (let [ids (set (map :id (:attachments w)))]
                                (assoc w
                                  :attachments
                                  (into (vec (:attachments w)) (remove (comp ids :id)) images)
                                  :image-counter (reduce max
                                                         (long (or (:image-counter w) 0))
                                                         (keep :image-number images))))))))

(reg-fx :gateway-retract-queued
        ;; The ONE writer (`:sync-queued-turn`) refused to mirror a submission the user
        ;; took back, so the gateway record it would have stood for must go too.
        ;; Deliberately does NOT reconcile the row back on failure the way
        ;; `:gateway-delete-queued` does: this row is retracted, and re-adding it would
        ;; bounce off the writer straight into an endless delete/re-add loop.
        ;; `retract-queued-turn!` cancels instead when the record already left the queue.
        (fn [sid tid]
          (when (and sid tid)
            (gateway-queue-io! (fn []
                                 (retract-queued-turn! sid tid))))))

(reg-fx :gateway-mark-queued
        ;; Set the delivery mode of ONE queued record. The caller already echoed the
        ;; mark locally, so this RECONCILES: a refusal (409 for a command, a record
        ;; that already left the queue, a transport failure) rolls the row back to
        ;; the mode the gateway still holds and says why.
        (fn [sid tid deliver workspace-id]
          (when (and sid tid)
            (gateway-queue-io!
              (fn []
                (let [failure (try (vis/gateway-mark-queued-turn! sid tid deliver)
                                   nil
                                   (catch Throwable t (or (ex-message t) (str t))))]
                  (when failure
                    (dispatch [:set-queued-deliver workspace-id tid
                               (if (= deliver gateway-contract/queued-turn-deliver-next-iteration)
                                 gateway-contract/default-queued-turn-deliver
                                 gateway-contract/queued-turn-deliver-next-iteration)])
                    (try (vis/notify! (str "Send now failed: " failure) :level :warn :ttl-ms 3000)
                         (catch Throwable _ nil)))))))))

(reg-fx :gateway-send-queue-now
        ;; Mark the whole queue for the next step. The gateway mirrors every changed
        ;; row back with `turn.queued.updated`; on failure the rows echoed by the
        ;; caller (`turn-ids`) return to turn-end delivery.
        (fn [sid workspace-id turn-ids]
          (when sid
            (gateway-queue-io!
              (fn []
                (let [failure (try (vis/gateway-send-queue-now! sid)
                                   nil
                                   (catch Throwable t (or (ex-message t) (str t))))]
                  (when failure
                    (doseq [tid turn-ids]
                      (dispatch [:set-queued-deliver workspace-id tid
                                 gateway-contract/default-queued-turn-deliver]))
                    (try (vis/notify! (str "Send now failed: " failure) :level :warn :ttl-ms 3000)
                         (catch Throwable _ nil)))))))))

(reg-fx :submit-orphan-sends
        ;; A closing tab still held AUTHORED submissions that never reached the
        ;; gateway. Submit explicit bytes with their text so both survive tab close.
        (fn [sid entries]
          (gateway-queue-io!
            (fn []
              (doseq [{:keys [text client-id attachments]} entries]
                (try (let [inline-attachments (composer-attachments/inline-payloads attachments)]
                       (vis/gateway-submit-turn! sid
                                                 (cond-> {:request text}
                                                   client-id
                                                   (assoc :idempotency-key client-id)

                                                   (seq inline-attachments)
                                                   (assoc :attachments inline-attachments))))
                     (catch Throwable t
                       (try (vis/notify! (str "Re-queue of unsent message failed: "
                                              (or (ex-message t) (str t)))
                                         :level :warn
                                         :ttl-ms 3000)
                            (catch Throwable _ nil)))))))))

(reg-fx :cancel-local-turn
        ;; Fast and synchronous by design: flip the cooperative flag and interrupt
        ;; every registered worker before any network work starts.
        (fn [token]
          (try (vis/cancel! token) (catch Throwable _ nil))))

(reg-fx :gateway-cancel-active
        ;; Best-effort server cancel on a dedicated lane. Never run gateway discovery
        ;; or HTTP on the Lanterna input/render thread. The generation-keyed result
        ;; event may release a first cancel early, without touching a newer turn.
        (fn [sid tid cancel-key owner-key & [tab-id]]
          (when sid
            (gateway-cancel-io! (fn []
                                  (let [result (gateway-cancel-turn-or-current! sid tid owner-key)]
                                    (when cancel-key
                                      (dispatch [:gateway-cancel-result cancel-key result tab-id]))))))))

(defn- probed-turn
  "The gateway row of turn `tid` of `sid`, or nil. One registry read of that turn;
   the full turn list, with content and images, only when the gateway does not
   know `tid` (404). The list then matches the row by its client id."
  [sid tid client-id]
  (try (or (when tid (vis/gateway-get-turn sid tid))
           (some (fn [t]
                   (when (or (and tid (= (str tid) (str (get t "turn_id"))))
                             (and client-id (= (str client-id) (str (get t "idempotency_key")))))
                     t))
                 (vis/gateway-list-turns sid)))
       (catch Throwable _ nil)))

(reg-fx :read-elided-terminal
        (fn [tab-id sid tid]
          (gateway-queue-io!
            (fn []
              (let [tab (db-for-tab @app-db tab-id)]
                (when (elided-terminal-read-needed? tab sid tid)
                  (when-let [row (try (vis/gateway-get-turn sid tid) (catch Exception _ nil))]
                    (when-let [messages (not-empty (chat/stored-terminal-messages row))]
                      (if (= tid (:gateway-turn-id tab))
                        (do (dispatch [:sync-turn-terminal tab-id
                                       {:phase :turn-terminal :turn-id tid :client-id (get row "idempotency_key")
                                        :status (get row "status") :content (vec (get row "content"))}])
                            (dispatch [:attach-turn-proof tab-id sid tid :settled]))
                        (dispatch [:elided-terminal-loaded tab-id sid tid messages]))))))))))

(reg-fx :probe-turn-liveness
        ;; Ask the gateway registry whether the turn this tab still paints as live has
        ;; actually settled (see `:turn-liveness-tick`). One cheap turn read on the queue
        ;; lane — never on the Lanterna input/render thread. Send a settled row to `:sync-turn-terminal`,
        ;; the handler for the terminal frame,
        ;; so a late/duplicate event is a harmless no-op (that handler bails unless the
        ;; tab is still loading on a MATCHING turn). Anything else — a still-running
        ;; turn, an unreachable daemon — leaves the live view untouched.
        (fn [workspace-id sid tid client-id]
          (when (and sid (or tid client-id))
            (gateway-queue-io! (fn []
                                 (when-let [row (probed-turn sid tid client-id)]
                                   (let [status (str (get row "status"))]
                                     (when (contains? gateway-contract/turn-execution-terminal-statuses status)
                                       (dispatch
                                         [:sync-turn-terminal workspace-id
                                          {:phase :turn-terminal
                                           :turn-id (or (get row "turn_id") tid)
                                           :client-id (or (get row "idempotency_key") client-id)
                                           :status status
                                           ;; The watchdog gets a FULL turn row, unlike the lean
                                           ;; terminal SSE event. Preserve a failed turn's canonical
                                           ;; error blocks so its fallback paints the same provider
                                           ;; card as live delivery and reload.
                                           :content (vec (or (get row "content") []))}])))))))))

(reg-fx :gateway-cancel-turn
        ;; Fire-and-forget cancel of the exact RUNNING gateway turn whose correlated
        ;; turn.started completed an Esc-before-bind cancellation.
        (fn [sid tid]
          (when (and sid tid)
            (gateway-cancel-io! (fn []
                                  (try (vis/gateway-cancel-turn! sid tid)
                                       (catch Throwable _ nil)))))))

(def ^:private running-turn-statuses
  "Turn statuses the daemon reports for work IT is still executing. Anything else
   is queued (the composer's own queue owns that) or settled."
  #{"running" "streaming"})

(reg-fx :cancel-detached-turn
        ;; Cancel asked for on a tab that believes it is idle (see `:cancel-turn`). The tab's
        ;; belief is not the truth, so ASK the gateway which turn this session is running and
        ;; cancel THAT id. Never a blind `cancel-current`: the session is shared and the
        ;; tid-less route would stop whatever another channel is doing (see
        ;; `gateway-cancel-turn-or-current!`). One cheap listing on the cancel lane, never on
        ;; the Lanterna input thread.
        (fn [sid]
          (when sid
            (gateway-cancel-io!
              (fn []
                (when-let [live (some (fn [turn]
                                        (when (contains? running-turn-statuses
                                                         (str (get turn "status")))
                                          turn))
                                      (try (vis/gateway-list-turns sid)
                                           (catch Throwable t
                                             (tel/log! {:level :warn
                                                        :id ::cancel-detached-list-failed
                                                        :data {:session-id (str sid)
                                                               :error (ex-message t)}})
                                             nil)))]
                  (gateway-cancel-turn-or-current! sid (str (get live "turn_id")) nil)))))))

(reg-fx :drain-idle-queue
        ;; Kick a server-side queued backlog into motion for an IDLE session on
        ;; open/resume: the daemon starts the head queued turn (no-op if one is
        ;; already running) and emits turn.started, which the tab's event
        ;; subscription turns into :sibling-turn-started -> :attach-running-turn.
        ;; Best-effort; a stopped daemon or lost race simply leaves it queued.
        (fn [sid]
          (when sid
            (gateway-queue-io! (fn []
                                 (try (vis/gateway-drain-idle! sid) (catch Throwable _ nil)))))))

(reg-fx :gateway-close-session
        (fn [sid]
          (when sid (try (vis/gateway-close-session! sid) (catch Throwable _ nil)))))

(reg-fx :release-session-runtime
        ;; Stop a session's live daemon runtime + background children (Bash commands,
        ;; managed REPLs) WITHOUT dropping the process client lease — fired by
        ;; `:close-tab` when the LAST view of an idle session closes. Keeps the
        ;; transcript resumable; best-effort, never daemon-spawning.
        (fn [sid]
          (when sid (try (vis/gateway-release-session-runtime! sid) (catch Throwable _ nil)))))

(reg-fx :unassign-session-project
        ;; Tabs ARE the launch project's member sessions, so an explicit tab
        ;; close drops that session from the project (SET NULL — the session is
        ;; NOT deleted; it lingers loose and is reachable via the navigator).
        ;; A project switch changes focus only and never reaches this effect.
        (fn [sid]
          (when sid (try (vis/gateway-assign-project! sid nil) (catch Throwable _ nil)))))

(reg-fx :mark-session-read
        ;; Focusing a session IS reading it. The gateway keeps the mark, so this
        ;; one PUT is what clears the companion badge and the session list for
        ;; the same reader. Best-effort and off the input thread: a lost mark
        ;; simply leaves the session new.
        (fn [sid]
          (when sid
            (gateway-queue-io! (fn []
                                 (try (refresh-session-settings! sid)
                                      (vis/gateway-mark-session-read! sid)
                                      (catch Throwable _ nil)))))))
