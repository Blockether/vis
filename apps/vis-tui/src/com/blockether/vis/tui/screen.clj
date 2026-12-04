(ns com.blockether.vis.tui.screen
  (:require
    [clojure.string :as str]
    [com.blockether.vis.contract.config :as contract-config]
    [com.blockether.vis.contract.gateway :as gateway-contract]
    [com.blockether.vis.tui.client :as vis]
    [com.blockether.vis.tui.artifact-inspector :as artifact-inspector]
    [com.blockether.vis.tui.attachments :as attachments]
    [com.blockether.vis.tui.attachment-intake :as attachment-intake]
    [com.blockether.vis.tui.automations :as automations]
    [com.blockether.vis.tui.cancellation :as cancellation]
            [com.blockether.vis.tui.chat :as chat]
    [com.blockether.vis.tui.composer-attachment-rail :as attachment-rail]
    [com.blockether.vis.tui.interactions :as interactions]
    [com.blockether.vis.tui.presentation :as presentation]
    [com.blockether.vis.tui.command-suggest :as slash]
    [com.blockether.vis.tui.components :as components]
    [com.blockether.vis.tui.file-suggest :as file-suggest]
    [com.blockether.vis.tui.file-picker :as file-picker]
    [com.blockether.vis.tui.background-popover :as background-popover]
    [com.blockether.vis.tui.footer :as footer]
    [com.blockether.vis.tui.frame :as frame]
    [com.blockether.vis.tui.header :as header]
    [com.blockether.vis.tui.agent-team :as agent-team]
    [com.blockether.vis.tui.queue-tray :as queue-tray]
    [com.blockether.vis.tui.app-log :as app-log]
    [com.blockether.vis.tui.picture :as picture]
    [com.blockether.vis.tui.media :as media]
    [com.blockether.vis.tui.app-model :as app-model]
    [com.blockether.vis.tui.app-surface :as app-surface]
    [com.blockether.vis.tui.app-surfaces :as app-surfaces]
    [com.blockether.vis.tui.canvas-map :as cm]
    [com.blockether.vis.tui.human-input :as hi]
    [com.blockether.vis.tui.input :as input]
    [com.blockether.vis.tui.live-view :as lv]
    [com.blockether.vis.tui.keymap :as keymap]
    [com.blockether.vis.tui.mcp :as mcp]
    [com.blockether.vis.tui.provider :as provider]
    [com.blockether.vis.tui.markers :as m]
    [com.blockether.vis.tui.ansi :as ansi]
    [com.blockether.vis.tui.primitives :as p]
    [com.blockether.vis.tui.projects :as projects]
    [com.blockether.vis.tui.recordings :as recordings]
    [com.blockether.vis.tui.render :as render]
    [com.blockether.vis.tui.scroll :as scroll]
    [com.blockether.vis.tui.selection :as selection]
    [com.blockether.vis.tui.session-export :as session-export]
    [com.blockether.vis.tui.state :as state]
    [com.blockether.vis.tui.system-theme :as system-theme]
    [com.blockether.vis.tui.terminal-image :as timg]
    [com.blockether.vis.tui.transient :as tr]
    [com.blockether.vis.tui.theme :as t]
    [com.blockether.vis.tui.toasts :as toasts]
    [com.blockether.vis.tui.virtual :as virtual]
    [com.blockether.vis.tui.voice-input :as voice-input]
    [com.blockether.vis.tui.voice-output :as voice-output]
    [com.blockether.vis.tui.dialogs :as dlg]
    [com.blockether.vis.tui.config :as vis-config]
    [com.blockether.vis.tui.external-opener :as opener]
    [com.blockether.vis.tui.header-model :as vis-header]
    [com.blockether.vis.tui.paths :as vis-paths]
    [com.blockether.vis.tui.workspace :as workspace]
    [com.blockether.vis.tui.tty :as tty]
    [taoensso.telemere :as tel])
  (:import [com.googlecode.lanterna SGR TerminalPosition TerminalSize]
           [com.googlecode.lanterna.gui2 Direction ScrollBar ScrollBar$DragResult
            ScrollBar$Geometry]
           [com.googlecode.lanterna.input InputCoalescer KeyStroke KeyType MouseAction
            MouseAction$WheelMomentum MouseActionType]
           [com.googlecode.lanterna.screen TerminalScreen Screen$RefreshType]
           [com.googlecode.lanterna.terminal MouseCaptureMode]
           [com.googlecode.lanterna.terminal.ansi ANSITerminal TerminalCapabilities
            TerminalCapabilities$ColorScheme UnixLikeTerminal$CtrlCBehaviour UnixTerminal]
           [com.googlecode.lanterna.terminal.html HtmlMedia HtmlMedia$Kind HtmlTerminal]
           [java.io PrintWriter StringWriter]
           [java.lang.management GarbageCollectorMXBean ManagementFactory]
           [java.nio.charset Charset]
           [java.util IdentityHashMap]
           [java.util.concurrent TimeUnit]
           [java.util.concurrent.atomic AtomicReference]
           [java.util.concurrent.locks ReentrantLock]
           [sun.misc Signal SignalHandler]))

;;; Threading
;; Input mutates state; render owns paint. All screen mutation runs under `draw-lock`,
;; which dialogs hold for their lifetime.
(defonce ^:private ^ReentrantLock draw-lock
  ^{:doc
    "Single screen-mutation lock. Held by the render thread for the
          duration of one paint, and by `with-dialog-lock` for the
          duration of a modal dialog session."}
  (ReentrantLock.))

(def ^:private ^:dynamic *skip-frame-refresh?*
  "When true, `render-frame!` paints into the back-buffer but does NOT push
   the delta to the terminal. Bound by `repaint-chat-frame!` so a modal
   dialog can repaint the chat behind it (e.g. live theme preview) and let
   the dialog's OWN refresh flush background + dialog chrome together — one
   paint, no flicker."
  false)

(defonce ^:private dialog-closed-at
  ;; millis of the last modal dialog close. Used to swallow a DUPLICATE bare
  ;; Escape that leaks into the editor right after Esc closes a dialog (see
  ;; `swallow-post-dialog-escape?`).
  (atom 0))

(def ^:private post-dialog-escape-window-ms
  "A bare Escape arriving within this many millis of a modal dialog close is
   treated as the DUPLICATE of the Esc that closed the dialog and swallowed,
   so it can't fall through to `handle-key` and wipe the editor draft."
  250)

;; Input box auto-sizing: starts at one row when empty (the smallest
;; surface that still reads as an input field) and grows by one row
;; per soft-wrap line of typed content, capped at four rows. Beyond
;; the cap `draw-input-box!` keeps the cursor in view by scrolling
;; the visible window vertically over the underlying text. The cap
;; was 8 rows; four is the sweet spot - long enough to show a real
;; multi-paragraph prompt, short enough that the input never eats
;; more than ~25% of a 1080p terminal's chat area.
(def ^:private input-min-lines 1)

(def ^:private input-max-lines 4)

(def ^:private mouse-double-click-ms
  "Maximum time between two selection clicks on the same row for line-select."
  500)

(def ^:private prewarm-sync-tail-count
  "How many newest bubbles to warm synchronously before launching
   the background pre-warm worker. Covers the region users hit on
   the first wheel-up after opening/switching sessions."
  16)

(def ^:private prewarm-sync-budget-ms
  "Wall-clock budget for synchronous tail warm-up. Keeps startup and
   workspace-switch responsive while eliminating first-scroll cold stalls."
  120)

(def ^:private slow-live-frame-threshold-ms
  "Log TUI frames at or above this wall-clock duration. Only slow frames
   warn; every repaint contributes to the rate-limited trend."
  35)

(def ^:private slow-refresh-threshold-ms
  "Log frames whose Lanterna DELTA refresh alone crosses this duration."
  20)

(defn- nanos->ms [start-ns end-ns] (/ (double (- (long end-ns) (long start-ns))) 1000000.0))

(defn- diagnostic-state
  "Content-free local UI facts for a stall. Never log drafts, key characters,
   progress payloads, view titles, credentials, or session configuration."
  [db]
  (let [max-scroll
        (max 0
             (- (long (or (get-in db [:layout :total-h]) 0))
                (long (or (get-in db [:layout :inner-h]) 0))))

        sc
        (:scroll db)

        lines
        (get-in db [:input :lines])]

    {:session-id (get-in db [:session :id])
     :tab-id (:active-tab-id db)
     :gateway-turn-id (:gateway-turn-id db)
     :loading? (boolean (:loading? db))
     :cancelling? (boolean (:cancelling? db))
     :background-loading? (boolean (state/any-background-loading? db))
     :turn-age-ms (when-let [started (:turn-start-ms db)]
                    (max 0 (- (System/currentTimeMillis) (long started))))
     :progress? (some? (:progress db))
     :progress-iterations (count (get-in db [:progress :iterations]))
     :open-views (count (remove lv/settled? (:live-views db)))
     :dialog-open? (boolean (:dialog-open? db))
     :messages (count (:messages db))
     :input-lines (count lines)
     :input-chars (reduce (fn [n line]
                            (+ (long n) (count line)))
                          0
                          lines)
     :scroll-mode (:mode sc)
     :scroll-displayed (scroll/displayed sc max-scroll)
     :scroll-desired (scroll/desired sc max-scroll)
     :scroll-animating? (scroll/animating? sc max-scroll)
     :render-version (:render-version db)}))

(def ^:private ^:dynamic *frame-metrics*
  "Phase measurements collected by the selected painter; the outer frame owns
   the total, including work after terminal refresh, and emits exactly once."
  nil)

(defn- record-frame-phases! [data] (when *frame-metrics* (vreset! *frame-metrics* data)))

(defonce ^:private painted-rail
  ;; `projects/paint-inputs` of the rail that the last full frame painted. Only the
  ;; full frame writes it; a cheap path reads it to keep those rail cells.
  (atom nil))

(defonce ^:private painted-frame
  ;; `{:screen :version}` of the frame in the back buffer: the screen and the
  ;; `:render-version` of the app-db that the render thread painted last. Only the
  ;; render thread writes it. nil before the first frame.
  (atom nil))

(def ^:private gc-beans (delay (vec (ManagementFactory/getGarbageCollectorMXBeans))))

(defn- gc-totals
  "Return `[collections pause-ms]` summed over every collector since process start.
   A slow frame subtracts two readings to show whether a GC pause caused the stall."
  []
  (reduce (fn [[n ms] ^GarbageCollectorMXBean bean]
            [(+ (long n) (max 0 (.getCollectionCount bean)))
             (+ (long ms) (max 0 (.getCollectionTime bean)))])
          [0 0]
          @gc-beans))

(def ^:private slow-input-threshold-ms 100)

(defn- log-slow-input!
  "Time nonblocking polling or draft-key handling, never the deliberate idle read.
   key-type is an enum name, NOT KeyStroke/toString or its character/text."
  [phase key-type started-ns db]
  (let [elapsed-ms (double (nanos->ms started-ns (System/nanoTime)))]
    (when (>= elapsed-ms (long slow-input-threshold-ms))
      (tel/log! {:level :warn
                 :id ::slow-input
                 :data (assoc (diagnostic-state db)
                         :phase phase
                         :key-type key-type
                         :elapsed-ms elapsed-ms)}
                (format "slow TUI input %s: %.1fms" (name phase) elapsed-ms)))))

(defn- finish-input-timing!
  "Finish before the next poll/idle wait so human think time is never a stall."
  [pending db]
  (when-let [[key-type started-ns] @pending]
    (vreset! pending nil)
    (log-slow-input! :handle key-type started-ns db)))

(defn- paint-phase-detail
  "Render the sub-paint phase split as a compact ` [regions n.n, messages n.n,
   chrome n.n, capture n.n, post n.n]` suffix, or \"\" when the frame carried no phase
   breakdown. The full-frame path times each pass so a stutter warning names the
   exact sub-pass that blew up (e.g. `messages` for the copy-region storm in
   issue #24) instead of hiding it in one opaque `paint` number."
  [data]
  (let [phases (for [[k label] [[:regions-ms "regions"] [:messages-ms "messages"]
                                [:chrome-ms "chrome"] [:capture-ms "capture"] [:post-ms "post"]
                                [:overlays-ms "overlays"] [:panel-ms "panel"] [:rail-ms "rail"]
                                [:fade-ms "fade"]]
                     :let [v (get data k)]
                     :when (some? v)]

                 (format "%s %.1f" label (double v)))]
    (if (seq phases) (str " [" (str/join ", " phases) "]") "")))

(defn- log-slow-frame!
  "Warn on slow totals or DELTA refreshes for every repaint path. Attach local
   turn/scroll state, phase timings and cardinalities, never transcript content."
  [data db]
  (let [total-ms
        (double (:total-ms data 0.0))

        refresh-ms
        (double (:refresh-ms data 0.0))

        layout-ms
        (double (:layout-ms data 0.0))

        paint-ms
        (double (:paint-ms data 0.0))

        path
        (:path data "live")]

    (when (or (>= total-ms (long slow-live-frame-threshold-ms))
              (>= refresh-ms (long slow-refresh-threshold-ms)))
      (tel/log!
        {:level :warn :id ::slow-frame :data (merge (diagnostic-state db) data)}
        (format
          "slow TUI %s frame: %.1fms total (setup %.1f, layout %.1f, paint %.1f%s, refresh %.1f, gc %dms/%d)"
          path
          total-ms
          (double (:setup-ms data 0.0))
          layout-ms
          paint-ms
          (paint-phase-detail data)
          refresh-ms
          (long (:gc-ms data 0))
          (long (:gc-count data 0)))))))

(def ^:private frame-trend-interval-ms
  "Emit the always-on `::frame-trend` summary at most this often (ms). Rate
   limiting keeps the trend line a trickle (~1/sec while frames actually render,
   nothing when idle) rather than the per-frame flood that forced the old
   diagnostics down to `:debug`."
  1000)

(def ^:private frame-trend-state
  "Accumulator for the always-on frame-trend line: an open window
   `{:since-ms :frames :sum-ms :max-ms :by-path}` plus, once the window closes, a
   carried `:emit` snapshot the caller drains and logs."
  (atom nil))

(defn- record-frame!
  "Fold every rendered frame into the trend accumulator and, once
   per `frame-trend-interval-ms`, emit a compact `::frame-trend` INFO line -
   frame count, avg/max wall-clock, and per-path counts. This is the always-on
   half: a slow creep (avg 400->430->460ms across a session) shows up in the
   trend BEFORE any single frame trips the `log-slow-frame!` stutter threshold,
   which is the regression the one-shot slow-frame warning misses. Runs on the
   single render thread, so the swap is uncontended."
  [path total-ms db]
  (let [now
        (System/currentTimeMillis)

        ms
        (double total-ms)

        st
        (swap! frame-trend-state (fn [s]
                                   (if (and s
                                            (< (- now (long (:since-ms s)))
                                               (long frame-trend-interval-ms)))
                                     ;; window still open - fold this frame in, clear any
                                     ;; already-drained emit snapshot.
                                     (-> s
                                         (update :frames inc)
                                         (update :sum-ms + ms)
                                         (update :max-ms max ms)
                                         (update-in [:by-path path] (fnil inc 0))
                                         (dissoc :emit))
                                     ;; first frame OR window elapsed - carry the closed window
                                     ;; out via :emit and open a fresh one seeded with THIS frame.
                                     {:since-ms now
                                      :frames 1
                                      :sum-ms ms
                                      :max-ms ms
                                      :by-path {path 1}
                                      :emit (when s (dissoc s :emit))})))]

    (when-let [w (:emit st)]
      (let [frames (long (:frames w))
            avg-ms (/ (double (:sum-ms w)) (max 1 frames))]

        (tel/log! {:level :info
                   :id ::frame-trend
                   :data (-> w
                             (dissoc :emit)
                             (assoc :avg-ms avg-ms
                                    :window-ms (- now (long (:since-ms w)))
                                    :current-state (diagnostic-state db)))}
                  (format "TUI frame-trend: %d frames, avg %.1fms, max %.1fms (%s)"
                          frames
                          avg-ms
                          (double (:max-ms w))
                          (str/join " "
                                    (map (fn [[k v]]
                                           (format "%s=%d" k v))
                                         (:by-path w)))))))))

(defn- input-empty?
  "True when the input editor has no text. The empty editor is `{:lines [\"\"]
   :crow 0 :ccol 0}` - a one-element vec with the empty string - so we
   can't just `(empty? lines)`."
  [{:keys [lines]}]
  (or (empty? lines) (every? str/blank? lines)))

(def ^:private drag-autoscroll-max-coalesce-factor
  "Upper bound for per-loop drag auto-scroll amplification."
  8)

(defn- smooth-wheel!
  "Store one surface's wheel momentum while Lanterna owns the smoothing protocol.
   Returns `{:old-mom :new-mom :eff}`; `:eff` is nil when inertia-tail jitter was absorbed.

   An absorbed tick neither spends the stored direction nor refreshes its hold, so a
   sign-flipped inertia tail cannot brake the lock down to zero and then slip the next
   tail tick through as a fresh gesture. Only opposition beyond the stored momentum, or
   the idle window since the last effective tick, releases the direction."
  [mom-vol at-vol delta]
  (let [now-ms
        (System/currentTimeMillis)

        old-mom
        (long (MouseAction/decayWheelMomentum (int @mom-vol) (long (- now-ms (long @at-vol)))))

        ^MouseAction$WheelMomentum merged
        (MouseAction/mergeWheelDelta (int old-mom) (int delta))

        eff
        (.delta merged)

        new-mom
        (if eff (long (.momentum merged)) old-mom)]

    ;; An absorbed tick writes nothing. The decay is then always from the last effective tick,
    ;; and a second absorbed tick cannot decay a value that is decayed already.
    (when eff (vreset! mom-vol new-mom) (vreset! at-vol now-ms))
    {:old-mom old-mom
     :new-mom new-mom
     :eff (some-> eff
                  long)}))

(defn- release-wheel-momentum!
  "Release one surface's stale wheel momentum once its directional-lock window has
   fully expired. The decay itself is time-based and computed at USE time in
   `smooth-wheel!`; this idle-branch call only drops the lock so it cannot linger
   across gestures. `surface` names the pair in the diagnostic."
  [mom-vol at-vol surface]
  (let [old-mom
        (long @mom-vol)

        idle-ms
        (- (System/currentTimeMillis) (long @at-vol))]

    (when (and (not (zero? old-mom)) (>= idle-ms (long MouseAction/WHEEL_MOMENTUM_HOLD_MILLIS)))
      (tel/log! {:level :debug
                 :id ::wheel-momentum-decay
                 :data {:surface surface :mom old-mom :idle-ms idle-ms}
                 :msg (str "wheel-momentum released "
                           old-mom
                           " -> 0 after "
                           idle-ms
                           "ms idle ("
                           (name surface)
                           ")")})
      (vreset! mom-vol 0))))

(defn- coalesced-drag-scroll-amount
  [amount drag-events]
  (let [amount
        (long (or amount 0))

        drag-events
        (long (or drag-events 1))

        factor
        (long (max 1 (min (long drag-autoscroll-max-coalesce-factor) drag-events)))]

    (long (* amount factor))))

(defn- scrollbar-position
  "Concrete row for Lanterna scrollbar math. Transcript layout uses `nil` as its
   settled auto-bottom sentinel, but pointer handling must always pass a number."
  ^long [scroll-state ^long max-scroll]
  (scroll/displayed scroll-state max-scroll))

(defn- swallow-post-dialog-escape?
  "True (and consumes the marker) when a bare Escape lands within
   `post-dialog-escape-window-ms` of a modal dialog close - i.e. it is the
   duplicate of the Esc that closed the dialog, not a fresh press. Only ONE
   escape is swallowed per close."
  []
  (let [closed @dialog-closed-at]
    (and (pos? (long closed))
         (<= (- (System/currentTimeMillis) (long closed)) (long post-dialog-escape-window-ms))
         (compare-and-set! dialog-closed-at closed 0))))

(defn- read-chat-input!
  "Read one canonical chat-loop event through Lanterna's stateful input coalescer."
  ^KeyStroke [^TerminalScreen screen ^InputCoalescer input-coalescer]
  (let [started-ns
        (System/nanoTime)

        poller
        (reify
          java.util.function.Supplier
            (get [_] (.pollInput screen)))

        key
        (loop []

          (let [key (.next input-coalescer poller poller)]
            (if (and (input/bare-escape? key) (swallow-post-dialog-escape?)) (recur) key)))]

    (log-slow-input! :poll
                     (some-> ^KeyStroke key
                             .getKeyType
                             .name)
                     started-ns
                     @state/app-db)
    key))

(defn- throwable-log-data
  [^Throwable t]
  (let [sw (StringWriter.)]
    (.printStackTrace t (PrintWriter. sw))
    {:class (.getName (class t))
     :message (or (ex-message t) (str t))
     :ex-data (ex-data t)
     :stack (.toString sw)}))

(defn- submit-input!
  "Submit the current editor buffer, then clear it.

   Important: `:send-message` must run before `:reset-input`. Large
   paste placeholders expand from `app-db :pastes`, and `:reset-input`
   clears that registry. Resetting first sends the cosmetic
   `[Pasted #N: ...]` token to the provider instead of the payload."
  [db input-state]
  (let [text
        (input/input->text input-state)

        ;; Pin the SUBMITTING tab from this snapshot. `:send-message` /
        ;; `:enqueue-message` otherwise resolve `current-tab-id` at swap! time,
        ;; and gateway ACKs / a tab switch on another thread can move the active
        ;; tab between this Enter and that reduce — routing the message (or the
        ;; queued send) into whatever session is focused THEN. Capturing it here
        ;; keeps the submission on the tab the user actually typed into.
        wid
        (or (:active-tab-id db) (:id (some #(when (:active? %) %) (:tabs db))))

        ;; The first painted tab intentionally has no gateway session yet. Its
        ;; build marker is the durable boundary that makes Enter queue locally
        ;; rather than disappearing while the startup worker connects.
        building?
        (boolean (some (fn [{:keys [id build-id]}]
                         (and (= wid id) build-id))
                       (:tabs db)))]

    ;; T-003: never silently drop a non-empty submission while a turn or the
    ;; initial session build is in flight. Idle -> send-message. Busy/building ->
    ;; enqueue with visible feedback; binding/completion drains it.
    ;; A subagent session has no prompt: a draft left in it is never sent.
    (when (and (seq (str/trim text))
               (or (:session db) building?)
               (not (keymap/subagent-session? db)))
      (cond
        ;; Cancel in flight: the user pressed Esc to STOP this turn, so a new
        ;; submission is a fresh intent — not queue fodder. Keep it in the editor
        ;; (NO :reset-input) for a resend once the cancel settles, rather than
        ;; parking it in the queue behind the turn being torn down.
        (:cancelling? db) nil
        (or building? (:loading? db)) (state/dispatch [:enqueue-message text wid
                                                       {:reset-input? true}])
        :else (state/dispatch [:send-message text wid {:reset-input? true}])))))

(defn- run-keybinding-fn!
  "Run the extension function of the C-x run binding `kb` in the gateway, off the
   input thread. It adds no turn, so a busy session runs it at once. The result
   title shows as a notice; an `error` result or a failed request shows as an error."
  [db kb]
  (if-let [sid (get-in db [:session :id])]
    (vis/worker-future
      "tui-keybinding-run"
      (fn []
        (try (let [{:keys [status title body]} (vis/gateway-run-session-keybinding sid (:run kb))
                   text (or (not-empty title)
                            (some-> body
                                    str/split-lines
                                    first
                                    not-empty))]

               (cond (= "error" status)
                     (vis/notify! (or text (str (:label kb) " failed")) :level :error)
                     text (vis/notify! text :level :info)))
             (catch Throwable t
               (tel/log! {:level :warn :id ::keybinding-run-failed :data {:error (ex-message t)}})
               (vis/notify! (str (:label kb) " failed: " (ex-message t)) :level :error)))))
    (vis/notify! "The session is not ready yet" :level :warn)))

(defn- run-keybinding!
  "Run the C-x extension key binding `kb`. A run binding calls its function
   (`run-keybinding-fn!`). A command binding sends its slash command as if the human
   typed it and pressed Enter, without touching the draft: a bare send carries no
   draft pastes or attachments. A busy session queues it, like Enter does."
  [kb]
  (let [db
        @state/app-db

        text
        (str/trim (str (:command kb)))

        wid
        (or (:active-tab-id db) (:id (some #(when (:active? %) %) (:tabs db))))]

    (cond (:run kb) (run-keybinding-fn! db kb)
          (str/blank? text) nil
          (nil? (:session db)) (vis/notify! "The session is not ready yet" :level :warn)
          (:cancelling? db) nil
          (:loading? db) (state/dispatch [:enqueue-message text wid {:is-bare true}])
          :else (state/dispatch [:send-message text wid {:is-bare true}]))))

(def ^:private copy-success-ttl-ms 1500)

(def ^:private status-error-ttl-ms 5000)

(defn- copy-text-async!
  "Copy off the input thread. `text` is a string, or a thunk producing one when
   the payload needs a gateway round trip — that fetch belongs on the worker
   rather than on the keystroke that asked for it. A copy that works is silent;
   only a failure shows a notice.

   A thunk that answers nil could NOT produce what was asked for. Nothing is
   copied then: the clipboard keeps what it already held and `failure-message`
   (a string, or a thunk for a reason known only once the fetch has failed) says
   what happened and that it is worth trying again."
  ([worker-name text] (copy-text-async! worker-name text nil))
  ([worker-name text failure-message]
   (vis/worker-future
     worker-name
     #(if-let [payload (if (fn? text) (text) text)]
        (let [copied? (try (true? (input/clipboard-copy! payload)) (catch Throwable _ false))]
          (when-not copied?
            (vis/notify! "Copy failed — terminal clipboard unavailable"
                         :level :error
                         :ttl-ms status-error-ttl-ms))
          copied?) (do (vis/notify! (or (if (fn? failure-message) (failure-message) failure-message)
                                        "Copy failed — nothing to copy")
                                    :level :error
                                    :ttl-ms status-error-ttl-ms)
                       false)))))

(defn- copy-session-id!
  "Copy the session id in its MARKED form (`vis_session_id#<uuid>`, see
   `vis-header/marked-session-id`). A bare UUID on the clipboard says nothing
   about what it addresses; the marker tells whoever it is pasted to — a person,
   an issue, another agent — that it names a Vis session."
  [text]
  (copy-text-async! "vis-tui-copy-session-id" (vis-header/marked-session-id text)))

(defn- copy-selection!
  [text]
  (copy-text-async! "vis-tui-copy-selection" text))

(defn- copy-bubble!
  [text]
  (copy-text-async! "vis-tui-copy-bubble" (selection/clean-copied-text text)))

(defn- copy-disclosure!
  "Copy a disclosure hit: an expanded body, a code header, or an Activity band.

   An Activity band paints one WINDOW of a record that keeps more, so its header
   copies what the RECORD holds — the gateway's whole-history export
   (`chat/activity-export`, one body per retained run), pinned to the revision the
   band is showing. Inline sources in a joined band remain between those exports.

   Anything short of the whole history is not what was asked for. A failed export,
   or one the gateway itself marked incomplete, leaves the clipboard UNTOUCHED and
   says so: quietly substituting the visible page is exactly the silent loss this
   copy exists to undo."
  [hit]
  (if-let [sources (seq (:history hit))]
    (let [session-id (:session-id hit)
          failure (volatile! nil)]

      (copy-text-async!
        "vis-tui-copy-activity-history"
        (fn []
          (let [exports (mapv (fn [{:keys [id revision] :as source}]
                                (if id (chat/activity-export session-id id revision) source))
                              sources)]
            (if (some :failed exports)
              (do (vreset! failure (if (some :stale exports) :stale :unavailable)) nil)
              (str/join "\n\n" (map #(force (:text %)) exports)))))
        (fn []
          (if (= :stale @failure)
            "Activity changed while copying — show it again from the first operation, then copy"
            "Could not copy the whole Activity history — press copy again to retry"))))
    (let [text (force (:text hit))]
      (when-not (str/blank? text) (copy-bubble! text)))))

(defn- copy-bubble-hit!
  "Copy a whole-bubble copy-region hit. The region's `:text` is a DELAY
   (see `bubble-copy-regions`) so the expensive clipboard formatting of a
   trace bubble runs once, at click time, instead of on every painted
   frame. Blank payloads (e.g. a still-empty streaming bubble) copy
   nothing rather than clobbering the clipboard."
  [hit]
  (let [text (force (:text hit))]
    (when-not (str/blank? text) (copy-bubble! text))))

(defn- selection-copy-payload
  "Text for a released transcript drag selection.

   The virtual-document rebuild (`doc-text`) is preferred because it survives
   auto-scroll — rows dragged off-screen before release still copy. But that
   rebuild can desync from the on-screen paint (an `:idx` miss or coordinate
   drift on a live / expanded-disclosure bubble) and return blank while the
   user still sees a highlight. When that happens, fall back to the exact
   painted cells the highlight was drawn from (`screen-cell-text-fn`) so a
   VISIBLE selection ALWAYS copies instead of silently no-op'ing.

   Only the transcript source has the two-path split; other sources already
   extract straight from screen cells, so `doc-text` is returned as-is."
  [source doc-text screen-cell-text-fn]
  (if (and (= source :transcript) (str/blank? doc-text)) (screen-cell-text-fn) doc-text))

(defn- handle-channel-event!
  [{:keys [op id text level ttl-ms] :as event}]
  (case op
    :input/replace
    (state/dispatch [:external-input :replace text (:workspace-id event) (:source event)])

    :input/append
    ;; The SOURCE travels with the text: an armed voice conversation submits what the
    ;; microphone appended and nothing else (a hook or an editor paste still waits for
    ;; Enter). See `:external-input` in state.clj.
    (state/dispatch [:external-input :append text (:workspace-id event) (:source event)])

    :input/insert
    (state/dispatch [:external-input :insert text (:workspace-id event) (:source event)])

    :status/set
    (let [status-id (or id (:source event) :external)]
      (cond (= :error level)
            (do (state/dispatch [:channel-status-clear status-id])
                (vis/notify! (or text "") :level :error :ttl-ms (or ttl-ms status-error-ttl-ms)))
            (= :ready (:phase event)) (state/dispatch [:channel-status-clear status-id])
            :else (let [until (when ttl-ms (+ (System/currentTimeMillis) (long ttl-ms)))]
                    (state/dispatch [:channel-status-set status-id
                                     (cond-> {:text text :level (or level :info)}
                                       until
                                       (assoc :until until))])
                    (when ttl-ms
                      (vis/worker-future "vis-tui-status-expire"
                                         #(do (Thread/sleep (long ttl-ms))
                                              (state/dispatch [:channel-status-clear-if-until
                                                               status-id until])))))))

    :status/clear
    (state/dispatch [:channel-status-clear (or id (:source event) :external)])

    :notify
    (vis/notify! (or text "") :level (or level :info) :ttl-ms (or ttl-ms copy-success-ttl-ms))

    ;; One lifecycle, capability-specific state. The renderer dispatches on the
    ;; declared kind rather than learning policy from transport event names.
    :view/open
    (case (:kind event)
      :input
      (state/dispatch [:human-input-open (hi/init-form (:view event))])

      :live
      (state/dispatch [:live-view-open (:view event)])

      nil)

    :view/patch
    (when (= :live (:kind event)) (state/dispatch [:live-view-patch (:patch event)]))

    :view/close
    (case (:kind event)
      :input
      (state/dispatch [:human-input-close (:view-id event)])

      :live
      (state/dispatch [:live-view-close (:view-id event) (:result event) (:session-id event)])

      nil)

    nil))

(defn- human-input-answer!
  "Answer `form` on the session route that delivered it, not the session that asks.
   Returns the outcome, or nil when the request fails. A 404 means that the gateway
   has no such form any more, so the answer has nothing to keep open."
  [session-id form op values]
  (try (vis/gateway-view-action! session-id
                                 (hi/request-id form)
                                 (cond-> {:action op}
                                   (= :submit op)
                                   (assoc :values values)))
       (catch Exception e (when (= 404 (:http-status (ex-data e))) {:is-accepted true}))))

(defn- error-card-row-geometry?
  "True when a bubble is painted as the failed-turn CARD.

   `render/draw-chat-bubble!` gives that card exactly the geometry of a user
   bubble - one pad row under the role label (`top-pad`) and a text inset of
   `h-pad` columns - so selection has to take the SAME decision. While it only
   asked `(= :user role)`, every range on a provider/turn failure named the
   blank pad row above the sentence and started two columns left of it: the
   error text was the one thing in the transcript you could not drag over."
  [message]
  (and (not= :queued (:status message))
       (not= :cancelled (:status message))
       (render/error-message? message)))

(defn- bubble-content-top
  "Absolute screen row of a visible message's FIRST content line.

   `render/draw-chat-bubble!` paints one role/timestamp row above the wrapped
   content - plus one padding row for user messages - so EVERY geometry that
   maps a projected line index onto a screen row has to skip the same chrome.
   Selection ranges and the per-disclosure copy targets both derive their rows
   from here: when only one of them carried the offset the two disagreed by a
   row, and a click on the last row of an expanded disclosure missed its block
   and fell through to the whole-bubble copy."
  ^long [message ^long text-top ^long top]
  (+ text-top top 1 (if (or (= :user (:role message)) (error-card-row-geometry? message)) 1 0)))

(defn- live-panel-layout
  "The side panel on `cols` chat columns, or nil while it is closed or has no view."
  [db cols]
  (let [live-panel
        (:live-panel db)

        panes
        (lv/panel-panes (:live-views db))]

    (case (app-surfaces/panel-content live-panel (:app-views db) panes)
      :app
      (assoc (lv/panel-geometry cols) :app (:app live-panel))

      :views
      (assoc (lv/panel-geometry cols) :panes (vec panes))

      nil)))

(defn- focus-areas
  "The areas that can hold the keyboard, from left to right: `:sidebar` while the
   project sidebar is open, `:chat`, and `:panel` while the side panel shows a view or an app."
  [db]
  (cond-> []
    (get-in db [:project-sidebar :open?])
    (conj :sidebar)

    true
    (conj :chat)

    (app-surfaces/panel-content (:live-panel db) (:app-views db) (lv/panel-panes (:live-views db)))
    (conj :panel)))

(defonce ^:private app-messages-memo
  ;; `[messages app-views result]` of the last `held-app-messages` call.
  (atom nil))

(defn- held-app-messages
  "`messages` with the runs of the held app views of `db`, so a durable app row keeps
   its surfaces and preview after its block ends. The same inputs give the same vector."
  [messages db]
  (let [app-views
        (:app-views db)

        [m v result]
        @app-messages-memo]

    (if (and (identical? m messages) (identical? v app-views))
      result
      (let [result (render/with-app-runs messages app-views)]
        (reset! app-messages-memo [messages app-views result])
        result))))

(defn- focused-area
  "The open area that holds the keyboard: the sidebar or the side panel with the
   focus, else the chat."
  [db]
  (let [areas (set (focus-areas db))]
    (cond (and (areas :sidebar) (get-in db [:project-sidebar :focused?])) :sidebar
          (and (areas :panel) (get-in db [:live-panel :focused?])) :panel
          :else :chat)))

(defn- begin-input-timing!
  "Keep one content-free timer for ordinary editing, not commands/modal dwell time.
   Only chat keys count: a sidebar or panel key can open a modal menu."
  [pending ^KeyStroke key db]
  (when (and key
             (not (.isCtrlDown key))
             (not (.isAltDown key))
             (not (get-in db [:input :prefix]))
             (not (:human-input db))
             (not (:detail-labels-active? db))
             (not (:attachment-focus? db))
             (= :chat (focused-area db))
             (contains? #{KeyType/Character KeyType/Backspace KeyType/Delete KeyType/ArrowLeft
                          KeyType/ArrowRight KeyType/Home KeyType/End}
                        (.getKeyType key)))
    (vreset! pending [(.name (.getKeyType key)) (System/nanoTime)])))

(defn- cycle-focus!
  "C-o: give the keyboard to the next open area, and wrap after the last one.
   Returns true when the focus moved, or nil while the chat is the only open area."
  [db]
  (let [areas (focus-areas db)]
    (when (< 1 (count areas))
      (let [at (.indexOf ^java.util.List areas (focused-area db))]
        (state/dispatch [:focus-area (nth areas (mod (inc at) (count areas)))])
        (state/dispatch [:bump-render-version])
        true))))

(def ^:private ^:const unfocused-ink-fade
  "How far the text of an area without the keyboard moves toward its background."
  0.45)

(def ^:private ^:const unfocused-paper-fade
  "How far the background of an area without the keyboard moves toward the terminal
   background."
  0.25)

(defonce ^:private faded-cells
  ;; The cells of the last faded frame, by screen index. A cell that no later paint
  ;; replaced is still the same object, so a repeated pass does not fade it again.
  (atom nil))

(defn- cell-rgb
  "`color` as RGB. The terminal default colour becomes `default`."
  ^com.googlecode.lanterna.TextColor$RGB
  [^com.googlecode.lanterna.TextColor color ^com.googlecode.lanterna.TextColor$RGB default]
  (cond (instance? com.googlecode.lanterna.TextColor$RGB color) color
        (or (nil? color) (= com.googlecode.lanterna.TextColor$ANSI/DEFAULT color)) default
        :else (com.googlecode.lanterna.TextColor$RGB. (.getRed color)
                                                      (.getGreen color)
                                                      (.getBlue color))))

(defn- faded-cell
  "`cell` with its text moved toward its background, and its background moved toward
   the terminal background."
  ^com.googlecode.lanterna.TextCharacter [^com.googlecode.lanterna.TextCharacter cell]
  (let [bg
        (cell-rgb (.getBackgroundColor cell) t/terminal-bg)

        fg
        (cell-rgb (.getForegroundColor cell) t/text-fg)]

    (-> cell
        (.withForegroundColor (t/mix-color fg bg unfocused-ink-fade))
        (.withBackgroundColor (t/mix-color bg t/terminal-bg unfocused-paper-fade)))))

(defonce ^:private fade-cache
  ;; Faded copies of painted cells by cell VALUE, for one theme. A full frame paints
  ;; new cell objects, so the identity check never saves their work; blank paper and
  ;; plain text repeat, so most cells of a faded area share a few hundred values.
  (atom nil))

(defn- fade-cache-cells
  "The faded-cell cache of the current theme. A theme change or 8192 values start a
   new cache."
  ^java.util.HashMap []
  (let [theme
        [t/terminal-bg t/text-fg]

        cache
        @fade-cache]

    (if (and cache (= theme (:theme cache)) (< (.size ^java.util.HashMap (:cells cache)) 8192))
      (:cells cache)
      (:cells (reset! fade-cache {:theme theme :cells (java.util.HashMap.)})))))

(defn- fade-unfocused-areas!
  "Fade every screen cell outside the area that holds the keyboard. `sidebar-width`
   is the rail's screen columns, 0 while it is closed. `panel` is the side panel's
   screen box `{:col :row :width :height}`, or nil. Nothing fades while the chat is
   the only open area."
  [^TerminalScreen screen db screen-cols rows sidebar-width panel]
  (let [cols
        (long screen-cols)

        rows
        (long rows)

        sidebar-width
        (long sidebar-width)

        focus
        (focused-area db)

        previous
        ^objects @faded-cells

        previous
        (when (and previous (= (* cols rows) (alength previous))) previous)

        faded
        (object-array (* cols rows))

        {:keys [col row width height]}
        panel

        area
        (fn [^long c ^long r]
          (cond (< c sidebar-width) :sidebar
                (and panel
                     (<= (long col) c)
                     (< c (+ (long col) (long width)))
                     (<= (long row) r)
                     (< r (+ (long row) (long height))))
                :panel
                :else :chat))]

    (when (< 1 (count (focus-areas db)))
      (let [^java.util.HashMap cache (fade-cache-cells)]
        (dotimes [r rows]
          (loop [c 0]
            (when (< c cols)
              (let [i (+ (* r cols) c)
                    cell (.getBackCharacter screen (int c) (int r))
                    wide? (and cell (.isDoubleWidth cell))]

                (when (and cell (not= focus (area c r)))
                  (if (and previous (identical? cell (aget previous i)))
                    (aset faded i cell)
                    (let [cell (or (.get cache cell)
                                   (let [fresh (faded-cell cell)]
                                     (.put cache cell fresh)
                                     fresh))]
                      (.setCharacter screen (int c) (int r) cell)
                      (aset faded i cell))))
                ;; A wide character owns the next cell too; that cell is not faded again.
                (recur (if wide? (+ c 2) (inc c)))))))))
    (reset! faded-cells faded)))

(defn- live-pane
  "The mounted view `view-id` of this session."
  [db view-id]
  (first (filter #(= view-id (lv/view-id %)) (:live-views db))))

(defn- viewer-panes
  "Project the selected transient view without modifying its transcript state."
  [db]
  (when-let [pane (live-pane db (:live-viewer-id db))]
    (let [search (:live-viewer-search db)]
      [(cond-> (assoc (lv/restored pane)
                 :is-reopened true
                 :is-viewer true)
         search
         (merge (select-keys search [:offset :is-following :total :visible])
                {:anchor (:anchor search) :log-search search}))])))

(defn- active-live-dialog-pane
  [db]
  (when-not (or (:human-input db) (:help-open? db) (:tasks-open? db))
    (let [viewer (live-pane db (:live-viewer-id db))]
      (some #(when (and % (not (lv/settled? %)) (lv/open-dialog (:view %) (:dialog-state %))) %)
            (cons viewer (rseq (vec (:live-views db))))))))

(defn- live-dialog-overlay
  [db]
  (when-let [pane (active-live-dialog-pane db)]
    (let [st (or (:dialog-state pane) (app-surface/initial-state))
          view (cond-> (:view pane) (:is-gap pane) (assoc :is-gap true))
          cols (long (or (get-in db [:layout :cols]) 80))
          rows (long (or (get-in db [:layout :rows]) 24))
          geom (app-surface/measure-dialog-overlay st cols rows view)]
      (when geom {:pane pane :geom geom :state (app-surface/reconcile st geom)}))))

(defn- live-band-pane
  "The explicitly opened transient under terminal row `my`, or nil over the transcript.
   A human-input form takes the band and its wheel input back."
  [db my]
  (when-not (:human-input db)
    (when-let [panes (viewer-panes db)]
      (let [ly (:layout db)
            {:keys [content-top prompt-h]} (state/band-anchor db)
            span (lv/band-rows (long (or (:cols ly) 0))
                               (long (or (:rows ly) 0))
                               panes
                               content-top
                               prompt-h)]

        (when (and span (<= (long (first span)) (long my) (long (second span)))) (last panes))))))

(defn- transcript-bar-owns-press?
  "Whether the transcript's own scrollbar may take a press at terminal row `my`.

   Its lane runs the full transcript height, the live band's rows included, so a
   press on a control inside an opened transient used to jump this bar AND fire
   that control on release: one click, two activations. Only a drag already
   holding the thumb keeps the bar wherever the pointer travels."
  [db my dragging?]
  (or (true? dragging?) (nil? (live-band-pane db my))))

(defn- live-view-wheel-event
  "The pane-local event for `wheel-delta` EFFECTIVE wheel rows over the live band
   (the caller has already smoothed the raw delta through the band's momentum).

   The rows are scaled by the pane's own height through `scroll/wheel-step`, so a
   gesture keeps the speed it had over the transcript when it crosses into a tall
   band, while a compact table — where the transcript's step would skip rails —
   stays at terminal-row granularity."
  [db my wheel-delta]
  (when (not (zero? (long (or wheel-delta 0))))
    (when-let [pane (live-band-pane db my)]
      ;; A compact status line returns its surface to the transcript; wheel input
      ;; crossing that line must therefore keep scrolling the transcript beneath it.
      (when-not (lv/minimized? pane)
        [:live-view-scroll (lv/view-id pane)
         (* (scroll/wheel-step (:visible pane)) (long wheel-delta))]))))

(defn- select-live-row!
  "Select one clicked table row through the shared View action without blocking input.

   The engine publishes the resulting ordinary patch back to every attached surface;
   the TUI keeps no optimistic private selection that could race the extension's next
   GitHub poll."
  [db {:keys [view-id node-id item-id item-ids]}]
  (when-let [pane (live-pane db view-id)]
    (let [session-id (get-in pane [:view :session-id])
          action {:action :select :node-id node-id :item-ids (or item-ids [item-id])}]

      (future (try
                (vis/gateway-view-action! session-id view-id action)
                (catch Throwable t
                  (vis/notify! (str "Could not select that row: " (ex-message t)) :level :error)))))
    true))

(defn- live-board-move-key!
  [panes ^KeyStroke key]
  (when (and key (.isShiftDown key) (not (.isCtrlDown key)) (not (.isAltDown key)))
    (when-let [direction (get {KeyType/ArrowLeft -1 KeyType/ArrowRight 1} (.getKeyType key))]
      (when-let [[pane action] (some #(when-let [action (lv/selected-board-move % direction)]
                                      [% action]) panes)]
        (future
          (try (when-not (:is-accepted (vis/gateway-view-action! (get-in pane [:view :session-id])
                                                                (lv/view-id pane) action))
                 (vis/notify! "The issue move was refused." :level :error))
               (catch Throwable _
                 (vis/notify! "Could not confirm the issue move." :level :error))))
        true))))

(defn- activate-live-button!
  "Send one explicit operator press; the shared patch is the acknowledgement. A
   submit button sends the value of every input in the view with it."
  [db {:keys [view-id node-id]}]
  (when-let [pane (live-pane db view-id)]
    (let [action (if (lv/submit-button? pane node-id)
                   {:action :submit :node-id node-id :values (lv/input-values pane node-id)}
                   {:action :activate :node-id node-id})]
      (future
        (try (let [outcome
                   (vis/gateway-view-action! (get-in pane [:view :session-id]) view-id action)]
               (when-not (:is-accepted outcome)
                 (vis/notify! "That button is disabled or the run has finished." :level :error)))
             (catch Throwable _
               (vis/notify! "The action could not be confirmed. Check the run before trying again."
                            :level
                            :error)))))))

(defn- search-live-log!
  [db {:keys [view-id node-id]}]
  (when (some #(= view-id (lv/view-id %)) (:live-views db))
    (state/dispatch [:live-view-search-open view-id node-id])
    true))

(defn- read-live-log!
  "Read off the input thread while the existing transient keeps painting."
  [db from]
  (when-let [search (:live-viewer-search db)]
    (when-let [pane (first (viewer-panes db))]
      (let [request-id (random-uuid)
            session-id (get-in pane [:view :session-id])
            view-id (lv/view-id pane)]

        (state/dispatch [:live-view-search-request request-id])
        (future (let [result (try {:page (vis/live-view-log session-id
                                                            view-id
                                                            (:node-id search)
                                                            from
                                                            lv/log-search-page-size
                                                            (input/input->text (:input search)))}
                                  (catch Exception _ {:error true}))]
                  (state/dispatch [:live-view-search-result request-id result])))))))

(defn- page-live-log!
  [db direction]
  (when-let [search (:live-viewer-search db)]
    (when-let [from (lv/log-search-page-from search direction)]
      (read-live-log! db from))))

(defn- fill-live-log!
  "Ask the record for the page the painted log is still MISSING, off the render
   thread. Each page that lands repaints and asks for the next one, so a log this
   terminal attached to late walks back to its first line without anybody pressing
   anything. A view with no gateway session cannot be read back at all, and the
   pane says that rather than promising lines nothing is fetching."
  []
  (let [db @state/app-db]
    (when-let [pane (first (viewer-panes db))]
      (when-let [{:keys [node-id from limit]} (lv/log-fill-request pane)]
        (let [request-id (random-uuid)
              session-id (not-empty (str (get-in pane [:view :session-id])))
              view-id (lv/view-id pane)]

          (state/dispatch [:live-view-log-fill view-id node-id request-id])
          (if session-id
            (future (let [result (try {:page
                                       (vis/live-view-log session-id view-id node-id from limit "")}
                                      (catch Throwable _ {:error true}))]
                      (state/dispatch [:live-view-log-filled view-id request-id result])))
            (state/dispatch [:live-view-log-filled view-id request-id {:error true}])))))))

(defn- live-log-search-key!
  "The query owns typing; Escape returns to the view without interrupting the run."
  [db ^KeyStroke key]
  (when (and (:live-viewer-search db)
             key
             (not (instance? MouseAction key))
             (not= KeyType/EOF (.getKeyType key)))
    (let [kt (.getKeyType key)]
      (cond (= kt KeyType/Escape) (state/dispatch [:live-view-search-close])
            (some? (get-in db [:live-viewer-search :paste])) (state/dispatch [:live-view-search-key
                                                                              key])
            (= kt KeyType/Enter) (read-live-log! db 0)
            (= kt KeyType/PageUp) (page-live-log! db -1)
            (= kt KeyType/PageDown) (page-live-log! db 1)
            :else (state/dispatch [:live-view-search-key key])))
    true))

(defn- activate-live-region!
  "Activate one click region owned by the live band; true when it was consumed."
  [db hit]
  (case (:kind hit)
    :live-expand
    (do (state/dispatch [:live-view-expand (:view-id hit) (:node-id hit)])
        (state/dispatch [:bump-render-version])
        true)

    :live-reopen
    (do (state/dispatch [:live-view-reopen (:view-id hit)])
        (state/dispatch [:bump-render-version])
        true)

    :live-viewer-close
    (do (state/dispatch [:live-viewer-close]) (state/dispatch [:bump-render-version]) true)

    :live-minimize
    (do (state/dispatch [:live-view-minimize (:view-id hit)])
        (state/dispatch [:bump-render-version])
        true)

    :live-restore
    (do (state/dispatch [:live-view-restore (:view-id hit)])
        (state/dispatch [:bump-render-version])
        true)

    :live-log-search
    (search-live-log! db hit)

    :live-log-page
    (do (when (= (:view-id hit) (:live-viewer-id db)) (page-live-log! db (:direction hit))) true)

    :live-media
    (do (when-let [pane (live-pane db (:view-id hit))]
          (let [view (:view pane)
                id (:node-id hit)
                preview (:diff-preview hit)]
            (media/open! (if preview
                           (app-model/find-preview view preview id)
                           (app-model/find-node view id))
                         (:item-id hit))))
        true)

    :live-activate
    (do (activate-live-button! db hit) true)

    :live-select
    (do (select-live-row! db hit) true)

    ;; A click on a panel title selects that view and folds or unfolds it.
    :live-panel-toggle
    (let [id (:view-id hit)]
      (state/dispatch [:live-panel-select id])
      (state/dispatch [:live-panel-fold id (not (contains? (get-in db [:live-panel :folded]) id))])
      (state/dispatch [:bump-render-version])
      true)

    :live-panel-tab
    (do (state/dispatch [:live-panel-tab (:tab hit)]) (state/dispatch [:bump-render-version]) true)

    false))

(defn- interrupt-front-live-view!
  "Stop the newest live view this terminal paints, with `note` — the comment the
   human typed into the armed stop, when they typed one.

   A view is ALWAYS stoppable, so this never has to refuse. WHERE the view is
   parked decides who is told: one raised in this process is stopped in-process,
   one raised in the serve daemon over the gateway that owns its session — the
   same split [[human-input-answer!]] obeys, for the same reason (issue #122).

   The verdict reads `interrupted`, says a HUMAN stopped it, carries the note, and
   still carries the picture that was on screen when they did — what they saw is
   exactly what the model reads."
  [db note]
  (when-let [pane (lv/interruptible (viewer-panes db))]
    (let [view-id (lv/view-id pane)
          session-id (get-in pane [:view :session-id])]

      (try (let [action (cond-> {:action :interrupt}
                          (some? note)
                          (assoc :note note))]
             (vis/gateway-view-action! session-id view-id action))
           (catch Throwable t
             (vis/notify! (str "Could not stop the view: " (ex-message t)) :level :error))))
    true))

(defn- arm-front-live-view!
  "Arm the stop on the newest live view this terminal paints, and answer true when
   there was one. NOTHING is stopped yet: the band takes one row for the comment,
   and [[live-stop-key!]] sends the interrupt when the human presses Enter, so
   their words leave WITH the stop instead of after it."
  [db]
  (when-let [pane (lv/interruptible (viewer-panes db))]
    (state/dispatch [:live-view-arm (lv/view-id pane)])
    true))

(defn- live-stop-key!
  "Feed one keystroke to an ARMED stop and act on its verdict.

   While the stop is armed this is the only consumer of keys, exactly as an open
   form is: the human is typing a comment, and a stray stroke must not reach the
   chat editor. Enter interrupts the view WITH the note, Escape leaves it
   running, and anything else just grows the line."
  [db ^KeyStroke key]
  (when-let [pane (lv/interruptible (viewer-panes db))]
    (let [{next-pane :pane :keys [action note]} (lv/typed pane (hi/key->event key))]
      (state/dispatch [:live-view-note (lv/view-id pane) next-pane])
      (when (= :stop action) (interrupt-front-live-view! db note)))))

(defn- pending-input-forms
  [sid]
  (into [] (comp (keep hi/request<-wire) (map hi/init-form)) (vis/gateway-input-views sid)))

(defn- read-human-input!
  "Read the pending forms of `session-id`. Stream events can arrive during the read."
  [session-id]
  (let [token (Object.)]
    (state/dispatch [:human-input-read session-id token])
    (vis/worker-future "tui-human-input-read"
                       #(state/dispatch [:human-input-read-result session-id token
                                         (try (pending-input-forms session-id)
                                              (catch Exception _ nil))]))))

(defn- replay-live-views!
  "Mount every live view `session-id` is SHOWING right now, oldest first.

   A view can be opened BEFORE this tab attaches — a run watched from the daemon,
   or a stream whose replay ring already rolled past the open — and a patch for a
   pane nothing ever mounted paints nothing at all. The gateway answers with the
   materialized views, so a terminal joining mid-run gets the whole picture rather
   than the rest of it. Deduped by `:live-view-open` against the live event."
  [session-id]
  (try (doseq [wire (vis/gateway-live-views session-id)]
         (when-let [view (hi/live-view<-wire wire)]
           (state/dispatch [:live-view-open view])))
       (catch Throwable _ nil)))

(defn- human-input-owns-key?
  "Forms own editing keys, but the existing C-x navigation remains available."
  [db ^KeyStroke key]
  (and key
       (:human-input db)
       (not (and (.isCtrlDown key) (:prefix (:state (input/handle-key key (input/empty-input))))))))

(defn- human-input-key!
  "Feed one keystroke to the open human-input dialog and act on its verdict.

   While a request is open this consumes its editing keys, so nothing leaks
   into the chat editor. C-x navigation is routed first. Submitting round-trips through
   [[human-input-answer!]], which re-validates: a rejected answer keeps
   the dialog open with per-field errors, an accepted one closes it and
   releases the waiting extension."
  [db ^KeyStroke key]
  (let [open-form
        (:human-input db)

        {:keys [form action]}
        (hi/handle-event open-form (hi/key->event key))

        request-id
        (hi/request-id form)

        session-id
        (get-in db [:session :id])]

    (case action
      :submit
      (let [outcome (human-input-answer! session-id form :submit (hi/submit-values form))]
        (when-not outcome (vis/notify! "Could not submit the form." :level :error))
        (if (:is-accepted outcome)
          (state/dispatch [:human-input-close request-id])
          (state/dispatch [:human-input-form (hi/set-errors form (:errors outcome)) session-id])))

      :cancel
      (if (:is-accepted (human-input-answer! session-id form :cancel nil))
        (state/dispatch [:human-input-close request-id])
        (vis/notify! "Could not cancel the form." :level :error))

      (state/dispatch [:human-input-form form session-id]))))

(defn- slash-spec->menu-command
  "Adapt a declarative slash spec into the legacy menu-command shape
   `command_suggest.clj` consumes. Both top-level and nested slashes
   get palette entries. The engine's `slash/dispatch` does longest-prefix
   resolution regardless of palette discoverability."
  [spec]
  (let [name
        (:slash/name spec)

        parent
        (vec (:slash/parent spec))

        path
        (into parent [name])

        path-s
        (str/join " " path)]

    {:id (keyword (str/join "." path))
     :label (or (:slash/doc spec)
                (some-> (:slash/usage spec)
                        (clojure.string/replace #"^/+" ""))
                name)
     :doc (:slash/doc spec)
     :slash/spec spec
     :slash/name path-s
     :slash/path path
     :slash/text (str "/" path-s)
     :slash/usage (or (:slash/usage spec) (str "/" path-s))
     :slash/saveable? (true? (:slash/saveable? spec))}))

(defn- slash-available-in-tui?
  "True when a slash spec is safe to expose in TUI slash UX.
   `registered-slashes` is env-less and includes non-TUI specs,
   so the TUI must apply channel availability itself before rendering
   suggestions."
  [spec]
  (and (not (:slash/hidden? spec))
       (if-let [available? (:slash/availability-fn spec)]
         (try (boolean (available? {:channel/id :tui})) (catch Throwable _ false))
         true)))

(defn- local-registry-slash-commands
  "The manifest-only slash catalog available without starting CPython in this process."
  []
  (try (let [specs
             (filter slash-available-in-tui? (vis/registered-slashes))

             parent-paths
             (into #{}
                   (keep (fn [s]
                           (let [p (vec (:slash/parent s))]
                             (when (seq p) p))))
                   specs)

             leaf?
             (fn [s]
               (let [path (conj (vec (:slash/parent s)) (:slash/name s))]
                 (not (contains? parent-paths path))))]

         (mapv slash-spec->menu-command (filter leaf? specs)))
       (catch Throwable _ [])))

(defn- active-slash-session-id
  [db]
  (some-> (get-in db [:session :id]) str))

(defn- registry-slash-commands
  "Read the active session catalog. Use local commands until the gateway replies."
  [db]
  (or (get-in db [:slash-catalogs (active-slash-session-id db) :commands])
      (local-registry-slash-commands)))

(defn- gateway-slash-row->menu-command
  "Adapt one strings-keyed gateway catalog row without importing executable handlers."
  [row]
  (let [raw-name
        (some-> (get row "name")
                str
                str/trim)

        command-name
        (some-> raw-name
                (str/replace #"^/+" "")
                str/trim)

        path
        (when-not (str/blank? command-name) (str/split command-name #"\s+"))

        path-s
        (some->> path
                 (str/join " "))

        slash-text
        (when path-s (str "/" path-s))

        doc
        (some-> (get row "doc")
                str)]

    (when (seq path)
      {:id (keyword (str/join "." path))
       :label (if (str/blank? doc) path-s doc)
       :doc doc
       :slash/name path-s
       :slash/path (vec path)
       :slash/text slash-text
       :slash/usage slash-text
       :slash/saveable? (true? (get row "saveable"))})))

(defn- finish-slash-request!
  [session-id request catalog]
  (let [path [:slash-catalogs session-id]
        [before after]
        (swap-vals! state/app-db
                    (fn [db]
                      (if (identical? request (get-in db (conj path :request)))
                        (if catalog
                          (assoc-in db path catalog)
                          (update db :slash-catalogs dissoc session-id))
                        db)))]
    (when (and catalog (not (identical? before after))
               (= session-id (active-slash-session-id after)))
      (state/dispatch [:bump-render-version]))))

(defn- refresh-gateway-slash-commands!
  "Fetch an absent session catalog. Local rows keep their TUI actions."
  [session-id]
  (let [path [:slash-catalogs session-id]
        request (Object.)
        [before _] (swap-vals! state/app-db #(if (get-in % path)
                                             %
                                             (assoc-in % path {:request request})))]
    (when-not (get-in before path)
      (try (let [local-by-text (into {} (map (juxt :slash/text identity))
                                      (local-registry-slash-commands))
                 commands (into []
                                (comp (keep gateway-slash-row->menu-command)
                                      (map (fn [command]
                                             (if-let [spec (get-in local-by-text [(:slash/text command)
                                                                               :slash/spec])]
                                               (assoc command :slash/spec spec)
                                               command))))
                                (vis/gateway-session-slashes session-id :tui))]
             (finish-slash-request! session-id request
                                    {:commands commands
                                     :saveable (into #{}
                                                     (comp (filter :slash/saveable?)
                                                           (map :slash/text))
                                                     commands)}))
           (catch Throwable t
             (finish-slash-request! session-id request nil)
             (tel/log! {:level :warn :id ::gateway-slash-command-load-failed
                        :data {:error (ex-message t)}}
                       "Gateway slash-command loading failed."))))))

(defonce ^:private last-refused-keybindings (atom nil))

(defn- refresh-gateway-keybindings!
  "Fetch the C-x key bindings of the session's extensions and merge them into the
   keymap. A set of refused bindings shows one notice."
  [session-id]
  (let [refused (keymap/set-keybindings! (vis/gateway-session-keybindings session-id))]
    (state/dispatch [:bump-render-version])
    (when (and (seq refused) (not= refused (first (reset-vals! last-refused-keybindings refused))))
      (tel/log! {:level :warn :id ::keybindings-refused :data {:refused refused}}
                "Extension key bindings refused.")
      (vis/notify! (str "Key bindings "
                        (str/join ", " (map #(get-in % [:binding :key]) refused))
                        ": "
                        (:reason (first refused))
                        (when (next refused) (str " (+" (dec (count refused)) " more)"))
                        (when-let [free (not-empty (keymap/free-prefix-letters))]
                          (str ". Free keys in " (keymap/group-chord keymap/default-binding-group)
                               ": " free)))
                   :level
                   :warn))
    refused))

(defn- start-deferred-gateway-slash-load!
  "Ask the already-listening gateway for its catalog and the C-x key bindings of its
   extensions after the first usable frame. The gateway initializes Python once;
   this TUI process never constructs CPython."
  [session-id]
  (vis/worker-future
    "tui-gateway-slash-load"
    (fn []
      (when session-id (refresh-gateway-slash-commands! session-id))
      (try (when session-id (refresh-gateway-keybindings! session-id))
           (catch Throwable t
             (tel/log!
               {:level :warn :id ::gateway-keybinding-load-failed :data {:error (ex-message t)}}
               "Gateway key-binding loading failed."))))))

(defn- load-slashes-on-session-change!
  [_ _ before after]
  (when-let [id (active-slash-session-id after)]
    (when (and (not= id (active-slash-session-id before))
               (not (get-in after [:slash-catalogs id])))
      (vis/worker-future "tui-session-slash-load" #(refresh-gateway-slash-commands! id)))))

(defonce ^:private last-extensions-reload (atom nil))

(defn- refresh-slash-commands-after-reload!
  "Discard old catalogs and request the active session catalog once per reload."
  [session-id reload-id]
  (when (and reload-id (not= reload-id (first (reset-vals! last-extensions-reload reload-id))))
    (let [db (swap! state/app-db dissoc :slash-catalogs)]
      ;; A reload can add or drop providers. The next paint reads the router again.
      (vis/refresh-cached-routers!)
      (start-deferred-gateway-slash-load! (or (active-slash-session-id db) session-id)))))

(defn- command-palette-extra-commands
  "Built-in team inspection is also reachable without a pointer."
  []
  (cond-> []
    (agent-team/enabled? (get-in @state/app-db [:session :id]))
    (conj {:id :agent-team
           :group "Session"
           :label "Agent team"
           :description "Inspect tasks, budgets and subagents"})

    (get-in @state/app-db [:session :agent :parent-id])
    (conj {:id :agent-parent
           :group "Session"
           :label "Back to Parent Session"
           :description "Open the session that started this subagent"})))

(def ^:private palette-only-commands
  "The palette commands that typed slash text does not offer. User request: a session
   export has a key and a menu, and no slash command. An import is the same."
  #{:export-session :import-session})

(defn- menu-commands
  "Command universe for typed slash suggestion/exact-match handling.

   Built-in palette commands stay here because input matching shares the
   legacy command shape; registered top-level slashes stay here so typing `/`
   discovers `/workspace`, `/voice`, etc. Ctrl+K itself uses
   `command-palette-extra-commands` and remains minimal."
  [_screen]
  (let [db @state/app-db]
    (into (filterv #(not (contains? palette-only-commands (:id %)))
                   (dlg/palette-commands-for
                     {:has-turns? (boolean (seq (:messages db)))
                      :thinking-summary? (state/thinking-summary-configurable? db)}))
          (registry-slash-commands db))))

(defn- slash-command-for-input
  [screen input-state]
  (slash/exact-command (input/input->text input-state) (menu-commands screen)))

(defn- navigator-slash-for-input
  "When the typed text names — by EXACT full slash path — a slash spec that
   declares `{:slash/ui {:kind :navigator}}`, return that spec. The channel
   realizes the navigator intent directly (opens the Ctrl+G session/workspace
   picker) instead of dispatching to the engine, so `/workspace` and
   `/workspace list` both land in the SAME unified list — no useless answer
   bubble, identical live vs resume.

   EXACT path only (no longest-prefix fallback): `/workspace new` must still
   dispatch to the engine even though its parent `/workspace` is a navigator
   slash. `exact-command` can't be reused here because it keys only on the
   first token, so nested commands like `workspace list` never match it."
  [input-state]
  (when-let [{:keys [path]} (vis/slash-parse (input/input->text input-state))]
    (let [target (vec path)
          spec (some (fn [s]
                       (when (= target (vec (concat (:slash/parent s) [(:slash/name s)]))) s))
                     (vis/registered-slashes))]

      (when (= :navigator (get-in spec [:slash/ui :kind])) spec))))

(defn- prompt-arg-slash-for-input
  "When the typed text is EXACTLY a registered slash that declares
   `:slash/prompt-arg` and carries NO argument, return {:slash-text :prompt}
   so the channel can pop a text-input for the missing argument instead of
   running the slash blank. A trailing argument (`/session-title Foo`) returns
   nil — that runs normally."
  [input-state]
  (let [text (str/trim (input/input->text input-state))]
    (some (fn [s]
            (when-let [prompt (:slash/prompt-arg s)]
              (let [full (str "/" (str/join " " (concat (:slash/parent s) [(:slash/name s)])))]
                (when (= text full) {:slash-text full :prompt prompt}))))
          (vis/registered-slashes))))

(defn- slash-suggestions-for-input
  ([screen input-state] (slash-suggestions-for-input screen input-state 0))
  ([screen input-state selected-index]
   (let [text
         (input/input->text input-state)

         ;; `slash/suggestions` returns nil unless the text is a slash query
         ;; (`slash-query` => starts with a single `/`). Guard on that FIRST so
         ;; non-slash input — the overwhelmingly common case, every streaming
         ;; tick and every plain keystroke — never pays `(menu-commands screen)`,
         ;; which rebuilds `template-slash-commands` (prompt-template scan +
         ;; dedup) unconditionally. That eager arg was a per-tick hot-path cost.
         slash
         (when (slash/slash-query text)
           (slash/suggestions text
                              (menu-commands screen)
                              {:limit Integer/MAX_VALUE :selected-index selected-index}))]

     ;; When no slash command matches, the same overlay + key handling drive
     ;; the inline `@` file picker (shared with the web; see file-suggest).
     (if (seq slash) slash (file-suggest/suggestions input-state selected-index)))))

(defn- slash-suggestions-for-db
  "The overlay THIS frame shows: [[slash-suggestions-for-input]] for the live
   editor, or nothing while `:slash-command-hidden?` says the buffer was RECALLED
   rather than typed (↑ history, a queued send pulled back).

   One gate for the paint AND the key router, because they must agree: an open
   overlay owns ArrowUp/Down, so a recalled `/reload` that popped it open also
   swallowed the next ↑ and stranded the user in the ring. The first keystroke
   on top of the recalled line re-arms it (`:update-input` in state.clj)."
  [screen db]
  (when-not (:slash-command-hidden? db)
    (binding [file-picker/*session-id* (get-in db [:session :id])]
      (slash-suggestions-for-input screen (:input db) (:slash-command-index db)))))

(defn- input-state-from-text [text] (input/paste-text (input/empty-input) (or text "")))

(defn- capture-screen-cells
  "Read the current Lanterna back-buffer as per-cell strings.

   The snapshot is captured before selection highlighting is overlaid, so the
   copy payload is the visible text, not an artifact of the reverse-video pass."
  [^TerminalScreen screen cols rows]
  (vec (for [row (range rows)]
         (vec (for [col (range cols)]
                (let [tc (frame/back-character screen col row)]
                  (or (some-> tc
                              .getCharacterString)
                      " ")))))))

(defn- paint-selection!
  "Overlay reverse-video on the selected back-buffer cells."
  [^TerminalScreen screen selection cols rows selectable-ranges viewport]
  (let [screen-selection (selection/document->screen-selection selection viewport)]
    (doseq [{:keys [row col width]}
            (selection/selected-ranges screen-selection cols rows selectable-ranges)
            x (range col (+ (long col) (long width)))]

      (when-let [tc (frame/back-character screen x row)]
        (frame/set-character! screen x row (.withModifier tc SGR/REVERSE))))))

(def ^:private search-hits-cache
  "Memoizes `paint-search-hits!`'s per-row match scan.

   Building a `StringBuilder` across all columns + lowercase + `indexOf` for
   every visible row is O(rows*cols) and ran on every live tick while search
   is open during a stream. The painted glyphs are fully determined by
   `[needle eff-scroll text-region cols render-version active-band]` (every
   db-mutating event bumps `:render-version`), so when that key is unchanged
   we reuse the computed match spans and only re-apply the SGR modifiers - the
   back buffer is rebuilt by the bubble paint each frame, so re-application is
   always required, but the expensive scan is not."
  (atom {:key nil :spans nil}))

(defn- paint-search-hits!
  "Overlay reverse-video on every visible back-buffer cell that belongs to a
   substring match for the active in-session search.

   Scans the WHOLE visible text region [text-top, text-top+inner-h) directly
   off the back buffer - whatever is painted gets highlighted - so matches
   show regardless of virtualization or a live/streaming render, and even on
   content not (yet) in `:search :hits` (which only drives scroll + the
   current-match accent). Bubble label rows (the role title \"Vis\"/\"You\" +
   timestamp) are EXCLUDED: search highlights CONTENT only, never chrome.

   Sentinels are NOT in the back buffer (the painter already translated them
   into ANSI style modifiers on each cell), so the row's characters are the
   visible glyphs only. Applies `SGR/REVERSE` on every matched column, or a
   solid accent block on the message the current match is parked on.

   The per-row scan is memoized in `search-hits-cache`: the painted glyphs are
   fully determined by `[needle eff-scroll top-y bot-y cols render-version
   active-band]` (every db-mutating event bumps `:render-version`), so when the
   key is unchanged we reuse the computed spans and skip the O(rows*cols)
   StringBuilder rebuild. The modifiers are still re-applied every frame because
   the bubble paint rebuilds the back buffer."
  [^TerminalScreen screen layout text-top inner-h cols db]
  (when-let [{:keys [active? query hits index case?]} (:search db)]
    (when (and active? (not (str/blank? (str query))))
      (let [needle (cond-> (str query)
                     (not case?)
                     str/lower-case)
            n-len (count needle)
            top-y (long text-top)
            bot-y (+ top-y (long inner-h))
            visible (:visible layout)
            label-rows (into #{}
                             (map (fn [{:keys [top]}]
                                    (+ top-y (long top))))
                             visible)
            active-msg (when (seq hits) (nth hits (mod (long (or index 0)) (count hits))))
            active-band (when active-msg
                          (some (fn [{:keys [idx top height]}]
                                  (when (= idx active-msg)
                                    [(+ top-y (long top)) (+ top-y (long top) (long height))]))
                                visible))
            cache-key [needle case? (:eff-scroll layout) top-y bot-y cols (:render-version db)
                       active-band]
            spans (if (= cache-key (:key @search-hits-cache))
                    (:spans @search-hits-cache)
                    (let [computed
                          (persistent!
                            (reduce
                              (fn [acc row]
                                (if (contains? label-rows row)
                                  acc
                                  (let [sb (StringBuilder.)
                                        _ (dotimes [c cols]
                                            (let [tc (frame/back-character screen c row)
                                                  s (or (some-> tc
                                                                .getCharacterString)
                                                        " ")]

                                              (.append sb ^String s)))
                                        lower (cond-> (.toString sb)
                                                (not case?)
                                                str/lower-case)
                                        current?
                                        (boolean (and active-band
                                                      (<= (long (first active-band)) (long row))
                                                      (< (long row) (long (second active-band)))))]

                                    (loop [from 0
                                           acc acc]

                                      (let [pos (.indexOf ^String lower ^String needle (int from))]
                                        (if (>= pos 0)
                                          (recur (+ pos n-len)
                                                 (conj! acc
                                                        {:row row :start pos :current? current?}))
                                          acc))))))
                              (transient [])
                              (range (max top-y 0) bot-y)))]
                      (reset! search-hits-cache {:key cache-key :spans computed})
                      computed))]

        (doseq [{:keys [row start current?]} spans
                x (range start (+ (long start) n-len))]

          (when-let [tc (frame/back-character screen x row)]
            (frame/set-character! screen
                                  x
                                  row
                                  (if current?
                                    (-> tc
                                        (.withBackgroundColor t/header-active-tab-accent)
                                        (.withForegroundColor t/dialog-bg))
                                    (.withModifier tc SGR/REVERSE)))))))))

(def ^:private bubble-content-h-pad
  "Horizontal text inset inside `render/draw-chat-bubble!` user content rows."
  2)

(def ^:private assistant-code-text-inset-markers
  #{m/MARKER_CODE m/MARKER_CODE_OK m/MARKER_CODE_ERR m/MARKER_RESULT m/MARKER_ERR_RESULT
    m/MARKER_MD_CODE m/MARKER_TH_MD_CODE})

(def ^:private selection-output-indent "  ")

(def ^:private selection-output-indent-markers
  "Structural markers whose rendered body carries a baked `tool-output-indent`
   left margin (see `render/->result`, which prefixes `MARKER_RESULT` op-card
   body rows with `tool-output-indent`). The mouse-selection copy path strips
   that inset from the copied text and shifts the selectable column so a drag
   over a result row highlights and copies the same cells the user sees.

   NOTE: kept in sync with the render-side `output-indentable-markers`. The old
   `MARKER_STDOUT/STDERR` markers were retired when tool output moved to the
   unified `MARKER_RESULT` model; emptying this set silently broke result-row
   copy alignment."
  #{m/MARKER_RESULT m/MARKER_ERR_RESULT})

(defn- assistant-code-text-row?
  [line]
  (let [line (or line "")]
    (some #(str/starts-with? line %) assistant-code-text-inset-markers)))

(defn- output-indented-row?
  [line]
  (let [line (or line "")]
    (some #(str/starts-with? line (str % selection-output-indent))
          selection-output-indent-markers)))

(defn- padded-bubble?
  "True when the rows of `message` start after the bubble content padding."
  [message]
  (boolean (or (= :user (:role message)) (error-card-row-geometry? message))))

(defn- line-text-col
  "Screen column where the text of one transcript row starts."
  [bubble-left padded? code-row? indented?]
  (cond padded? (+ (long bubble-left) (long bubble-content-h-pad))
        code-row?
        (+ (long bubble-left) 1 (if indented? (long (p/display-width selection-output-indent)) 0))
        :else bubble-left))

(defn- bubble-line-text-col
  [message bubble-left line]
  (line-text-col bubble-left
                 (padded-bubble? message)
                 (assistant-code-text-row? line)
                 (output-indented-row? line)))

(def ^:private transcript-copy-skip-markers
  "Line markers that paint TUI chrome rather than message content.

   Mouse-selection copy operates on rendered screen cells, so clipping these
   rows before extraction keeps copied transcript text free of role banners,
   answer dividers, padding bands, iteration labels, and provider/model footers."
  #{m/MARKER_ITERATION_HDR m/MARKER_SEP m/MARKER_ANSWER_SEP m/MARKER_ANSWER_HDR m/MARKER_ANSWER_PAD
    m/MARKER_CODE_PAD m/MARKER_CODE_OK_PAD m/MARKER_CODE_ERR_PAD m/MARKER_ITERATION_PAD
    m/MARKER_USER_INPUT_HDR})

(defn- copyable-transcript-line?
  [line]
  (let [line (or line "")]
    (not-any? #(str/starts-with? line %) transcript-copy-skip-markers)))

(defn- projected-content-lines
  "Lines for clipboard / selection layout from the message text projection."
  [message content-w]
  (or (:prewrapped-lines message) (render/wrap-text (or (:text message) "") content-w)))

(defn- selectable-line-visible-text*
  [line]
  (let [visible (selection/clean-copied-text line)]
    (if (and (output-indented-row? line) (str/starts-with? visible selection-output-indent))
      (subs visible (count selection-output-indent))
      visible)))

(defn- viewport-indexes
  "Indexes of a bubble's rows that fall in `[top-limit, bottom-limit)`.
   `content-top` is the screen row of index 0 and `n` is the row count."
  [content-top top-limit bottom-limit n]
  (range (max 0 (- (long top-limit) (long content-top)))
         (min (long n) (max 0 (- (long bottom-limit) (long content-top))))))

(defn- line-first-token-width
  "Display width of the first whitespace-delimited token of `s`."
  [s]
  (let [s
        (or s "")

        i
        (str/index-of s " ")]

    (p/display-width (if i (subs s 0 i) s))))

;; Facts of one transcript row that selection needs on every frame. A bubble keeps its
;; row strings across frames, so each row is cleaned and measured once, not per frame.
(deftype ^:private SelectableLine [text copyable? code-row? indented? ^long text-w
                                   ^long first-token-w])

(defn- selectable-line-facts*
  ^SelectableLine [line]
  (let [text (selectable-line-visible-text* line)]
    (SelectableLine. text
                     (boolean (copyable-transcript-line? line))
                     (boolean (assistant-code-text-row? line))
                     (boolean (output-indented-row? line))
                     (p/display-width text)
                     (line-first-token-width text))))

;; Identity memo for `selectable-line-facts*`. Each frame cleans every row in the
;; viewport with several regular expressions. A bubble keeps its row strings, so a
;; scroll tick cleans only the rows that are new. Cleared on overflow.
;; A `def`, not a `defonce`: a reload redefines `SelectableLine`, so old entries must go.
(def ^:private ^IdentityHashMap selectable-line-memo (IdentityHashMap. 1024))

(defn- selectable-line-facts
  "Memoized `selectable-line-facts*` for a string row, keyed by row identity."
  ^SelectableLine [line]
  (if (string? line)
    (or (locking selectable-line-memo (.get ^IdentityHashMap selectable-line-memo line))
        (let [facts (selectable-line-facts* line)]
          (locking selectable-line-memo
            (when (> (.size ^IdentityHashMap selectable-line-memo) 16384)
              (.clear ^IdentityHashMap selectable-line-memo))
            (.put ^IdentityHashMap selectable-line-memo line facts))
          facts))
    (selectable-line-facts* line)))

(defn- selectable-line-continuation?
  "True when `cur` is a soft-wrap continuation of the preceding `prev` selectable
   range: vertically adjacent, same left column, and `cur`'s first token could
   not have fit at the end of `prev` under greedy word-wrap. Reconstructs the
   wrap grouping the projection discarded so a wrapped line shares one `:line-id`.
   Each range carries its row facts as `:facts`."
  [prev cur]
  (boolean (and prev
                (= (long (:row cur)) (inc (long (:row prev))))
                (= (:col prev) (:col cur))
                (> (+ (.-text-w ^SelectableLine (:facts prev))
                      1
                      (.-first-token-w ^SelectableLine (:facts cur)))
                   (long (:wrap-w prev))))))

(defn- assign-selectable-line-ids
  "Tag each raw selectable range (carrying `:facts` + `:wrap-w`) with a `:line-id`
   shared across the soft-wrap fragments of one logical line, then drop the
   reconstruction-only keys so downstream range consumers are unaffected."
  [ranges]
  (loop [ranges
         (seq ranges)

         out
         (transient [])

         prev
         nil

         id
         -1]

    (if-let [cur (first ranges)]
      (let [id (if (selectable-line-continuation? prev cur) id (inc id))]
        (recur (next ranges)
               (conj! out {:row (:row cur) :col (:col cur) :width (:width cur) :line-id id})
               cur
               id))
      (persistent! out))))

(defn- bubble-selectable-ranges*
  [layout text-top inner-h cols]
  (let [bubble-left
        (long render/MESSAGE_MARGIN_LEFT)

        bubble-w
        (long (max 0 (- (long cols) render/MESSAGE_SIDE_PAD)))

        content-w
        (long (max 0 (- bubble-w (* 2 (long bubble-content-h-pad)))))

        indent-cols
        (p/display-width selection-output-indent)

        top-limit
        (long text-top)

        bottom-limit
        (+ top-limit (long (max 0 (long inner-h))))]

    (if (or (not (pos? content-w)) (<= bottom-limit top-limit))
      []
      (assign-selectable-line-ids
        (for [{:keys [top projected]}
              (:visible layout)

              :let [message
                    (or projected {})

                    content-top
                    (bubble-content-top message top-limit top)

                    padded?
                    (padded-bubble? message)

                    lines
                    (projected-content-lines message content-w)

                    lines
                    (if (vector? lines) lines (vec lines))]
              ;; Walk only the rows in the viewport, not the whole bubble.
              idx
              (viewport-indexes content-top top-limit bottom-limit (count lines))

              :let [^SelectableLine facts
                    (selectable-line-facts (nth lines idx))

                    row
                    (+ content-top (long idx))]
              :when (and (<= top-limit row) (< row bottom-limit) (.-copyable? facts))]

          {:row row
           :col (line-text-col bubble-left padded? (.-code-row? facts) (.-indented? facts))
           :width content-w
           :facts facts
           :wrap-w (if (.-indented? facts) (max 1 (- content-w indent-cols)) content-w)})))))

;; One-slot memo of the last frame's ranges. A steady frame shows the same projected
;; messages at the same rows, so it reuses the ranges instead of walking the rows again.
(defonce ^:private ^AtomicReference last-selectable-ranges (AtomicReference. nil))

(defn- same-visible-bubbles?
  "True when two `(:visible layout)` vectors place identical projections at equal rows."
  [a b]
  (let [n (count a)]
    (and (= n (count b))
         (loop [i 0]
           (or (= i n)
               (let [x (nth a i)
                     y (nth b i)]

                 (and (= (:top x) (:top y))
                      (identical? (:projected x) (:projected y))
                      (recur (inc i)))))))))

(defn- bubble-selectable-ranges
  "Return absolute screen-cell ranges for visible transcript message content.

   Selection deliberately excludes the header, input box, footer, scrollbar
   gutter, message-area margins, role/timestamp row, final inter-bubble gap,
   assistant provider/model footer, and structural separator/padding rows.
   Dragging across those cells may continue a gesture, but highlight/copy is
   clipped back to user/model-authored text rows.

   Each range also carries a `:line-id` shared by the soft-wrap fragments of one
   logical source line, so a double-click can expand to the whole wrapped line."
  [layout text-top inner-h cols]
  (let [visible
        (:visible layout)

        ^objects prev
        (.get ^AtomicReference last-selectable-ranges)]

    (if (and prev
             (= text-top (aget prev 0))
             (= inner-h (aget prev 1))
             (= cols (aget prev 2))
             (same-visible-bubbles? visible (aget prev 3)))
      (aget prev 4)
      (let [ranges (bubble-selectable-ranges* layout text-top inner-h cols)]
        (.set ^AtomicReference last-selectable-ranges
              (object-array [text-top inner-h cols visible ranges]))
        ranges))))

(defn- transcript-document-copy-lines
  "Return selectable transcript rows in document coordinates.

   Mouse drag anchors live in virtual transcript coordinates so selection can
   survive auto-scroll. The old copy path projected that selection back onto the
   current screen cells, losing rows that had scrolled off-screen before
   release. This builds the selected document rows from messages/layout instead."
  [messages layout cols settings copy-opts selection]
  (let [bubble-left
        (long render/MESSAGE_MARGIN_LEFT)

        bubble-w
        (long (max 0 (- (long cols) render/MESSAGE_SIDE_PAD)))

        content-w
        (long (max 0 (- bubble-w (* 2 (long bubble-content-h-pad)))))

        offsets
        (vec (:offsets layout))

        heights
        (vec (:heights layout))

        visible-entry-by-idx
        (into {}
              (keep (fn [{:keys [idx] :as entry}]
                      (when (some? idx) [idx entry]))
                    (:visible layout)))

        {:keys [start end]}
        (selection/normalize selection)

        start-row
        (long (:row start))

        end-row
        (long (:row end))]

    (if (or (not (pos? content-w)) (empty? offsets))
      []
      (vec
        (for [[idx message]
              (map-indexed vector messages)

              :let [top
                    (long (or (get offsets idx) 0))

                    bottom
                    (long (or (get offsets (inc (long idx)))
                              (+ top (long (or (get heights idx) 0)))))]
              :when (and (<= top end-row) (>= (dec bottom) start-row))
              :let [visible-entry
                    (get visible-entry-by-idx idx)

                    visible-projected
                    (:projected visible-entry)

                    projected
                    (cond
                      ;; Copy from the projected visible rows; a live bubble is shorter than its
                      ;; full transcript and must retain the layout that sized it.
                      (and visible-projected (nil? (:lines-window visible-projected)))
                      visible-projected
                      ;; A WINDOWED paint holds only a mid-scroll slice of a taller
                      ;; plain-markdown bubble; the document allocates the FULL height,
                      ;; so re-project the whole body to map every selected row.
                      visible-projected
                      (virtual/project-message message bubble-w settings copy-opts)
                      (:prewrapped-lines message) message
                      :else (virtual/project-message message bubble-w settings copy-opts))

                    message
                    (or projected message {})

                    top-pad
                    (if (= :user (:role message)) 1 0)

                    content-top
                    (+ top 1 top-pad)]
              [line-idx line]
              (map-indexed vector (projected-content-lines message content-w))

              :let [row
                    (+ content-top (long line-idx))]
              :when (and (<= start-row row) (<= row end-row) (copyable-transcript-line? line))]

          (let [visible
                (selection/clean-copied-text line)

                visible
                (if (and (output-indented-row? line)
                         (str/starts-with? visible selection-output-indent))
                  (subs visible (count selection-output-indent))
                  visible)]

            {:row row
             :col (bubble-line-text-col message bubble-left line)
             :width content-w
             :text visible}))))))

(defn- selected-transcript-text
  "Extract selected transcript text from virtual document rows, not only
   current screen cells. Used when mouse selection auto-scroll moves earlier
   selected rows off-screen before release."
  [messages layout cols settings copy-opts selection]
  (let [doc-lines
        (transcript-document-copy-lines messages layout cols settings copy-opts selection)

        total-h
        (long (or (:total-h layout) (peek (vec (:offsets layout))) 0))

        by-row
        (into {} (map (juxt :row identity) doc-lines))

        ranges
        (selection/selected-ranges selection
                                   cols
                                   total-h
                                   (mapv #(select-keys % [:row :col :width]) doc-lines))]

    (selection/clean-copied-text (str/join "\n"
                                           (map (fn [{:keys [row col width]}]
                                                  (let [{line-col :col text :text}
                                                        (get by-row row)

                                                        text
                                                        (or text "")

                                                        from
                                                        (max 0
                                                             (- (long col) (long (or line-col 0))))

                                                        to
                                                        (min (count text) (+ from (long width)))]

                                                    (if (< from to) (subs text from to) "")))
                                                ranges)))))

(defn- release-selection-focus
  "Return document-space focus for a mouse-selection release.

   Drag-copy must use the release event's current viewport so a selection that
   auto-scrolled past the original screen includes the newly exposed rows.
   Double-click line selection is pre-expanded at click-down, so keep that
   stored focus."
  [anchor stored-focus line-selection? screen-point viewport]
  (if line-selection?
    (or stored-focus anchor)
    (selection/screen->document-point screen-point viewport)))

(defn- copyable-bubble-text
  "Whole-bubble copy hands the user complete text, not the collapsed viewport.

   For trace bubbles, expand disclosure blocks for clipboard export so a copied
   bubble does not paste `N chars hidden` placeholders back into the prompt.
   Plain answer/user bubbles retain the projection's source text: visual wrapping
   and justification must not enter the clipboard, including during streaming."
  [message bubble-w settings {:keys [session-id detail-expansions]}]
  (if (and (= :assistant (:role message)) (:traces message))
    (let [opts {:session-id session-id
                :session-turn-id (or (:turn-id message) (:session-turn-id message) (:id message))
                :detail-expansions (assoc (or detail-expansions {})
                                     :vis.channel-tui/expand-all-details? true)
                ;; The rail of finished runs is part of the bubble, so a copied
                ;; bubble carries the runs it watched.
                :runs (:runs message)}]
      (:text (render/format-answer-with-thinking-data (:text message)
                                                      (:traces message)
                                                      bubble-w
                                                      settings
                                                      (:confidence message)
                                                      (= :cancelled (:status message))
                                                      opts)))
    (or (:copy-source-text message) (presentation/council-content (:council message)) (:text message) "")))

(defn- bubble-copy-regions
  "Return absolute screen-cell rectangles for single-click whole-bubble copy.

   Drag selection remains clipped to `bubble-selectable-ranges`; these wider
   regions only answer the release-time question: which message did this
   simple click land on? They cover the visible bubble rectangle except for
   the final inter-bubble gap row, so clicking the role row or bubble padding
   still copies the message while clicking between bubbles does nothing.

   Each region's `:text` is a DELAY, not a string. Whole-bubble clipboard
   text for a trace bubble runs a full `format-answer-with-thinking-data`
   pass with every disclosure expanded — a cache key the draw path never
   warms, so computing it eagerly here made EVERY full frame re-pay that
   formatting for every visible trace bubble (the ::slow-frame paint storm
   of issue #24). The frame now only pays for geometry; the click handler
   forces the payload via `copy-bubble-hit!`."
  [layout messages text-top inner-h cols settings copy-opts]
  (let [bubble-left
        (long render/MESSAGE_MARGIN_LEFT)

        bubble-w
        (long (max 0 (- (long cols) render/MESSAGE_SIDE_PAD)))

        top-limit
        (long text-top)

        bottom-limit
        (+ top-limit (long (max 0 (long inner-h))))]

    (if (or (not (pos? bubble-w)) (<= bottom-limit top-limit))
      []
      (vec
        (for [{:keys [idx top height projected]}
              (:visible layout)

              :let [;; Use the projected message for live text, but prefer the raw
                    ;; persisted message when expanding trace details.
                    raw-message
                    (nth messages idx nil)

                    ;; Prefer the raw persisted message for trace bubbles so
                    ;; clipboard can expand hidden blocks. Keep projected text
                    ;; for live streaming/plain bubbles; it may carry fresher
                    ;; visible content than the raw placeholder.
                    message
                    (if (:traces raw-message) raw-message (or projected raw-message))

                    ;; Cheap content check — the old eager
                    ;; `(str/blank? text)` guard forced the full clipboard
                    ;; formatting per bubble per frame just to decide the
                    ;; region exists.
                    has-copyable-content?
                    (boolean (or (:traces message)
                                 (seq (:content message))
                                 (not (str/blank? (:text message)))))

                    text
                    (delay (copyable-bubble-text message bubble-w settings copy-opts))

                    sep-pad
                    0

                    bubble-top
                    (+ top-limit (long top) sep-pad)

                    copy-height
                    (max 1 (- (long height) sep-pad 1))

                    copy-bottom
                    (min bottom-limit (+ bubble-top copy-height))

                    row
                    (max top-limit bubble-top)

                    clipped-height
                    (- copy-bottom row)]
              :when (and (pos? clipped-height) has-copyable-content?)]

          {:row row :col bubble-left :width bubble-w :height clipped-height :text text})))))

(defn- disclosure-copy-regions
  "Copy targets for expanded bodies and the single compact source header.
   Header targets occupy only the inset COPY label; the rest toggles code.
   These win over whole-bubble copy without affecting drag selection."
  [layout text-top inner-h cols]
  (let [bubble-left
        (long render/MESSAGE_MARGIN_LEFT)

        bubble-w
        (long (max 0 (- (long cols) render/MESSAGE_SIDE_PAD)))

        top-limit
        (long text-top)

        bottom-limit
        (+ top-limit (long (max 0 (long inner-h))))]

    (if (or (not (pos? bubble-w)) (<= bottom-limit top-limit))
      []
      (vec
        (for [{:keys [top projected]}
              (:visible layout)

              :let [line-meta
                    (:line-meta projected)

                    content-top
                    (bubble-content-top projected top-limit top)]
              :when (sequential? line-meta)
              :let [line-meta
                    (vec line-meta)]
              ;; Walk only the rows in the viewport, not the whole bubble.
              i
              (viewport-indexes content-top top-limit bottom-limit (count line-meta))

              :let [m
                    (nth line-meta i nil)

                    abs-row
                    (+ content-top (long i))

                    copy-width
                    (long (or (:copy-width m) 0))

                    header?
                    (and (:copy-text m) (pos? copy-width))

                    text
                    (if header? (:copy-text m) (:text m))]
              :when (and (map? m)
                         (or header? (= :copy-block-body (:kind m)))
                         (or header? (not (str/blank? (str text))))
                         (>= abs-row top-limit)
                         (< abs-row bottom-limit))]

          {:row abs-row
           :col
           (if header? (+ bubble-left (- bubble-w (long (:right-inset m)) copy-width)) bubble-left)
           :width (if header? copy-width bubble-w)
           :height 1
           :text text
           ;; What an Activity header offers to copy is the whole retained
           ;; record, which the gateway holds and this window does not.
           :session-id (:session-id m)
           :history (:copy-history m)
           :node-id (:node-id m)})))))

(defn- visible-slice
  "`img` cut to the rows `crop-top` to `crop-top` + `visible` of its full box, at the same
   scale. Kitty cuts with its source rectangle; another protocol gets the slice as a
   source `:view` in pixels, the same way the image viewer shows a zoomed part. A picture
   that already shows a `:view`, such as a cropped thumbnail, is cut inside it. Returns
   nil when the size of the picture is unknown."
  [img crop-top visible kitty?]
  (let [full-rows
        (long (:rows img))

        crop-top
        (long crop-top)

        visible
        (long visible)]

    (if kitty?
      (assoc img
        :crop-top crop-top
        :crop-bottom (max 0 (- full-rows crop-top visible)))
      (when-let [{:keys [x y w h]} (or (:view img)
                                       (when (and (:width img) (:height img))
                                         {:x 0 :y 0 :w (:width img) :h (:height img)}))]
        (let [height (long h)
              dy (min (dec height) (Math/round (/ (* (double height) crop-top) full-rows)))
              dh (max 1 (min (- height dy) (Math/round (/ (* (double height) visible) full-rows))))]

          (assoc img
            :id (str (or (:id img) (:path img)) "#rows " crop-top "+" visible)
            :rows visible
            :height dh
            :view {:x (long x) :y (+ (long y) dy) :w (long w) :h dh}))))))

(defn- fitting-image-placements
  "Keep every inline-image placement that INTERSECTS the transcript viewport
   `[messages-top, messages-bottom)`, so a partially-scrolled picture stays
   VISIBLE instead of vanishing the instant its box isn't fully on screen.

   The graphics layer can't be cell-clipped to the scroll region, so a picture
   that crosses an edge of the band shows only its visible rows, at the same size
   (see [[visible-slice]]). A picture never shrinks while it scrolls: a thumbnail
   in a table keeps its cell. A picture without a known pixel size is dropped
   until it is whole on screen. `placements` are the exact painted positions
   recorded via `render/*image-placements*`."
  [placements messages-top messages-bottom]
  (let [top
        (long messages-top)

        bottom
        (long messages-bottom)

        kitty?
        (= :kitty (timg/images-protocol))]

    (->> placements
         ;; Only rows actually painted inside the band.
         (filter (fn [{:keys [row]}]
                   (let [r (long row)]
                     (and (>= r top) (< r bottom)))))
         ;; Collapse the per-row placements of ONE image (same `:img` instance,
         ;; one per reserved cell row) back into a single placement.
         (group-by (fn [{:keys [img]}]
                     (System/identityHashCode img)))
         vals
         (keep
           (fn [rows-of-img]
             (let [sorted
                   (sort-by (comp long :img-idx) rows-of-img)

                   topmost
                   (first sorted)

                   img
                   (:img topmost)

                   crop-top
                   (long (or (:img-idx topmost) 0))

                   visible
                   (count sorted)]

               (if (and (zero? crop-top) (= visible (long (:rows img))))
                 topmost
                 (when-let [slice (visible-slice img crop-top visible kitty?)]
                   (assoc topmost :img slice))))))
         vec)))

(defonce ^:private image-paint-state
  ;; Signature of the images currently drawn on the terminal's graphics layer.
  ;; Guards the post-refresh emit so a multi-KB Kitty/iTerm2 sequence rides
  ;; the wire ONLY when the visible image set (path / position / box) changes,
  ;; not on every spinner heartbeat.
  (atom nil))

(defonce ^:private last-image-regions
  ;; The placements currently on the graphics layer. A prompt-attached band (such
  ;; as C-x) has to re-place the images it does NOT cover, and it never runs a
  ;; frame of its own, so the last painted set is remembered here instead of recomputed.
  (atom []))

(defonce ^:private active-html-terminal (atom nil))

(defonce ^:private kitty-image-state
  ;; Cache each rendered region and box independently, even for the same file.
  ;; Each upload owns one placement with the same numeric ID. Track insertion
  ;; order for eviction and the IDs currently on screen.
  (atom {:transmits {} :order [] :placed #{} :next-id 1}))

(defn- image-ready!
  "Ask for a full frame from the picture worker: a picture that was not ready is ready.
   A live tick, a header tick and a header hover frame paint no pictures."
  []
  (state/dispatch [:bump-render-version :full-frame]))

(def ^:private ^:dynamic *wait-for-pictures*
  "True while a modal paints: no frame follows it, so its pictures are prepared in
   the paint that shows them."
  false)

(def ^:private kitty-max-transmits
  "Cap on distinct images kept uploaded in the terminal before the oldest
   off-screen one is freed — bounds terminal-side image memory over a long session."
  32)

(defn- emit-iterm2-images!
  "Append the iTerm2 inline-image sequences for `regions` to `sb`. iTerm2 images are
   cell-bound (repainting the cells erases them), so there is no transmit/placement
   split — each region re-emits its full sequence at its cursor, as before."
  [^StringBuilder sb regions]
  (doseq [{:keys [row col img]} regions]
    (when-let [seqstr (timg/render-sequence (:path img)
                                            (:mime img)
                                            {:cols (:cols img)
                                             :rows (:rows img)
                                             :crop-top (:crop-top img)
                                             :crop-bottom (:crop-bottom img)
                                             :width (:width img)
                                             :height (:height img)
                                             :view (:view img)})]
      (.append sb (format "\u001b[%d;%dH" (inc (long row)) (inc (long col))))
      (.append sb seqstr))))

(defn- emit-kitty-images!
  "Append Kitty graphics for `regions` to `sb`, uploading each region/box once
   and re-placing it on later frames. Regions have independent cached image and
   placement IDs even when they reference the same file. Placements leaving the
   viewport are deleted without freeing data; evict the oldest off-screen
   uploads above the cache cap. Mutates `kitty-image-state`.

   The picture worker decodes and scales a new picture. Its box stays empty and
   `:pending?` stays set until the worker asks for the frame that uploads it.
   Under [[*wait-for-pictures*]] the picture is prepared here."
  [^StringBuilder sb regions]
  (let [st
        @kitty-image-state

        pending?
        (volatile! false)]

    (loop [rs
           regions

           transmits
           (:transmits st)

           order
           (:order st)

           placed
           #{}

           next-id
           (long (:next-id st))]

      (if-let [{:keys [row col img]} (first rs)]
        (let [tkey [(:id img) (:path img) (:cols img) (:rows img)]
              [transmits order next-id entry]
              (if-let [e (get transmits tkey)]
                [transmits order next-id e]
                (let [box {:cols (:cols img)
                           :rows (:rows img)
                           :width (:width img)
                           :height (:height img)
                           :view (:view img)}
                      png (if *wait-for-pictures*
                            (timg/kitty-png (:path img) (:mime img) box)
                            (timg/kitty-png-ready (:path img) (:mime img) box image-ready!))]

                  (if (map? png)
                    (let [id next-id
                          e {:id id :img-w (:w png) :img-h (:h png)}]

                      (.append sb ^String (timg/kitty-transmit (:data png) id))
                      [(assoc transmits tkey e) (conj order tkey) (inc (long next-id)) e])
                    (do (when (= :pending png) (vreset! pending? true))
                        [transmits order next-id nil]))))]

          (if entry
            (do (.append sb (format "\u001b[%d;%dH" (inc (long row)) (inc (long col))))
                (.append sb
                         ^String
                         (timg/kitty-place {:id (:id entry)
                                            :placement-id (:id entry)
                                            :cols (:cols img)
                                            :rows (:rows img)
                                            :crop-top (:crop-top img)
                                            :crop-bottom (:crop-bottom img)
                                            :img-w (:img-w entry)
                                            :img-h (:img-h entry)}))
                (recur (rest rs) transmits order (conj placed (long (:id entry))) (long next-id)))
            (recur (rest rs) transmits order placed (long next-id))))
        ;; All regions emitted. Delete placements that left the viewport (keep data),
        ;; then evict the oldest off-screen transmits if we're over the cap.
        (do (doseq [id (:placed st)]
              (when-not (placed id) (.append sb ^String (timg/kitty-delete-placement id id))))
            (let [[transmits order]
                  (loop [transmits transmits
                         order order]

                    (let [victim (when (> (count order) (long kitty-max-transmits))
                                   (first (remove #(placed (:id (get transmits %))) order)))]
                      (if victim
                        (do (.append sb
                                     ^String (timg/kitty-free-image (:id (get transmits victim))))
                            (recur (dissoc transmits victim) (vec (remove #(= % victim) order))))
                        [transmits order])))]
              (reset! kitty-image-state {:transmits transmits
                                         :order order
                                         :placed placed
                                         :next-id next-id
                                         :pending? @pending?})))))))

(defn- region->html-media
  [{:keys [row col img]}]
  (try (let [path
             (str (:path img))

             builder
             (if (timg/video-source? path (:mime img))
               (HtmlMedia/video (.toPath (java.io.File. path)))
               (when-let [data (timg/html-png-data
                                 path
                                 {:cols (:cols img) :rows (:rows img) :view (:view img)})]
                 (HtmlMedia/builder HtmlMedia$Kind/IMAGE "image/png" ^bytes data)))]

         (when builder
           (-> builder
               (.id (str (or (:id img) path)))
               (.position (TerminalPosition. (int col) (int row)))
               (.size (TerminalSize. (int (:cols img)) (int (:rows img))))
               (.description (.getName (java.io.File. path)))
               (.build))))
       (catch Throwable t
         (tel/log! {:level :debug :id ::html-media-skipped :data {:error (ex-message t)}}
                   "HTML terminal media could not be embedded.")
         nil)))

(defn- sync-html-media!
  [regions]
  (when-let [^HtmlTerminal terminal @active-html-terminal]
    (.replaceMedia terminal (vec (keep region->html-media regions)))))

(defn- paint-terminal-images!
  "Draw visible image regions through the active terminal backend."
  [regions]
  (reset! last-image-regions (vec regions))
  (let [proto
        (timg/images-protocol)

        signature
        (mapv (fn [{:keys [row col img]}]
                [row col (:id img) (:path img) (:cols img) (:rows img) (:crop-top img)
                 (:crop-bottom img)])
              regions)]

    (when (and proto (not= signature @image-paint-state))
      (if (= proto :html)
        (sync-html-media! regions)
        (let [^java.io.OutputStream out
              @vis/tty-out

              sb
              (StringBuilder.)]

          (.append sb "7") ;; DECSC save cursor
          (if (= proto :kitty) (emit-kitty-images! sb regions) (emit-iterm2-images! sb regions))
          (.append sb "8") ;; DECRC restore cursor
          (try (when out (.write out (.getBytes (.toString sb) "UTF-8")) (.flush out))
               (catch Throwable _ nil))))
      ;; A frame with a picture in work must not match the next frame, or the upload
      ;; of the ready picture is skipped.
      (reset! image-paint-state (if (and (= proto :kitty) (:pending? @kitty-image-state))
                                  (conj signature ::image-pending)
                                  signature)))))

(defn- drop-terminal-images!
  "Remove every image from the active terminal media layer."
  []
  (if (= (timg/images-protocol) :html)
    (when-let [^HtmlTerminal terminal @active-html-terminal]
      (.replaceMedia terminal []))
    (when (and (= (timg/images-protocol) :kitty) (seq @image-paint-state))
      (let [^java.io.OutputStream out @vis/tty-out]
        (try (when out
               (.write out (.getBytes (str (char 27) "_Ga=d,d=A,q=2" (char 27) "\\") "UTF-8"))
               (.flush out))
             (catch Throwable _ nil)))))
  (reset! image-paint-state nil)
  (reset! kitty-image-state {:transmits {} :order [] :placed #{} :next-id 1})
  (reset! last-image-regions []))

(defn- images-above-band
  "The placements a session BAND may KEEP on the graphics layer: every image that
   starts above `band-top`, cut to its rows above the band.

   A band is not a modal. It is a strip glued to the prompt, with the transcript
   still readable above it —
   dropping every inline image the way a full-screen dialog does made every
   picture in the session vanish the moment C-x was pressed and only come back
   after the band closed. Kitty graphics ride above the text cells, so an image
   whose box reaches into the band's rows would paint over the band itself. Such
   an image shows only its rows above the band ([[visible-slice]]), the same cut
   as a picture scrolled past an edge. A picture of unknown size, or one that
   starts in the band, leaves the layer."
  [regions ^long band-top]
  (let [kitty? (= :kitty (timg/images-protocol))]
    (into []
          (keep (fn [{:keys [row img] :as region}]
                  (let [rows (long (or (:rows img) 1))
                        ;; A Kitty slice keeps its full box and names its cut rows.
                        crop-top (if kitty? (long (or (:crop-top img) 0)) 0)
                        shown (if kitty? (- rows crop-top (long (or (:crop-bottom img) 0))) rows)
                        room (- band-top (long row))]

                    (cond (<= shown room) region
                          (pos? room) (some->> (visible-slice img crop-top room kitty?)
                                               (assoc region :img))))))
          regions)))

(defn- clip-terminal-images-to-band!
  "Re-place exactly the images that stay clear of a band starting at `band-top`;
   the rest leave the graphics layer. Delegates to `paint-terminal-images!`, so
   the kept placements keep their uploads and the dropped ones are deleted.
   The band holds the draw lock while it is open, so no frame follows this paint:
   a picture that is not ready is prepared here."
  [band-top]
  (binding [*wait-for-pictures* true]
    (paint-terminal-images! (images-above-band @last-image-regions band-top))))

(defn- bubble-copy-hit
  [point regions]
  (let [col
        (long (:col point))

        row
        (long (:row point))]

    (some (fn [{r :row c :col w :width h :height :as region}]
            (when (and (>= row (long r))
                       (< row (+ (long r) (long h)))
                       (>= col (long c))
                       (< col (+ (long c) (long w))))
              region))
          regions)))

(defn- input-selectable-ranges
  "Return absolute screen-cell ranges for the visible input editor text rows.

   The ranges start at the same horizontal text inset used by
   `render/draw-input-box!`, so selection copies the user's draft text without
   the input box padding or border chrome."
  [input-top text-rows cols]
  (let [cols
        (long (max 0 (long cols)))

        text-w
        (render/input-text-w cols)

        left
        (long (max 0 (quot (- cols text-w) 2)))

        text-top
        (+ (long input-top) 1 (long render/input-pad-y))

        n
        (long (max 0 (long text-rows)))]

    (if (or (not (pos? text-w)) (not (pos? n)))
      []
      (vec (for [row (range text-top (+ text-top n))]
             {:row row :col left :width text-w})))))

(defn- selectable-ranges-for-source
  [source transcript-ranges input-ranges]
  (if (= source :input) input-ranges transcript-ranges))

(defonce ^:private modal-images
  ;; While a modal is open: `:hidden` holds the transcript pictures that it took off the
  ;; graphics layer, `:kept` the hidden ones that no open modal covers, and `:own` the
  ;; pictures that the modal paints itself. nil when no modal is open.
  (atom nil))

(defn- paint-modal-images!
  "Place the kept transcript pictures and the modal's own pictures."
  []
  (let [{:keys [kept own]} @modal-images]
    (binding [*wait-for-pictures* true]
      (paint-terminal-images! (into (vec kept) own)))))

(defn- images-clear-of
  "The image `regions` whose whole box stays outside every `[left top right bottom]`
   rectangle of `footprints`."
  [regions footprints]
  (filterv (fn [{:keys [row col img]}]
             (let [top
                   (long row)

                   left
                   (long col)

                   bottom
                   (+ top (dec (max 1 (long (or (:rows img) 1)))))

                   right
                   (+ left (dec (max 1 (long (or (:cols img) 1)))))]

               (not-any? (fn [[l t r b]]
                           (and (<= (long l) right)
                                (<= left (long r))
                                (<= (long t) bottom)
                                (<= top (long b))))
                         footprints)))
    regions))

(defn- modal-footprints-changed!
  "`dlg/*on-modal-footprints*` while a modal is open: show again each hidden picture that
   no open modal covers."
  [footprints]
  (swap! modal-images (fn [images]
                        (case footprints
                          :blank
                          (assoc images
                            :hidden []
                            :kept [])

                          :unknown
                          (assoc images :kept [])

                          (assoc images :kept (images-clear-of (:hidden images) footprints)))))
  (paint-modal-images!))

(declare repaint-chat-frame!)

(defn- paint-due-frame!
  "Paint the chat frame again, without a flush, when the app-db is newer than the frame
   in the back buffer. Call it with `draw-lock` held, before a dialog or a band opens.
   The lock stops the render thread, so a frame that was due is not painted: the
   dialog then keeps cells of an older state around it until it closes, for example
   the rows of a slash menu that is closed. Only the first holder of the lock paints:
   a dialog that opens from a dialog has that dialog under it, not the chat frame."
  []
  (when (= 1 (.getHoldCount ^ReentrantLock draw-lock))
    (when-let [{:keys [screen version]} @painted-frame]
      (when (not= version (:render-version @state/app-db)) (repaint-chat-frame! screen)))))

(defn- with-dialog-lock
  "Mark a dialog open in app-db AND grab `draw-lock` for the dialog's
   whole session. Holding the lock blocks the render thread cleanly
   regardless of timing: even if the version bump from
   `:set-dialog-open true` races a render in flight, the dialog can't
   start drawing until the render thread releases the lock, and once
   we hold it, the render thread's next attempt blocks until we're
   done. After the dialog returns we release the lock and the
   `:set-dialog-open false` dispatch wakes the render thread to
   repaint over the dialog area."
  [f]
  (.lock ^ReentrantLock draw-lock)
  (paint-due-frame!)
  (let [outer? (nil? @modal-images)]
    (when outer? (reset! modal-images {:hidden @last-image-regions :kept [] :own []}))
    ;; Kitty inline images ride ABOVE text cells, so any transcript image would
    ;; bleed over the modal we're about to open. Drop them (and clear the paint
    ;; signature) so the dialog is the top surface. When the modal reports where it
    ;; paints, the pictures that it does not cover come back at once; the post-dialog
    ;; frame re-places the rest once the lock is released and the render thread wakes.
    (drop-terminal-images!)
    (try (state/dispatch [:set-dialog-open true])
         (try (binding [dlg/*on-modal-footprints* modal-footprints-changed!]
                (dlg/with-host repaint-chat-frame! f))
              (finally (reset! dialog-closed-at (System/currentTimeMillis))
                       (when outer? (reset! modal-images nil))
                       (state/dispatch [:set-dialog-open false])))
         (finally (.unlock ^ReentrantLock draw-lock)))))

(defonce ^:private app-pane
  ;; Hosts are keyed by session and view so a tab switch keeps unfinished reviews.
  ;; The render thread paints them; the input thread gives them keys.
  (atom {}))

(defn- app-pane-id [{:keys [session-id view-id]}] [session-id view-id])

(defn- current-app-pane [] (get @app-pane (app-pane-id (get-in @state/app-db [:live-panel :app]))))

(defn- update-app-pane! [app f] (swap! app-pane update (app-pane-id app) #(when % (f %))))

(declare open-app-picture!)

(defn- pane-log-view [fallback] (or (get-in (current-app-pane) [:geom :view]) fallback))

(defn- open-pane-log!
  "Open the log of the app in the side pane. The dialog reads the newest copy on each frame."
  [^TerminalScreen screen]
  (when-let [view (get-in (current-app-pane) [:geom :view])]
    (with-dialog-lock #(app-log/show! screen (partial pane-log-view view)))))

(defn- new-app-pane-host!
  [screen session-id view-id k]
  (let [c
        (app-surface/component session-id
                               view-id
                               (get-in @state/app-db [:app-views view-id :view])
                               screen
                               "back to chat"
                               {:on-change #(state/dispatch [:bump-render-version])
                                :modal! with-dialog-lock
                                :open-picture! (fn [node]
                                                 (open-app-picture! screen node))})

        init
        (:init c)]

    (get (swap! app-pane assoc k {:key k :component c :state (if (fn? init) (init) init)}) k)))

(defn- app-pane-host
  "Keep each session app host while another tab uses the side pane."
  [screen {:keys [session-id view-id]}]
  (let [k
        [session-id view-id]

        host
        (get @app-pane k)]

    (if (= k (:key host)) host (new-app-pane-host! screen session-id view-id k))))

(defn- paint-app-pane!
  "Paint the app of the side pane into its box, and place the cursor of its editor
   while the pane holds the keyboard."
  [^TerminalScreen screen g db app left top width height]
  (let [{:keys [component] :as host}
        (app-pane-host screen app)

        held
        (:state host)

        geom
        ((:measure-pane component) held left top width height)

        st
        ((:reconcile component) held geom)

        cursor
        ((:paint component) g st geom)]

    ;; A key that arrived during this paint keeps its newer state.
    (update-app-pane! app
                      #(when %
                         (cond-> (assoc %
                                   :geom geom
                                   :box {:left left :top top :width width :height height})
                           (identical? held (:state %))
                           (assoc :state st))))
    (when (= :panel (focused-area db)) (frame/set-cursor! screen cursor))))

(defn- app-pane-owns-key?
  [db ^KeyStroke key]
  (and key
       (= :panel (focused-area db))
       (not (instance? MouseAction key))
       (or (boolean (get-in @app-pane
                            [(app-pane-id (get-in db [:live-panel :app])) :state :key-menu]))
           (not (and (.isCtrlDown key)
                     (:prefix (:state (input/handle-key key (input/empty-input)))))))))

(defn- app-pane-key!
  "Give `key` to the app in the side pane. An Esc that the app does not use itself
   gives the keyboard back to the chat. Returns true while the pane shows an app."
  [db key]
  (when-let [{:keys [component state geom]} (when (get-in db [:live-panel :app])
                                              (current-app-pane))]
    (when geom
      (let [result ((:on-key component) state key geom)]
        (if (= :chat (app-surfaces/pane-focus-after result))
          (state/dispatch [:focus-area :chat])
          (update-app-pane! (get-in db [:live-panel :app]) #(assoc % :state result)))))
    (state/dispatch [:bump-render-version])
    true))

(defn- app-pane-point
  "Where a click at `mx` and `my` lands in the shown side pane app, or nil outside it.
   The close control keeps its own click."
  [db mx my]
  (when (= :app
           (app-surfaces/panel-content (:live-panel db)
                                       (:app-views db)
                                       (lv/panel-panes (:live-views db))))
    (when-not (#{:app-log} (:kind (.lookup interactions/hit-map (int mx) (int my))))
      (let [{:keys [box geom state]} (current-app-pane)]
        (app-surfaces/pane-click box geom (or (:scroll state) 0) (count (:rows geom)) mx my)))))

(defn- app-pane-map-mouse!
  [db key mx my action]
  (when (get-in db [:live-panel :app])
    (let [{:keys [state geom]} (current-app-pane)]
      (when (and (not= action MouseActionType/MOVE)
                 (app-surface/map-mouse-target? state geom mx my))
        (when (= action MouseActionType/CLICK_DOWN) (state/dispatch [:focus-area :panel]))
        (app-pane-key! db key)))))

(defn- app-pane-wheel!
  "Send wheel rows inside the canvas list to the app, not to the chat."
  [db key mx my]
  (when (get-in db [:live-panel :app])
    (let [{:keys [canvas? bounds content-top list-h]} (:geom (current-app-pane))]
      (when (and canvas? (< (long (:left bounds)) (long mx) (long (:right bounds)))
                 (<= (long content-top) (long my))
                 (< (long my) (+ (long content-top) (long list-h))))
        (app-pane-key! db key)))))

(defn- app-pane-click!
  "A press at `mx` and `my` in the side pane app gives the pane the keyboard, like C-o,
   and moves the app cursor to the clicked row. Returns true when the press hit the pane.
   A press outside the pane gives the keyboard back to the chat and returns nil, so the
   chat also handles the press."
  [db mx my]
  (if-let [{:keys [row]} (app-pane-point db mx my)]
    (do (state/dispatch [:focus-area :panel])
        (when row
          (let [{:keys [bounds rows]} (:geom (current-app-pane))
                cell (app-surface/mouse-cell (nth rows row nil) bounds mx)]
            (update-app-pane! (get-in db [:live-panel :app])
                              #(update % :state (fn [st]
                                                 (assoc (dissoc st :reading? :canvas-focus)
                                                   :selected row :cell cell))))))
        (state/dispatch [:bump-render-version])
        true)
    (let [{:keys [left top width height]} (:box (current-app-pane))]
      (when (and (= :panel (focused-area db))
                 (get-in db [:live-panel :app])
                 (not (and left
                           (<= (long left) (long mx) (dec (+ (long left) (long width))))
                           (<= (long top) (long my) (dec (+ (long top) (long height)))))))
        (state/dispatch [:focus-area :chat])
        (state/dispatch [:bump-render-version])
        nil))))

(defn- edit-live-input!
  "Edit one input of a live view and send the new value at once as a `change`.
   The engine answers with the ordinary patch, so the TUI keeps no private copy."
  [screen db {:keys [view-id node-id]}]
  (when-let [pane (live-pane db view-id)]
    (when-let [node (lv/input-node pane node-id)]
      (when-let [{:keys [value]} (with-dialog-lock #(dlg/live-input-value! screen node))]
        (future
          (try (let [outcome (vis/gateway-view-action!
                               (get-in pane [:view :session-id])
                               view-id
                               {:action :change :node-id node-id :value value})]
                 (when-not (:is-accepted outcome)
                   (vis/notify! "That value was refused or the run has finished." :level :error)))
               (catch Throwable _
                 (vis/notify!
                   "The change could not be confirmed. Check the run before trying again."
                   :level
                   :error)))))))
  true)

(defn- live-dialog-key!
  [screen db key]
  (when (instance? KeyStroke key)
    (when-let [{:keys [pane state geom]} (live-dialog-overlay db)]
      (let [view-id (lv/view-id pane)
            session-id (get-in pane [:view :session-id])
            send! (fn [action]
                    (future (try (when-not (:is-accepted (vis/gateway-view-action! session-id view-id action))
                                   (vis/notify! "That action was refused or the run has finished." :level :error))
                                 (catch Throwable _
                                   (vis/notify! "The action could not be confirmed." :level :error)))))
            effects {:activate! send! :select! send! :change! send! :move! send!
                     :send! (fn [action _] (send! action))
                     :edit! (fn [node] (edit-live-input! screen db {:view-id view-id :node-id (:id node)}))
                     :reload! (constantly nil) :paste identity}
            next (app-surface/handle-key state key geom effects)]
        (state/dispatch [:live-dialog-state view-id next])
        (state/dispatch [:bump-render-version :full-frame])
        true))))

(defn- transcript-map!
  [screen db]
  (let [pane (or (first (filter #(seq (cm/cards-in (:view %))) (viewer-panes db)))
                 (last (filter #(seq (cm/cards-in (:view %))) (:live-views db))))
        view-id (lv/view-id pane)
        initial (:view pane)
        session-id (:session-id initial)]
    (when-let [node (first (cm/cards-in initial))]
      (with-dialog-lock
        #(app-surface/show-transcript-map!
           screen
           (fn []
             (let [current (or (live-pane @state/app-db view-id) pane)]
               (assoc (:view current) :is-transient true :is-closed (lv/settled? current))))
           (:id node)
           {:select! (fn [action]
                       (vis/worker-future "vis-canvas-select"
                         (fn []
                           (try
                             (vis/gateway-view-action! session-id view-id action)
                             (catch Throwable _
                               (vis/notify! "Could not select that card" :level :error))))))
            :activate! (constantly nil) :reload! (constantly nil) :log! (constantly nil)
            :inspect! (constantly nil) :copy! input/clipboard-copy! :edit! (constantly nil)}))
      true)))

(defn- choose-live-menu!
  [screen db {:keys [view-id node-id] :as hit}]
  (when-let [pane (live-pane db view-id)]
    (when-not (lv/settled? pane)
      (when-let [root (app-model/find-node (:view pane) node-id)]
        (loop [node root]
          (let [items (into [] (keep (fn [{:keys [type label is-selected is-disabled] :as child}]
                                       (case type
                                         :divider {:label "────────" :section? true}
                                         (:button :menu)
                                         (when-not is-disabled
                                           (assoc child :label (str (when is-selected "✓ ") label
                                                                    (when (= :menu type) " ▸")))))))
                            (:children node))]
            (when-let [picked (and (seq items)
                                   (with-dialog-lock #(dlg/list-dialog! screen (:label node) items
                                                                        {:height :content :enter-label "choose"})))]
              (if (= :menu (:type picked))
                (recur (app-model/find-node (:view pane) (:id picked)))
                (when (= :button (:type picked))
                  (activate-live-button! db (assoc hit :node-id (:id picked)))))))))))
  true)

(defn- live-controls!
  "F3 controls belong to the explicitly opened viewer, never a hidden receipt. The
   side panel passes its selected view as `panes`."
  ([screen db] (live-controls! screen db (viewer-panes db)))
  ([screen _db panes]
   (when-let [items (seq (lv/controls panes))]
     (when-let [choice (with-dialog-lock #(dlg/list-dialog! screen
                                                            "Live view controls"
                                                            items
                                                            {:enter-label "activate"
                                                             :height :content}))]
       (case (:kind choice)
         :live-edit (edit-live-input! screen @state/app-db choice)
         :live-menu (choose-live-menu! screen @state/app-db choice)
         (activate-live-region! @state/app-db choice))))))

(defn- open-live-panel!
  "C-x b p: hide or reopen the side panel without losing its retained app."
  []
  (let [db @state/app-db]
    (if (or (contains? (:app-views db) (get-in db [:live-panel :app :view-id]))
            (seq (lv/panel-panes (:live-views db))))
      (do (state/dispatch [:live-panel-toggle-open])
          (state/dispatch [:bump-render-version :full-frame]))
      (vis/notify! "No view uses the side panel in this session." :level :info))))

(defn- read-global-apps!
  "Read the global apps again: the fleet stream keeps no replay."
  []
  (vis/worker-future "vis-global-apps"
                     (fn []
                       (try (state/dispatch
                              [:global-apps-loaded
                               (into [] (keep hi/live-view<-wire) (vis/gateway-global-apps))])
                            (catch Throwable e
                              (tel/log! {:level :debug
                                         :id ::global-apps-read-failed
                                         :error e
                                         :msg "Global apps read failed"}))))))

(defn- apply-global-app-frame!
  "Apply one fleet frame to the global apps. Return true when it was one of theirs."
  [event]
  (when-let [[op a b] (app-surfaces/fleet-app-frame event)]
    (case op
      :refetch
      (read-global-apps!)

      :open
      (some->> (hi/live-view<-wire a)
               (vector :global-app-open)
               state/dispatch)

      :patch
      (when-let [patch (hi/live-patch<-wire a)]
        (state/dispatch [:global-app-patch patch b]))

      :behind
      (state/dispatch [:global-app-behind a b])

      :close
      (state/dispatch [:global-app-close a]))
    (state/dispatch [:bump-render-version])
    true))

(defn- read-app-settings!
  "Read the app views of session `sid` and the global apps again. Each view carries its
   EFFECTIVE surfaces, so a settings save changes where the apps show."
  [sid]
  (when sid
    (vis/worker-future "vis-app-views"
                       (fn []
                         (try (doseq [view (keep hi/live-view<-wire (vis/gateway-app-views sid))]
                                (state/dispatch [:app-view-loaded view]))
                              (state/dispatch [:bump-render-version])
                              (catch Throwable e
                                (tel/log! {:level :debug
                                           :id ::app-views-read-failed
                                           :error e
                                           :msg "Session app views read failed"}))))))
  (read-global-apps!))

(defn- read-app-states!
  "Read the state of each app of session `sid` again, without the bodies. The gateway
   stores no `view.patch` of an app, so a change that came while the event stream was
   away shows only here. A newer seq marks the held app for a read."
  [sid]
  (vis/worker-future "vis-app-states"
                     (fn []
                       (try (doseq [view (keep hi/live-view<-wire (vis/gateway-app-summaries sid))]
                              (state/dispatch [:app-view-loaded view]))
                            (state/dispatch [:bump-render-version])
                            (catch Throwable e
                              (tel/log! {:level :debug
                                         :id ::app-states-read-failed
                                         :error e
                                         :msg "Session app states read failed"}))))))

(defn- live-panel-key!
  "Keys of the focused side panel. ↑ and ↓ select a view, ← folds it, → unfolds it,
   Enter lists its controls, Tab shows the next owner and Esc closes the panel.
   Returns true when the panel used the key."
  [screen db ^KeyStroke key]
  (when-let [panes (seq (lv/panel-panes (:live-views db)))]
    (let [{:keys [tab selected]} (:live-panel db)
          tabs (lv/panel-tabs panes)
          shown (lv/panel-shown panes tab)
          ids (mapv lv/view-id shown)
          selected (lv/panel-selected shown selected)
          idx (long (or (first (keep-indexed #(when (= selected %2) %1) ids)) 0))
          select! #(state/dispatch [:live-panel-select (get ids (max 0 (min (dec (count ids)) %)))])
          selected-panes (filter #(= selected (lv/view-id %)) shown)
          handled?
          (or (live-board-move-key! selected-panes key)
              (case (some-> key
                            .getKeyType
                            .name)
                "ArrowUp"
                (do (select! (dec idx)) true)

                "ArrowDown"
                (do (select! (inc idx)) true)

                "ArrowLeft"
                (do (state/dispatch [:live-panel-fold selected true]) true)

                "ArrowRight"
                (do (state/dispatch [:live-panel-fold selected false]) true)

                "Tab"
                (do (when (> (count tabs) 1)
                      (let [at (long (or (first (keep-indexed #(when (= tab %2) %1) tabs)) 0))]
                        (state/dispatch [:live-panel-tab (get tabs (mod (inc at) (count tabs)))])))
                    true)

                "Escape"
                (do (state/dispatch [:live-panel-close]) true)

                "Enter"
                (do (live-controls! screen db selected-panes) true)

                false))]

      (when handled? (state/dispatch [:bump-render-version]))
      handled?)))

(defn- attachment-capabilities!
  []
  (or (:attachment-capabilities @state/app-db)
      (when-let [capabilities (vis/gateway-capabilities)]
        (state/dispatch [:set-attachment-capabilities capabilities])
        capabilities)))

(defn- apply-attachment-intake!
  [{:keys [handled? rejected] :as result}]
  (when handled?
    (state/dispatch [:apply-attachment-intake result])
    (when (seq rejected)
      (vis/notify! (str/join "; " rejected) :level :warn :ttl-ms status-error-ttl-ms))
    true))

(defn- suggest-directories!
  "Keep the rail field's completions in step with the path being typed. ONE
   listing per directory: narrowing inside it is filtered locally, so a keystroke
   costs no round trip. The listing comes off the GATEWAY host's disk - the
   machine a workspace root belongs to - and an answer the typing has already
   left behind is dropped."
  [field]
  (let [dir (projects/add-field-dir (:text field))]
    (when-not (= dir (:dir field))
      (state/dispatch [:project-sidebar {:adding (projects/add-field-listing field dir nil)}])
      (vis/worker-future
        "tui-project-suggest"
        (fn []
          (let [listing (try (vis/gateway-browse-directories dir) (catch Throwable _ nil))]
            (when-let [open (get-in @state/app-db [:project-sidebar :adding])]
              (when (= dir (projects/add-field-dir (:text open)))
                (state/dispatch
                  [:project-sidebar
                   {:adding
                    (assoc (projects/add-field-listing open dir (or (get listing "entries") []))
                      :listing-path (get listing "path"))}])))))))))

(defn- store-add-field!
  "Store the rail's add field and follow it with the completions its text asks
   for. A nil field closes it."
  [field]
  (state/dispatch [:project-sidebar {:adding field}])
  (when field (suggest-directories! field)))

(defn- insert-pasted-text!
  [text]
  (when-not (empty? text)
    (if-let [field (get-in @state/app-db [:project-sidebar :adding])]
      ;; The rail's own add field is a text input: a pasted path belongs in it.
      (store-add-field! (projects/add-field-insert field text))
      (if (input/use-placeholder? text)
        (do (state/dispatch [:add-paste text])
            (let [{:keys [paste-counter pastes] :as db} @state/app-db
                  entry (get pastes paste-counter)]

              (state/dispatch [:update-input
                               (input/paste-text (:input db)
                                                 (input/format-paste-placeholder entry))])))
        (let [db @state/app-db]
          (state/dispatch [:update-input (input/paste-text (:input db) text)]))))))

(defn- pick-attachments!
  "C-x a a: a searchable file list. Type to filter the workspace files, or type a
   path such as `~/Downloads/a.png` for a file outside it. Tab marks several files;
   Enter attaches the marked files, else the selected one."
  [screen]
  (let [db @state/app-db]
    (binding [file-picker/*session-id* (get-in db [:session :id])]
      (if-let [capabilities (attachment-capabilities!)]
        (let [workspace-root (or (:workspace/root db) (workspace/workspace-root (:workspace db)))
              items (attachment-intake/workspace-picker-items capabilities workspace-root)
              typed-path (fn [query]
                           (attachment-intake/typed-path-items capabilities workspace-root query))
              open! (fn []
                      (dlg/list-dialog! screen
                                        "Attach Files"
                                        items
                                        {:filter? true
                                         :multi? true
                                         :query-items typed-path
                                         :placeholder
                                         "Find a file, or type a path like ~/Downloads/a.png"
                                         :enter-label "attach"
                                         :height :content
                                         :max-rows 30}))]

          (when-let [selected (with-dialog-lock open!)]
            (apply-attachment-intake! (attachment-intake/picker-selection capabilities
                                                                          (:attachments db)
                                                                          (mapv :id selected)))))
        (vis/notify! "Attachment capabilities are unavailable from the gateway."
                     :level :warn
                     :ttl-ms status-error-ttl-ms)))))

(defn- band-top-row
  "First screen row a session band for `spec` will paint on, at the anchor the
   live layout published. Bands are bottom-anchored, so their top is what decides
   which inline images they would sit under.

   Measured through `tr/layout`, never through `tr/geometry`: the band deals its
   groups into PANES, so its height is the tallest pane, not every row of the
   spec stacked — the stacked count made a four-column C-x hydra look tall enough
   to reach the header and no image survived it."
  ^long [db spec]
  (let [{:keys [content-top prompt-h dock-h]}
        (state/band-anchor db)

        {:keys [cols rows]}
        (:layout db)

        region
        (tr/band-region (long (or cols 80)) (long (or rows 24)) (long content-top) (long prompt-h))]

    ;; The agent dock sits on the rows directly above the band.
    (- (long (:sep-row (tr/band-geometry region (long (:row-count (tr/layout spec region))))))
       (long dock-h))))

(defn- with-band-lock
  "`with-dialog-lock` for an in-session BAND: the transcript above it stays on
   screen, so only the inline images the band would cover leave the graphics
   layer (`clip-terminal-images-to-band!`). Dropping all of them is what made
   every picture disappear the moment C-x was pressed."
  [band-top f]
  (.lock ^ReentrantLock draw-lock)
  (paint-due-frame!)
  (clip-terminal-images-to-band! band-top)
  (try (state/dispatch [:set-dialog-open true])
       (try (dlg/with-host repaint-chat-frame! f)
            (finally (reset! dialog-closed-at (System/currentTimeMillis))
                     (state/dispatch [:set-dialog-open false])))
       (finally (.unlock ^ReentrantLock draw-lock))))

(defn- paint-search-bar!
  "Call-site adapter for `components/find-bar!` — the reusable find bar and its
   `button!` widgets (paint + hover + click region, together) live in
   components.clj now, so this can't drift from the highlight/key controller.

   Returns the bar's cursor cell [col row] (nil when inactive) so callers can
   move the terminal cursor into the query field while the bar owns typing."
  [g cols text-top db]
  (components/find-bar! g cols text-top (:search db)))

(declare current-session-id)

(defn- toast-cards
  "The `toasts/cards` of this frame for the session in front, in the chat pane at
   `frame/*column-offset*`."
  [^TerminalScreen screen cols text-top messages-bottom]
  (let [size (.getTerminalSize screen)]
    (toasts/cards (vis/show-notifications! (current-session-id))
                  {:screen-cols (.getColumns size)
                   :rows (.getRows size)
                   :chat-left frame/*column-offset*
                   :cols cols
                   :text-top text-top
                   :messages-bottom messages-bottom})))

(defn- paint-global-toast!
  "Paint the global `card` in window columns. With `register?`, register its clicks in
   the pane columns that the mouse handler gets."
  [^TerminalScreen screen card register?]
  (when card
    (let [shift
          (- (long frame/*column-offset*))

          size
          (.getTerminalSize screen)]

      (binding [frame/*column-offset* 0]
        (toasts/paint! (frame/surface-graphics screen (.getColumns size) (.getRows size))
                       card
                       register?
                       shift)))))

(defn- paint-toasts!
  "Paint the session card in the top-left corner of the transcript and the global card
   in the top-left corner of the window, and register their clicks. Every path that
   repaints the transcript calls it."
  [screen g cols text-top messages-bottom]
  (let [{:keys [global session]} (toast-cards screen cols text-top messages-bottom)]
    (toasts/paint! g session true)
    (paint-global-toast! screen global true)))

(defn- remaining-message-count
  "Count bubbles with any rows still below the viewport's lower edge. The
   virtual layout's offsets include estimated heights for off-screen bubbles."
  [layout inner-h]
  (let [offsets
        (:offsets layout)

        end
        (+ (long (:eff-scroll layout)) (long inner-h))

        n
        (count offsets)]

    (loop [low
           1

           high
           n]

      (if (< low high)
        (let [mid (quot (+ low high) 2)]
          (if (<= (long (nth offsets mid)) end) (recur (inc mid) high) (recur low mid)))
        (- n low)))))

(defn- paint-jump-bottom!
  "Floating jump-to-bottom chip with the number of messages below the fold.
   Only a reader parked above the live bottom sees it; clicking re-arms FOLLOW.
   Reuses `components/button!` for matching paint and click geometry."
  [g cols messages-bottom max-scroll layout inner-h db]
  (when (scroll/jump-chip-visible? (:scroll db) max-scroll)
    (let [remaining
          (remaining-message-count layout inner-h)

          label
          (str " ↓ "
               remaining
               (if (= remaining 1) " message" " messages")
               " ("
               (keymap/label-or-palette :recenter)
               ") ")

          w
          (p/display-width label)

          ;; Horizontally centered just above the echo area.
          col
          (max 0 (quot (- (long cols) w) 2))

          row
          (max 0 (dec (long messages-bottom)))]

      (components/button! g col row label :jump-bottom))))

(defn- reveal-saved-file!
  "Show a saved `file` in the host file manager and say where it is. The notice
   names the folder also when no file manager answers, so the file stays easy to find."
  [^java.io.File file]
  (let [{:keys [status]}
        (opener/reveal-local! file)

        where
        (vis-paths/abbreviate-home (.getPath file))]

    (if (= :ok status)
      (vis/notify! (str "Saved to " where) :ttl-ms 4000)
      (vis/notify! (str "Saved to " where ". No file manager could show it.")
                   :level :warn
                   :ttl-ms status-error-ttl-ms))))

(defn- open-produced-artifact!
  [session-id target]
  (vis/worker-future
    "vis-tui-open-produced-artifact"
    #(try
       (let [row
             (artifact-inspector/artifact-row! session-id target)

             local-path
             (artifact-inspector/reference-local-path row (vis/gateway-local?))]

         (cond (attachments/mcp-app-artifact? row)
               (let [{:keys [status error]} (opener/open! (vis/mcp-app-url session-id
                                                                           (:iteration-id row)
                                                                           (:index row)))]
                 (if (= :ok status)
                   (vis/notify! "Opened the MCP app in the browser." :ttl-ms 2500)
                   (vis/notify! (or error "The browser could not open the MCP app.")
                                :level :warn
                                :ttl-ms status-error-ttl-ms)))
               (attachments/live-artifact? row)
               (do (vis/notify! "Loading recorded live view…" :ttl-ms 1500)
                   (if-let [bytes (vis/gateway-iteration-attachment-bytes session-id
                                                                          (:iteration-id row)
                                                                          (:index row))]
                     (state/dispatch [:live-record-open session-id
                                      (lv/recorded-pane (String.
                                                          ^bytes bytes
                                                          java.nio.charset.StandardCharsets/UTF_8)
                                                        session-id)])
                     (vis/notify! "Live view record unavailable. Click to retry."
                                  :level :warn
                                  :ttl-ms status-error-ttl-ms)))
               ;; #450: a large file stays on the gateway machine. When the gateway runs
               ;; here, open that file in place; a copy would double a large file on disk.
               local-path (let [{:keys [status error]} (if (attachments/file-manager-artifact?
                                                             (:media-type row)
                                                             (:filename row))
                                                         (opener/reveal-local! local-path)
                                                         (opener/open-local! local-path))]
                            (when-not (= :ok status)
                              (vis/notify! (or error "Artifact could not be opened")
                                           :level :warn
                                           :ttl-ms status-error-ttl-ms)))
               ;; An archive has no viewer: keep it in the downloads folder and show it there.
               (attachments/file-manager-artifact? (:media-type row) (:filename row))
               (if-let [file (artifact-inspector/materialize-artifact!
                               session-id
                               row
                               (artifact-inspector/saved-artifacts-dir))]
                 (reveal-saved-file! file)
                 (vis/notify! "Artifact bytes are unavailable."
                              :level :warn
                              :ttl-ms status-error-ttl-ms))
               :else (if-let [file (artifact-inspector/materialize-artifact! session-id row)]
                       (let [{:keys [status error]} (opener/open-local! file)]
                         (when-not (= :ok status)
                           (vis/notify! (or error "Artifact could not be opened")
                                        :level :warn
                                        :ttl-ms status-error-ttl-ms)))
                       (vis/notify! "Artifact bytes are unavailable."
                                    :level :warn
                                    :ttl-ms status-error-ttl-ms))))
       (catch Throwable _
         (vis/notify! "Artifact could not be opened." :level :warn :ttl-ms status-error-ttl-ms)))))

(defn- open-artifact-hit!
  "Open a clicked transcript artifact: an app on its app surface, other rows in
   their viewer."
  [screen session-id artifact]
  (if (app-model/app-row? artifact)
    (with-dialog-lock (fn []
                        (app-surface/show! screen
                                           session-id
                                           artifact
                                           {:open-picture! (fn [node]
                                                             (open-app-picture! screen node))})))
    (open-produced-artifact! session-id artifact)))

(defn- prompt-activity-search!
  "Ask what a whole Activity record is searched for, then read the FIRST window of
   the result. The gateway matches every retained operation of that record, not the
   window on screen. Esc or an empty answer leaves the band exactly as it was."
  [screen hit]
  (let [query (dlg/text-input-dialog! screen
                                      "Search Activity" "Text"
                                      :initial (str (:query hit))
                                      :body "Searches every retained operation of this Activity.")]
    (when-not (str/blank? (str query))
      (state/dispatch [:activity-page (:session-id hit) (:history-id hit) 0 nil (str/trim query)])
      (state/dispatch [:bump-render-version]))))

(defn- open-file-target!
  "Open ONE path a step reported, in the operator's own editor, and say so when
   the machine refuses: a press that silently does nothing reads as a dead row.
   Runs on the caller's thread — every call site is already off the input loop."
  [path]
  (let [{:keys [status error]} (opener/open-file-in-editor! path)]
    (when-not (= :ok status)
      (vis/notify! (or error "File could not be opened")
                   :level :warn
                   :ttl-ms status-error-ttl-ms))))

(defn- activate-detail-label!
  "Resolve a frozen jump label against the current frame and activate its target.
   Live cards share the durable opener used by mouse input; other labels toggle folds,
   page an Activity record or open its search."
  [screen db ^KeyStroke key]
  (let [chr
        (when (= KeyType/Character (.getKeyType key)) (.getCharacter key))

        frozen
        (or (seq (:detail-labels db)) (interactions/assign-labels (.current interactions/hit-map)))

        hit
        (when (and chr (not (.isCtrlDown key)) (not (.isAltDown key)))
          (get (into {} frozen) (str (Character/toLowerCase ^char chr))))

        target
        (when hit
          (or (some #(when (= (interactions/label-key hit) (interactions/label-key %)) %)
                    (.current interactions/hit-map))
              hit))]

    (case (:kind target)
      :artifact
      (open-artifact-hit! screen (:session-id target) (:artifact target))

      :toggle-details
      (state/dispatch [:toggle-detail (:session-id target) (:node-id target) (:collapsed? target)])

      :activity-page
      (state/dispatch [:activity-page (:session-id target) (:history-id target) (:after target)
                       (:revision target) (:query target)])

      :activity-search
      (prompt-activity-search! screen target)

      ;; A jump label reaches a path exactly as a click does.
      :file
      (vis/worker-future "vis-tui-open-file-label"
                         #(try (open-file-target! (:url target)) (catch Throwable _ nil)))

      ;; A jump label presses a queue control exactly as a click does.
      :queue-send-now
      (state/dispatch [:queue-send-now nil (:turn-id target) (:deliver target)])

      :queue-send-all-now
      (state/dispatch [:queue-send-all-now nil])

      nil)
    (state/dispatch [:set-detail-labels false])
    (state/dispatch [:bump-render-version])))

(defn- report-open-result!
  "Say when the OS opener could not open a clicked target. The notice names the
   target, so the person can copy it when no browser opens. A refused scheme
   (#499) is not a failure to report: Vis never opens it."
  [{:keys [status error]}]
  (when-not (#{:ok :rejected-scheme} status)
    (vis/notify! (or error "Link could not be opened") :level :warn :ttl-ms status-error-ttl-ms)))

(declare open-settings-modal!)

(defn- open-click-target!
  ([{:keys [kind url session-id user-written?]}]
   ;; #499: a `sandbox:` link names a session attachment by its filename.
   (if (and (= :url kind) (re-find #"(?i)^(attachment|sandbox):" (str url)))
     ;; Capture the clicked session before the worker runs: changing tabs must
     ;; not resolve the link against another session's attachments.
     (open-produced-artifact! (or session-id (get-in @state/app-db [:session :id])) url)
     (vis/worker-future "vis-tui-open-click-target"
                        #(try (case kind
                                :file
                                (open-file-target! url)

                                ;; A `file:///` URL that the user wrote names a file on this
                                ;; machine, such as a recording outside the workspace. The
                                ;; user chose it, so the cwd confinement of `open!` does not
                                ;; apply. A file URL from the model stays confined.
                                :url
                                (report-open-result! (if-let [path (when user-written?
                                                                     (opener/file-url-path url))]
                                                       (opener/open-local! path)
                                                       (opener/open! url)))

                                ;; Inline transcript image: the PNG lives in the
                                ;; system temp dir (outside the workspace), so the
                                ;; cwd-confined `open!` would reject it — use the
                                ;; local-file opener (OS previewer).
                                :image
                                (report-open-result! (opener/open-local! url))

                                ;; A `vis-doc` card: the PDF/HTML the sandbox
                                ;; produced lives in the display cache outside the
                                ;; workspace, so it takes the same local-file
                                ;; opener the inline images use.
                                :doc
                                (report-open-result! (opener/open-local! url))

                                (report-open-result! (opener/open! url)))
                              (catch Throwable _ nil)))))
  ([^TerminalScreen screen ref]
   (if (and (= :url (:kind ref)) (= "vis:providers" (:url ref)))
     (with-dialog-lock #(open-settings-modal! screen "Providers"))
     (open-click-target! ref))))

(defn- open-toast-link!
  "Open the link `target` of a toast on a worker. A `:path` is a local file: show it in
   the host file manager. A `:url` goes to the OS opener."
  [{:keys [path url] :as target}]
  (vis/worker-future
    "vis-tui-open-toast-link"
    #(try (report-open-result! (if path (opener/reveal-local! path) (opener/open! url)))
          (catch Throwable e
            (tel/log! {:level :warn :id ::open-toast-link :data {:target target} :error e}
                      "could not open the link of a notification")))))

(defn- inspect-attachment!
  "Open a staged item in the OS viewer without requiring it to be under cwd. An
   archive is shown in the file manager instead, where the person can unpack it."
  [attachment]
  (when-let [path (:path attachment)]
    (vis/worker-future "vis-tui-inspect-attachment"
                       #(try (if (attachments/file-manager-artifact? (:media-type attachment)
                                                                     (:filename attachment))
                               (report-open-result! (opener/reveal-local! path))
                               (opener/open-local! path))
                             (catch Throwable _ nil)))))

(defn- open-image-externally!
  "Open the picture at `path` in the system viewer, off the input thread."
  [path]
  (when path
    (vis/worker-future "vis-tui-open-image"
                       #(try (report-open-result! (opener/open-local! path))
                             (catch Throwable e
                               (tel/log! {:level :warn :id ::open-image :data {:path path} :error e}
                                         "could not open the picture in the system viewer"))))))

(defn- open-image-viewer!
  "Show `images` enlarged in the image viewer at `index`. Enter opens the selected picture
   in the system viewer. A terminal that cannot show pictures gets no viewer."
  [^TerminalScreen screen images index]
  (when (and (seq images) (timg/graphical-terminal?))
    (when-let [{:keys [image]} (with-dialog-lock
                                 #(try (artifact-inspector/show-images!
                                         screen
                                         images
                                         index
                                         {:paint-images!
                                          (fn [regions]
                                            (swap! modal-images assoc
                                              :own
                                              (mapv (fn [region]
                                                      (update region :col frame/screen-column))
                                                    regions))
                                            (paint-modal-images!))})
                                       ;; The enlarged picture leaves the graphics layer with the modal.
                                       (finally (drop-terminal-images!))))]
      (open-image-externally! (:path image)))))

(defn- write-app-picture!
  [{:keys [picture ext] :as entry}]
  (let [f (java.io.File/createTempFile "vis-picture-" ext)]
    (.deleteOnExit f)
    (java.nio.file.Files/write (.toPath f)
                               (picture/data-bytes (:data picture))
                               ^"[Ljava.nio.file.OpenOption;"
                               (into-array java.nio.file.OpenOption []))
    (-> entry
        (dissoc :picture :ext)
        (assoc :path (.getPath f)))))

(defn- show-app-pictures!
  [screen images]
  (if (timg/graphical-terminal?)
    (open-image-viewer! screen images (dec (count images)))
    (open-image-externally! (:path (peek images)))))

(defn- open-app-picture!
  "Open an app picture, with its old version first when present."
  [screen node]
  (let [images (mapv write-app-picture! (picture/viewer-entries node))]
    (if (empty? images)
      (vis/notify! "The picture has no data here" :level :info)
      (show-app-pictures! screen images))))

(defn- open-image-hit!
  "A click on a transcript picture: the image viewer when the hit lists its gallery and the
   terminal can show pictures, else the system viewer."
  [^TerminalScreen screen hit]
  (cond (empty? (:images hit)) (open-click-target! screen hit)
        (timg/graphical-terminal?) (open-image-viewer! screen (:images hit) (:index hit))
        :else (open-image-externally! (:path (nth (:images hit) (:index hit 0) nil)))))

(defn- session-images
  "Every available picture in `messages`, oldest first, once for each file path."
  [messages]
  (let [images (for [message messages
                     text (if (:history-media message) [(:text message)] (tree-seq coll? seq message))
                     {:keys [path] :as image} (render/markdown-images text)
                     :let [cached (get (:history-media-paths message) path)
                           path (cond (nil? cached) path
                                      (.isFile (java.io.File. ^String path)) path
                                      (.isFile (java.io.File. ^String cached)) cached)]
                     :when path]
                 (assoc image :path path))]
    (:images (reduce (fn [{:keys [seen] :as acc} image]
                       (if (contains? seen (:path image))
                         acc
                         (-> acc
                             (update :seen conj (:path image))
                             (update :images conj image))))
                     {:seen #{} :images []}
                     images))))

(defn- open-session-images!
  "C-x a v: the image viewer over every picture in the session, at the newest one. A terminal
   that cannot show pictures has no viewer; C-x a o opens the newest picture there."
  [^TerminalScreen screen]
  (let [images (session-images (:messages @state/app-db))]
    (cond (empty? images) (vis/notify! "No pictures in this session" :level :info :ttl-ms 2000)
          (timg/graphical-terminal?) (open-image-viewer! screen images (dec (count images)))
          :else (vis/notify! (str "This terminal cannot show pictures. Press "
                                  (keymap/label-for :open-newest-image)
                                  " to open the newest one.")
                             :level :info
                             :ttl-ms 3000))))

(defn- open-newest-image!
  "C-x a o: open the newest picture of the session in the system viewer."
  []
  (if-let [image (peek (session-images (:messages @state/app-db)))]
    (open-image-externally! (:path image))
    (vis/notify! "No pictures in this session" :level :info :ttl-ms 2000)))

(defn- recording-file
  "Recording `entry` of session `sid` as `{:file :is-temp}`. A file that the person sent
   plays from its local path. A file that the model attached plays in place when the
   gateway runs here and keeps it, else from a downloaded temporary copy."
  [sid {:keys [source path] :as entry}]
  (if (= :user source)
    {:file (or (when path
                 (let [file (java.io.File. (str path))]
                   (when (.isFile file) file)))
               (recordings/fetch-recording! sid entry)
               (throw (ex-info "The gateway has no bytes for this recording" {})))
     :is-temp false}
    (if-let [local (artifact-inspector/reference-local-path entry (vis/gateway-local?))]
      {:file (java.io.File. (str local)) :is-temp false}
      {:file (or (artifact-inspector/materialize-artifact! sid entry)
                 (throw (ex-info "The gateway has no bytes for this recording" {:entry entry})))
       :is-temp true})))

(defn- start-recording!
  [sid entry]
  (voice-output/play-recording! {:title (:filename entry)
                                 :hint (str (keymap/label-for :play-recording) " stops")
                                 :load! #(recording-file sid entry)}))

(defn- pick-recording!
  "The recording that the person picks from `entries`, newest first, or nil."
  [screen entries]
  (:entry (with-dialog-lock #(dlg/list-dialog! screen
                                               "Recordings"
                                               (mapv (fn [entry]
                                                       {:label (:filename entry)
                                                        :description (if (= :user (:source entry))
                                                                       "you sent it"
                                                                       "Vis attached it")
                                                        :entry entry})
                                                     (rseq entries))
                                               {:enter-label "play" :height :content}))))

(defn- play-recording!
  "C-x a p: stop the recording that plays, or play a recording of the session. With more
   than one recording, the person picks one."
  [screen]
  (if (voice-output/recording-playing?)
    (voice-output/stop!)
    (let [db
          @state/app-db

          sid
          (get-in db [:session :id])

          entries
          (recordings/session-recordings (:messages db))]

      (case (count entries)
        0
        (vis/notify! "No recordings in this session" :level :info :ttl-ms 2000)

        1
        (start-recording! sid (first entries))

        (some->> (pick-recording! screen entries)
                 (start-recording! sid))))))

(defn- sent-images
  "The pictures that the person sent in the user messages of `messages`, oldest first."
  [messages]
  (session-images (filterv #(= :user (:role %)) messages)))

(defn- paint-inspector-images!
  [regions]
  (swap! modal-images assoc :own (mapv #(update % :col frame/screen-column) regions))
  (paint-modal-images!))

(defn- inspector-picture-options
  [session-id]
  (when (timg/graphical-terminal?)
    {:thumbnail (artifact-inspector/thumbnail-loader session-id)
     :paint-images! paint-inspector-images!}))

(defn- read-inspector-choice!
  [screen session-id sent]
  (let [{:keys [artifacts error]} (artifact-inspector/fetch-session-artifacts! session-id)]
    (with-dialog-lock #(try (artifact-inspector/show! screen
                                                      (:attachments @state/app-db)
                                                      sent
                                                      artifacts
                                                      error
                                                      (inspector-picture-options session-id))
                            (finally (drop-terminal-images!))))))

(defn- inspect-sent-picture!
  [screen sent row]
  (if (timg/graphical-terminal?)
    (open-image-viewer! screen sent (:index row))
    (open-image-externally! (get-in row [:image :path]))))

(defn- inspect-artifact-row!
  [session-id row]
  ((get {:staged #(inspect-attachment! (:attachment row))
         :sent #(open-image-externally! (get-in row [:image :path]))
         :produced #(open-produced-artifact! session-id row)}
        (:source row)
        (constantly nil))))

(defn- inspector-action!
  [screen session-id sent {:keys [action row]}]
  ((get {:remove #(do (state/dispatch [:remove-attachment (get-in row [:attachment :id])]) true)
         :view #(do (inspect-sent-picture! screen sent row) false)
         :open #(do (inspect-artifact-row! session-id row) false)}
        action
        (constantly false))))

(defn- inspector-step!
  [screen session-id]
  (let [sent
        (sent-images (:messages @state/app-db))

        choice
        (read-inspector-choice! screen session-id sent)]

    (inspector-action! screen session-id sent choice)))

(defn- open-attachment-inspector!
  "Open staged files and session artifacts. Removal returns here."
  [screen]
  (let [session-id (get-in @state/app-db [:session :id])]
    (while (inspector-step! screen session-id))))

(defn- open-automations!
  "Open the Automations view: run one now, pause or resume it, read its runs, create a
   one-time secret or delete it."
  [^TerminalScreen screen]
  (with-dialog-lock #(automations/show! screen)))

(defn- open-table-viewer!
  "Click an inline `vis-table` grid → the whole CSV as a live spreadsheet: page
   through it, move the row/column cursor, sort by a column. The
   transcript only ever paints a PREVIEW of the rows, so the full payload travels
   in the click region's `:table`; this dialog is how the rest of it is read
   without leaving the TUI."
  [^TerminalScreen screen hit]
  (when-let [tbl (:table hit)]
    (when-not (:dialog-open? @state/app-db)
      (with-dialog-lock #(dlg/table-view-dialog! screen tbl))))
  nil)

(defn- screen-size
  "Lanterna size + lazy resize handling. MUST be called with `draw-lock`
   held (or before the render thread is started) because
   `doResizeIfNecessary` reallocates the back buffer."
  ^com.googlecode.lanterna.TerminalSize [^TerminalScreen screen]
  (if-let [new-size (frame/resize! screen)]
    (do (try (frame/refresh! screen)
             (catch NullPointerException _
               ;; Lanterna buffer may have null cells after resize before first
               ;; full render. DELTA is safe because it only touches dirty cells,
               ;; and the full repaint stays armed for the next flush.
               (try (.refresh screen Screen$RefreshType/DELTA) (catch Exception _ nil))))
        new-size)
    (.getTerminalSize screen)))

;; `apply-settings` was retired in favour of
;; `com.blockether.vis.tui.virtual/layout`, which
;; projects ONLY the messages whose viewport interval is non-empty
;; (cold-open of long sessions no longer pays
;; `format-answer-with-thinking` for every off-screen bubble before
;; the first frame). The `:show-timestamps` projection moved into
;; `virtual/project-message`; the loading-bubble swap moved into
;; `virtual/layout`'s pass-2 logic. See `virtual.clj` for the why.
(defn- input-text-rows
  "Compute visible text rows for the input box based on content,
   counting SOFT-WRAPPED visual rows so the box grows as a single
   logical line overflows the box width. Capped between
   `input-min-lines` and `input-max-lines`; beyond the cap the box
   stops growing and `draw-input-box!` scrolls vertically to keep
   the cursor visible."
  ^long [{:keys [lines]} cols]
  (let [text-w
        (render/input-text-w cols)

        n
        (render/input-visual-row-count lines text-w)]

    (min (long input-max-lines) (max (long input-min-lines) n))))

(defn- running-turn-id
  "The gateway id of the turn that runs now, or nil. The agent dock pins to its team."
  [db]
  (when (:loading? db) (:gateway-turn-id db)))

(defn- running-leader
  "The running leader turn for the first row of the agent dock: its start and its live steps."
  [db]
  (when (:loading? db) {:start (:turn-start-ms db) :steps (get-in db [:progress :iterations])}))

(defn- queue-focus-view
  "The C-x e queue focus that the renderer paints, with `:undo?` while a removal can come
   back. Nil without focus, or when the queue is empty and nothing can come back."
  [db]
  (when-let [focus (:queue-focus db)]
    (let [undo? (state/queue-undo-open? db (System/currentTimeMillis))]
      (when (or undo? (seq (:pending-sends db))) (assoc focus :undo? undo?)))))

(defn- queue-input
  "The queue tray input of `db`: the queued rows, the hold, the C-x e focus and the run state.
   `under-team?` when the agent team frame stands directly above the tray."
  [db under-team?]
  {:under-team? under-team?
   :pending (:pending-sends db)
   :paused (:queue-paused db)
   :focus (queue-focus-view db)
   :running? (boolean (and (:loading? db)
                           (not (and (:queue-paused db)
                                     (empty? (get-in db [:progress :iterations]))
                                     (not (:cancelling? db))))))
   :session-id (get-in db [:session :id])})

(def ^:private min-transcript-rows
  "Transcript rows that the agent team frame leaves free above it."
  6)

(defn- composer-geometry
  "One geometry contract for the prompt, attachment rail, and echo boundary."
  [db cols rows]
  (let [;; A subagent session has no prompt and no attachment rail.
        prompt?
        (not (keymap/subagent-session? db))

        text-rows
        (if prompt? (input-text-rows (:input db) cols) 0)

        input-box-h
        (if prompt? (+ text-rows 2 (* 2 (long render/input-pad-y))) 0)

        footer-row
        (- (long rows) (long (footer/rows db)))

        input-top
        (- footer-row input-box-h)

        ;; The attachment rail touches the prompt, so the two read as one control.
        rail-h
        (if prompt? (attachment-rail/rail-height (:attachments db)) 0)

        rail-top
        (- input-top rail-h)

        ;; The echo row sits under the agent dock, directly above the rail.
        echo-row
        (dec rail-top)

        ;; The agent team frame, then the queue frame, sit above the echo row. The team frame
        ;; shows fewer agents, or folds, so the transcript keeps `min-transcript-rows`.
        team-h
        (agent-team/dock-height (get-in db [:session :id])
                                (running-turn-id db)
                                cols
                                (running-leader db)
                                (- echo-row
                                   (long (header/header-rows db))
                                   1
                                   (long min-transcript-rows)
                                   (long (queue-tray/height (queue-input db true) cols))))

        dock-h
        (+ (long team-h) (long (queue-tray/height (queue-input db (pos? (long team-h))) cols)))

        dock-top
        (- echo-row dock-h)]

    {:text-rows text-rows
     :input-box-h input-box-h
     ;; The prompt and its attachment rail. A band sits directly above them, on the
     ;; echo row, and the agent dock moves above the band (`state/band-anchor`).
     :composer-h (+ input-box-h rail-h)
     :input-top input-top
     :rail-top rail-top
     :rail-h rail-h
     :dock-top dock-top
     :dock-h dock-h
     :messages-bottom dock-top
     :footer-row footer-row
     :echo-row echo-row}))

(defn- overlay-locked?
  "True when an F1 help / F2 context modal card or a human-input dialog
   owns the whole screen. While locked, the cheap render fast-paths are
   disabled and the input cursor is hidden — the card is the only
   interactive surface, but the chrome underneath stays painted so the
   input is visible behind the overlay."
  [db]
  (boolean (or (:help-open? db) (:tasks-open? db) (:human-input db) (active-live-dialog-pane db))))

(defn- project-sidebar-locked?
  "Modal cards own the screen; a human-input band only hides an overlapping rail."
  [db cols]
  (boolean (or (:help-open? db)
               (:tasks-open? db)
               (and (:human-input db)
                    (zero? (long (or (:chat-left (projects/geometry db cols 0)) 0)))))))

(def ^:private zen-min-cols
  "The narrowest Zen column. A narrower chat pane keeps its full width."
  60)

(defn- zen-column
  "The Zen mode column of a `cols`-wide chat pane as `[left width]`, or nil.
   Its width is the pane width divided by the golden ratio, and it is centred."
  [db cols]
  (when (get-in db [:settings :zen-mode])
    (let [cols
          (long cols)

          width
          (min cols
               (max (long zen-min-cols)
                    (Math/round (/ (double cols) (/ (+ 1.0 (Math/sqrt 5.0)) 2.0)))))]

      (when (< width cols) [(quot (- cols width) 2) width]))))

(defn- chat-pane
  "The chat pane in screen columns: `{:left :cols}` for the transcript and the prompt,
   and `{:base-left :base-cols}` for the area right of a docked project rail.
   Zen mode narrows the pane to its centred golden ratio column."
  [db cols rows]
  (let [locked?
        (project-sidebar-locked? db cols)

        base-left
        (if locked? 0 (long (or (:chat-left (projects/geometry db cols rows)) 0)))

        base-cols
        (long (if locked? cols (projects/chat-cols db cols)))

        [zen-left zen-cols]
        (zen-column db base-cols)]

    {:left (+ base-left (long (or zen-left 0)))
     :cols (long (or zen-cols base-cols))
     :base-left base-left
     :base-cols base-cols}))

(def ^:private zen-margin-pad
  "Blank cells between a Zen margin picture and the sides of its margin."
  2)

(defn- zen-margin-boxes
  "The Zen margins of a `cols` x `rows` screen that name a file, as `{:key :path :col :row
   :cols :rows}` in screen columns. Settings `:zen-left-image` and `:zen-right-image` name
   the files. Each box stands inside a blank border of its margin. A margin that is too
   small has no box."
  [db cols rows]
  (when (get-in db [:settings :zen-mode])
    (let [{:keys [left base-left base-cols] zen-cols :cols}
          (chat-pane db cols rows)

          pad
          (long zen-margin-pad)

          right
          (+ (long left) (long zen-cols))

          box-h
          (- (long rows) 2)]

      (vec (for [[k x w]
                 [[:zen-left-image base-left (- (long left) (long base-left))]
                  [:zen-right-image right (- (+ (long base-left) (long base-cols)) right)]]

                 :let [box-w
                       (- (long w) (* 2 pad))

                       path
                       (get-in db [:settings k])]
                 :when (and path (>= box-w 4) (>= box-h 2))]

             {:key k :path path :col (+ (long x) pad) :row 1 :cols box-w :rows box-h})))))

(defn- zen-margin-images
  "The Zen margin pictures of a `cols` x `rows` screen as image regions in screen columns.
   Each picture keeps its aspect ratio and is centred in its margin box. A file that is
   no picture shows no image."
  [db cols rows]
  (vec
    (for [{:keys [key path col row] box-w :cols box-h :rows}
          (zen-margin-boxes db cols rows)

          :let [picture
                (timg/picture-file path)]
          :when picture
          :let [fit
                (timg/cell-size {:w (:width picture) :h (:height picture)} box-w box-h)

                pic-cols
                (min (long box-w) (long (:cols fit)))

                pic-rows
                (min (long box-h) (long (:rows fit)))]]

      {:row (+ (long row) (quot (- (long box-h) pic-rows) 2))
       :col (+ (long col) (quot (- (long box-w) pic-cols) 2))
       :img (assoc picture
              :id (str (name key) " " (:path picture))
              :cols pic-cols
              :rows pic-rows)})))

(defn- text-art-width
  "Display columns of one text art `line`, without its colour codes."
  ^long [line]
  (p/display-width (p/strip-sgr line)))

(defn- zen-margin-art
  "The Zen margin text art of a `cols` x `rows` screen as `{:col :row :lines}` in screen
   columns. A text file that is no picture is ASCII art, so every terminal can show it.
   The art keeps its shape and is centred in its margin box. Art larger than its box
   loses its right columns and its bottom lines."
  [db cols rows]
  (vec (for [{:keys [path col row] box-w :cols box-h :rows}
             (zen-margin-boxes db cols rows)

             :when (not (timg/picture-file path))
             :let [art
                   (timg/text-art-file path)]
             :when art
             :let [lines
                   (vec (take box-h (:lines art)))

                   art-cols
                   (min (long box-w) (long (reduce max 0 (map text-art-width lines))))]]

         {:row (+ (long row) (quot (- (long box-h) (count lines)) 2))
          :col (+ (long col) (quot (- (long box-w) art-cols) 2))
          :lines (mapv #(p/ansi-truncate-cols % box-w) lines)})))

(defn- paint-zen-art!
  "Paint the Zen margin text art in muted ink. Colour codes in the art pick theme colours."
  [screen cols rows db]
  (when-let [arts (seq (zen-margin-art db cols rows))]
    (binding [frame/*column-offset* 0]
      (let [g (frame/surface-graphics screen cols rows)]
        (doseq [{:keys [col row lines]} arts
                [i line] (map-indexed vector lines)]

          (ansi/paint-line! g col (+ (long row) (long i)) line t/dialog-hint t/terminal-bg))))))

(defn- frame-image-regions
  "The pictures of one frame in screen columns: the transcript `placements` that show in
   the band from `messages-top` to `messages-bottom`, then the Zen margin pictures of a
   `screen-cols` x `rows` screen. Native image layers cannot clip behind an overlay rail,
   so no picture starts under it."
  [db screen-cols rows placements messages-top messages-bottom]
  (let [rail-width (long (or (:width (projects/geometry db screen-cols rows)) 0))]
    (->> (zen-margin-images db screen-cols rows)
         (into (mapv #(update % :col frame/screen-column)
                     (fitting-image-placements placements messages-top messages-bottom)))
         (filterv #(>= (long (:col %)) rail-width)))))

(defn- project-sidebar-key-allowed?
  "Keep sidebar help keys available to dismiss help while other rail actions are locked."
  [db cols key]
  (or (not (project-sidebar-locked? db cols)) (and (:help-open? db) (projects/help-key? db key))))

(defn- task-output
  "The output lines of Task `id` for the log viewer, or one line that says why there are none."
  [sid id]
  (try (let [lines (vis/task-log sid id)]
         (cond (nil? lines) ["This task keeps no output."]
               (empty? lines) ["No output yet."]
               :else lines))
       (catch Exception e
         [(str "Could not read the output: " (or (ex-message e) (str e)))])))

(defn- show-background-tasks!
  "Open the background list (C-x b b) or its stop all question (C-x b s) when the
   session has background work. Enter on a row opens its view, else the output of its
   Task, which follows the newest line."
  [screen confirm?]
  (when (state/background-task-dock @state/app-db)
    (let [[op a b] (background-popover/show! screen confirm?)]
      (case op
        :open (state/dispatch [:live-view-reopen a])
        :log (let [id (get b "id")
                   fetch #(task-output a id)]
               (dlg/log-view-dialog! screen (background-popover/label b) (fetch)
                                     :refresh-fn fetch :tail? true :poll-ms 1000))
        nil))))

(defn- paint-agent-dock!
  "Paint the agent team frame of the session at `dock-top`, then the queue frame under it.
   `dock-h` is the height of both from `composer-geometry`, or nil for no limit."
  [g db dock-top dock-h cols]
  (let [sid (get-in db [:session :id])
        turn-id (running-turn-id db)
        leader (running-leader db)
        ;; The team frame takes what the tray, touching it, leaves of `dock-h`.
        max-lines (when dock-h (- (long dock-h) (long (queue-tray/height (queue-input db true) cols))))
        team-h (agent-team/dock-height sid turn-id cols leader max-lines)]
    (agent-team/draw-dock! g sid turn-id dock-top cols leader max-lines)
    (let [queue-top (+ (long dock-top) (long team-h))]
      (queue-tray/draw! g (queue-input db (pos? (long team-h))) queue-top cols))))

(defn- session-band-anchor
  "`state/band-anchor` with the painter that puts the agent dock directly above a band."
  [db]
  (let [cols (long (or (get-in db [:layout :cols]) 80))
        anchor (state/band-anchor db)]
    (assoc anchor
      :paint-dock! (fn [g top]
                     (paint-agent-dock! g db top (:dock-h anchor) cols)))))

(defn- frame-band-top
  "First row of the human-input or Live View band that a full frame paints, or nil."
  [db cols rows content-top prompt-h]
  (if-let [form (:human-input db)]
    (first (hi/band-rows cols rows form content-top prompt-h))
    (when-let [panes (viewer-panes db)]
      (first (lv/band-rows cols rows panes content-top prompt-h)))))

(defn- paint-attachment-rail!
  "Paint the attachment rail at `rail-top`, directly above the prompt."
  [g db rail-top cols]
  (attachment-rail/draw! g
                         (:attachments db)
                         rail-top
                         cols
                         {:focused? (:attachment-focus? db) :focused-index (:attachment-index db)}))

(defn- paint-composer!
  "Paint the prompt and return its cursor, or nil in a subagent session, which has no prompt."
  ^TerminalPosition [g db input input-top text-rows cols]
  (when-not (keymap/subagent-session? db)
    (let [[cx cy] (render/draw-input-box! g input input-top text-rows cols nil)]
      (TerminalPosition. (int cx) (int cy)))))

(defn- draw-bottom-chrome!
  "Paint the bottom screen chrome — attachment rail, composer, echo area, and
   footer — then place the text cursor. The full-frame path invokes these same
   painters as separate GridLayout children; this helper remains the focused
   test/modal entry point."
  [^TerminalScreen screen g db
   {:keys [input input-top dock-top dock-h rail-top text-rows cols now-ms echo-row footer-row
           slash-suggestions slash-command-index]}]
  (paint-agent-dock! g db dock-top dock-h cols)
  (paint-attachment-rail! g db rail-top cols)
  (let [cursor (paint-composer! g db input input-top text-rows cols)]
    (footer/draw-echo-area! g db echo-row cols now-ms)
    (footer/draw-footer! g db footer-row cols now-ms)
    (when-not (:human-input db)
      (render/draw-slash-command-suggestions! g
                                              slash-suggestions
                                              input-top
                                              cols
                                              slash-command-index))
    (if (overlay-locked? db) (frame/set-cursor! screen nil) (frame/set-cursor! screen cursor))))

(defn- tab-content-loading?
  "True when the ACTIVE tab is still hydrating/building with an EMPTY transcript
   — a freshly focused pending tab or an optimistic 'Starting…' new session. A
   real turn always carries the user's message, so this never fires
   mid-conversation. Drives the in-content loading spinner."
  [db]
  (and (:loading? db)
       (empty? (:messages db))
       ;; A brand-new session whose env is still building carries `:build-id` on
       ;; its active tab entry (`:init-building-tab` / `:open-building-tab`; cleared
       ;; by `:bind-built-session`). That is creation, not hydration, so show the
       ;; empty transcript rather than a "Loading session…" spinner. Existing
       ;; sessions hydrating on focus (`:pending?`/`:session-id`, no build-id)
       ;; still spin.
       (let [active-id (or (:active-tab-id db) (:id (some #(when (:active? %) %) (:tabs db))))]
         (not (some #(and (= (:id %) active-id) (:build-id %)) (:tabs db))))))

(defn- paint-content-loading!
  "Center an animated spinner + 'Loading session…' in the transcript band while
   a freshly focused tab hydrates, so switching to a not-yet-loaded tab shows
   motion inside the tab content instead of a blank void. Caller holds
   `draw-lock`."
  [g cols messages-top messages-bottom now-ms]
  (let [messages-top
        (long messages-top)

        messages-bottom
        (long messages-bottom)

        row
        (max messages-top (quot (+ messages-top messages-bottom) 2))

        label
        (str (render/spinner-frame (long now-ms)) "  Loading session…")]

    (p/set-colors! g t/text-fg t/terminal-bg)
    (p/put-str! g 0 row (p/center-text label (long cols)))))

(def ^:private tab-session-keys
  "The keys of a resumed session that its tab keeps. A launch with `--session-id` and an opened
   tab keep the same keys, so a subagent session opened at launch also knows its parent."
  [:id :status :current-turn-id :history-cursor :archived-at :group-id :runtime-id :agent])

(defn- paint-agent-wait!
  "Paint why the subagent session of `db` did not start, such as `Waiting for a7`, on the last
   transcript row. Its leader gives it work, so its empty transcript has nothing else to say.
   Caller holds `draw-lock`."
  [g db cols messages-bottom]
  (when-let [line (and (empty? (:messages db))
                       (get-in db [:session :agent :parent-id])
                       (agent-team/wait-line (get-in db [:session :id])))]
    (p/set-colors! g t/dialog-hint t/terminal-bg)
    (p/put-str! g
                render/MESSAGE_MARGIN_LEFT
                (- (long messages-bottom) (long render/MESSAGE_MARGIN_BOTTOM) 1)
                (p/ellipsize line (max 0 (- (long cols) (long render/MESSAGE_SIDE_PAD)))))))

(defn- progress-live-runs
  "Project active views only when their receipt has not landed on an earlier turn. Held
   apps join too: their rows land only when the block ends (#429)."
  [db]
  ;; The receipt scan walks every message, so it runs only when a live view exists.
  (let [live-views
        (:live-views db)

        earlier-view-ids
        (if (seq live-views)
          (into #{} (mapcat #(map :view-id (:runs %))) (butlast (:messages db)))
          #{})]

    (into (mapv lv/transcript-run
                (remove #(or (lv/dormant? %) (contains? earlier-view-ids (lv/view-id %)))
                  live-views))
          (keep render/app-run)
          (vals (:app-views db)))))

(def ^:private side-canvas-moving? (volatile! false))

(defn- paint-side-areas!
  "Paint the live side panel and the project rail, then fade the areas without the keyboard.
   Record each pass end in `post-marks`."
  [^TerminalScreen screen db live-panel cols rows screen-cols messages-top messages-bottom now-ms
   post-marks]
  (vreset! side-canvas-moving? false)
  (let [panel-box
        (when-let [{:keys [left width is-docked panes app]} live-panel]
          (let [left (if is-docked cols left)
                top (if is-docked 0 messages-top)
                height (if is-docked rows (- (long messages-bottom) (long messages-top)))
                g (frame/surface-graphics screen (+ (long left) (long width)) rows)]

            (if app
              (do (paint-app-pane! screen g db app left top width height)
                  (let [{:keys [state geom]} (current-app-pane)]
                    (vreset! side-canvas-moving? (boolean (app-surface/canvas-moving? state geom)))))
              (let [geom (lv/paint-panel! g left top width height panes (:live-panel db) now-ms)]
                (vreset! side-canvas-moving? (:canvas-moving? geom))
                (when (not= (:selected geom) (get-in db [:live-panel :selected]))
                  (state/dispatch [:live-panel-select (:selected geom)]))))
            {:col (frame/screen-column left) :row top :width width :height height}))]
    (vswap! post-marks assoc :panel (System/nanoTime))
    (let [rail-db (if (project-sidebar-locked? db screen-cols)
                    (assoc-in db [:project-sidebar :open?] false)
                    db)
          rail-cursor (binding [frame/*column-offset* 0]
                        (projects/paint! (frame/surface-graphics screen screen-cols rows)
                                         rail-db
                                         screen-cols
                                         rows))]

      (reset! painted-rail (projects/paint-inputs rail-db screen-cols rows now-ms))
      (when-not (project-sidebar-locked? db screen-cols)
        (when-let [{:keys [width]} (projects/geometry db screen-cols rows)]
          ;; The rail's inline add field owns the caret while it is open; otherwise
          ;; the rail hides a chat cursor it would paint over.
          (if rail-cursor
            (binding [frame/*column-offset* 0]
              (frame/set-cursor! screen rail-cursor))
            (when-let [^TerminalPosition cursor (.getCursorPosition screen)]
              (when (or (get-in db [:project-sidebar :focused?])
                        (< (.getColumn cursor) (long width)))
                (.setCursorPosition screen nil)))))))
    (vswap! post-marks assoc :rail (System/nanoTime))
    ;; The areas without the keyboard fade, so the focused area stands out. A modal
    ;; card owns the screen and keeps its colours.
    (when-not (overlay-locked? db)
      (fade-unfocused-areas! screen
                             db
                             screen-cols
                             rows
                             (if (project-sidebar-locked? db screen-cols)
                               0
                               (long (or (:width (projects/geometry db screen-cols rows)) 0)))
                             panel-box))
    (vswap! post-marks assoc :fade (System/nanoTime))))

(defn- render-frame-content!
  "Draw one frame: background, messages area (bubbles), input box,
   echo-area row, and two unboxed footer rows.

   Returns the layout map `{:total-h, :inner-h, :cols, :rows}` so the
   render thread can publish it back into app-db for the input thread's
   scroll handlers. `apply-settings` runs ONCE here and feeds both the
   layout calculation and the actual draw - the old code path computed
   it twice per frame, which doubled cost on long traces."
  [^TerminalScreen screen cols rows
   {:keys [messages input progress loading? cancelling? turn-start-ms settings slash-command-index]
    :as db} now-ms]
  (let [now-ms
        (long now-ms)

        screen-cols
        (long cols)

        cols
        (long (:cols (chat-pane db cols rows)))

        ;; A docked side panel takes its columns from the chat; an overlay keeps them.
        live-panel
        (live-panel-layout db cols)

        cols
        (long (if (:is-docked live-panel) (:chat-cols live-panel) cols))

        rows
        (long rows)

        frame-start-ns
        (System/nanoTime)

        g
        (frame/surface-graphics screen cols rows)

        {:keys [^long text-rows ^long input-box-h ^long composer-h ^long rail-h ^long dock-h]}
        (composer-geometry db cols rows)

        paint-context
        (volatile! {})

        root-frame
        (frame/layout cols
                      rows
                      {:header (header/header-rows db)
                       :dock dock-h
                       :attachments rail-h
                       :composer input-box-h
                       :footer (footer/rows db)}
                      (into {}
                            (map (fn [section-id]
                                   [section-id
                                    (fn [graphics component]
                                      (when-let [paint-section (get @paint-context section-id)]
                                        (paint-section graphics component)))])
                                 frame/section-order)))

        section-bounds
        (into {}
              (map (fn [[section-id component]]
                     [section-id (frame/bounds component)]))
              (:sections root-frame))

        header-top
        (get-in section-bounds [:header :row])

        footer-row
        (get-in section-bounds [:footer :row])

        ;; `GridLayout` owns the one-row gap below the header and gives every
        ;; section painter its measured origin.
        messages-top
        (get-in section-bounds [:transcript :row])

        messages-bottom
        (+ messages-top (get-in section-bounds [:transcript :rows]))

        echo-row
        (get-in section-bounds [:echo :row])

        dock-top
        (get-in section-bounds [:dock :row])

        ;; A human-input or Live View band covers the dock's rows; the dock moves
        ;; directly above that band. The band never climbs over those rows.
        band-content-top
        (+ (long messages-top) dock-h)

        band-top
        (when (pos? dock-h) (frame-band-top db cols rows band-content-top composer-h))

        rail-top
        (get-in section-bounds [:attachments :row])

        input-top
        (get-in section-bounds [:composer :row])

        ;; Single source of truth for the gutter math lives in `render.clj`
        ;; (`MESSAGE_SIDE_PAD`). Reference it directly; do
        ;; NOT inline a literal here. Two layers disagreeing by even
        ;; one column makes `format-iteration-entry` size labels for
        ;; one bubble-w while `draw-chat-bubble!` paints into a
        ;; different bubble-w - right-aligned labels (`BLOCK 3`,
        ;; `✓ 3ms`, `FINAL ANSWER`) wrap onto two lines from the
        ;; mismatch. Use the const, never the value.
        bubble-w
        (max 1 (- cols (long render/MESSAGE_SIDE_PAD)))

        inner-h
        (max 0 (- messages-bottom messages-top 2))

        ;; top + bottom margins
        ;; Derive the concrete layout offset from the `:scroll` variant. nil
        ;; = FOLLOW settled at the bottom (auto-bottom, never anchored); a
        ;; number = parked or mid-ease. `prev-max-s` from the previously
        ;; published layout is good enough to tell "settled" from "easing".
        prev-max-s
        (max 0 (- (long (or (:total-h (:layout db)) inner-h)) inner-h))

        messages-scroll
        (scroll/layout-offset (:scroll db) prev-max-s)

        ;; `:viewport-rows` lets the live progress bubble truncate its
        ;; iteration trace to what actually fits on screen instead of
        ;; formatting all 15-of-N iterations every spinner tick. Off-screen
        ;; iterations collapse under the existing `PROGRESS HISTORY`
        ;; toggle; clicking it expands the full trace on demand.
        progress-extra
        {:agent-name (get-in db [:workspace "agent_name"])
         :now-ms now-ms
         :turn-start-ms turn-start-ms
         :cancelling? (boolean cancelling?)
         :viewport-rows inner-h
         :live-title (lv/watching-title (:live-views db))
         :live-runs (progress-live-runs db)}

        ;; Single virtualized layout pass: cheap height estimate for
        ;; every message, full projection + real height ONLY for
        ;; messages whose viewport interval is non-empty. The
        ;; resulting `:total-h` feeds the scrollbar geometry +
        ;; gets published into app-db so input-thread scroll handlers
        ;; have an accurate ceiling.
        layout-start-ns
        (System/nanoTime)

        layout
        (virtual/layout (held-app-messages messages db)
                        bubble-w
                        settings
                        messages-scroll
                        inner-h
                        {:progress progress :loading? loading? :progress-extra progress-extra}
                        {:session-id (get-in db [:session :id])
                         :detail-expansions (:detail-expansions db)
                         ;; Previous frame's cumulative offsets let `layout`
                         ;; anchor the scroll to the message that was at the
                         ;; top of the viewport, so estimate->real height
                         ;; corrections (which move `total-h`) don't lurch the
                         ;; viewport / scrollbar thumb mid-scroll.
                         :prev-offsets (get-in db [:layout :offsets])
                         :prev-row-anchors (get-in db [:layout :row-anchors])
                         :running-turn-id (running-turn-id db)})

        layout-end-ns
        (System/nanoTime)

        ;; Persist the anchor-corrected scroll so the input thread's
        ;; wheel/drag math and the next layout share the same offset.
        ;; nil = auto-bottom (never written back). Skip the dispatch
        ;; when unchanged to avoid churning render versions. Pass the
        ;; delta so an in-flight scroll animation's target re-anchors
        ;; with the offset (otherwise leaving auto-bottom lurches).
        anchored-scroll
        (:anchored-scroll layout)

        _
        (when (and (some? anchored-scroll)
                   (some? messages-scroll)
                   (not= anchored-scroll messages-scroll))
          (state/dispatch [:reanchor-scroll anchored-scroll
                           (- (long anchored-scroll) (long messages-scroll))]))

        total-h
        (long (:total-h layout))

        text-top
        (+ messages-top (long render/MESSAGE_MARGIN_TOP))

        transcript-selectable-ranges
        (bubble-selectable-ranges layout text-top inner-h cols)

        transcript-bubble-copy-regions
        (bubble-copy-regions layout
                             messages
                             text-top
                             inner-h
                             cols
                             settings
                             {:session-id (get-in db [:session :id])
                              :detail-expansions (:detail-expansions db)})

        transcript-disclosure-copy-regions
        (disclosure-copy-regions layout text-top inner-h cols)

        input-selectable-ranges
        (input-selectable-ranges input-top text-rows cols)

        selectable-ranges
        (into transcript-selectable-ranges input-selectable-ranges)

        slash-suggestions
        (slash-suggestions-for-db screen db)

        ;; F2 context panel snapshot ({:tasks :facts}) — derived once here (like
        ;; slash-suggestions) from the active session's cache, refreshed at each
        ;; turn end. The paint body just reads it; no inline let, no DB hit.
        ctx-snapshot
        (get-in db [:ctx-by-session (get-in db [:session :id])] {:tasks {} :facts {} :archived {}})

        ;; Collector for inline-image placements. `draw-messages-area!` conj's
        ;; the exact painted position of each expanded `vis-image` row here;
        ;; the post-refresh graphics pass drains it below.
        image-sink
        (atom [])

        ;; Copy regions, selectable ranges and suggestions above are paint work
        ;; that no sub-phase timed; `:regions-ms` names them in a slow-frame warning.
        regions-end-ns
        (System/nanoTime)]

    (render/fill-background! g cols rows)
    ;; The remaining paint passes live in ONE `let` so each phase-end timestamp
    ;; is a real binding; `log-slow-frame!` then splits the opaque `:paint-ms`
    ;; into `:messages-ms` / `:chrome-ms` / `:capture-ms` / `:post-ms` (see
    ;; `paint-phase-detail`) so a stutter warning names the pass that regressed
    ;; instead of one lumped paint number (issue #24 lived in `messages`).
    (let [;; Messages area draws FIRST. It opens a new click-region staging
          ;; Stage click regions and publish them only after the whole frame is painted, so
          ;; input always sees one complete frame. Time message-region work separately.
          cursor-position
          (volatile! nil)

          _
          (vreset! paint-context
                   {:transcript
                    (fn [graphics _]
                      (binding [render/*image-placements* image-sink]
                        (render/draw-messages-area! graphics
                                                    layout
                                                    messages-top
                                                    messages-bottom
                                                    cols
                                                    (get-in db [:workspace "agent_name"])))
                      (if (tab-content-loading? db)
                        (paint-content-loading! graphics cols messages-top messages-bottom now-ms)
                        (paint-agent-wait! graphics db cols messages-bottom)))
                    :header (fn [graphics _]
                              (header/draw-header! graphics db header-top cols))
                    :dock (fn [graphics _]
                            (when-not band-top (paint-agent-dock! graphics db dock-top dock-h cols)))
                    :attachments (fn [graphics _]
                                   (paint-attachment-rail! graphics db rail-top cols))
                    :composer (fn [graphics _]
                                (vreset!
                                  cursor-position
                                  (paint-composer! graphics db input input-top text-rows cols)))
                    :echo (fn [graphics _]
                            (footer/draw-echo-area! graphics db echo-row cols now-ms))
                    :footer (fn [graphics _]
                              (footer/draw-footer! graphics db footer-row cols now-ms))})

          ;; Messages paint first because they start click-region staging. Every
          ;; surface is nevertheless invoked through its laid-out GUI2 component.
          messages-start-ns
          (System/nanoTime)

          _
          (frame/paint! g root-frame :transcript)

          messages-end-ns
          (System/nanoTime)

          _
          (frame/paint! g root-frame :header)

          _
          (doseq [section-id [:dock :attachments :composer :echo :footer]]
            (frame/paint! g root-frame section-id))

          _
          (when-not (:human-input db)
            (render/draw-slash-command-suggestions! g
                                                    slash-suggestions
                                                    input-top
                                                    cols
                                                    slash-command-index))

          _
          (if (overlay-locked? db)
            (frame/set-cursor! screen nil)
            (frame/set-cursor! screen @cursor-position))

          ;; Publish chrome regions atomically. Capture screen cells only during selection;
          ;; mouse events force a fresh frame before those cells are consumed.
          overlay-geom
          (when (:tasks-open? db)
            (components/context-overlay! g
                                         cols
                                         rows
                                         ctx-snapshot
                                         (:ctx-scroll db)
                                         (:expanded-facts db)))

          overlay-selectable-ranges
          (:selectable-ranges overlay-geom)

          sel
          (:mouse-selection db)

          overlay-sel?
          (= :overlay (:source sel))

          need-cells?
          (boolean sel)

          ;; F2 context panel (W3) is painted by the `overlay-geom` binding ABOVE
          ;; this `screen-cells` capture, so its text lands in the back buffer in
          ;; time to be copyable. The panel used to paint LAST (after capture),
          ;; which is exactly why its cells were never selectable.
          ;; The 10k-cell capture is the OTHER known-heavy full-frame pass, so
          ;; bracket it with its own timestamps for a `:capture-ms` phase.
          capture-start-ns
          (System/nanoTime)

          screen-cells
          (when need-cells? (capture-screen-cells screen cols rows))

          capture-end-ns
          (System/nanoTime)

          viewport
          (if overlay-sel?
            {:viewport-top 0 :eff-scroll 0}
            {:viewport-top text-top :eff-scroll (:eff-scroll layout)})

          ;; End times of the post passes, so a slow `post` names its pass.
          post-marks
          (volatile! {})]

      (when overlay-geom
        (when (not= (:max-scroll overlay-geom) (:ctx-scroll-max db))
          (state/dispatch [:set-ctx-scroll-max (:max-scroll overlay-geom)])))
      (when sel
        (paint-selection! screen
                          sel
                          cols
                          rows
                          (if overlay-sel?
                            overlay-selectable-ranges
                            (selectable-ranges-for-source (:source sel)
                                                          transcript-selectable-ranges
                                                          input-selectable-ranges))
                          viewport))
      ;; Inline highlight of in-session search hits. Runs AFTER
      ;; the main paint and AFTER mouse-selection overlay so a search
      ;; hit inside an actively-selected range still shows reverse
      ;; (the modifier is idempotent — stacking it doesn't double-flip).
      (paint-search-hits! screen layout text-top inner-h cols db)
      ;; Find bar (top-right overlay) + its prev/next/close click regions.
      ;; While the bar is ACTIVE it owns the keyboard, so the terminal cursor
      ;; moves INTO its query field — overriding the prompt-input placement
      ;; from `draw-bottom-chrome!` above. The prompt's logical cursor state
      ;; is untouched while searching, so closing the bar restores the cursor
      ;; to exactly where it sat in the input box.
      (when-let [[sx sy] (paint-search-bar! g cols text-top db)]
        (when-not (overlay-locked? db) (frame/set-cursor! screen (TerminalPosition. sx sy))))
      (paint-toasts! screen g cols text-top messages-bottom)
      ;; The jump chip follows parked intent, not transient FOLLOW easing.
      (paint-jump-bottom! g
                          cols
                          messages-bottom
                          (max 0 (- total-h (long inner-h)))
                          layout
                          inner-h
                          db)
      ;; Shortcut help paints LAST, on top of everything. It
      ;; registers its dedicated close-button click region, which commit-frame!
      ;; below publishes so the locked-overlay mouse branch can dismiss on click.
      (when (:help-open? db)
        (let [help-geom (components/help-overlay! g cols rows (:help-scroll db))]
          (when (not= (:max-scroll help-geom) (:help-scroll-max db))
            (state/dispatch [:set-help-scroll-max (:max-scroll help-geom)]))))
      ;; A human-input request is a TRANSIENT band, not a modal: the band
      ;; takes over the prompt's rows and grows upward over the transcript, never
      ;; past the first message row, so the operator still sees WHAT they are
      ;; answering. It paints last and owns the text cursor while it is open.
      (when-let [human-form (:human-input db)]
        (if-let [pos (hi/paint! g
                                cols
                                rows
                                human-form
                                band-content-top
                                composer-h
                                (count (:human-input-queue db)))]
          (frame/set-cursor! screen pos)
          (frame/set-cursor! screen nil)))
      ;; Only an explicitly opened viewer paints the transient. Live events and
      ;; transcript ownership never open it, and a human-input form takes priority.
      (when-not (:human-input db)
        (when-let [geom (lv/paint! g
                                   cols
                                   rows
                                   (viewer-panes db)
                                   band-content-top
                                   composer-h
                                   (System/currentTimeMillis))]
          (state/dispatch [:live-view-painted (:view-id geom) geom])
          ;; The frame that painted the log asks for the record page it is still
          ;; missing; the page that lands repaints and asks for the next one.
          (fill-live-log!)
          (when (:is-log-search geom) (.setCursorPosition screen (:cursor geom)))))
      ;; The agent dock goes ABOVE the band, never between the band and the prompt.
      (when band-top (paint-agent-dock! g db (- (long band-top) dock-h) dock-h cols))
      (vswap! post-marks assoc :overlays (System/nanoTime))
      ;; The side panel spans the whole height when docked; an overlay covers only
      ;; the transcript rows, so the composer stays usable.
      (paint-side-areas! screen
                         db
                         live-panel
                         cols
                         rows
                         screen-cols
                         messages-top
                         messages-bottom
                         now-ms
                         post-marks)
      ;; The rail and the side panel paint over the window corner, so the global card
      ;; paints again on top of them.
      (paint-global-toast! screen
                           (:global (toast-cards screen cols text-top messages-bottom))
                           false)
      (.commitFrame interactions/hit-map)
      ;; Vim-style jump-label overlay for disclosures (C-x t). Painted AFTER
      ;; the commit so `interactions/hit-map` holds this frame's fresh toggle regions and
      ;; each letter badge lands on the chevron the user sees. No-op when off.
      (render/draw-detail-labels! g (:detail-labels-active? db) (:detail-labels db))
      (when-let [{:keys [state geom]} (live-dialog-overlay (assoc db :layout {:cols cols :rows rows}))]
        (binding [interactions/hit-map (interactions/create-hit-map)]
          (app-surface/paint-dialog-overlay! g state geom))
        (frame/set-cursor! screen nil))
      (when-not *skip-frame-refresh?*
        (let [refresh-start-ns (System/nanoTime)]
          (frame/refresh! screen)
          (let [frame-end-ns (System/nanoTime)
                total-ms (nanos->ms frame-start-ns frame-end-ns)]

            (record-frame-phases!
              {:path "full"
               :total-ms total-ms
               :setup-ms (nanos->ms frame-start-ns layout-start-ns)
               :layout-ms (nanos->ms layout-start-ns layout-end-ns)
               :paint-ms (nanos->ms layout-end-ns refresh-start-ns)
               ;; Sub-paint phase split: a regression names its own
               ;; pass instead of hiding in :paint-ms (issue #24).
               :regions-ms (nanos->ms layout-end-ns regions-end-ns)
               :messages-ms (nanos->ms messages-start-ns messages-end-ns)
               :chrome-ms (nanos->ms messages-end-ns capture-start-ns)
               :capture-ms (nanos->ms capture-start-ns capture-end-ns)
               :post-ms (nanos->ms capture-end-ns refresh-start-ns)
               :overlays-ms (nanos->ms capture-end-ns (:overlays @post-marks))
               :panel-ms (nanos->ms (:overlays @post-marks) (:panel @post-marks))
               :rail-ms (nanos->ms (:panel @post-marks) (:rail @post-marks))
               :fade-ms (nanos->ms (:rail @post-marks) (:fade @post-marks))
               :refresh-ms (nanos->ms refresh-start-ns frame-end-ns)
               :cols cols
               :rows rows
               ;; "What is rendered" cardinalities that drive paint
               ;; cost - a copy-region/image spike names itself.
               :messages (count messages)
               :visible (count (:visible layout))
               :copy-regions (+ (count transcript-bubble-copy-regions)
                                (count transcript-disclosure-copy-regions))
               :images (count @image-sink)
               :total-h total-h})))
        ;; Inline images ride the terminal's graphics layer, which Lanterna
        ;; doesn't model. Draw them AFTER the delta so they sit on top of the
        ;; blank cells the renderer reserved for each expanded `vis-image`.
        ;; `draw-messages-area!` recorded the EXACT painted position of each
        ;; image row into `image-sink`; only those whose full box fits the
        ;; viewport are placed.
        (if (overlay-locked? db)
          ;; F1 help / F2 context modal cards own the screen — drop the
          ;; graphics-layer images so they don't paint over the overlay.
          (drop-terminal-images!)
          ;; A band moves the agent dock up over the transcript; no image may
          ;; cover the dock.
          (paint-terminal-images! (frame-image-regions
                                    db
                                    screen-cols
                                    rows
                                    @image-sink
                                    messages-top
                                    (if band-top (- (long band-top) dock-h) messages-bottom)))))
      {:cols cols
       :screen-cols screen-cols
       :chat-left (long frame/*column-offset*)
       ;; The prompt box's LIVE height: an in-session band (a transient, the C-x
       ;; hydra, a human-input form) is anchored directly above it, so it has to
       ;; know how tall the editor grew.
       :input-h composer-h
       ;; The agent dock's height: every band keeps these rows above it for the dock.
       :dock-h dock-h
       :rows rows
       :total-h total-h
       :inner-h inner-h
       :messages-top messages-top
       :text-top text-top
       :eff-scroll (:eff-scroll layout)
       :heights (:heights layout)
       :offsets (:offsets layout)
       :row-anchors (:row-anchors layout)
       :visible (:visible layout)
       :inline-live-ids (render/owned-live-view-ids (:iterations progress)
                                                    (:live-runs progress-extra))
       ;; Did this frame place any inline terminal images? Carried for downstream
       ;; state; both the full and scroll paths now re-place images (transmit-once
       ;; + placement), so this no longer forces a full frame.
       :has-images? (boolean (seq @image-sink))
       :screen-cells screen-cells
       :selectable-ranges selectable-ranges
       :transcript-selectable-ranges transcript-selectable-ranges
       :transcript-bubble-copy-regions transcript-bubble-copy-regions
       :transcript-disclosure-copy-regions transcript-disclosure-copy-regions
       :input-selectable-ranges input-selectable-ranges
       :overlay-selectable-ranges overlay-selectable-ranges})))

(defn- render-frame!
  "Paint the chat in its local surface and the project rail in screen coordinates.
   The Zen column leaves margins at its sides, blank or with their text art."
  [screen cols rows db now-ms]
  (let [{:keys [left base-left base-cols]} (chat-pane db cols rows)]
    (when (not= left base-left)
      (binding [frame/*column-offset* base-left]
        (let [g (frame/surface-graphics screen base-cols rows)]
          (p/clear-styles! g)
          (p/set-colors! g t/text-fg t/terminal-bg)
          (p/fill-rect! g 0 0 base-cols rows)))
      (paint-zen-art! screen cols rows db))
    (binding [frame/*column-offset* left]
      (render-frame-content! screen cols rows db now-ms))))

(defn- repaint-chat-frame!
  "Repaint the full chat frame (background, transcript, working-area outline,
   input, footer) into the screen back-buffer using the CURRENT theme, WITHOUT
   flushing to the terminal. Modal dialogs run their own blocking loop while
   holding `draw-lock`, so the render thread is parked and the area behind /
   around the dialog is frozen on the theme that was active when the dialog
   opened. Calling this after a live theme change repaints that background with
   the new colors; the dialog's next `.refresh` pushes background + chrome as a
   single delta (no flicker). Best-effort — never throws into the modal loop."
  [^TerminalScreen screen]
  (try (binding [*skip-frame-refresh?* true]
         (let [size (or (frame/resize! screen) (.getTerminalSize screen))
               cols (.getColumns size)
               rows (.getRows size)]

           (render-frame! screen cols rows @state/app-db (System/currentTimeMillis))))
       (catch Throwable _ nil)))

(defn- open-settings-modal!
  "Open Settings: the one hub for everything configurable, providers included.

   Its own callbacks (`:provider-add`, `:provider-transient`, `:mcp-add`,
   `:mcp-action`) run
   from INSIDE the settings dialog loop, which already holds `draw-lock` via
   `with-dialog-lock`; so neither this nor they may re-grab the lock.
   Top-level callers (command palette, C-x o) wrap it in
   `with-dialog-lock` themselves. Live `:on-change` and the returned value
   both dispatch `:update-settings`, so a tweak applies whether the user
   edits a row or just closes. Repaints the chat frame so a live theme change
   shows immediately.

   `focus-section` parks the cursor on one section label: the palette's MCP
   entry opens Settings on `MCP servers` and its Providers entry on
   `Providers`, where every provider row runs its OWN transient inside the
   settings frame and the `:mcp-add` / `:provider-add` header buttons add a new entry.

   `target` opens one Project, Group or Session target instead. `context-session-id`
   names the session whose more specific settings lock the rows they decide. A locked
   inherited row opens the settings that decide it with `:open-settings` (#373).
   Returns nil."
  ([^TerminalScreen screen] (open-settings-modal! screen nil))
  ([^TerminalScreen screen focus-section]
   (open-settings-modal! screen focus-section nil (get-in @state/app-db [:session :id])))
  ([^TerminalScreen screen focus-section {:keys [scope target-id label]} context-session-id]
   (let [open-settings
         (fn [target]
           (open-settings-modal! screen nil target context-session-id))

         mcp-callbacks
         {:mcp-add (fn [{:keys [g region]}]
                     (mcp/save-server! screen g region nil))
          ;; One verb the server's transient fired — the manager runs
          ;; it IN THAT SAME BAND (its own frame handle comes back
          ;; here) and reports its own failures; Settings just reloads.
          :mcp-action (fn [{:keys [server action g region]}]
                        (mcp/run-action! screen g region server action))
          ;; A models row adds a model as a provider band, then a models band.
          :choose-model (fn [g region title]
                          (provider/choose-model-transient! screen g region title))
          :open-settings open-settings
          :context-session-id context-session-id}]

     (if (and scope (not= "global" (str scope)))
       (dlg/settings-dialog! screen
                             {}
                             (assoc mcp-callbacks
                               :settings-target
                               {:scope scope :target-id (str target-id) :label label}))
       (do (when-let [s (dlg/settings-dialog!
                          screen
                          (:settings @state/app-db)
                          (merge mcp-callbacks
                                 {:focus-section focus-section
                                  ;; Machine settings always read the open session's rows.
                                  :context-session-id (or context-session-id
                                                          (get-in @state/app-db [:session :id]))
                                  ;; Adding a provider is a BAND inside Settings, not a second
                                  ;; manager on top of it: same frame, same hint bar, and the
                                  ;; provider list it just changed stays visible behind it.
                                  :provider-add
                                  (fn [{:keys [g region]}]
                                    (provider/add-provider-transient! screen g region))
                                  ;; The provider's transient paints INSIDE the settings frame,
                                  ;; so it borrows that frame's graphics and geometry.
                                  :provider-transient
                                  (fn [{:keys [provider-id g region]}]
                                    (provider/provider-transient! screen g region provider-id))
                                  :on-change (fn [settings]
                                               (state/dispatch [:update-settings settings])
                                               (repaint-chat-frame! screen))}))]
             (state/dispatch [:update-settings s]))
           ;; Settings can change a gateway default that the open session inherits, such as
           ;; `simplified_thinking_modes`. Read the session rows again so its footer agrees.
           (when-let [sid (get-in @state/app-db [:session :id])]
             (state/dispatch [:refresh-session-settings sid]))))
     ;; Subagents can change in each settings scope. Read it again for the agent dock.
     (some-> (get-in @state/app-db [:session :id])
             agent-team/settings-changed!)
     ;; App settings change where each app shows.
     (read-app-settings! (get-in @state/app-db [:session :id]))
     nil)))

(defn- open-settings-target!
  "Open the shared settings dialog for one `scope` target. `context-session-id`
   names the session whose more specific settings lock the rows they decide."
  [screen scope target-id label context-session-id]
  (open-settings-modal! screen
                        nil
                        {:scope scope :target-id target-id :label label}
                        context-session-id))

(defn- open-scoped-settings-modal!
  "Open the shared dialog for the active session or one of its current ancestors."
  [screen scope]
  (try (let [sid
             (get-in @state/app-db [:session :id])

             row
             (first (vis/list-sessions {:ids [(str sid)] :archived :include}))

             target-id
             (case scope
               "session"
               sid

               "group"
               (get row "group_id")

               "project"
               (get row "project_id"))]

         (if target-id
           (open-settings-target! screen
                                  scope
                                  target-id
                                  (if (= scope "session") (get row "title") (str target-id))
                                  sid)
           (vis/notify! (str "This session has no " scope) :level :warn))
         (state/dispatch [:refresh-session-settings sid])
         (read-app-settings! sid))
       (catch Exception e
         (vis/notify! (str "Settings unavailable: " (ex-message e)) :level :error))))

(def ^:private view-churn-keys
  "app-db keys the render thread mutates as bookkeeping only — never part of the
   ACTIVE view, so every fast-path predicate ignores them. Mirrors
   `state/active-view-slice`; keep the two in sync."
  [:tab-locals :render-version :layout])

(defn- differ-only-in?
  "True when app-db snapshots `a` and `b` differ ONLY in the keys `ignore` —
   every OTHER key holds an `identical?` value in both.

   Reference equality per key makes this O(#keys) and, crucially, it NEVER
   deep-walks a large value like `:messages`: a fresh-but-structurally-equal
   vector reads as CHANGED and correctly falls through to the full painter. That
   is what makes these fast-path predicates immune to the `dissoc`+`=`
   O(transcript) blow-up on a message-boundary tick — every dispatch reducer
   `assoc`s only the keys it touches and structurally shares the rest, so an
   untouched key is always identical? across frames."
  [a b ignore]
  (let [ignore (set ignore)]
    (and (= (count a) (count b))
         (reduce-kv (fn [_ k v]
                      (if (or (contains? ignore k) (identical? v (get b k))) true (reduced false)))
                    true
                    a))))

(defn- live-progress-only-change?
  "True when the next frame only changed live progress bookkeeping.
   Those frames should keep the 80ms heartbeat but not repaint the header,
   footer, input, or stable transcript bubbles. Full renders still happen for
   scroll/input/settings/notification/layout changes."
  [previous-db db]
  (and previous-db
       (:loading? db)
       ;; Exclude `:tab-locals` — a BACKGROUND tab's spinner tick mutates it every
       ;; frame but never touches the active view, so without this a turn that runs
       ;; while other tabs are open (or streaming) fell to a FULL repaint on every
       ;; 80ms tick instead of the cheap partial-live path. partial-live still
       ;; repaints the header, so the background tab's spinner keeps animating.
       ;; Mirrors `active-view-unchanged?` / `scroll-only-change?`.
       (differ-only-in? previous-db db (conj view-churn-keys :progress))))

(defn- partial-live-frame?
  "True when the render loop may use the live-bubble-only repaint path."
  [previous-db db same-size? last-layout]
  (and (:loading? db)
       (not (:cancelling? db))
       same-size?
       last-layout
       (not (:mouse-selection db))
       ;; Jump-label mode owns the frame while active: fall through to the full
       ;; painter so `draw-detail-labels!` repaints the frozen badges every tick,
       ;; instead of this live-bubble path silently dropping them (the "jump
       ;; doesn't work in the live stream" bug). Mirrors `scroll-only-change?`.
       (not (:detail-labels-active? db))
       (live-progress-only-change? previous-db db)))

(defn- scroll-only-change?
  "True when the ONLY thing that changed vs the last painted frame is the
   scroll position, AND the view is parked ABOVE the live bottom. In that
   state a full frame would repaint header/footer/input to byte-identical
   cells (their inputs didn't change) and keep the composer caret where it is —
   so a messages-only repaint is pixel-identical to a full frame at a
   fraction of the cost. Anything that could make the fast path diverge —
   loading (live bubble grows), a mouse selection, an open overlay / find bar /
   jump-label mode, or the settle back to FOLLOW — fails the test and falls through to the full painter. The scroll
   value itself is diffed out; every other db key must be equal."
  [prev-db db]
  (and prev-db
       (scroll/scrolled-up? (:scroll db))
       (not (:loading? db))
       (not (:mouse-selection db))
       (not (:tasks-open? db))
       (not (:help-open? db))
       (not (:detail-labels-active? db))
       (not (get-in db [:search :active?]))
       (not= (:scroll prev-db) (:scroll db))
       ;; Exclude the same churn keys the sibling predicates do: :tab-locals is
       ;; per-background-tab state (spinners, cursor blink) that ticks every frame
       ;; and never affects the active scroll view; :render-version / :layout are
       ;; render-thread bookkeeping. Mirrors `active-view-unchanged?`.
       (differ-only-in? prev-db db (conj view-churn-keys :scroll))))

(defn- input-head-text
  "Return the text before the caret. Test fixtures often omit cursor fields;
   in that case the whole input text is the best available head."
  [{:keys [lines crow ccol] :as input-state}]
  (if (and (sequential? lines) (number? crow) (number? ccol))
    (let [lines
          (vec lines)

          crow
          (long crow)]

      (str/join "\n" (conj (subvec lines 0 crow) (subs (nth lines crow "") 0 (long ccol)))))
    (input/input->text input-state)))

(defn- suggestion-trigger-active?
  "True while the composer text is in the inline suggestion state.

   The input fast path only repaints bottom chrome; if it is used while a
   suggestion overlay opens/closes, stale overlay rows above the input can stay
   on screen. Force a full frame whenever either side of an input edit is inside
   an active `/` command token or `@` file mention, so typing the terminating
   space restores the transcript band instead of leaving the picker ghosted."
  [input-state]
  (let [head
        (input-head-text input-state)

        s
        (str/triml (input/input->text input-state))]

    (boolean (or (file-suggest/mention-at head)
                 (and (str/starts-with? s "/")
                      (not (str/starts-with? s "//"))
                      (not (boolean (re-find #"\s" (subs s 1)))))))))

(defn- active-draft-mirror-only?
  "True when `:session-drafts` changed at most in the entry of the active session.
   That entry mirrors the composer itself, so typing changes it on every key."
  [prev-db db]
  (let [before
        (:session-drafts prev-db)

        after
        (:session-drafts db)

        sid
        (some-> db
                :session
                :id
                str)]

    (or (identical? before after) (and sid (= (dissoc before sid) (dissoc after sid))))))

(defn- input-only-change?
  "True when the ONLY thing that changed vs the last painted frame is the input
   TEXT, AND the input box's rendered height is unchanged. The transcript
   viewport is a function of the input box height (`input-box-h` => `input-top`
   => `rail-top`/`messages-bottom` => `inner-h`), so as long as the box still
   occupies the same number of visual rows, the whole band ABOVE the input —
   transcript, scrollbar, header — is byte-identical to the previous full frame.
   In that state a full frame would repaint every bubble to identical cells and
   re-run the O(N) `virtual/layout`; a bottom-chrome-only repaint is pixel-
   identical at a fraction of the cost, and skips `virtual/layout` entirely.

   Anything that could make the fast path diverge — loading (the live bubble
   grows), a mouse selection, an open overlay / find bar / jump-label mode, an
   active inline suggestion token, or a keystroke that WRAPS/UNWRAPS the input
   to a different number of visual rows (which resizes the transcript band) —
   fails the test and falls through to the full painter. The `:input` value
   itself is diffed out, and so is the active session's draft mirror; every other
   db key must be equal (same churn keys excluded as `scroll-only-change?`)."
  [prev-db db cols]
  (and prev-db
       (not= (:input prev-db) (:input db))
       (not (:loading? db))
       (not (:mouse-selection db))
       (not (:tasks-open? db))
       (not (:help-open? db))
       (not (:detail-labels-active? db))
       (not (get-in db [:search :active?]))
       (not (suggestion-trigger-active? (:input prev-db)))
       (not (suggestion-trigger-active? (:input db)))
       ;; Box height unchanged => transcript viewport geometry unchanged. A wrap
       ;; that grows/shrinks the box moves `messages-bottom` and MUST take the
       ;; full painter so the transcript re-lays-out against the new `inner-h`.
       (= (input-text-rows (:input prev-db) cols) (input-text-rows (:input db) cols))
       (active-draft-mirror-only? prev-db db)
       (differ-only-in? prev-db db (conj view-churn-keys :input :session-drafts))))

(defn- active-view-unchanged?
  "True when two app-db snapshots paint the SAME active view — they differ only
   in background tab state (`:tab-locals`), the dirty counter
   (`:render-version`), or the published `:layout`. The header-spinner-only fast
   path guards on this so it fires ONLY for a genuine background-spinner tick:
   any real change to the active view (a tab switch, a new message, a scroll)
   fails the test and falls through to a full frame, instead of repainting just
   the header and leaving the previous tab's body frozen on screen. Mirrors
   `state/active-view-slice` — keep the excluded keys in sync."
  [a b]
  (differ-only-in? a b view-churn-keys))

(def ^:private header-hover-kinds
  #{:copy-id :header-help :footer-reasoning :footer-thinking :header-tasks :header-search})

(defn- header-hover-region? [region] (contains? header-hover-kinds (:kind region)))

(defn- header-hover-only-change?
  "True when a render bump only exists to repaint header hover chrome.

   Header affordance (`<id>`) lives outside the
   transcript body. Repainting the whole scrollback when the mouse enters
   or leaves those cells makes the body visibly flash. Body link hovers
   still take the full path for now, because their highlight row lives
   inside the virtualized transcript."
  [previous-db db previous-hover current-hover]
  (and previous-db
       (differ-only-in? previous-db db [:render-version :layout])
       (or (header-hover-region? current-hover)
           (and (nil? current-hover) (header-hover-region? previous-hover)))))

(defn- live-loading-idx
  [messages loading?]
  (when (and loading? (seq messages) (= :assistant (:role (peek messages))))
    (long (dec (count messages)))))

(defn- render-header-hover-frame!
  "Cheap repaint for header-only hover changes.

   Do not begin/commit click regions here: geometry did not change, and
   the previous full frame's published regions remain authoritative.
   Bind header registration off so header-only redraws do not fill the
   staging buffer."
  [^TerminalScreen screen cols _rows db]
  (let [started-ns
        (System/nanoTime)

        g
        (frame/surface-graphics screen cols _rows)]

    (binding [header/*register-click-regions?* false]
      (header/draw-header! g db 0 cols))
    ;; The header paints over the window corner. The clicks of the last full frame stay.
    (paint-global-toast! screen (:global (toast-cards screen cols 0 0)) false)
    (let [refresh-ns (System/nanoTime)]
      (frame/refresh! screen)
      (let [ended-ns (System/nanoTime)]
        (record-frame-phases! {:total-ms (nanos->ms started-ns ended-ns)
                               :paint-ms (nanos->ms started-ns refresh-ns)
                               :refresh-ms (nanos->ms refresh-ns ended-ns)})))))

(defn- render-scrollbar!
  [g cols bar-top inner-h track-h total-h eff-scroll]
  (ScrollBar/draw g
                  Direction/VERTICAL
                  (TerminalPosition. (int (- (long cols) 2)) (int bar-top))
                  (int track-h)
                  (int total-h)
                  (int inner-h)
                  (when (some? eff-scroll) (Integer/valueOf (int eff-scroll)))
                  t/border-fg
                  t/terminal-bg
                  t/dialog-hint-key
                  t/terminal-bg))

(defn- shift-transcript-rows!
  "Move the rows of the last painted transcript by the scroll change, so the
   delta refresh sends only the rows that came into view. Lanterna moves its
   back buffer now, and its front buffer and the terminal (a scroll region) in
   the next refresh. Use it only when this frame paints every cell of these rows
   again: a moved cell that nobody paints stays moved on the terminal. Skip it
   for a narrowed pane (rail or Zen margins), for inline images, for other
   geometry and for a jump of a whole viewport."
  [^TerminalScreen screen previous-layout layout cols text-top inner-h]
  (let [text-top
        (long text-top)

        inner-h
        (long inner-h)

        before
        (:eff-scroll previous-layout)

        after
        (:eff-scroll layout)]

    (when (and (some? before)
               (some? after)
               (zero? (long frame/*column-offset*))
               (= (long cols) (.getColumns (.getTerminalSize screen)))
               (= inner-h (:inner-h previous-layout))
               (= text-top (:text-top previous-layout))
               (not (:has-images? previous-layout)))
      (let [shift (- (long after) (long before))]
        (when (< 0 (Math/abs shift) inner-h)
          (.scrollLines screen (int text-top) (int (+ text-top inner-h -1)) (int shift)))))))

(defn- render-live-bubble-frame!
  "Fast path for 80ms live ticks. Recompute virtual layout, but only
   repaint the live assistant bubble + the chrome bands that the user
   can actually interact with mid-turn (header, footer, input,
   scrollbar). Stable transcript bubbles above the live one are left
   alone - that's the optimization that keeps long traces from
   re-rendering every 80ms.

   Why repaint chrome here even though it's nominally stable:
   `(vis/notify! ...)` from a header click pushes a banner into the
   LEFT slot of the header. The notifications watcher bumps
   `:render-version` but leaves app-db otherwise untouched, so the
   render loop classifies the next frame as `partial-live?`. If we
   skipped header paint there, every header copy / footer status /
   cursor blink during a turn would feel frozen until the next full
   render. Header + footer + input boxes are cheap text ops; do
   them every tick. Click regions stay valid because the prior full
   frame's `HitRegionMap.commitFrame` is still authoritative - we don't
   begin/commit a new region pass here, so transcript chrome stays
   clickable too."
  [^TerminalScreen screen cols rows
   {:keys [messages input progress loading? cancelling? turn-start-ms settings slash-command-index]
    :as db} now-ms previous-layout]
  (let [frame-start-ns
        (System/nanoTime)

        g
        (frame/surface-graphics screen cols rows)

        cols
        (long cols)

        rows
        (long rows)

        {:keys [^long text-rows ^long input-top ^long dock-top ^long dock-h ^long rail-top
                ^long echo-row ^long messages-bottom ^long footer-row]}
        (composer-geometry db cols rows)

        ;; Keep partial-frame geometry identical to `render-frame!`; even a one-row
        ;; mismatch shifts content, scroll bounds and click targets.
        messages-top
        (inc (long (header/header-rows db)))

        bubble-w
        (max 1 (- cols (long render/MESSAGE_SIDE_PAD)))

        inner-h
        (max 0 (- messages-bottom messages-top 2))

        ;; Same `:scroll`-variant → concrete-offset derivation as the
        ;; full-frame path (see `render-frame!`).
        prev-max-s
        (max 0 (- (long (or (:total-h (:layout db)) inner-h)) inner-h))

        messages-scroll
        (scroll/layout-offset (:scroll db) prev-max-s)

        text-top
        (+ messages-top (long render/MESSAGE_MARGIN_TOP))

        header-top
        0

        progress-extra
        {:agent-name (get-in db [:workspace "agent_name"])
         :now-ms now-ms
         :turn-start-ms turn-start-ms
         :cancelling? (boolean cancelling?)
         :viewport-rows inner-h
         :live-title (lv/watching-title (:live-views db))
         :live-runs (progress-live-runs db)}

        layout-start-ns
        (System/nanoTime)

        layout
        (virtual/layout (held-app-messages messages db)
                        bubble-w
                        settings
                        messages-scroll
                        inner-h
                        {:progress progress :loading? loading? :progress-extra progress-extra}
                        {:session-id (get-in db [:session :id])
                         :detail-expansions (:detail-expansions db)
                         ;; Anchor for paint parity with the full-frame path:
                         ;; estimate→real height fixes must keep the scrolled
                         ;; content visually put instead of lurching.
                         :prev-offsets (get-in db [:layout :offsets])
                         :prev-row-anchors (get-in db [:layout :row-anchors])
                         :running-turn-id (running-turn-id db)})

        layout-end-ns
        (System/nanoTime)

        ;; Persist that anchor correction, exactly as `render-frame!` /
        ;; `render-scroll-frame!` do. This path PAINTS and republishes the
        ;; corrected `:offsets`/`:eff-scroll`, so leaving `:scroll` at the stale
        ;; pre-correction value made the NEXT frame's anchor delta 0 and the
        ;; viewport slid back down — the "scroll up jumps down" bug.
        anchored-scroll
        (:anchored-scroll layout)

        _
        (when (and (some? anchored-scroll)
                   (some? messages-scroll)
                   (not= anchored-scroll messages-scroll))
          (state/dispatch [:reanchor-scroll anchored-scroll
                           (- (long anchored-scroll) (long messages-scroll))]))

        ;; In-session search consumes its pending scroll target
        ;; here — the layout's `:offsets` vec gives the Y of any
        ;; message-idx in O(1). One-shot: clear pending so subsequent
        ;; frames don't re-scroll.
        _
        (when-let [target (:scroll-to-message-pending db)]
          (let [offsets (:offsets layout)
                total-h (long (:total-h layout))
                max-s (max 0 (- total-h inner-h))]

            (when (and (vector? offsets) (< (long target) (count offsets)))
              (state/dispatch [:set-scroll (max 0 (min max-s (long (nth offsets (long target)))))]))
            (state/dispatch [:scroll-to-message-resolved])))

        live-idx
        (live-loading-idx messages loading?)

        live-entry
        (first (filter #(= live-idx (:idx %)) (:visible layout)))

        old-entry
        (first (filter #(= live-idx (:idx %)) (:visible previous-layout)))

        ;; Auto-bottom follow moves `eff-scroll` with no db change at all, so a
        ;; streaming tick slides every stable bubble — and the reserved image
        ;; boxes with them. The picture itself sits on the terminal's graphics
        ;; layer, which no cell repaint can move: unless this path re-places it,
        ;; it stays pinned to the row the last FULL frame put it on while its box
        ;; scrolls out from under it, so it drifts out of its frame and over the
        ;; chrome below.
        transcript-shifted?
        (boolean (and previous-layout (not= (:eff-scroll layout) (:eff-scroll previous-layout))))

        ;; Collector for inline-image placements, as in the full and scroll paths.
        ;; Only the shift branch fills it — it is the only one that repaints the
        ;; whole messages band.
        image-sink
        (atom [])]

    ;; Diagnostic: capture per-tick geometry so we can see whether
    ;; iteration 2/3 actually reach the painter. Fires only when
    ;; the bubble's height changed since the last frame (keeps log
    ;; tight — spinner ticks without content change skip).
    (when (and live-entry (not= (long (or (:height old-entry) -1)) (long (:height live-entry))))
      ;; Per-tick geometry diagnostic. Fires every paint where the
      ;; live bubble's height changed — several times per second
      ;; while an iteration is streaming. At `:info` it dominated
      ;; vis.log alongside the mouse-event flood. Demote to `:debug`
      ;; so the default file handler drops it; flip min-level to
      ;; `:debug` to re-enable.
      (tel/log! {:level :debug
                 :id ::live-bubble-tick
                 :data {:iteration-count (count (or (:iterations progress) []))
                        :total-h (long (:total-h layout))
                        :inner-h inner-h
                        :eff-scroll (long (:eff-scroll layout))
                        :live-top (long (:top live-entry))
                        :live-h (long (:height live-entry))
                        :old-top (some-> old-entry
                                         :top
                                         long)
                        :old-h (some-> old-entry
                                       :height
                                       long)
                        :messages-scroll messages-scroll}}))
    ;; Rebuild click regions for the growing live bubble while retaining unchanged
    ;; regions only when the transcript has not shifted.
    (let [prev-live-entry old-entry]
      (if transcript-shifted?
        ;; Follow mode shifts every bubble, so repaint the message band and republish
        ;; all click regions at their new rows.
        (do (binding [render/*image-placements* image-sink]
              (render/draw-messages-area! g
                                          layout
                                          messages-top
                                          messages-bottom
                                          cols
                                          (get-in db [:workspace "agent_name"])))
            ;; Carry only chrome regions OUTSIDE the messages band; the
            ;; in-band ones were just re-registered fresh above.
            (doseq [r (.current interactions/hit-map)]
              (let [row (long (:row (:bounds r)))]
                ;; The toasts register their clicks again below; an old card region would stay.
                (when (and (or (< row messages-top) (>= row messages-bottom))
                           (not (#{:toast-dismiss :toast-next :toast-link} (:kind r))))
                  (.register interactions/hit-map r))))
            (header/draw-header! g db header-top cols)
            (paint-search-bar! g cols text-top db)
            (paint-toasts! screen g cols text-top messages-bottom)
            (footer/draw-echo-area! g db echo-row cols now-ms)
            (footer/draw-footer! g db footer-row cols now-ms)
            (.commitFrame interactions/hit-map))
        ;; ── Cheap live-band path (transcript did NOT shift) ──────────
        (let [prev-text-top (long (or (:text-top previous-layout) text-top))
              live-row-band (when prev-live-entry
                              (let [lo (+ prev-text-top (long (:top prev-live-entry)))
                                    hi (+ lo (long (:height prev-live-entry)))]

                                [lo hi]))
              header-rows-n (long (header/header-rows db))
              carry-over (vec (remove (fn [{:keys [bounds]}]
                                        (let [row (long (:row bounds))]
                                          (or
                                            ;; header re-registers below
                                            (< row header-rows-n)
                                            ;; live bubble re-registers below
                                            (and live-row-band
                                                 (>= row (long (first live-row-band)))
                                                 (< row (long (second live-row-band))))
                                            ;; footer re-registers below (its button
                                            ;; click-regions: dirs / resources) — drop
                                            ;; stale copies so the fresh ones win.
                                            (>= row (long footer-row)))))
                                (.current interactions/hit-map)))]

          (.beginFrame interactions/hit-map)
          (doseq [r carry-over]
            (.register interactions/hit-map r))
          (when live-entry
            (let [clip
                  (.newTextGraphics g (TerminalPosition. 0 text-top) (TerminalSize. cols inner-h))
                  y0 (max 0
                          (min (long (:top live-entry))
                               (long (or (:top old-entry) (:top live-entry)))))
                  y1 (min inner-h
                          (max (+ (long (:top live-entry)) (long (:height live-entry)))
                               (+ (long (or (:top old-entry) (:top live-entry)))
                                  (long (or (:height old-entry) (:height live-entry))))))]

              (when (< y0 y1)
                (p/set-colors! clip t/text-fg t/terminal-bg)
                (p/fill-rect! clip 0 y0 cols (- y1 y0)))
              (render/draw-chat-bubble! clip
                                        (:projected live-entry)
                                        (:top live-entry)
                                        render/MESSAGE_MARGIN_LEFT
                                        bubble-w
                                        {:viewport-top text-top
                                         :viewport-h inner-h
                                         :agent-name (get-in db [:workspace "agent_name"])})))
          ;; Chrome refresh - cheap text writes, kept inside the partial
          ;; path so notification banners and footer status update on
          ;; every spinner tick instead of waiting for the next full
          ;; frame. Header re-registers its click rectangles into the
          ;; staged frame above so they survive the upcoming
          ;; `HitRegionMap.commitFrame`.
          (header/draw-header! g db header-top cols)
          ;; Find bar overlay + its prev/next/close click regions, staged into
          ;; THIS frame so they stay clickable while a turn streams.
          (paint-search-bar! g cols text-top db)
          (paint-toasts! screen g cols text-top messages-bottom)
          ;; Footer painted INSIDE the staged frame so its button click-regions
          ;; (dirs / resources) are published by `commit-frame!` below. Painting it
          ;; AFTER the commit (as before) left those regions in an uncommitted
          ;; staging buffer that the next `begin-frame!` dropped — so the footer
          ;; buttons were never clickable on the live/partial render path.
          (paint-agent-dock! g db dock-top dock-h cols)
          (paint-attachment-rail! g db rail-top cols)
          (footer/draw-echo-area! g db echo-row cols now-ms)
          (footer/draw-footer! g db footer-row cols now-ms)
          (.commitFrame interactions/hit-map))))
    (let [cursor (paint-composer! g db input input-top text-rows cols)]
      (if-let [[sx sy] (components/find-bar-cursor cols text-top (:search db))]
        ;; Active find bar owns the keyboard — cursor sits in its query field
        ;; (see the full-frame path / `find-bar-cursor` for the why).
        (frame/set-cursor! screen (TerminalPosition. sx sy))
        (frame/set-cursor! screen cursor)))
    ;; Outer chat scrollbar FIRST, then the suggestion popup on top — the
    ;; SAME order as the full-frame path (`draw-messages-area!` scrollbar →
    ;; `draw-bottom-chrome!` suggestions). The popup sits just above the input
    ;; box and its bottom rows overlap the scrollbar track; painting the
    ;; scrollbar AFTER the popup let it re-draw over those rows every streaming
    ;; tick, so the outer scroll thumb churned through the picker — the
    ;; "flickering of the outer scroll" behind an open `@` file picker.
    (render-scrollbar! g
                       cols
                       messages-top
                       inner-h
                       (- messages-bottom messages-top)
                       (:total-h layout)
                       (:eff-scroll layout))
    ;; Suggestion popup (slash commands / inline `@` file picker) is drawn
    ;; just above the input box, in rows the live-bubble repaint above
    ;; overdraws. Re-paint it here every tick so it stays on top instead of
    ;; flickering / vanishing under the streaming bubble; empty suggestions
    ;; no-op, and non-`/`/`@` input returns empty cheaply (no index crawl).
    (render/draw-slash-command-suggestions! g
                                            (slash-suggestions-for-db screen db)
                                            input-top
                                            cols
                                            slash-command-index)
    ;; Search hit highlights: painted on the live path too so they survive
    ;; streaming ticks instead of only appearing on full frames.
    (paint-search-hits! screen layout text-top inner-h cols db)
    (let [refresh-start-ns (System/nanoTime)]
      (frame/refresh! screen)
      (let [refresh-end-ns (System/nanoTime)]
        (record-frame-phases!
          {:path "live"
           :total-ms (nanos->ms frame-start-ns refresh-end-ns)
           :setup-ms (nanos->ms frame-start-ns layout-start-ns)
           :layout-ms (nanos->ms layout-start-ns layout-end-ns)
           :paint-ms (nanos->ms layout-end-ns refresh-start-ns)
           :refresh-ms (nanos->ms refresh-start-ns refresh-end-ns)
           :cols cols
           :rows rows
           :messages (count messages)
           :visible (count (:visible layout))
           :live-top (some-> live-entry
                             :top
                             long)
           :live-h (some-> live-entry
                           :height
                           long)
           :total-h (long (:total-h layout))
           :inner-h inner-h
           :eff-scroll (long (:eff-scroll layout))
           :search-active? (boolean (get-in db [:search :active?]))})))
    ;; Re-anchor inline images to the rows this tick just painted — cheap
    ;; transmit-once `a=p` placements, the same ones `render-scroll-frame!`
    ;; emits. The cheap live-band path deliberately does NOT paint: it repaints
    ;; no image row, so its empty sink would delete every live placement.
    (when transcript-shifted?
      (paint-terminal-images! (frame-image-regions db
                                                   (or (:screen-cols previous-layout) cols)
                                                   rows
                                                   @image-sink
                                                   messages-top
                                                   messages-bottom)))
    (merge previous-layout
           {:cols cols
            :rows rows
            :total-h (long (:total-h layout))
            :inner-h inner-h
            :messages-top messages-top
            :text-top text-top
            :eff-scroll (:eff-scroll layout)
            :heights (:heights layout)
            :offsets (:offsets layout)
            :row-anchors (:row-anchors layout)
            :visible (:visible layout)})))

(defn- render-scroll-frame!
  "Fast path for a pure history scroll (see `scroll-only-change?`): the user is
   parked/easing ABOVE the live bottom and NOTHING but the scroll offset
   changed. Repaint ONLY the messages viewport + scrollbar + jump-to-bottom
   chip. `draw-messages-area!` fills its own band, opens a fresh click-region
   frame, draws the visible bubbles and the scrollbar, and re-registers the
   transcript click regions; we then carry over the previous frame's header /
   footer / input click regions (their rows aren't repainted, so their regions
   must survive `commit-frame!`). The composer caret stays where the last frame
   put it, as `draw-bottom-chrome!` would put it again.

   Header, footer, input box and the background OUTSIDE the messages band are
   left exactly as the previous frame painted them — their inputs didn't
   change, so a full repaint would produce byte-identical cells and the
   Lanterna delta emits nothing for them. That skips the bulk of a full scroll
   frame (static chrome rebuild) while staying pixel-identical to
   `render-frame!` for this state; force it off with `force-full-frame?`."
  [^TerminalScreen screen cols rows {:keys [messages progress settings] :as db} now-ms
   previous-layout]
  (let [cols
        (long cols)

        rows
        (long rows)

        frame-start-ns
        (System/nanoTime)

        g
        (frame/surface-graphics screen cols rows)

        ;; Geometry MUST match render-frame! / render-live-bubble-frame!
        ;; EXACTLY — a one-row slip shifts the viewport + scrollbar and reads
        ;; as a jump on the fast<->full flip (see render-live-bubble-frame!).
        {:keys [^long messages-bottom]}
        (composer-geometry db cols rows)

        messages-top
        (inc (long (header/header-rows db)))

        bubble-w
        (max 1 (- cols (long render/MESSAGE_SIDE_PAD)))

        inner-h
        (max 0 (- messages-bottom messages-top 2))

        prev-max-s
        (max 0 (- (long (or (:total-h (:layout db)) inner-h)) inner-h))

        messages-scroll
        (scroll/layout-offset (:scroll db) prev-max-s)

        text-top
        (+ messages-top (long render/MESSAGE_MARGIN_TOP))

        progress-extra
        {:agent-name (get-in db [:workspace "agent_name"])
         :now-ms now-ms
         :turn-start-ms (:turn-start-ms db)
         :cancelling? false
         :viewport-rows inner-h
         :live-title (lv/watching-title (:live-views db))
         :live-runs (progress-live-runs db)}

        layout-start-ns
        (System/nanoTime)

        layout
        (virtual/layout (held-app-messages messages db)
                        bubble-w
                        settings
                        messages-scroll
                        inner-h
                        {:progress progress :loading? false :progress-extra progress-extra}
                        {:session-id (get-in db [:session :id])
                         :detail-expansions (:detail-expansions db)
                         :prev-offsets (get-in db [:layout :offsets])
                         :prev-row-anchors (get-in db [:layout :row-anchors])
                         :running-turn-id (running-turn-id db)})

        layout-end-ns
        (System/nanoTime)

        anchored-scroll
        (:anchored-scroll layout)

        image-sink
        (atom [])]

    ;; Anchor correction, exactly as render-frame! — estimate→real height fixes
    ;; keep the scrolled content visually put instead of lurching.
    (when (and (some? anchored-scroll)
               (some? messages-scroll)
               (not= anchored-scroll messages-scroll))
      (state/dispatch [:reanchor-scroll anchored-scroll
                       (- (long anchored-scroll) (long messages-scroll))]))
    (shift-transcript-rows! screen previous-layout layout cols text-top inner-h)
    (binding [render/*image-placements* image-sink]
      (render/draw-messages-area! g
                                  layout
                                  messages-top
                                  messages-bottom
                                  cols
                                  (get-in db [:workspace "agent_name"])))
    ;; Carry over chrome click regions (rows OUTSIDE the messages band). The
    ;; transcript regions in-band were just re-registered by draw-messages-area!
    ;; at their new scrolled rows, so they are deliberately NOT carried.
    (doseq [r (.current interactions/hit-map)]
      (let [row (long (:row (:bounds r)))]
        ;; The toasts register their clicks again below; an old card region would stay.
        (when (and (or (< row messages-top) (>= row messages-bottom))
                   (not (#{:toast-dismiss :toast-next :toast-link} (:kind r))))
          (.register interactions/hit-map r))))
    (paint-toasts! screen g cols text-top messages-bottom)
    ;; Recompute both the count and click region on every scroll-only frame.
    (paint-jump-bottom! g
                        cols
                        messages-bottom
                        (max 0 (- (long (:total-h layout)) inner-h))
                        layout
                        inner-h
                        db)
    (.commitFrame interactions/hit-map)
    ;; The composer did not change, so its caret stays where the last frame put it.
    (let [refresh-start-ns (System/nanoTime)]
      (frame/refresh! screen)
      (let [frame-end-ns (System/nanoTime)
            total-ms (nanos->ms frame-start-ns frame-end-ns)]

        (record-frame-phases! {:path "scroll"
                               :total-ms total-ms
                               :setup-ms (nanos->ms frame-start-ns layout-start-ns)
                               :layout-ms (nanos->ms layout-start-ns layout-end-ns)
                               :paint-ms (nanos->ms layout-end-ns refresh-start-ns)
                               :refresh-ms (nanos->ms refresh-start-ns frame-end-ns)
                               :cols cols
                               :rows rows
                               :messages (count messages)
                               :visible (count (:visible layout))
                               :total-h (long (:total-h layout))})))
    ;; Re-anchor inline images to the scrolled rows. Transmit-once + placement means
    ;; this is a handful of tiny `a=p` escapes, not a per-tick re-upload — so image
    ;; sessions get the cheap scroll path instead of a forced full frame.
    (paint-terminal-images! (frame-image-regions db
                                                 (or (:screen-cols previous-layout) cols)
                                                 rows
                                                 @image-sink
                                                 messages-top
                                                 messages-bottom))
    (merge previous-layout
           {:cols cols
            :rows rows
            :total-h (long (:total-h layout))
            :inner-h inner-h
            :messages-top messages-top
            :text-top text-top
            :eff-scroll (:eff-scroll layout)
            :heights (:heights layout)
            :offsets (:offsets layout)
            :row-anchors (:row-anchors layout)
            :has-images? (boolean (seq @image-sink))
            :visible (:visible layout)})))

(defn- render-input-frame!
  "Fast path for a pure input-text edit (see `input-only-change?`): the user is
   typing and NOTHING but `:input` changed, AND the input box height is unchanged
   — so the transcript band, scrollbar, header and footer are all byte-identical
   to the previous full frame. Repaint ONLY the bottom chrome (input box + echo
   row + footer + slash suggestions) and re-place the cursor via the SAME
   `draw-bottom-chrome!` the full painter uses, so geometry is guaranteed to
   match. Everything above the input is left exactly as the previous frame
   painted it; the Lanterna delta emits nothing for it. Skips `virtual/layout`
   entirely.

   Like `render-header-hover-frame!` this does NOT begin/commit a click-region
   pass: the transcript / header / footer rows are unchanged, so the previous
   full frame's published regions remain authoritative (the footer buttons
   re-register into the staging buffer, which the next `begin-frame!` drops).
   The caller reuses `previous-layout` verbatim (returned as `[last-layout
   false]`), so no layout is republished."
  [^TerminalScreen screen cols rows {:keys [input slash-command-index] :as db} now-ms]
  (let [started-ns
        (System/nanoTime)

        cols
        (long cols)

        rows
        (long rows)

        g
        (frame/surface-graphics screen cols rows)

        {:keys [^long text-rows ^long input-top ^long dock-top ^long dock-h ^long rail-top
                ^long echo-row ^long footer-row]}
        (composer-geometry db cols rows)

        slash-suggestions
        (slash-suggestions-for-db screen db)

        paint-ns
        (System/nanoTime)]

    (draw-bottom-chrome! screen
                         g
                         db
                         {:input input
                          :input-top input-top
                          :dock-top dock-top
                          :dock-h dock-h
                          :rail-top rail-top
                          :text-rows text-rows
                          :cols cols
                          :now-ms now-ms
                          :echo-row echo-row
                          :footer-row footer-row
                          :slash-suggestions slash-suggestions
                          :slash-command-index slash-command-index})
    (let [refresh-ns (System/nanoTime)]
      (frame/refresh! screen)
      (let [ended-ns (System/nanoTime)]
        (record-frame-phases! {:total-ms (nanos->ms started-ns ended-ns)
                               :setup-ms (nanos->ms started-ns paint-ns)
                               :paint-ms (nanos->ms paint-ns refresh-ns)
                               :refresh-ms (nanos->ms refresh-ns ended-ns)})))))

;;; ── Render thread ───────────────────────────────────────────────────────────────
(def ^:private spinner-tick-ms
  "How often the live turn frame advances while a turn is in flight. Drives
   both the wait-timeout cap and the animate? predicate, so a quiet render
   thread still repaints on the live heartbeat. Keep this at 80ms: higher
   values make streamed reasoning feel frozen, lower values waste work."
  80)

(def ^:private scroll-anim-tick-ms
  "Frame budget for smooth-scroll interpolation: while an ease is in
   flight the render loop wakes every N ms to dispatch `:ease-scroll`
   (steps the on-screen `:scroll` `:pos` toward its desired row) and
   repaint. 16ms = ~60fps, the largest tick that still reads as
   continuous motion on the terminal cell grid. Bigger ticks feel
   chunky; smaller ticks burn CPU for no perceptual gain."
  16)

(defn- scroll-anim-active?
  "True when the `:scroll` ease hasn't reached its desired row yet, using
   the previously published layout's max-scroll. Drives the fast tick
   cadence; settles to false so an idle view stops repainting."
  [db]
  (let [ly
        (:layout db)

        total-h
        (long (or (:total-h ly) 0))

        inner-h
        (long (or (:inner-h ly) 0))

        max-s
        (max 0 (- total-h inner-h))]

    (scroll/animating? (:scroll db) max-s)))

(def ^:private force-full-frame?
  "When set (env `VIS_FORCE_FULL_FRAME`) every render takes the FULL frame
   path — all incremental fast paths (scroll, header-hover, partial-live,
   header-spinner) are disabled. A production escape hatch: if a fast path ever
   mis-paints on some terminal, this restores the always-full-repaint behaviour
   without a rebuild.

   A `delay`, never an eager read: `native-image` initializes this namespace at
   BUILD time, so a top-level `getenv` would ship the BUILDER's answer."
  (delay (some? (System/getenv "VIS_FORCE_FULL_FRAME"))))

(defn- ease-step!
  "Advance the smooth-scroll / follow ease at most once per animation tick.
   One `:ease-scroll` covers BOTH smooth wheel/key animation AND stick-to-bottom
   follow: in FOLLOW the desired row is the growing bottom, so streamed content
   eases in; in AT the user's parked row is fixed, so they're never yanked.
   Pulse it while a turn streams (content grows every frame) OR whenever an ease
   is still in flight; idle + settled dispatches nothing, so the view stops
   repainting instead of livelocking on render-version bumps.

   THROTTLED to `scroll-anim-tick-ms`: each ease step bumps `:render-version`,
   which forces an immediate repaint AND an immediate re-loop (the loop never
   parks after a paint). Without this clock the ease re-fires every raw iteration
   while a turn streams — chasing the growing bottom flat-out — and pegs a core.
   Returns the new last-ease timestamp (unchanged when nothing was dispatched)."
  [db now-top last-ease-ms]
  (let [ly
        (:layout db)

        ease?
        (and ly
             (:total-h ly)
             (:inner-h ly)
             (or (:loading? db) (scroll-anim-active? db))
             (>= (- (long now-top) (long last-ease-ms)) (long scroll-anim-tick-ms)))]

    (when ease? (state/dispatch [:ease-scroll (:total-h ly) (:inner-h ly)]))
    (if ease? now-top last-ease-ms)))

(defn- frame-change-flags
  "Classify what changed since the last painted frame into the cheap
   repaint-path booleans the render loop chooses between. Pure given the
   supplied snapshots — extracted from `render-loop!` so the CPU-critical
   path decision is unit-testable in isolation. `eligible?` is the shared
   guard (no forced full frame, no locking overlay, not recovering from a
   dialog block); `with-layout?` additionally needs a stable size + a prior
   published layout to diff against.

   A hydrating tab with an EMPTY transcript (`tab-content-loading?`) forces the
   FULL path every tick so the centered in-content loading spinner animates."
  [{:keys [last-db db last-layout last-hover current-hover cols same-size? animate? loading?
           scroll-anim? overlay-open? was-blocked?]}]
  (let [eligible?
        (and (not @force-full-frame?)
             (= (:full-frame-version last-db) (:full-frame-version db))
             (not overlay-open?)
             (not was-blocked?))

        with-layout?
        (and eligible? same-size? last-layout)]

    ;; Live pictures may be inline or in the fallback band. Either needs the complete
    ;; projection/geometry pass, including when a non-spinning pane scrolls offscreen.
    (if (or (:live-viewer-id db)
            (:live-viewer-id last-db)
            (tab-content-loading? db)
            (some (complement lv/dormant?) (:live-views db)))
      {:header-hover-only? false
       :partial-live? false
       :header-spinner-only? false
       :scroll-frame? false
       :input-only? false}
      {;; Only header hover chrome changed.
       :header-hover-only? (and with-layout?
                                (not animate?)
                                (header-hover-only-change? last-db db last-hover current-hover))
       ;; Live streaming bubble tick — recompute layout but repaint only the live band.
       :partial-live? (and eligible? (partial-live-frame? last-db db same-size? last-layout))
       ;; ONLY a background spinner tick — the active view is byte-for-byte unchanged.
       :header-spinner-only? (and with-layout?
                                  (not loading?)
                                  (not scroll-anim?)
                                  (active-view-unchanged? last-db db)
                                  (state/any-background-loading? db))
       ;; Pure history scroll: repaint messages band + scrollbar, skip static chrome.
       ;; Inline images ride along: `render-scroll-frame!` re-places them with cheap
       ;; transmit-once placement escapes, so image sessions keep the fast path too.
       :scroll-frame? (and with-layout? (scroll-only-change? last-db db))
       ;; Pure input-text edit: only the bottom chrome changed, box height held.
       :input-only? (and with-layout? (not animate?) (input-only-change? last-db db cols))})))

(defn- choose-frame-path
  "Pick the cheapest repaint path from the precomputed `frame-change-flags`.
   Returns one of :header-hover :partial-live :header-spinner :scroll :input
   :full. Order matters — earlier (cheaper) paths win ties."
  [{:keys [header-hover-only? partial-live? header-spinner-only? scroll-frame? input-only?]}]
  (cond header-hover-only? :header-hover
        partial-live? :partial-live
        header-spinner-only? :header-spinner
        scroll-frame? :scroll
        input-only? :input
        :else :full))

(defonce ^:private history-media-viewport* (atom {:files {}}))

(defn- retain-visible-history-media!
  [sid visible-messages current-frame?]
  (let [[before after]
        (swap-vals! history-media-viewport*
                    (fn [{:keys [load] :as viewport}]
                      (cond
                        (not (current-frame?)) viewport
                        (not= sid (:sid viewport)) {:sid sid :files {}}
                        (nil? visible-messages) viewport
                        :else (let [current? (fn [[tid {:keys [revision]}]]
                                               (= revision (get visible-messages tid)))]
                                (cond-> (update viewport :files #(into {} (filter current?) %))
                                  (not (contains? visible-messages (:turn-id load))) (dissoc :load))))))]
    (when-let [{:keys [token]} (when-not (= (:load after) (:load before)) (:load before))]
      (vis/cancel! token))
    (doseq [[tid {:keys [paths]}] (:files before) :when (not (contains? (:files after) tid))]
      (timg/delete-view-attachments! paths))
    after))

(defn- history-media-revision
  [message]
  ;; Repair replaces the message, not the turn ID. In particular its fresh
  ;; transcript has no viewport paths, even when some pictures hit the cache.
  (select-keys message [:history-media :history-media-paths]))

(defn- read-visible-history-media!
  [sid {:keys [turn-id token] :as load} message]
  (let [loaded (volatile! nil)]
    (try
      (vreset! loaded (chat/load-visible-images sid message #(cancellation/cancelled? token)))
      (when (and @loaded (= load (:load @history-media-viewport*)))
        (state/dispatch [:history-media-loaded sid message @loaded]))
      (finally
        (let [paths (keys (:history-media-paths @loaded))
              entry {:paths paths :revision (history-media-revision (or @loaded message))}
              [before _] (swap-vals! history-media-viewport*
                                     (fn [viewport]
                                       (if (= load (:load viewport))
                                         (-> viewport (dissoc :load) (assoc-in [:files turn-id] entry))
                                         viewport)))]
          (if (= load (:load before))
            (state/dispatch [:bump-render-version])
            (timg/delete-view-attachments! paths)))))))

(defn- load-visible-history-media!
  ([sid messages visible] (load-visible-history-media! sid messages visible (constantly true)))
  ([sid messages visible current-frame?]
   (let [candidates (when visible
                      (into [] (keep (fn [{:keys [idx]}]
                                       (let [message (get messages idx)]
                                         (when (:history-media message) message))))
                            (rseq visible)))
         revisions (when visible (into {} (map (juxt :session-turn-id history-media-revision)) candidates))
         viewport (retain-visible-history-media! sid revisions current-frame?)]
     (when (and sid (current-frame?) (nil? (:load viewport)))
       (when-let [message (some #(when-not (contains? (:files viewport) (:session-turn-id %)) %) candidates)]
         (let [token (vis/cancellation-token)
               load {:turn-id (:session-turn-id message) :token token}]
           (when (compare-and-set! history-media-viewport* viewport (assoc viewport :load load))
             (vis/cancellation-set-future!
               token (vis/worker-future "tui-history-media" #(read-visible-history-media! sid load message))))))))))

(defn- paint-frame!
  "Run and measure EVERY repaint path, including input-only and header-only.
   Returns [layout publish-layout?]; only geometry changes publish a layout."
  [^TerminalScreen screen path cols rows db now-ms last-layout]
  (let [sidebar?
        (get-in db [:project-sidebar :open?])

        pane
        (chat-pane db cols rows)

        chat-cols
        (:cols pane)

        ;; The side panel repaints with every full frame; a docked one also narrows
        ;; the composer that the cheap typing path paints.
        live-panel
        (live-panel-layout db chat-cols)

        path
        (if (and live-panel (not= path :input)) :full path)

        ;; The focused side panel fades the chat; only a full frame fades it again.
        path
        (if (= :panel (focused-area db)) :full path)

        chat-cols
        (if (:is-docked live-panel) (:chat-cols live-panel) chat-cols)

        ;; Every cheap path paints only the chat pane, so it keeps the rail cells of the
        ;; last full frame. An overlay rail covers the pane, a focused rail fades the
        ;; chat, and a changed rail must paint again: each takes the full frame. The
        ;; typing path skips the rail check, because each key changes the tab draft.
        path
        (if (and sidebar?
                 (or (zero? (long (:base-left pane)))
                     (get-in db [:project-sidebar :focused?])
                     (and (not= path :input)
                          (not= @painted-rail (projects/paint-inputs db cols rows now-ms)))))
          :full
          path)

        ;; A full frame finds the chat pane itself. Every cheap path paints only the
        ;; chat pane, so the Zen column keeps its place.
        cols
        (case path
          :full
          cols

          :input
          chat-cols

          (:cols pane))

        gc-before
        (gc-totals)

        started-ns
        (System/nanoTime)

        phases
        (volatile! nil)

        result
        (binding [*frame-metrics*
                  phases

                  frame/*column-offset*
                  (:left pane)]

          (case path
            :header-hover
            (do (render-header-hover-frame! screen cols rows db) [last-layout false])

            :partial-live
            [(render-live-bubble-frame! screen cols rows db now-ms last-layout) true]

            :header-spinner
            (do (render-header-hover-frame! screen cols rows db) [last-layout false])

            :scroll
            [(render-scroll-frame! screen cols rows db now-ms last-layout) true]

            :input
            (do (binding [frame/*column-offset* (long (or (:chat-left last-layout) 0))]
                  (render-input-frame! screen cols rows db now-ms))
                [last-layout false])

            :full
            [(render-frame! screen cols rows db now-ms) true]))

        total-ms
        (nanos->ms started-ns (System/nanoTime))

        [gc-count gc-ms]
        (map - (gc-totals) gc-before)

        path-name
        (name path)]

    (log-slow-frame! (assoc @phases
                       :path path-name
                       :total-ms total-ms
                       :cols cols
                       :rows rows
                       :gc-count gc-count
                       :gc-ms gc-ms
                       :outside-phases-ms (max 0.0 (- total-ms (double (:total-ms @phases 0.0)))))
                     db)
    (record-frame! path-name total-ms db)
    (let [sid (get-in db [:session :id])
          messages (:messages db)]
      (load-visible-history-media! sid messages (when (second result) (or (:visible (first result)) []))
                                   ;; A worker can install new paths during this paint.
                                   ;; Do not retire those paths using an older snapshot.
                                   #(let [current @state/app-db]
                                      (and (= sid (get-in current [:session :id]))
                                           (identical? messages (:messages current))))))
    result))

(defn- park-wait-ms
  "How long the render thread should sleep before re-checking for work:
   the rest of the scroll tick while an ease is in flight, the spinner tick
   while a turn streams, else a defensive ~250ms idle cap on lost wakeups.

   `since-ease-ms` is the time since the last ease step. The painted frame has
   already used that part of the tick, so a full tick here cuts the ease rate."
  [db loading? since-ease-ms]
  (cond (scroll-anim-active? db) (max 1 (- (long scroll-anim-tick-ms) (long since-ease-ms)))
        loading? spinner-tick-ms
        :else 250))

(defn- render-loop!
  "The render thread's main loop. Sleeps on `state/render-monitor` and
   only paints when `:render-version` advances, the terminal gets
   resized, or - while loading - the spinner frame advances. Skips
   painting entirely while a dialog is up by failing to acquire
   `draw-lock`.

   The per-frame work is factored out so this body reads as a thin
   read -> ease -> classify -> paint -> park sequence: `ease-step!`
   advances the scroll ease, `frame-change-flags` + `choose-frame-path`
   pick the cheapest repaint path, `paint-frame!` runs it, and
   `park-wait-ms` says how long to sleep."
  [^TerminalScreen screen frame-rendered!]
  (loop [last-v
         -1

         last-cols
         -1

         last-rows
         -1

         last-frame-ms
         0

         last-db
         nil

         last-layout
         nil

         last-hover
         nil

         was-blocked?
         false

         last-ease-ms
         0]

    (let [db
          @state/app-db

          now-top
          (System/currentTimeMillis)

          ;; Advance the scroll ease BEFORE acquiring draw-lock so the re-read
          ;; inside the try/let below paints the freshly stepped offset.
          new-ease-ms
          (ease-step! db now-top last-ease-ms)]

      ;; STUCK-cancel self-heal: while a cancel is pending, poke the state layer on
      ;; the heartbeat (this loop wakes every spinner-tick-ms while loading) so a
      ;; dropped terminal `turn.completed` event can't wedge input for minutes.
      ;; The handler no-ops until the pending flag outlives its timeout.
      (when (:cancelling? db) (state/dispatch [:cancel-self-heal-tick]))
      ;; STUCK-turn self-heal: same heartbeat, for a turn the GATEWAY already
      ;; settled while this client still paints it live (dropped terminal event,
      ;; wedged attach worker). The handler throttles itself and only probes the
      ;; registry after the turn has outlived its grace window.
      (when (or (:loading? db) (state/any-background-loading? db))
        (state/dispatch [:turn-liveness-tick]))
      ;; A new transcript snapshot may carry only its first transport page. Finish
      ;; reading it on workers without requiring the reader to reveal missing rows.
      (when (or (not (identical? (:messages db) (:messages last-db)))
                (not (identical? (:progress db) (:progress last-db))))
        (state/dispatch [:load-activity-history]))
      (when-not (:shutdown? db)
        (let [version
              (long (or (:render-version @state/app-db) 0))

              ;; tryLock so a dialog session (which holds the lock for
              ;; seconds) doesn't pin us. Time out fast and re-poll.
              got-lock?
              (.tryLock ^ReentrantLock draw-lock 50 TimeUnit/MILLISECONDS)

              [rendered? new-cols new-rows new-frame-ms rendered-db rendered-layout rendered-hover
               new-was-blocked?]
              (if-not got-lock?
                ;; Lock contention while a dialog session paints onto
                ;; Lanterna's back buffer. Remember it so the next
                ;; successful render forces a full repaint over the
                ;; dialog cells - the partial-live / header-hover-only
                ;; paths only touch a subset of rows and would leave
                ;; the dialog overlay ghosted on screen.
                [false last-cols last-rows last-frame-ms last-db last-layout last-hover true]
                (try
                  ;; Re-read AFTER acquiring the lock - dialog state
                  ;; could have flipped while we were waiting.
                  (let [size
                        (screen-size screen)

                        cols
                        (.getColumns size)

                        rows
                        (.getRows size)

                        ;; Geometry changed under a live view: re-wrapping moves the
                        ;; bottom row in one step, and an ease across that step is the
                        ;; "whole turn reflows/scrolls by itself after a resize" bug.
                        ;; Land the scroll on the new geometry BEFORE reading app-db,
                        ;; so this very frame paints the settled position. Skipped on
                        ;; the first frame (last-cols -1) — nothing was painted yet.
                        _
                        (when (and (pos? (long last-cols))
                                   (or (not= last-cols cols) (not= last-rows rows)))
                          (state/dispatch [:terminal-resized]))

                        db
                        @state/app-db

                        now-ms
                        (System/currentTimeMillis)

                        loading?
                        (boolean (:loading? db))

                        any-loading?
                        (or loading?
                            (state/any-background-loading? db)
                            (lv/animating? (:live-views db))
                            @side-canvas-moving?)

                        scroll-anim?
                        (scroll-anim-active? db)

                        ;; F1 (help) / F2 (context) overlays LOCK the
                        ;; background: while one is up we suppress every
                        ;; incremental repaint path. The overlay paints once
                        ;; on the version bump that opened it and then sits
                        ;; still; a real change bumps :render-version and
                        ;; forces ONE full frame that repaints it cleanly.
                        overlay-open?
                        (overlay-locked? db)

                        animate?
                        (and (not overlay-open?)
                             (or (and any-loading?
                                      (>= (- (long now-ms) (long last-frame-ms))
                                          (long spinner-tick-ms)))
                                 (and scroll-anim?
                                      (>= (- (long now-ms) (long last-frame-ms))
                                          (long scroll-anim-tick-ms)))
                                 ;; A running timeline lane moves by the second;
                                 ;; the idle park wakes often enough to see it.
                                 (and (>= (- (long now-ms) (long last-frame-ms))
                                          (long lv/timeline-tick-ms))
                                      (lv/ticking? (:live-views db)))))

                        same-size?
                        (and (= last-cols cols) (= last-rows rows))

                        current-hover
                        (.hovered interactions/hit-map)

                        path
                        (choose-frame-path (frame-change-flags {:last-db last-db
                                                                :db db
                                                                :last-layout last-layout
                                                                :last-hover last-hover
                                                                :current-hover current-hover
                                                                :cols cols
                                                                :same-size? same-size?
                                                                :animate? animate?
                                                                :loading? loading?
                                                                :scroll-anim? scroll-anim?
                                                                :overlay-open? overlay-open?
                                                                :was-blocked? was-blocked?}))]

                    (if (and (not (:shutdown? db))
                             (not (:dialog-open? db))
                             (or (not= last-v version)
                                 (not= last-cols cols)
                                 (not= last-rows rows)
                                 animate?
                                 was-blocked?))
                      (let [[layout publish-layout?]
                            (paint-frame! screen path cols rows db now-ms last-layout)]
                        (reset! painted-frame {:screen screen :version (:render-version db)})
                        ;; Publish layout back to app-db without bumping the version (see
                        ;; no-render-bump-events).
                        (when publish-layout? (state/dispatch [:set-layout layout]))
                        ;; Terminal WIDTH change: every sticky height is keyed
                        ;; by the old bubble-w, so the whole transcript just
                        ;; fell back to estimates. Re-warm in the background so
                        ;; total-h re-settles while the user is idle instead of
                        ;; correcting - and jumping the scrollbar thumb - on
                        ;; their next scroll-up. Skipped on the first frame
                        ;; (last-cols -1): the startup path already warms.
                        (when (and (not= last-cols cols) (pos? (long last-cols)))
                          (virtual/rewarm! (:messages db)
                                           (max 1 (- cols render/MESSAGE_SIDE_PAD))
                                           (or (:settings db) {})
                                           {:session-id (get-in db [:session :id])
                                            :detail-expansions (:detail-expansions db)
                                            :on-warm #(state/dispatch [:bump-render-version])}))
                        ;; Cleared was-blocked? - the dialog overlay has just been painted
                        ;; over.
                        [true cols rows now-ms db layout current-hover false])
                      ;; Dialog still open (or nothing to paint) - keep
                      ;; the blocked flag sticky until we actually paint.
                      [false cols rows last-frame-ms last-db last-layout last-hover
                       (or was-blocked? (boolean (:dialog-open? db)))]))
                  (catch Throwable t
                    ;; Drawing must never crash the thread - a stray
                    ;; resize race or null cell will recover next frame.
                    (tel/log! {:level :warn
                               :id ::render-frame-failed
                               :data (throwable-log-data t)
                               :msg (str "render frame failed: " (or (ex-message t) (str t)))})
                    [false last-cols last-rows last-frame-ms last-db last-layout last-hover
                     was-blocked?])
                  (finally (.unlock ^ReentrantLock draw-lock))))]

          (when rendered? (frame-rendered!))
          (when-not rendered?
            ;; Park until the next dispatch wakes us, or until the
            ;; spinner needs to tick.
            (locking state/render-monitor
              (let [v-now
                    (long (or (:render-version @state/app-db) 0))

                    loading?
                    (or (boolean (:loading? @state/app-db))
                        (state/any-background-loading? @state/app-db)
                         (lv/animating? (:live-views @state/app-db))
                         @side-canvas-moving?)]

                (when (= v-now version)
                  (try (.wait ^Object state/render-monitor
                              (long (park-wait-ms @state/app-db
                                                  loading?
                                                  (- (System/currentTimeMillis)
                                                     (long new-ease-ms)))))
                       (catch InterruptedException _ nil))))))
          (recur (if rendered? version last-v)
                 (long (or new-cols last-cols))
                 (long (or new-rows last-rows))
                 (long new-frame-ms)
                 rendered-db
                 rendered-layout
                 rendered-hover
                 (boolean new-was-blocked?)
                 (long new-ease-ms)))))))

(defn- start-render-thread!
  "Spawn the render thread. Daemon so the JVM can still exit even if a bug traps
   it in the loop. The optional callback runs once, after the first successful paint."
  ([screen]
   (start-render-thread! screen
                         (fn []
                           nil)))
  ([^TerminalScreen screen on-first-frame]
   (let [first-frame?
         (atom true)

         notify-first-frame!
         (fn []
           (when (compare-and-set! first-frame? true false)
             (try (on-first-frame)
                  (catch Throwable t
                    (tel/log!
                      {:level :warn :id ::first-frame-callback-failed :data {:error (ex-message t)}}
                      "TUI first-frame callback failed.")))))

         t
         (Thread. ^Runnable
                  (fn []
                    (render-loop! screen notify-first-frame!))
                  "vis-tui-render")]

     (.setDaemon t true)
     (.start t)
     t)))

(def ^:private provider-limits-refresh-ms 60000)

(defn- active-provider-id
  []
  (or
    ;; Use the same provider precedence as the footer: session override, stored model,
    ;; then session default, then router default.
    (some-> (:session-model-pref @state/app-db)
            :provider
            not-empty
            keyword)
    ;; Poll the provider the ACTIVE SESSION routes through — the unified
    ;; per-session pref the footer model label and the engine already use.
    ;; Polling the global router default (resolve-effective-model) made the
    ;; usage row fetch the wrong plan's limits after a per-session switch.
    (when-let [sid (get-in @state/app-db [:session :id])]
      (some-> (vis/gateway-session-model-cached sid)
              :provider
              not-empty
              keyword))
    ;; A project `.vis/config.yml` overlay can set the session's own default.
    (when-let [sid (get-in @state/app-db [:session :id])]
      (some-> (vis/gateway-session-default-model-cached sid)
              :provider
              not-empty
              keyword))
    (when-let [router (try (vis/get-router) (catch Throwable _ nil))]
      (some-> (try (vis/resolve-effective-model router) (catch Throwable _ nil))
              :provider))))

(defn- start-provider-limits-thread!
  "Refresh provider limit metadata outside the render thread.

   `active-provider-id` is EXPENSIVE on some machines (~100ms: gateway
   session-model read + get-router/resolve-effective-model fallback — the
   same call behind the #29 footer lag), so it must NOT run on every 1s
   tick (#31). Each tick only reads app-db (cheap): the resolve fires
   solely when a refresh is actually DUE — the 60s stale window elapsed,
   a :force-provider-limits-refresh was dispatched, or the cheap change
   signal (session id + per-session model pref, the same source the
   footer reads) moved. Provider changes made OUTSIDE app-db (e.g. a
   router-default edit) are picked up by the 60s stale refresh."
  ^Thread []
  (let [t (Thread.
            ^Runnable
            (fn []
              (loop [last-provider-id nil
                     last-refresh-ms 0
                     last-signal ::init]

                (when-not (:shutdown? @state/app-db)
                  (let [db @state/app-db
                        now-ms (System/currentTimeMillis)
                        signal [(get-in db [:session :id]) (:session-model-pref db)]
                        forced? (:provider-limits-force? db)
                        stale? (>= (- now-ms (long last-refresh-ms))
                                   (long provider-limits-refresh-ms))
                        due? (or (not= signal last-signal) forced? stale?)
                        provider-id (if due? (active-provider-id) last-provider-id)
                        changed? (not= provider-id last-provider-id)
                        refresh? (and due? (or changed? stale? forced?))]

                    (try
                      (cond (and due? (nil? provider-id))
                            (when last-provider-id (state/dispatch [:clear-provider-limits]))
                            refresh? (state/dispatch [:set-provider-limits provider-id
                                                      (vis/gateway-provider-limits provider-id)]))
                      (catch Throwable t
                        (tel/log! {:level :warn
                                   :id ::provider-limits-refresh-failed
                                   :data {:provider provider-id :error (or (ex-message t) (str t))}
                                   :msg "Provider limits refresh failed"})))
                    (try (Thread/sleep 1000) (catch InterruptedException _ nil))
                    (recur provider-id (if refresh? now-ms last-refresh-ms) signal)))))
            "vis-tui-provider-limits")]
    (.setDaemon t true)
    (.start t)
    t))

(def ^:private workspace-refresh-ms 4000)

(defn- start-workspace-refresh-thread!
  "Keep gateway workspace identity and Git facts fresh between
   turns. The shared refresh path pins each response to its requesting tab and
   rejects obsolete snapshots; unchanged facts never churn the render loop."
  ^Thread []
  (let [t (Thread. ^Runnable
                   (fn []
                     (while (not (:shutdown? @state/app-db))
                       (try (state/refresh-workspace!)
                            (catch Throwable t
                              (tel/log! {:level :warn
                                         :id ::workspace-refresh-failed
                                         :data {:error (or (ex-message t) (str t))}
                                         :msg "Workspace refresh failed"})))
                       (try (Thread/sleep (long workspace-refresh-ms))
                            (catch InterruptedException _ nil))))
                   "vis-tui-workspace-refresh")]
    (.setDaemon t true)
    (.start t)
    t))

(defn- format-session-not-found
  "Build a friendly multi-line message for `--session-id` misses,
   listing the most recent sessions so the user has
   something to copy-paste."
  [cid]
  (let [available
        (try (vec (vis/gateway-list-sessions {:limit 10})) (catch Throwable _ []))

        line
        (fn [c]
          (let [id-str
                (str (get c "id"))

                id8
                (if (>= (count id-str) 8) (subs id-str 0 8) id-str)

                title
                (let [t (get c "title")]
                  (when-not (str/blank? t) t))]

            (str "  " id8 "  " (or title "(untitled)"))))]

    (str "Session not found: "
         cid
         (if (seq available)
           (str "\n\nAvailable sessions (most recent first):\n"
                (str/join "\n" (map line available))
                "\n\nUse the 8-char prefix or full UUID with --session-id.")
           "\n\nNo sessions exist yet - run `vis-agent tui` without --session-id first."))))

(defn- current-session-id
  []
  (some-> @state/app-db
          :session
          :id
          str))

(defn- app-picker!
  "List `views` under `title` and return the chosen view, or nil."
  [screen title views]
  (when-let [choice (with-dialog-lock #(dlg/list-dialog! screen
                                                         title
                                                         (app-surfaces/picker-items
                                                           views
                                                           (comp app-model/status-label
                                                                 app-model/status))
                                                         {:enter-label "open" :height :content}))]
    (some #(when (= (:view-id choice) (str (:id %))) %) views)))

(defn- open-picked-pane! [sid view] (state/dispatch [:app-pane-open sid (str (:id view))]))

(defn- open-picked-chat!
  [^TerminalScreen screen sid view]
  (let [size
        (.getTerminalSize screen)

        chat
        (chat-pane @state/app-db (.getColumns size) (.getRows size))]

    (with-dialog-lock #(app-surface/show-app! screen
                                              sid
                                              (str (:id view))
                                              {:band (app-surfaces/chat-band chat)
                                               :close-label "back to chat"
                                               :open-picture! (partial open-app-picture!
                                                                       screen)}))))

(defn- open-picked-session-app!
  [screen sid view]
  (let [target (app-surfaces/picked-target (:live-panel @state/app-db) view)]
    (if (= :chat target)
      (open-picked-chat! screen sid view)
      (do ((get {:close #(state/dispatch [:app-pane-close]) :pane #(open-picked-pane! sid view)}
                target))
          (state/dispatch [:bump-render-version :full-frame])))))

(defn- pick-session-app!
  [screen sid views]
  (when-let [view (app-picker! screen "Apps" views)]
    (if (:picker-global? view)
      (with-dialog-lock #(app-surface/show-app! screen
                                                nil
                                                (str (:id view))
                                                {:open-picture! (partial open-app-picture!
                                                                         screen)}))
      (open-picked-session-app! screen sid view))))

(defn- open-session-apps!
  "Pick a session or global app and open it in its declared surface."
  [screen]
  (let [db
        @state/app-db

        sid
        (current-session-id)

        views
        (app-surfaces/picker-views db)]

    ((get {:blocked (constantly nil)
           :empty #(vis/notify! "No app is open." :level :info)
           :ready #(pick-session-app! screen sid views)}
          (app-surfaces/picker-state (:dialog-open? db)
                                     views
                                     (boolean (some (complement :picker-global?) views))
                                     sid)))))

(defn- reveal-app!
  "Show the app that a press revealed, once it is open, where the session apps picker
   opens it. A dialog in front keeps the reveal waiting."
  [screen]
  (let [db @state/app-db]
    (when-let [reveal (when-not (:dialog-open? db) (:app-reveal db))]
      (let [sid (current-session-id)
            step (app-surfaces/reveal-step reveal sid (:app-views db) (System/currentTimeMillis))]

        (when (or (= :drop step) (map? step)) (state/dispatch [:app-reveal-clear reveal]))
        (case (:show step)
          :pane
          (do (state/dispatch [:app-pane-open sid (:view-id step)])
              (state/dispatch [:bump-render-version :full-frame]))

          :chat
          (open-picked-chat! screen sid {:id (:view-id step)})

          nil)))))

(defn- toggle-agent-dock!
  "Show or hide the agent table under the dock summary line (C-x b a or a click on the line)."
  []
  (when-let [sid (current-session-id)]
    (agent-team/toggle-dock! sid)
    (state/dispatch [:bump-render-version :full-frame])))

(defn- toggle-agent-timeline!
  "Switch the agent dock between its table and its timeline (C-x b l or a click on the switch)."
  []
  (when-let [sid (current-session-id)]
    (agent-team/toggle-timeline! sid)
    (state/dispatch [:bump-render-version :full-frame])))

(defn- toggle-zen-mode!
  "Show or hide the header and the footer (C-x b Z). The choice is saved like a Settings row."
  []
  (state/dispatch [:update-settings {:zen-mode (not (get-in @state/app-db [:settings :zen-mode]))}])
  (state/dispatch [:bump-render-version :full-frame]))

(defn- source-soul
  "The gateway soul of `source-sid`, the session the user started from, or nil."
  [source-sid]
  (when-let [sid (not-empty (str source-sid))]
    (try (vis/gateway-soul sid)
         (catch Throwable e
           (tel/log! {:level :warn :id ::new-session-source :data {:session-id sid} :error e}
                     "could not read the source session of a new session")
           nil))))

(defn- new-session-place
  "The `{:group-id :project-id}` that a new session joins. An explicit `:group-id`
   wins, and a group carries its own project. A session started without a group,
   project or root joins the group of `source-sid`, the session the user started
   from. Else an explicit `:project-id` wins. Then the project of `source-sid`, its
   tab and then the active project."
  [db {:keys [group-id project-id root]} source-sid]
  (let [soul
        (delay (source-soul source-sid))

        gid
        (or group-id
            (when-not (or project-id root)
              (some-> (get @soul "group_id")
                      str
                      not-empty)))]

    {:group-id gid
     :project-id (when-not gid
                   (or (some-> project-id
                               str
                               not-empty)
                       (some-> (get @soul "project_id")
                               str
                               not-empty)
                       (:project-id (some #(when (= (:active-tab-id db) (:id %)) %) (:tabs db)))
                       (:active-project-id db)))}))

(defn- create-tab-session!
  "Create the session for a new tab and file it in its group or project. This
   blocks, so call it on a worker. Returns the session with its group and project IDs."
  [config db opts source-sid]
  (let [{gid :group-id pid :project-id}
        (new-session-place db opts source-sid)

        project
        (some #(when (= pid (str (get % "id"))) %) (get-in db [:project-sidebar :items]))

        {:keys [id] :as session}
        (chat/make-session config
                           (cond-> {:root (or (:root opts) (get project "workspace_root") (:workspace/root db))
                                    :group-id gid}
                             (:runtime-id opts) (assoc :runtime-id (:runtime-id opts))))]

    (when pid (vis/gateway-assign-project! id pid))
    (assoc session :group-id gid :project-id pid)))

(defn- session-column-offset
  "Left column of the live session pane, so that a picker stays in that pane."
  [cols rows]
  (:left (chat-pane @state/app-db cols rows)))

(defn- pick-session-model!
  "Open the model picker in the live session pane and apply its choice."
  [screen]
  (when-not (:dialog-open? @state/app-db)
    (let [sid
          (current-session-id)

          current
          (when sid
            (or (:session-model-pref @state/app-db)
                (try (vis/gateway-session-model-cached sid) (catch Throwable _ nil))))]

      (when-let [choice
                 (with-dialog-lock
                   #(dlg/model-picker! screen current {:column-offset session-column-offset}))]
        (if (:reset? choice)
          (state/dispatch [:set-model nil nil])
          (state/dispatch [:set-model (:provider choice) (:model choice)]))))))

(defn- pick-session-reasoning!
  "Change the thinking level of the live session.

   Simplified modes step to the next of quick, balanced and deep. With simplified
   modes off, a list in the session pane offers every thinking level of the model."
  [screen]
  (when-not (:dialog-open? @state/app-db)
    (when-let [{:keys [id title items selected]} (state/reasoning-picker @state/app-db)]
      (if (= "reasoning_level" id)
        (state/dispatch [:cycle-reasoning-level])
        (when-let [choice (with-dialog-lock #(dlg/list-dialog! screen
                                                               title
                                                               items
                                                               {:height :content
                                                                :selected selected
                                                                :column-offset
                                                                session-column-offset}))]
          (state/dispatch [:set-reasoning-choice id (:value choice)]))))))

(defn- workspace-sessions
  []
  (let [db @state/app-db]
    (->> (concat (keep :session (vals (:tab-locals db))) [(:session db)])
         (filter :id)
         (reduce (fn [{:keys [seen out] :as acc} session]
                   (let [id (:id session)] ; UUID; hashes + equality work natively
                     (if (contains? seen id) acc {:seen (conj seen id) :out (conj out session)})))
                 {:seen #{} :out []})
         :out)))

(defn- release-workspace-sessions!
  "Detach every TUI view through the gateway lifecycle path. Busy turns stay
   daemon-owned; `chat/dispose!` releases the process client lease without
   cancelling them."
  []
  (run! chat/dispose! (workspace-sessions)))

(defn- quit-tui!
  "Stop only this UI. Gateway-owned active and queued turns keep running."
  []
  (state/dispatch [:shutdown])
  nil)

(defn- terminal-interrupt-action
  "Action for terminal-level interrupts (SIGINT from Ctrl+C, SIGTSTP from
   Ctrl+Z) that never reach Lanterna as KeyStrokes on some terminals.
   Match the in-band Ctrl+C contract: first interrupt clears a draft; the
   next interrupt on an empty editor exits the TUI."
  [db]
  (if (input-empty? (:input db)) :quit :clear-input))

(defn- handle-terminal-interrupt!
  []
  (case (terminal-interrupt-action @state/app-db)
    :clear-input
    (state/dispatch [:reset-input])

    :quit
    (quit-tui!)))

(defn- register-terminal-signal-handler!
  [signal-name f]
  (try (let [signal
             (Signal. signal-name)

             previous
             (Signal/handle signal
                            (reify
                              SignalHandler
                                (handle [_ _signal] (try (f) (catch Throwable _ nil)))))]

         (fn []
           (try (Signal/handle signal previous) (catch Throwable _ nil))))
       (catch IllegalArgumentException _ nil)
       (catch Throwable _ nil)))

(defn- register-terminate-handler!
  "SIGTERM ends the process outside the tear-down of the screen. Give the terminal its
   default background back first, then let the earlier handler end the process."
  []
  (try (let [signal
             (Signal. "TERM")

             previous
             (atom nil)]

         (reset! previous (Signal/handle signal
                                         (reify
                                           SignalHandler
                                             (handle [_ received]
                                               (try (input/reset-default-bg! @vis/tty-out)
                                                    (input/reset-cursor-color! @vis/tty-out)
                                                    (catch Throwable _ nil))
                                               (try (Signal/handle received @previous)
                                                    (Signal/raise received)
                                                    (catch Throwable _ nil))))))
         (fn []
           (try (Signal/handle signal @previous) (catch Throwable _ nil))))
       (catch Throwable _ nil)))

(defn- register-terminal-interrupt-handlers!
  []
  (let [cleanups (concat (keep #(register-terminal-signal-handler! % handle-terminal-interrupt!)
                               ["INT" "TSTP"])
                         (keep identity [(register-terminate-handler!)]))]
    (fn []
      (doseq [cleanup cleanups]
        (cleanup)))))

(defn- repair-session!
  [pending generation sid tab-id]
  (let [owns? #(and (identical? generation @pending)
                    (= tab-id (state/tab-id-for-session @state/app-db sid)))
        tasks-before (get-in @state/app-db [:background-tasks (str sid)])
        ready (some-> (vis/session-events-snapshot sid) chat/gateway-event->chunk)
        page (chat/history-page sid {:limit chat/resume-tail-turns})]
    (when (and ready (not (:failed page)))
      (let [before (state/repair-baseline @state/app-db tab-id)
            views (into [] (keep hi/live-view<-wire) (vis/gateway-live-views sid))
            queue (vis/queued-turns sid)
            token (Object.)
            read-input? (locking pending
                          (when (owns?)
                            (state/dispatch [:human-input-read sid token])
                            true))]
        (when read-input?
          (let [forms (pending-input-forms sid)]
            (locking pending
              (when (owns?)
                (state/dispatch [:repair-transcript tab-id sid (:messages page)])
                (state/dispatch [:repair-session-mirrors tab-id sid before views queue])
                (state/dispatch [:sync-background-tasks sid ready tasks-before])
                (agent-team/stream-ready! sid (:agents ready) (:team-clocks ready))
                (state/dispatch [:sync-agent-name tab-id ready])
                (state/dispatch [:sync-gateway-ready tab-id (assoc ready :is-repair true)])
                (state/dispatch [:human-input-read-result sid token forms])
                (vis/refresh-session-model! sid)
                (let [after (state/repair-baseline @state/app-db tab-id)]
                  (= (select-keys before [:pane-close-revision :queue-delete-revision])
                     (select-keys after [:pane-close-revision :queue-delete-revision])))))))))))

(defn- wait-repair-retry!
  []
  (Thread/sleep 500))

(defn- run-session-repair!
  [pending sid]
  (loop []
    (let [token @pending]
      (when (and token (not= :closed token))
        (if-let [tab-id (state/tab-id-for-session @state/app-db sid)]
          (if (try (repair-session! pending token sid tab-id)
                   (catch Exception e
                     (tel/log! {:level :debug :id ::session-repair-failed :error e
                                :msg "Session repair read failed"})
                     false))
            (when-not (compare-and-set! pending token nil) (recur))
            (when-not (= :closed @pending)
              (wait-repair-retry!)
              (recur)))
          (when-not (compare-and-set! pending token nil) (recur)))))))

(defn- attach-session!
  "Seed the tab before the event stream can dispatch newer state."
  [{:keys [id queue-paused] :as session}]
  (let [tab-id (state/tab-id-for-session @state/app-db id)]
    (state/dispatch [:sync-queue-paused tab-id {:queue-paused queue-paused}])
    (state/dispatch [:attach-running-turn tab-id session])))

(defn- subscribe-session-live!
  "Per-OPEN-session live subscription bundle. Returns a zero-arg cleanup fn.

   1. Host title writes (`titling/set-title-with-broadcast!` — async
      auto-title generation or a rename) dispatch `[:set-title]` so the next
      render frame paints the new title without polling. One listener stays
      subscribed per OPEN session (not just the active one), so a background
      tab's async auto-title lands live.

   2. A PERSISTENT gateway event stream (chat/subscribe-session-events!):
      queue-sync and turn-start events land even while the tab is IDLE (no
      blocking attach loop), so sibling TUIs/web stay in lockstep — a
      queued/edited/deleted message mirrors instantly, and a turn started
      elsewhere attaches this tab instead of leaving it frozen-idle."
  [session-id & [cursor]]
  (let [session-id
        (str session-id)

        listener
        (vis/add-title-listener! session-id
                                 (fn [new-title]
                                   ;; Dispatch for EVERY session (focused or not), carrying our
                                   ;; session-id so `:set-title` can relabel the owning tab even
                                   ;; when it's in the background.
                                   (state/dispatch [:set-title (or new-title "") session-id])))

        ;; Host signals when auto-title generation starts/ends so the
        ;; header can spinner the active tab. Scoped to the active session,
        ;; same as the value listener — a background generation must not
        ;; spinner the tab you're looking at.
        pending-listener
        (vis/add-title-pending-listener! session-id
                                         (fn [pending?]
                                           (when (= session-id (current-session-id))
                                             (state/dispatch [:title-loading (boolean pending?)]))))

        pending (atom nil)
        repair! (fn [chunk]
                  (let [token (Object.)
                        previous (locking pending
                                   (let [previous @pending]
                                     (when-not (= :closed previous)
                                       (reset! pending token)
                                       (when (:is-repair chunk)
                                         (state/dispatch [:sync-background-tasks session-id chunk])))
                                     previous))]
                    (when (nil? previous)
                      (vis/worker-future "tui-session-repair" (fn [] (run-session-repair! pending session-id))))))

        events-cleanup
        (try
          (chat/subscribe-session-events!
            session-id
            (fn [chunk]
              (when-let [tab-id (state/tab-id-for-session @state/app-db session-id)]
                (case (:phase chunk)
                  :session-deleted
                  (state/dispatch [:session-deleted session-id])

                  :queue-sync
                  (state/dispatch [:sync-queued-turn tab-id chunk])

                  ;; The gateway paused/resumed this session's queue after a
                  ;; provider failure — surface it next to the Queued strip.
                  :queue-paused
                  (state/dispatch [:sync-queue-paused tab-id chunk])

                  :turn-start
                  (do (state/dispatch [:sync-turn-clock tab-id chunk])
                      (state/dispatch [:sibling-turn-started tab-id chunk]))

                  :turn-metadata
                  (state/dispatch [:sync-turn-metadata tab-id chunk])

                  :turn-terminal
                  (state/dispatch [:sync-turn-terminal tab-id chunk])

                  :turn-attachment-words
                  (state/dispatch [:refresh-turn-attachment-words session-id chunk])

                  :title-sync
                  ;; Title generated/renamed in a SIBLING process (another
                  ;; TUI / web / the serve daemon) — the in-process value
                  ;; listener above never fires for those. :set-title
                  ;; resolves the OWNING tab from the titled session's id
                  ;; (a foreign copy may concern a different session; an
                  ;; unresolvable id is a no-op).
                  (state/dispatch [:set-title (or (:title chunk) "")
                                   (or (:session-id chunk) session-id)])

                  ;; Auth can complete while this tab is idle or waiting for its first token.
                  :provider-limits-changed
                  (state/dispatch [:force-provider-limits-refresh])

                  ;; Extensions in another client changed the slash commands.
                  :extensions-reloaded
                  (do (vis/refresh-session-model! session-id)
                      (refresh-slash-commands-after-reload! session-id (:reload-id chunk)))

                  ;; An extension of this session called vis.notice.
                  :notification
                  (when-not (str/blank? (str (:text chunk)))
                    (apply vis/notify!
                      (str (:text chunk))
                      (cond-> [:level
                               (get {"success" :success "warn" :warn "error" :error}
                                    (str (:level chunk))
                                    :info)]
                        (not-empty (:notice-id chunk))
                        (conj :id (:notice-id chunk))

                        (not-empty (:title chunk))
                        (conj :title (:title chunk))

                        (not-empty (:extension chunk))
                        (conj :source (:extension chunk))

                        (pos-int? (:duration-ms chunk))
                        (conj :ttl-ms (:duration-ms chunk))

                        ;; A session notice waits until its tab is in front.
                        (= "session" (:scope chunk))
                        (conj :session-id session-id))))

                  ;; Model preference changed for THIS session somewhere else —
                  ;; keep the tab's chip in sync with the shared store.
                  :model-sync
                  (do (vis/note-session-model! session-id
                                               (when (and (not-empty (str (:provider chunk)))
                                                          (not-empty (str (:model chunk))))
                                                 {:provider (str (:provider chunk))
                                                  :model (str (:model chunk))}))
                      (state/dispatch [:sync-session-model tab-id chunk]))

                  :agent-name-sync
                  (state/dispatch [:sync-agent-name tab-id chunk])

                  :goal-sync
                  (state/dispatch [:sync-session-goal tab-id chunk])

                  ;; The changed rows merge after the rows of the last ready frame.
                  :team-sync
                  (agent-team/team-updated! (or (:session-id chunk) session-id) chunk)

                  :task-sync
                  (state/dispatch [:sync-background-tasks session-id chunk])

                  :stream-lost
                  (agent-team/stream-lost! session-id)

                  ;; A run is BLOCKED on the operator in a process that is NOT
                  ;; this one — typically the serve daemon. The in-process `:tui`
                  ;; channel bus never crosses a JVM, so this stream is the only
                  ;; way that request reaches a terminal at all (issue #122).
                  ;; `hi/request<-wire` rehydrates the ENGINE's own view, and
                  ;; `:human-input-open` is idempotent by request id, so a
                  ;; request parked locally — which arrives on both routes —
                  ;; still opens exactly one dialog.
                  :human-input-open
                  (when-let [request (hi/request<-wire (:request chunk))]
                    (state/dispatch [:human-input-open (hi/init-form request) session-id]))

                  ;; ANY surface answered it, or it timed out.
                  :human-input-close
                  (state/dispatch [:human-input-close (:request-id chunk)])

                  ;; The PICTURE takes the same route out of the daemon as the form,
                  ;; and the terminal has had panes for it all along — it just never
                  ;; heard about a view raised in ANOTHER process, so a watched run
                  ;; painted on the phone and nowhere in the terminal. Every dispatch
                  ;; here is idempotent (open by view id, patch by seq, close by
                  ;; settled pane), so a view raised in THIS process — which arrives
                  ;; on both routes — is still painted exactly once.
                  :live-view-open
                  (when-let [view (hi/live-view<-wire (:view chunk))]
                    (state/dispatch [:live-view-open view]))

                  :live-view-patch
                  (when-let [patch (hi/live-patch<-wire (:patch chunk))]
                    (state/dispatch [:live-view-patch patch (:first-seq chunk)]))

                  :app-view-behind
                  (state/dispatch [:app-view-behind (:view-id chunk) (:last-seq chunk)])

                  :live-view-close
                  (when-let [view-id (:view-id chunk)]
                    (state/dispatch [:live-view-close view-id
                                     (hi/live-result<-wire (:result chunk)) session-id]))

                  ;; The server's `subscription.ready` verdict: it names the turn the
                  ;; DAEMON is running for this session right now, before any replay.
                  ;; Disagreement with the turn painted here is proof of a gap.
                   :gateway-elided
                   (repair! chunk)

                   :gateway-ready
                   (if (:is-repair chunk)
                     (repair! chunk)
                     (do (state/dispatch [:sync-background-tasks session-id chunk])
                         (agent-team/stream-ready! session-id (:agents chunk) (:team-clocks chunk))
                         (vis/refresh-session-model! session-id)
                         (read-human-input! session-id)
                         (read-app-states! session-id)
                         (state/dispatch [:sync-agent-name tab-id chunk])
                         (state/dispatch [:sync-gateway-ready tab-id chunk])))

                  nil)))
            cursor)
          (catch Throwable _
            (fn [])))

        _
        (vis/worker-future "tui-live-view-replay" #(replay-live-views! session-id))

        ;; The footer reads the model pref from this cache and never sends a request.
        _
        (vis/refresh-session-model! session-id)

        cleanup
        #(do (locking pending (reset! pending :closed))
             (vis/remove-title-listener! session-id listener)
             (vis/remove-title-pending-listener! session-id pending-listener)
             (events-cleanup))]

    ;; `run-chat!` owns these cleanups and drains them in its `finally`.
    ;; Do NOT install one JVM shutdown hook per tab: Java runs those hooks
    ;; concurrently, and removing N sessions one-by-one restarts the shared mux
    ;; while the JVM is finalizing. The gateway client has one process-level
    ;; finalization barrier that closes the mux without reconnecting.
    cleanup))

(defn- session-summary
  "Summary row for the session picker. The gateway folds `turn_count` + `modified_at`
   into every `list-sessions` soul server-side (ONE grouped SQL for the whole store), so
   a row is COMPLETE as it arrives and this only defaults the modified stamp for a
   session nothing has touched yet. The picker never asks about sessions one at a time —
   it reads a window, and what changes after that read arrives on the fleet stream."
  [session]
  (assoc session "modified_at" (or (get session "modified_at") (get session "created_at"))))

(defn- empty-untitled-session?
  [s]
  (let [title (get s "title")]
    (and (not (pos? (long (or (get s "turn_count") 0))))
         (or (str/blank? (str title))
             (#{"untitled" "untitled session"} (str/lower-case (str/trim (str title))))))))

(defn- session-sort-key
  "Default session picker ordering.

   A STAR is the one piece of ordering a human typed in themselves, so it outranks
   every heuristic below it: starred sessions lead, oldest star first. The gateway
   allocates `favorite_rank` as max + 1, so two stars can never tie.

   Then prefer sessions with real turns, then newest latest-turn/modified time,
   then higher turn count. This keeps the latest active session first while
   still pushing empty/new shells behind sessions with history."
  [s]
  (let [turn-count
        (get s "turn_count")

        modified-at
        (get s "modified_at")

        created-at
        (get s "created_at")

        favorite-rank
        (get s "favorite_rank")]

    ;; `latest-modified-first` compares DESCENDING, so the starred band needs the
    ;; LARGER key: negate the rank, and leave every unstarred row underneath it.
    [(if favorite-rank (- (long favorite-rank)) Long/MIN_VALUE)
     (if (pos? (long (or turn-count 0))) 1 0)
     (or (dlg/date->millis modified-at) (dlg/date->millis created-at) 0) (long (or turn-count 0))]))

(defn- latest-modified-first
  [sessions]
  (sort-by session-sort-key
           (fn [a b]
             (compare b a))
           sessions))

(defn- tui-session-summaries
  "Session rows this channel paints, newest-first. `opts` is the gateway's own window
   (`:limit`, `:after`, `:project-id`, `:id-prefix`, `:ids`): there is no fleet-wide call
   left here - every surface names the rows it needs and pays for those."
  [opts]
  (try (->> (vis/gateway-list-sessions opts)
            (map session-summary)
            latest-modified-first
            vec)
       (catch Throwable _ [])))

(defn- refresh-session-metadata!
  "Refresh the owning tab's archive state and title from one gateway record."
  [session-id]
  (when-let [session (try (vis/gateway-soul session-id) (catch Throwable _ nil))]
    (state/dispatch [:session-archive-changed session-id (get session "archived_at")])
    (let [title (get session "title")]
      (when-not (str/blank? (str title)) (state/dispatch [:set-title (str title) session-id])))))

(defn- retained-session?
  "True when the session has a hydrated tab in this TUI."
  [db session-id]
  (when-let [tab-id (state/tab-id-for-session db session-id)]
    (not (:pending? (some #(when (= tab-id (:id %)) %) (:tabs db))))))

(defn- select-session-target!
  "Focus a retained tab before scheduling its metadata refresh. Resume new sessions normally."
  [target-id open! refresh!]
  (when-not (= (str target-id) (current-session-id))
    (if (retained-session? @state/app-db target-id)
      (do (state/dispatch [:select-tab-by-session target-id]) (refresh! true))
      (if-let [session-result (chat/resume-session target-id)]
        (open! session-result true)
        (vis/notify! "Session no longer exists" :level :warn :ttl-ms copy-success-ttl-ms)))))

(defn- session-workspace
  "Workspace metadata pinned to `session-id`."
  [session-id]
  (try (vis/gateway-session-workspace session-id) (catch Throwable _ nil)))

(defn- abbrev-home
  "Shorten an absolute path by replacing the user's home dir with `~`."
  [^String p]
  (let [home (System/getProperty "user.home")]
    (if (and p home (str/starts-with? p home)) (str "~" (subs p (count home))) (str p))))

(defn- short-dir
  "A compact, IDENTIFYING directory label: home-abbreviated, and when still
   long, keeping the last two path segments (`…/parent/dir`) so two projects
   never collapse to the same head-truncated prefix in the navigator."
  [^String p]
  (when p
    (let [p (abbrev-home p)]
      (if (<= (count p) 22)
        p
        (let [segs (remove str/blank? (str/split p #"/"))]
          (if (<= (count segs) 2) p (str "…/" (str/join "/" (take-last 2 segs)))))))))

(defn- enrich-session-row
  "Attach the compact project directory the session navigator paints, read from the
   workspace map the gateway folds into every list-sessions row."
  [s]
  (let [ws (get s "workspace")]
    (assoc s :work-dir (short-dir (get ws "root")))))

(def ^:private picker-page-size
  "Rows the session PICKER opens on, and pulls at a time as the reader nears the end of
   what it holds. The whole fleet was ~825KB built in ~450ms on every C-g; a screen is
   fifty rows."
  50)

(def ^:private picker-search-rows
  "Rows one picker search asks for, freshest match first. The gateway searches the whole
   store, so a query can name more sessions than a reader will ever scroll; this bounds
   what one keystroke costs."
  60)

(defn- with-session-drafts
  [opts]
  (let [ids (state/session-draft-ids @state/app-db)]
    (cond-> opts
      (seq ids)
      (assoc :dirty ids))))

(defn- tui-session-page
  "One recency window, enriched for the navigator, and the cursor for its next
   page. The gateway orders blank searches by content time across projects,
   groups and stars, so the picker keeps that same order between pages."
  [opts]
  (let [page (vis/gateway-search-sessions "" (with-session-drafts opts))]
    {:sessions (mapv (comp enrich-session-row session-summary) (:sessions page))
     :next-cursor (:next-cursor page)}))

(defn- picker-first-page
  "The recency window the picker opens on, including the session in use. If
   newer sessions pushed it out of that window, read its own row by id so the
   dialog can select it without moving it ahead of newer sessions."
  [active-id]
  (let [page
        (tui-session-page {:limit picker-page-size})

        active
        (some-> active-id
                str)]

    (if (or (str/blank? active) (some #(= active (str (get % "id"))) (:sessions page)))
      page
      ;; The page stands without it: the row places the cursor, it does not make the list.
      (let [own (try (some-> (vis/gateway-soul active)
                             session-summary
                             enrich-session-row)
                     (catch Exception _ nil))]
        (cond-> page
          own
          (update :sessions conj own))))))

(defn- fleet-search-catalog
  "Complete project and group names for the picker, including archived and empty projects."
  []
  (let [{:keys [projects session-groups]}
        (vis/gateway-project-search-catalog)

        groups
        (or session-groups
            (mapcat (fn [project]
                      (vis/gateway-list-session-groups {:project-id (get project "id")
                                                        :archived :include}))
                    projects))]

    {:projects projects :groups (into {} (map (juxt #(str (get % "id")) identity)) groups)}))

(defonce ^:private picker-cache*
  ;; The last head page and catalog that the picker read. The next C-x s paints them at
  ;; once, and its own head page then replaces the rows.
  (atom {}))

(defonce ^:private picker-warming*
  ;; True while a background picker read runs. At most one runs at a time.
  (atom false))

(defn- picker-head!
  "Read the head page of the picker and keep it for the next open."
  [active-id]
  (let [page (picker-first-page active-id)]
    (swap! picker-cache* assoc :page page)
    page))

(defn- picker-catalog!
  "Read the project and group catalog of the picker and keep it for the next open."
  []
  (let [catalog (fleet-search-catalog)]
    (swap! picker-cache* assoc :catalog catalog)
    catalog))

(defn- warm-picker-cache!
  "Read the head page off the UI thread, and the catalog when none is kept, so the next
   C-x s opens on current rows. Returns false when a read already runs."
  [active-id]
  (boolean (when (compare-and-set! picker-warming* false true)
             (try (vis/worker-future "tui-picker-warm"
                                     (fn []
                                       (try (picker-head! active-id)
                                            (when-not (:catalog @picker-cache*) (picker-catalog!))
                                            (catch Throwable _ nil)
                                            (finally (reset! picker-warming* false)))))
                  true
                  (catch Throwable _ (reset! picker-warming* false) false)))))

(defn- refresh-picker-after-change!
  "Read the head page again after a picker action changed sessions. When the read
   fails, forget the kept rows, so the next open does not paint the old list."
  [active-id]
  (try (picker-head! active-id) (catch Throwable _ (swap! picker-cache* dissoc :page))))

(defn- show-session-picker!
  "Open the navigator without gateway I/O on the input thread. Rows and the catalog of
   the last read paint at once; the dialog then reads its head page again. The dialog
   owns page loading, retry and cancellation; a search answers its hits WITH their rows."
  ([screen active-id db] (show-session-picker! screen active-id db identity))
  ([screen active-id db selected!]
   (let [{:keys [page catalog]} @picker-cache*]
     (with-dialog-lock
       #(let [choice
              (dlg/navigator-dialog!
                screen
                {:sessions (:sessions page)
                 :next-cursor (:next-cursor page)
                 :groups (:groups catalog)
                 :projects (:projects catalog)
                 :load-initial (fn []
                                 (picker-head! active-id))
                 :load-more (fn [cursor scope]
                              (tui-session-page (assoc scope
                                                  :limit picker-page-size
                                                  :after cursor)))
                 :load-catalog picker-catalog!
                 :watch-fleet (fn [sink]
                                (try (vis/gateway-fleet-subscribe! sink)
                                     (catch Throwable _
                                       (fn []))))
                 :active-session-id active-id
                 :db db
                 :drafts (state/session-drafts db)
                 :recent-messages vis/fork-points
                 :search-sessions
                 (fn [q scope]
                   (try (let [answer (vis/gateway-search-sessions
                                       q
                                       (cond-> (with-session-drafts (assoc scope
                                                                      :limit picker-search-rows))
                                         (and (not (str/blank? q)) (nil? (:archived scope)))
                                         (assoc :archived :include)))]
                          {:sessions (mapv enrich-session-row
                                           (map session-summary (:sessions answer)))
                           :next-cursor (:next-cursor answer)
                           :total (:total answer)
                           :matches (into {}
                                          (map (fn [{:keys [id rank in-title? in-request? in-reply?
                                                            in-thinking? request-snippet
                                                            reply-snippet hits]}]
                                                 [id
                                                  {:rank rank
                                                   :kind (cond in-title? :title
                                                               (and in-request? in-reply?) :both
                                                               in-request? :request
                                                               in-reply? :reply
                                                               in-thinking? :thinking
                                                               :else :both)
                                                   :request-snippet request-snippet
                                                   :reply-snippet reply-snippet
                                                   :hits hits}]))
                                          (:matches answer))})
                        (catch Throwable _ nil)))})] (selected! choice) choice)))))

(def ^:private startup-session-window
  "How many newest rows a STARTUP lookup reads from the gateway. The gateway owns the
   order, so `--continue` and the no-sidecar workspace probe ask for this head instead
   of the fleet."
  15)

(defn- latest-project-session-id
  "Most recent non-empty session PINNED to this launch directory — the
   startup fallback when the per-place tab sidecar has nothing resumable
   (first launch here after the sidecar was lost, or every saved id is
   dead). Probes newest-first summaries, matching each session's pinned
   workspace root (`:root`) against the
   launch dir, across the `startup-session-window` newest rows. Every row carries its
   own folded `workspace` map, so the probe costs ONE windowed read and nothing per
   session."
  []
  (try (let [canonical
             #(try (.getCanonicalPath (java.io.File. (str %))) (catch Throwable _ (str %)))

             place
             (canonical (System/getProperty "user.dir"))]

         (->> (tui-session-summaries {:limit startup-session-window})
              (remove empty-untitled-session?)
              (some (fn [s]
                      (let [sid
                            (get s "id")

                            ws
                            (get s "workspace")

                            root
                            (get ws "root")]

                        (when (and root (= place (canonical root))) sid))))))
       (catch Throwable _ nil)))

(defonce ^:private persist-tabs-running*
  ;; True while a `persist-tabs!` worker is in flight. Guarantees at most ONE
  ;; persist runs at a time — concurrent persists last-writer-race the reorder
  ;; and can transiently reshuffle `project_position`.
  (atom false))

(defonce ^:private persist-tabs-pending*
  ;; A persist was requested while one was running. The in-flight worker
  ;; coalesces the burst into ONE more pass instead of spawning N scans.
  (atom false))

(defonce ^:private refresh-active-tab-running*
  ;; True while the coalescing active-tab refresh worker is in flight. At most one
  ;; runs; a burst of switches (held Tab) collapses into one trailing pass.
  (atom false))

(defonce ^:private refresh-active-tab-pending*
  ;; A refresh was requested while one was already running — loop once more.
  (atom false))

(defn- launch-root
  "Canonical path of the launch directory (`user.dir`) — the workspace root the
   auto-project binds to."
  []
  (try (.getCanonicalPath (java.io.File. (System/getProperty "user.dir")))
       (catch Throwable _ (System/getProperty "user.dir"))))

(defn- ensure-launch-project-id!
  "Resolve (and cache) the project bound to the launch root, get-or-creating it on
   first launch here. Returns the project id string, or nil when the gateway is
   unreachable (persistence then degrades to a no-op, never a crash)."
  []
  (or (:launch-project-id @state/app-db)
      (let [root
            (launch-root)

            nm
            (.getName (java.io.File. ^String root))

            pid
            (try (some-> (vis/gateway-ensure-project-for-root! root nm)
                         (get "id")
                         str)
                 (catch Throwable _ nil))]

        (when pid (state/dispatch [:init-project pid]))
        pid)))

(defonce ^:private launch-member-ids*
  ;; Session ids of the launch project's members AS THEY WERE ON DISK at startup.
  ;; A startup tab already in this set must NOT be persisted alone: a one-tab
  ;; reorder promotes it to `project_position` 0 and rotates the whole strip by
  ;; one on every relaunch.
  (atom #{}))

(defn- project-member-sessions
  "Souls belonging to `pid`, in manual (`project_position`) order — the
   project's tab set, oldest-position first. The GATEWAY cuts the listing to the
   project (`project_id=`), so a few tabs never cost a fleet download."
  [pid]
  (when pid
    (->> (try (vis/gateway-list-sessions {:project-id (str pid)}) (catch Throwable _ nil))
         (sort-by #(or (get % "project_position") Long/MAX_VALUE))
         vec)))

(defn- most-recent-session-ids
  "`sessions` as id strings, most recently active FIRST. This picks only WHICH
   member the startup tab resumes eagerly — the strip's ORDER stays the stored
   `project_position` (see `:order-project-tabs`)."
  [sessions]
  (->> sessions
       (sort-by #(- (long (or (dlg/date->millis (get % "modified_at"))
                              (dlg/date->millis (get % "created_at"))
                              0))))
       (mapv #(str (get % "id")))))

(defn- persist-tabs-order!
  "Persist an EXPLICIT project + ordered tab ids in ONE gateway call. LOOSE tabs
   (no project) and brand-new ones are ADOPTED into `pid` server-side; tabs OWNED
   by ANOTHER project are GUESTS — never stolen. `project_position` is rewritten to
   match `ids` (member-scoped, so guests drop out of the order automatically). A
   single round-trip — the gateway derives loose-vs-guest from the DB, so no
   client-side session scan or per-tab assign loop is needed. BLOCKS on the one
   round-trip — call OFF the input thread. Best effort — a gateway hiccup is
   swallowed."
  [pid ids]
  (when (and pid (seq ids))
    (try (vis/gateway-reorder-project-sessions! pid ids) (catch Throwable _ nil))))

(defn- project-page-size
  "Keep the gateway window close to the terminal height, with room for project bands."
  []
  (max 5 (min 30 (- (long (or (get-in @state/app-db [:layout :rows]) 24)) 10))))

(defn- project-search-page-size
  "A search hit may have a snippet below it; keep both inside one terminal page."
  []
  (max 5 (min 40 (quot (- (long (or (get-in @state/app-db [:layout :rows]) 24)) 8) 2))))

(def ^:private project-search-rows
  "Hits one sidebar search asks for. The store bounds a transcript search at 200 sessions
   (`db-search-session-matches`), so this is the whole answer, painted a page at a time."
  200)

(defn- show-project-search-page!
  "Paint one page of the hits a search already answered. Every hit arrived WITH its row,
   so turning a page reads nothing from the gateway."
  [request-id hits offset]
  (let [limit (project-search-page-size)]
    (state/dispatch [:project-search-loaded request-id hits (vec (take limit (drop offset hits)))
                     offset limit (< (+ offset limit) (count hits))])))

(defn- search-projects!
  "Settle typing before the gateway search; stale queries never repaint."
  [field]
  (let [request-id
        (str (java.util.UUID/randomUUID))

        needle
        (str/trim (:text field))]

    (state/dispatch [:project-search-change field request-id])
    (when (seq needle)
      (vis/worker-future
        "tui-project-search"
        (fn []
          (Thread/sleep 200)
          (when (= request-id (get-in @state/app-db [:project-sidebar :search :request-id]))
            (try
              (let [answer
                    (vis/gateway-search-sessions needle
                                                 {:limit project-search-rows :archived :include})

                    match-by-id
                    (into {} (map (juxt :id identity)) (:matches answer))

                    hits
                    (into []
                          (keep (fn [session]
                                  (when-let [match (get match-by-id (str (get session "id")))]
                                    {:session session :match match})))
                          (:sessions answer))]

                (when (= request-id (get-in @state/app-db [:project-sidebar :search :request-id]))
                  (show-project-search-page! request-id hits 0)))
              (catch Throwable _
                (state/dispatch [:project-search-failed request-id "gateway unavailable"])))))))))

(defn- page-focus-index
  "Compute the cursor against the page and group rows a gateway answer will paint."
  [db pid page group-page]
  (let [sidebar
        (:project-sidebar db)

        changes
        (cond-> {:pages (assoc (:pages sidebar) pid page)}
          group-page
          (assoc :groups
            (assoc (:groups sidebar) pid (:groups group-page)) :group-total
            (assoc (:group-total sidebar) pid (:total group-page))))]

    (projects/focused-index db changes)))

(defn- load-project-page!
  "Read one saved-session window and the project's groups, never preallocating local views.
  Every live group comes back whole; only archived groups come one page at a time."
  [pid & [automatic?]]
  (let [request-id
        (str (java.util.UUID/randomUUID))

        page
        (get-in @state/app-db [:project-sidebar :pages pid])

        draft-ids
        (state/session-draft-ids @state/app-db)

        page
        (cond-> page
          (not= (set (:dirty page)) draft-ids)
          (assoc :after
            nil :history
            []))

        limit
        (project-page-size)

        session-archive?
        (true? (get-in @state/app-db [:project-sidebar :session-archived? pid]))

        group-archive?
        (true? (get-in @state/app-db [:project-sidebar :group-archived? pid]))

        session-archive
        (if session-archive? :only :exclude)

        group-archive
        (if group-archive? :only :exclude)

        ;; Live groups are never paged: without a window the gateway answers every live
        ;; group and the sessions filed under it. Only the archive steps through pages.
        group-limit
        (when group-archive? state/archived-groups-page-size)

        group-offset
        (when group-archive? (long (or (:group-offset page) 0)))

        request-page
        (assoc page
          :loading? (or (:loading? page) (not automatic?))
          :error nil
          :request-id request-id)]

    (state/dispatch [:project-page-request pid request-id
                     (when-not automatic? (page-focus-index @state/app-db pid request-page nil))
                     automatic? draft-ids])
    (vis/worker-future
      "tui-project-page"
      (fn []
        (try
          (let [group-window
                {:project-id pid
                 :dirty draft-ids
                 :archived group-archive
                 :grouped :aside
                 :group-limit group-limit
                 :group-offset group-offset
                 :shelf-limit (state/shelf-limit @state/app-db pid)}

                sessions
                (vis/gateway-list-sessions-page (assoc group-window
                                                  :limit limit
                                                  :after (:after page)
                                                  :archived session-archive))

                ;; The two sets switch archives independently, and only the head carries the wall.
                group-head
                (if (and (= group-archive session-archive) (nil? (:after page)))
                  sessions
                  (vis/gateway-list-sessions-page (assoc group-window :limit 1)))

                groups
                (or (:session-group-page group-head)
                    (vis/gateway-list-session-groups-page
                      {:project-id pid :archived group-archive :limit group-limit :offset group-offset}))

                grouped
                (:grouped group-head)

                active-id
                (when (= pid (:active-project-id @state/app-db))
                  (some-> (get-in @state/app-db [:session :id])
                          str))

                loaded?
                (some #(= active-id (str (get % "id")))
                      (concat (:sessions sessions) grouped (:awaiting sessions)))

                current
                (when (and active-id (not loaded?))
                  (first (:sessions (vis/gateway-list-sessions-page {:ids [active-id]
                                                                     :archived session-archive}))))

                page-data
                (assoc (dissoc sessions :session-group-page)
                  :grouped grouped
                  :grouped-rest (:grouped-rest group-head)
                  :current current)

                db
                @state/app-db

                next-page
                (merge (get-in db [:project-sidebar :pages pid])
                       (assoc page-data
                         :loading? false
                         :error nil))]

            (state/dispatch [:project-page-loaded pid request-id page-data groups
                             (when-not automatic? (page-focus-index db pid next-page groups))
                             automatic?]))
          (catch Throwable _
            (let [db
                  @state/app-db

                  next-page
                  (assoc (get-in db [:project-sidebar :pages pid])
                    :loading? false
                    :error "Load failed")]

              (state/dispatch [:project-page-failed pid request-id
                               (page-focus-index db pid next-page nil)]))))))))

(defn- refresh-projects!
  "Refresh gateway-owned projects off the input thread, retaining the last usable list."
  [& [automatic?]]
  (when-not automatic? (state/dispatch [:project-sidebar {:loading? true :error nil}]))
  (vis/worker-future
    "tui-projects"
    (fn []
      (try
        (let [items
              (projects/with-gateway-counts (vec (vis/gateway-list-projects))
                                            (vis/gateway-projects-overview (with-session-drafts
                                                                             {})))

              sidebar
              (:project-sidebar @state/app-db)

              first-id
              (or (when (some #(= (:active-project-id @state/app-db) (str (get % "id"))) items)
                    (:active-project-id @state/app-db))
                  (some-> items
                          first
                          (get "id")
                          str))

              expanded
              (or (:expanded sidebar) (if first-id #{first-id} #{}))

              changes
              {:items items :pages (or (:pages sidebar) {}) :expanded expanded :loading? false}]

          (state/dispatch [:project-sidebar
                           (assoc changes :index (projects/focused-index @state/app-db changes))])
          (doseq [pid
                  expanded

                  :when (some #(= pid (str (get % "id"))) items)]

            (load-project-page! pid automatic?)))
        (catch Throwable _
          (state/dispatch [:project-sidebar {:loading? false :error "Load failed · r retry"}]))))))

(defn- created-project-ids
  "Ids of the projects in `items` that hold the sessions of `frames`, or nil when a
   frame names no project in `items`. Only a full read shows such a session."
  [items frames]
  (reduce (fn [ids frame]
            (let [pid
                  (str (get frame "project_id"))

                  root
                  (str (get frame "root"))]

              (if-let [id (some (fn [item]
                                  (when (or (and (seq pid) (= pid (str (get item "id"))))
                                            (and (seq root)
                                                 (= root (str (get item "workspace_root")))))
                                    (str (get item "id"))))
                                items)]
                (conj ids id)
                (reduced nil))))
          #{}
          frames))

(defn- refresh-project-counts!
  "Read the project counts again and keep the loaded rows. With a kept ETag an
   unchanged answer is a 304."
  []
  (vis/worker-future "tui-project-counts"
                     (fn []
                       (try (let [overview (vis/gateway-projects-overview (with-session-drafts {}))]
                              (state/dispatch [:project-sidebar
                                               {:items (projects/with-gateway-counts
                                                         (vec (get-in @state/app-db
                                                                      [:project-sidebar :items]))
                                                         overview)}]))
                            (catch Throwable _ nil)))))

(defn- refresh-created-projects!
  "Show the sessions that `frames` announce as created or forked. Read the project
   counts and the page of each expanded project that holds one, not every project."
  [frames]
  (let [sidebar
        (:project-sidebar @state/app-db)

        pids
        (created-project-ids (:items sidebar) frames)]

    (if (nil? pids)
      (refresh-projects! true)
      (do (refresh-project-counts!)
          (doseq [pid
                  pids

                  :when (contains? (set (:expanded sidebar)) pid)]

            (load-project-page! pid true))))))

(defn- refresh-moved-projects!
  "Read the project counts and each expanded page that shows one of `sids`.
   With a kept ETag an unchanged page is a 304."
  [sids]
  (let [db
        @state/app-db

        expanded
        (set (get-in db [:project-sidebar :expanded]))]

    (refresh-project-counts!)
    (doseq [pid
            (into #{} (mapcat #(state/session-page-ids db %)) sids)

            :when (contains? expanded pid)]

      (load-project-page! pid true))))

(def ^:private projects-safety-poll-ms
  "The gap between two full sidebar reads without a fleet frame. The fleet stream
   carries every change of this gateway; this read only catches a missed frame."
  60000)

(defn- patch-picker-rows!
  "Apply `f` to the kept picker row of `sid`. A nil result removes the row. The
   next C-x s then paints current rows without a background read."
  [sid f]
  (swap! picker-cache* (fn [cache]
                         (cond-> cache
                           (:page cache)
                           (update :page state/patch-session-rows sid f))))
  nil)

(defn- apply-fleet-frame!
  "Apply one fleet frame to the sidebar and the kept picker rows. Returns
   `:created` when only a read can show the change, `:status` when the row may
   also move in its page, `:counts` when only the project counts changed, else
   nil. The row change itself never reads the gateway."
  [event]
  (let [sid (str (get event "session_id"))]
    (case (get event "type")
      "event.elided"
      (do (apply-global-app-frame! event) :resync)

      "session.created"
      :created

      "session.status"
      (do (state/dispatch [:project-session-status sid event])
          (patch-picker-rows! sid (state/status-row-patch event))
          :status)

      "session.title_updated"
      (let [title (str (get event "title"))]
        (state/dispatch [:project-session-retitled sid title])
        (patch-picker-rows! sid #(assoc % "title" title))
        nil)

      "session.deleted"
      (do (state/dispatch [:project-session-removed sid])
          (patch-picker-rows! sid (constantly nil))
          :counts)

      "settings.changed"
      (do (dlg/note-settings-changed!) nil)

      ;; A frame of a global app, or a new connection that reads them again.
      (do (apply-global-app-frame! event) nil))))

(defn- start-projects-refresh!
  "Follow fleet deltas and catch a missed frame with a slow full read. A status,
   title or delete frame changes the loaded rows in place; status and delete then
   read only the project counts. A created or forked session reads only its own
   project. The same frames keep the kept rows of the C-x s picker current."
  []
  (let [counts?
        (atom false)

        ;; Sessions of `session.status` frames since the last tick. A status change can
        ;; move a row into the awaiting strip, so the page that shows it is read again.
        moved
        (atom #{})

        ;; `session.created` frames since the last tick; each names its project.
        created
        (atom [])

        ;; The interrupt below only ends the 1s sleep, so the loop also reads this flag.
        stopped?
        (atom false)

        stop
        (try (vis/gateway-fleet-subscribe! (fn [event]
                                             (case (apply-fleet-frame! event)
                                               :resync
                                               (do (refresh-projects! true) (warm-picker-cache! (current-session-id)))

                                               :created
                                               (swap! created conj event)

                                               :status
                                               (swap! moved conj (str (get event "session_id")))

                                               :counts
                                               (reset! counts? true)

                                               nil)))
             (catch Throwable _
               (fn [])))

        thread
        (Thread.
          ^Runnable
          (fn []
            (loop [last-read
                   0

                   last-drafts
                   (state/session-draft-ids @state/app-db)

                   last-picker
                   nil]

              (when-not (or @stopped? (:shutdown? @state/app-db))
                (let [db
                      @state/app-db

                      sidebar
                      (:project-sidebar db)

                      drafts
                      (state/session-draft-ids db)

                      now
                      (System/currentTimeMillis)

                      ready?
                      (and (:open? sidebar)
                           (not (:adding sidebar))
                           (not (:search sidebar))
                           (not (:removing sidebar))
                           (not (:loading? sidebar))
                           (not-any? :loading? (vals (:pages sidebar))))

                      due?
                      (and ready?
                           (or (not= drafts last-drafts)
                               (>= (- now last-read) (long projects-safety-poll-ms))))

                      ;; Only a session switch or a draft change reads the picker head. A
                      ;; fleet frame patches the kept rows, and an open reads them again.
                      picker-key
                      [(str (get-in db [:session :id])) drafts]

                      picker-started?
                      (and (not= picker-key last-picker) (warm-picker-cache! (first picker-key)))]

                  (cond due? (do (reset! counts? false)
                                 (reset! moved #{})
                                 (reset! created [])
                                 (refresh-projects! true))
                        (not (:open? sidebar))
                        (do (reset! counts? false) (reset! moved #{}) (reset! created []))
                        (and ready? (seq @created)) (do (reset! counts? false)
                                                        (reset! moved #{})
                                                        (refresh-created-projects!
                                                          (first (reset-vals! created []))))
                        (and ready? (seq @moved)) (do (reset! counts? false)
                                                      (refresh-moved-projects!
                                                        (first (reset-vals! moved #{}))))
                        (and ready? @counts?) (do (reset! counts? false) (refresh-project-counts!)))
                  (try (Thread/sleep 1000) (catch InterruptedException _ nil))
                  (recur (if due? now last-read)
                         (if due? drafts last-drafts)
                         (if picker-started? picker-key last-picker))))))
          "vis-tui-projects-refresh")]

    (.setDaemon thread true)
    (.start thread)
    (fn []
      (reset! stopped? true)
      (stop)
      (.interrupt thread)
      (try (.join thread 500) (catch InterruptedException _ nil)))))

(defn- request-project!
  "Expand/collapse a project. Its saved rows arrive on demand, not as local tabs."
  [project _open!]
  (when-let [pid (some-> (get project "id")
                         str)]
    (let [sidebar (:project-sidebar @state/app-db)
          expanded (:expanded sidebar)
          open? (not (contains? expanded pid))]

      (state/dispatch [:project-sidebar
                       {:expanded ((if open? conj disj) (or expanded #{}) pid) :focused? true}])
      (when (and open? (not (get-in sidebar [:pages pid :sessions]))) (load-project-page! pid)))))

(defn- choose-project!
  "Open this project's current view, one saved session, or a fresh session in its root."
  [project open-saved! start-new!]
  (when-let [pid (some-> (get project "id")
                         str)]
    (state/dispatch [:project-sidebar {:adding nil :focused? true :error nil}])
    (if (some #(= pid (:project-id %)) (:tabs @state/app-db))
      (state/dispatch [:select-project pid [] (str (java.util.UUID/randomUUID))])
      (vis/worker-future
        "tui-choose-project"
        (fn []
          (try (let [page (vis/gateway-list-sessions-page
                            {:project-id pid :limit 1 :grouped :aside :group-limit 1 :shelf-limit 1})
                     saved (first (concat (:sessions page) (:grouped page)))]

                 (if-let [sid (some-> (get saved "id")
                                      str)]
                   (open-saved! sid)
                   (let [build-id (str (java.util.UUID/randomUUID))]
                     (state/dispatch [:select-project pid [] build-id])
                     (start-new! (get project "workspace_root") build-id))))
               (catch Throwable error
                 (state/dispatch [:project-sidebar
                                  {:error (str "Choose failed · " (ex-message error))}]))))))))

(defn- add-project!
  "Get or create a root-bound project from a path typed in the rail's own field."
  [path select!]
  (when-not (str/blank? path)
    (state/dispatch [:project-sidebar {:loading? true :error nil}])
    (vis/worker-future "tui-add-project"
                       (fn []
                         (try (let [project (vis/gateway-ensure-project-for-root! (str/trim path))]
                                (refresh-projects!)
                                (select! project))
                              (catch Throwable _
                                (state/dispatch [:project-sidebar
                                                 {:loading? false
                                                  :error "Add failed · check directory"}])))))))

(defn- move-project!
  "Give `project` the folder at `path`. The gateway moves the project's sessions
   with it, and it refuses a missing folder or a folder of another project."
  [project path]
  (let [pid
        (some-> (get project "id")
                str)

        root
        (str/trim (str path))]

    (when (and pid (not (str/blank? root)))
      (state/dispatch [:project-sidebar {:loading? true :error nil}])
      (vis/worker-future
        "tui-move-project"
        (fn []
          (try (vis/gateway-update-project! pid {:workspace-root root})
               (refresh-projects!)
               (vis/notify! (str "Moved " (projects/project-label project) " to its new folder")
                            :level :success
                            :ttl-ms copy-success-ttl-ms)
               (catch Throwable error
                 (state/dispatch [:project-sidebar
                                  {:loading? false
                                   :error (str "Move failed · " (ex-message error))}]))))))))

(defn- create-project-folder!
  "Create a folder in the gateway listing. Then add it as a project, or give it to the
   project whose folder the field changes."
  [screen field add!]
  (if-let [parent (:listing-path field)]
    (when-let [entered (with-dialog-lock
                         #(dlg/text-input-dialog! screen "New folder" "Folder name"))]
      (let [name (str/trim entered)]
        (when-not (str/blank? name)
          (when-not (get-in @state/app-db [:project-sidebar :saving?])
            (state/dispatch [:project-sidebar {:saving? true :error nil}])
            (vis/worker-future
              "tui-create-project-folder"
              (fn []
                (try (let [path (get (vis/gateway-create-directory! parent name) "path")]
                       (when-not (seq path)
                         (throw (ex-info "Gateway did not return the folder path" {})))
                       (state/dispatch [:project-sidebar {:adding nil :saving? false}])
                       (if-let [project (:moving field)]
                         (move-project! project path)
                         (add! path)))
                     (catch Throwable error
                       (state/dispatch [:project-sidebar
                                        {:saving? false
                                         :error (str "Folder failed · "
                                                     (ex-message error))}])))))))))
    (state/dispatch [:project-sidebar {:error "Wait for the folder listing"}])))

(defn- group-color-items
  "One pick row per palette token, straight from the gateway contract's closed
   `session_group_color` vocabulary."
  []
  (mapv (fn [token]
          {:id token :label (str "● " (str/capitalize (str token)))})
        gateway-contract/session-group-colors))

(defn- group-move-items
  "Pick rows for a move: every group of the project, then the two verbs a move
   always offers — a fresh group, or no group at all."
  [groups]
  (vec (concat (mapv (fn [group]
                       {:id (str (get group "id"))
                        :label (str (get group "name") "  (" (get group "session_count" 0) ")")})
                     groups)
               [{:id ::new-group :label "New group…"}
                {:id ::remove-group :label "Remove from group"}])))

(defn- move-project-sessions!
  "File the chosen saved IDs one at a time, clearing only successful selections."
  [pid ids gid]
  (when (and pid (seq ids))
    (vis/worker-future "tui-project-group-move"
                       (fn []
                         (let [succeeded
                               (reduce (fn [moved sid]
                                         (try (vis/gateway-assign-session-group! sid gid)
                                              (conj moved sid)
                                              (catch Throwable _ moved)))
                                       []
                                       ids)

                               failed
                               (- (count ids) (count succeeded))]

                           (state/dispatch [:project-sessions-moved pid succeeded])
                           (refresh-projects!)
                           (vis/notify!
                             (if (pos? failed)
                               (str "Could not move " failed " of " (count ids) " sessions")
                               (str (if gid "Moved " "Ungrouped ") (count ids) " sessions"))
                             :level (if (pos? failed) :warn :success)
                             :ttl-ms copy-success-ttl-ms))))))

(defn- create-group!
  "Ask for a group name and colour, create it inside `pid`, and refresh the rail.
   Returns the new group, or nil when the human cancels or the name is taken -
   a group is addressed by the name a human typed, so a duplicate is a conflict."
  [screen pid]
  (when-let [entered (with-dialog-lock #(dlg/text-input-dialog!
                                          screen
                                          "New group" "Group name"
                                          :body "A group holds sessions inside this project"))]
    (when-not (str/blank? (str entered))
      (let [color (:id (with-dialog-lock
                         #(dlg/select-dialog! screen "Group colour" (group-color-items))))
            group (try (vis/gateway-create-session-group! (cond-> {:name (str/trim (str entered))
                                                                   :project-id pid}
                                                            color
                                                            (assoc :color color)))
                       (catch Throwable _ nil))]

        (if (get group "id")
          (do (refresh-projects!)
              (vis/notify! "Created group" :level :success :ttl-ms copy-success-ttl-ms)
              group)
          (do (vis/notify! "Could not create that group - the name may already be taken"
                           :level :warn
                           :ttl-ms copy-success-ttl-ms)
              nil))))))

(defn- move-session-to-group!
  "Move ONE session into a group inside its own project: pick an existing group,
   make a fresh one, or leave the session ungrouped inside the project. Groups live
   inside a project, so a session without one is asked to join a project first."
  [screen sid]
  (when sid
    (let [pid (some-> (try (vis/gateway-soul (str sid)) (catch Throwable _ nil))
                      (get "project_id")
                      str
                      not-empty)]
      (if-not pid
        (vis/notify! "Add this session to a project first - groups live inside one"
                     :level :warn
                     :ttl-ms copy-success-ttl-ms)
        (let [groups (try (vis/gateway-list-session-groups {:project-id pid})
                          (catch Throwable _ nil))
              pick (with-dialog-lock #(dlg/searchable-select! screen
                                                              "Move session to group…"
                                                              (group-move-items groups)
                                                              {:placeholder "Type to filter groups…"
                                                               :enter-label "move"}))]

          (when pick
            (let [gid (cond (= (str ::new-group) (str (:id pick))) (get (create-group! screen pid)
                                                                        "id")
                            (= (str ::remove-group) (str (:id pick))) nil
                            :else (:id pick))]
              (when (or (= (str ::remove-group) (str (:id pick))) gid)
                (try (vis/gateway-assign-session-group! (str sid) gid) (catch Throwable _ nil))
                (refresh-projects!)
                (vis/notify! (if gid "Moved session to group" "Removed session from group")
                             :level :success
                             :ttl-ms copy-success-ttl-ms)))))))))

(defn- rename-session!
  "Ask for a new title of the session `sid`, then send it to the gateway. The field
   starts with `title`, the current title."
  [screen sid title]
  (when sid
    (when-let [entered (with-dialog-lock #(dlg/text-input-dialog! screen
                                                                  "Rename session" "Session name"
                                                                  :initial (str (or title ""))))]
      (if (str/blank? (str entered))
        (vis/notify! "A session name cannot be empty" :level :warn :ttl-ms copy-success-ttl-ms)
        (when (not= (str/trim (str entered)) (str/trim (str title)))
          (vis/worker-future "tui-session-rename"
                             (fn []
                               (try (vis/gateway-set-session-title! sid (str/trim (str entered)))
                                    (state/dispatch [:project-session-retitled sid
                                                     (str/trim (str entered))])
                                    (refresh-projects!)
                                    (catch Throwable _
                                      (vis/notify! "Could not rename session"
                                                   :level :warn
                                                   :ttl-ms copy-success-ttl-ms))))))))))

(defn- rename-current-session!
  "C-x s r: rename the session of the current tab."
  [screen]
  (when-let [sid (current-session-id)]
    (rename-session! screen
                     sid
                     (get (try (vis/gateway-soul (str sid)) (catch Throwable _ nil)) "title"))))

(def ^:private export-notice-ttl-ms
  "How long the notice of an export stays: the person reads the path and can click it."
  10000)

(defn- export-session!
  "Export the session `sid` to a file. The person chooses the format. Then a worker
   reads the export from the gateway and writes it into the saved-artifacts folder.
   The notice shows the folder and the file name as links that show the file in the
   file manager. A session without turns has nothing to export."
  [screen sid]
  (when sid
    (let [soul (try (vis/gateway-soul (str sid)) (catch Throwable _ nil))]
      (if (some-> (get soul "turn_count")
                  long
                  zero?)
        (vis/notify! "No turns to export yet" :level :warn :ttl-ms copy-success-ttl-ms)
        (when-let [{:keys [id label ext]} (with-dialog-lock
                                            #(dlg/select-dialog!
                                               screen
                                               "Export session as…"
                                               (mapv (fn [fmt]
                                                       (assoc fmt :hint (str (:key fmt))))
                                                     session-export/formats)
                                               {:height :content :enter-label "export"}))]
          (vis/worker-future "tui-session-export"
                             (fn []
                               (try
                                 (let [file (session-export/write!
                                              (artifact-inspector/saved-artifacts-dir)
                                              (session-export/file-name (get soul "title") sid ext)
                                              (vis/session-export (str sid) id))
                                       folder (vis-paths/abbreviate-home (.getParent file))]

                                   ;; The folder and the file name each get a line, so the
                                   ;; wrap does not cut the name in the middle of a word.
                                   (vis/notify! (str folder "\n" (.getName file))
                                                :title (str "Exported as " label)
                                                :level :success
                                                :ttl-ms export-notice-ttl-ms
                                                :links (mapv (fn [part]
                                                               {:text part :path (.getPath file)})
                                                             [folder (.getName file)])))
                                 (catch Throwable e
                                   (tel/log! {:level :warn
                                              :id ::session-export
                                              :data {:session-id (str sid) :format id}
                                              :error e}
                                             "could not export the session")
                                   (vis/notify! (str "Could not export the session: "
                                                     (or (ex-message e) (.getSimpleName (class e))))
                                                :level :error
                                                :ttl-ms status-error-ttl-ms))))))))))

(defn- import-place-items
  "Pick rows for an import: the sessions of the project, then each of its groups."
  [groups]
  (into [{:id ::no-group :label "Sessions" :description "In the project, in no group"}]
        (map
          (fn [group]
            {:id (str (get group "id")) :label (str "Group · " (get group "name")) :group group}))
        groups))

(defn- import-place
  "The `{:project-id :root :group}` that an import from the session `sid` joins. The
   project is the project of `sid`, else the active project. When that project has
   groups, the person chooses its sessions or one group, and the group of `sid`
   starts selected. Nil when the person cancels."
  [screen sid]
  (let [db
        @state/app-db

        soul
        (source-soul sid)

        pid
        (or (some-> (get soul "project_id")
                    str
                    not-empty)
            (:active-project-id db))

        project
        (some #(when (= pid (str (get % "id"))) %) (get-in db [:project-sidebar :items]))

        place
        {:project-id pid :root (or (get project "workspace_root") (:workspace/root db))}

        groups
        (when pid
          (try (vis/gateway-list-session-groups {:project-id pid}) (catch Throwable _ nil)))]

    (if (empty? groups)
      place
      (let [items
            (import-place-items groups)

            gid
            (str (get soul "group_id"))]

        (when-let [pick (with-dialog-lock #(dlg/select-dialog!
                                             screen
                                             "Import session into…"
                                             items
                                             {:height :content
                                              :enter-label "import"
                                              :selected (or (first
                                                              (keep-indexed
                                                                (fn [i item]
                                                                  (when (= gid (str (:id item))) i))
                                                                items))
                                                            0)}))]
          (assoc place :group (:group pick)))))))

(defn- import-session!
  "Import a snapshot or ATIF file as a new session. The person types its path.
   `place` is the `{:project-id :root :group}` of a rail row. Without it, the person
   chooses a place in the project of the open session. A worker sends the file to
   the gateway. Then `open!` gets the id of the new session."
  [screen place open!]
  (when-let [entered (with-dialog-lock
                       #(dlg/text-input-dialog!
                          screen
                          "Import session" "Session file"
                          :body "Enter the path of a snapshot (.vissnap) or ATIF (.json) file."))]
    (when-not (str/blank? (str entered))
      (if-let [file (session-export/import-file entered)]
        (when-let [{:keys [project-id root group]} (or place
                                                       (import-place screen (current-session-id)))]
          (vis/worker-future
            "tui-session-import"
            (fn []
              (try (let [gid (some-> (get group "id")
                                     str
                                     not-empty)
                         soul (vis/import-session! file (if gid {:group-id gid} {:root root}))
                         id (str (get soul "id"))]

                     ;; A group carries its project. A session without a group gets the
                     ;; project here, as a new session does.
                     (when (and project-id (not gid)) (vis/gateway-assign-project! id project-id))
                     (when (get-in @state/app-db [:project-sidebar :open?])
                       (refresh-created-projects! [(cond-> soul
                                                     project-id
                                                     (assoc "project_id" project-id))]))
                     (vis/notify! (str (or (not-empty (str (get soul "title"))) (.getName file))
                                       "\n"
                                       (if gid
                                         (str "In the group " (get group "name"))
                                         "In the sessions of the project"))
                                  :title "Imported session"
                                  :level :success
                                  :ttl-ms export-notice-ttl-ms)
                     (when open! (open! id)))
                   (catch Throwable e
                     (tel/log!
                       {:level :warn :id ::session-import :data {:file (.getPath file)} :error e}
                       "could not import the session")
                     (vis/notify! (str "Could not import the session: "
                                       (or (ex-message e) (.getSimpleName (class e))))
                                  :level :error
                                  :ttl-ms status-error-ttl-ms))))))
        (vis/notify! (str "No readable file at " (str/trim (str entered)))
                     :level :warn
                     :ttl-ms status-error-ttl-ms)))))

(defn- show-session-details!
  "Read the selected saved row's metrics/health without switching or hydrating its view."
  [screen sid session]
  (when (and sid session) (with-dialog-lock #(dlg/session-metrics-dialog! screen sid session))))

(defn- remove-projects!
  "Confirm the destructive gateway operation, then remove each of `projects` in turn.
   Only a successful answer drops the local rows of its project; a refusal keeps them."
  [screen projects]
  (let [projects
        (filterv #(some? (get % "id")) projects)

        many?
        (< 1 (count projects))

        sessions
        (reduce + 0 (map #(long (or (get % "session_count") 0)) projects))]

    (when
      (and
        (seq projects)
        (with-dialog-lock
          #(dlg/confirm-dialog!
             screen
             (if many? (str "Remove " (count projects) " projects") "Remove project")
             [(if many?
                (str "Remove " (count projects) " projects and their " sessions " saved sessions?")
                (str "Remove "
                     (projects/project-label (first projects))
                     " and its "
                     sessions
                     " saved sessions?")) "This deletes their transcripts and cannot be undone."])))
      (when-not (get-in @state/app-db [:project-sidebar :removing])
        (state/dispatch
          [:project-sidebar
           {:removing (str (get (first projects) "id")) :progress "Removing…" :error nil}])
        (vis/worker-future
          "tui-project-remove"
          (fn []
            (try
              (let [failures
                    (into []
                          (keep (fn [project]
                                  (let [pid (str (get project "id"))]
                                    (state/dispatch [:project-sidebar
                                                     {:removing pid :progress "Removing…"}])
                                    (try
                                      (let [result
                                            (vis/gateway-delete-project! pid {:is-recursive? true})
                                            deleted (mapv str (get result "deleted_session_ids"))]

                                        (state/dispatch [:project-sidebar
                                                         {:progress "Updating views…"}])
                                        (doseq [sid deleted]
                                          (state/dispatch [:session-deleted sid]))
                                        (state/dispatch [:project-removed pid])
                                        nil)
                                      (catch Throwable error error)))))
                          projects)

                    message
                    (when-let [error (first failures)]
                      (str (when many? (str (count failures) " of " (count projects) " projects: "))
                           (ex-message error)))]

                (when (< (count failures) (count projects)) (refresh-projects!))
                (if message
                  (do (state/dispatch [:project-sidebar {:error (str "Remove failed · " message)}])
                      (vis/notify! (str "Could not remove " (if many? "projects" "project")
                                        ": " message)
                                   :level :warn
                                   :ttl-ms copy-success-ttl-ms))
                  (vis/notify! (if many?
                                 (str "Removed "
                                      (count projects)
                                      " projects and their saved sessions")
                                 "Removed project and its saved sessions")
                               :level :success
                               :ttl-ms copy-success-ttl-ms)))
              (finally (state/dispatch [:project-sidebar {:removing nil :progress nil}])))))))))

(defn- rename-project!
  "Ask for a new project name, then store it on the gateway. The rail changes only
   from the gateway's answer. A blank or unchanged name sends nothing."
  [screen project]
  (when-let [pid (some-> (get project "id")
                         str)]
    (when-let [entered (with-dialog-lock #(dlg/text-input-dialog! screen
                                                                  "Rename project" "Project name"
                                                                  :initial (projects/project-label
                                                                             project)))]
      (let [name (str/trim (str entered))]
        (cond (str/blank? name) (vis/notify! "A project name cannot be empty"
                                             :level :warn
                                             :ttl-ms copy-success-ttl-ms)
              (not= name (str/trim (str (get project "name"))))
              (vis/worker-future "tui-project-rename"
                                 (fn []
                                   (try (vis/gateway-update-project! pid {:name name})
                                        (refresh-projects!)
                                        (catch Throwable error
                                          (vis/notify! (str "Could not rename project: "
                                                            (ex-message error))
                                                       :level :warn
                                                       :ttl-ms copy-success-ttl-ms))))))))))

(defn- sidebar-row-menu!
  "Run the row verb `:initial-action` of `entry`, or show the session details of a
   `:show-details?` entry. The sidebar keys and the sidebar menu act through it,
   with the verb that `projects/row-menu-items` gives the key. Every verb that
   changes the gateway refreshes the rail from the gateway's own answer.
   `start-in-group!` is called with a group id, its project root and its project
   id when the human starts a session from the rail. `open-session!` is called with
   the id of an imported session."
  [screen entry start-in-group! & [choose! open-session!]]
  (let [group
        (:group entry)

        project
        (:project entry)

        pid
        (some-> (get project "id")
                str)

        gid
        (some-> (get group "id")
                str)

        session
        (:session entry)

        sid
        (some-> (get session "id")
                str)

        selected
        (get-in @state/app-db [:project-sidebar :selected pid] #{})

        moving
        (when sid (if (contains? selected sid) (sort selected) [sid]))

        pick
        {:id (if (:show-details? entry) :details (:initial-action entry))}]

    (case (:id pick)
      :use-project
      (when choose! (choose! project))

      :delete-project
      (remove-projects! screen
                        (if (contains? (get-in @state/app-db [:project-sidebar :selected-projects])
                                       pid)
                          (projects/selected-projects @state/app-db)
                          [project]))

      :pick-project
      (when pid (state/dispatch [:project-select-toggle pid]))

      :rename-project
      (rename-project! screen project)

      :move-project
      (when pid
        (state/dispatch [:project-sidebar {:focused? true :index 0}])
        (store-add-field! (assoc (projects/add-field) :moving project)))

      :toggle-session
      (when sid (state/dispatch [:project-session-select-toggle pid sid]))

      :move-selected
      (move-project-sessions! pid (sort selected) gid)

      :ungroup-selected
      (move-project-sessions! pid (sort selected) nil)

      :ungroup-session
      (when (and pid (seq moving)) (move-project-sessions! pid moving nil))

      :move-session
      (when (and pid (seq moving))
        (try (let [groups
                   (vis/gateway-list-session-groups {:project-id pid})

                   pick
                   (with-dialog-lock #(dlg/searchable-select! screen
                                                              "Move sessions to group…"
                                                              (group-move-items groups)
                                                              {:placeholder "Type to filter groups…"
                                                               :enter-label "move"}))]

               (when pick
                 (let [id
                       (:id pick)

                       gid
                       (cond (= (str ::new-group) (str id)) (get (create-group! screen pid) "id")
                             (= (str ::remove-group) (str id)) nil
                             :else id)]

                   (when (or (= (str ::remove-group) (str id)) gid)
                     (move-project-sessions! pid moving gid)))))
             (catch Throwable _
               (vis/notify! "Could not load project groups"
                            :level :warn
                            :ttl-ms copy-success-ttl-ms))))

      :details
      (show-session-details! screen sid session)

      :export-session
      (export-session! screen sid)

      :import-session
      ;; A session row imports into the group that holds that session.
      (import-session! screen
                       {:project-id pid
                        :root (get project "workspace_root")
                        :group (or group (:session-group entry))}
                       open-session!)

      :copy-session-id
      (when sid (copy-session-id! sid))

      :favorite
      (vis/worker-future "tui-session-favorite"
                         (fn []
                           (try (vis/gateway-set-session-favorite! sid (not (:favorite? entry)))
                                (refresh-projects!)
                                (catch Throwable _
                                  (vis/notify! "Could not change favorite"
                                               :level :warn
                                               :ttl-ms copy-success-ttl-ms)))))

      :rename-session
      (rename-session! screen sid (get session "title"))

      (:archive-session :unarchive-session)
      (let [away? (= :archive-session (:id pick))]
        (if (and away? (or (true? (get session "live")) (true? (get session "is_awaiting_input"))))
          (vis/notify! "This session is still active. Archive it once its turn is done."
                       :level :warn
                       :ttl-ms copy-success-ttl-ms)
          (vis/worker-future
            "tui-session-archive"
            (fn []
              (try (let [result (vis/gateway-set-session-archived! sid away?)]
                     (state/dispatch [:session-archive-changed sid (get result "archived_at")]))
                   (refresh-projects!)
                   (catch Throwable error
                     (vis/notify!
                       (if (= 409 (:http-status (ex-data error)))
                         "This session is still active. Archive it once its turn is done."
                         (str "Could not " (if away? "archive" "unarchive")
                              " session: " (ex-message error)))
                       :level :warn
                       :ttl-ms copy-success-ttl-ms)))))))

      :delete-session
      (when (with-dialog-lock #(dlg/confirm-dialog! screen
                                                    "Delete session"
                                                    (str "Permanently delete "
                                                         (:label entry)
                                                         "? This cannot be undone.")))
        (vis/worker-future
          "tui-session-delete"
          (fn []
            (try (vis/gateway-close-session! sid)
                 ;; Unlike closing a local view, a DELETE removes the saved row.
                 ;; Its event drops that exact id, never whichever tab is now active.
                 (state/dispatch [:session-deleted sid])
                 (state/dispatch [:project-sessions-moved pid [sid]])
                 (refresh-projects!)
                 (vis/notify! "Deleted session" :level :success :ttl-ms copy-success-ttl-ms)
                 (catch Throwable error
                   (vis/notify! (str "Could not delete session: " (ex-message error))
                                :level :warn
                                :ttl-ms copy-success-ttl-ms))))))

      :toggle-session-archive
      (when pid (state/dispatch [:project-session-archive-toggle pid]) (load-project-page! pid))

      :toggle-group-archive
      (when pid (state/dispatch [:project-group-archive-toggle pid]) (load-project-page! pid))

      :new-session
      ;; Starting FROM a group row files the session as the gateway mints it, so the
      ;; new conversation opens INSIDE the band the cursor stood on (BLO-167). The
      ;; chat takes the keys next, as when a saved session opens: typing a first
      ;; message never runs the rail's single-letter commands.
      ;; A session row starts the new session in the group that holds that session.
      (when (and pid start-in-group!)
        (state/dispatch [:project-sidebar {:focused? false :adding nil}])
        (start-in-group! (or gid
                             (some-> (get session "group_id")
                                     str
                                     not-empty))
                         (get project "workspace_root")
                         pid))

      :new
      (when pid (create-group! screen pid))

      :rename
      (when-let [entered (with-dialog-lock #(dlg/text-input-dialog! screen
                                                                    "Rename group" "Group name"
                                                                    :initial (str (get group
                                                                                       "name"))))]
        (when-not (str/blank? (str entered))
          (vis/worker-future
            "tui-group-rename"
            (fn []
              (try (vis/gateway-update-session-group! gid {:name (str/trim (str entered))})
                   (refresh-projects!)
                   (catch Throwable _
                     (vis/notify! "Could not rename group"
                                  :level :warn
                                  :ttl-ms copy-success-ttl-ms)))))))

      :recolour
      (when-let [color (:id (with-dialog-lock
                              #(dlg/select-dialog! screen "Group colour" (group-color-items))))]
        (vis/worker-future "tui-group-colour"
                           (fn []
                             (try (vis/gateway-update-session-group! gid {:color color})
                                  (refresh-projects!)
                                  (catch Throwable _
                                    (vis/notify! "Could not change group colour"
                                                 :level :warn
                                                 :ttl-ms copy-success-ttl-ms))))))

      (:archive-group :unarchive-group)
      (let [away? (= :archive-group (:id pick))]
        (vis/worker-future
          "tui-group-archive"
          (fn []
            (try (let [result (vis/gateway-update-session-group! gid {:archived away?})]
                   (state/dispatch [:session-group-archive-changed gid (get result "archived_at")]))
                 (refresh-projects!)
                 (catch Throwable error
                   (vis/notify!
                     (if (= 409 (:http-status (ex-data error)))
                       "This group has an active session. Archive it once its turn is done."
                       (str "Could not " (if away? "archive" "unarchive")
                            " group: " (ex-message error)))
                     :level :warn
                     :ttl-ms copy-success-ttl-ms))))))

      :delete
      ;; BLO-167: the delete asks what becomes of the members. A group with no
      ;; sessions, archived or not, has nothing to ask about (#361). Cancel never
      ;; touches the gateway; only the answer's exact IDs update local views.
      (when-let [answer (if (= 0 (get group "session_count"))
                          :detach
                          (:id (with-dialog-lock
                                 #(dlg/select-dialog!
                                    screen
                                    (str "Delete group · " (get group "name"))
                                    [{:id :detach :label "Keep its sessions, ungrouped"}
                                     {:id :with-sessions :label "Delete its sessions too"}]))))]
        (vis/worker-future "tui-group-delete"
                           (fn []
                             (try (let [result (vis/gateway-delete-session-group! gid answer)
                                        scattered (get result "scattered_session_ids")
                                        deleted (get result "deleted_session_ids")]

                                    (doseq [id deleted]
                                      (state/dispatch [:session-deleted (str id)]))
                                    (state/dispatch [:project-sessions-moved pid
                                                     (mapv str (concat scattered deleted))])
                                    (refresh-projects!)
                                    (vis/notify! (if (= :with-sessions answer)
                                                   "Deleted group and its sessions"
                                                   "Deleted group")
                                                 :level :success
                                                 :ttl-ms copy-success-ttl-ms))
                                  (catch Throwable error
                                    (vis/notify! (str "Could not delete group: " (ex-message error))
                                                 :level :warn
                                                 :ttl-ms copy-success-ttl-ms))))))

      :refresh
      (refresh-projects!)

      :settings
      ;; Settings is a hub with tabs, so it takes the whole screen, not the rail.
      (binding [dlg/*dialog-region* nil]
        (with-dialog-lock
          #(try (cond
                  sid (open-settings-target! screen "session" sid (:label entry) sid)
                  gid (open-settings-target! screen "group" gid (get group "name") nil)
                  pid
                  (open-settings-target! screen "project" pid (projects/project-label project) nil)
                  :else (open-settings-modal! screen))
                (catch Exception e
                  (vis/notify! (str "Settings unavailable: " (ex-message e)) :level :error))))
        (when-let [active (get-in @state/app-db [:session :id])]
          (state/dispatch [:refresh-session-settings active])))

      nil)))

(def ^:private group-verb-actions
  "The row-menu verb that each C-x Group verb runs."
  {:group-new :new
   :group-rename :rename
   :group-recolour :recolour
   :group-settings :settings
   :group-archive :archive-group
   :group-delete :delete})

(defn- session-group-verb!
  "Run the C-x Group verb `action` on the group that holds the session `sid`, through the
   sidebar row menu. A session outside a project, or outside a group for a verb that
   needs one, gets a notice instead."
  [screen sid action]
  (when sid
    (let [soul
          (try (vis/gateway-soul (str sid)) (catch Throwable _ nil))

          pid
          (some-> (get soul "project_id")
                  str
                  not-empty)

          gid
          (some-> (get soul "group_id")
                  str
                  not-empty)

          verb
          (group-verb-actions action)

          group
          (when (and pid gid (not= :new verb))
            (some #(when (= gid (str (get % "id"))) %)
                  (try (vis/gateway-list-session-groups {:project-id pid :archived :include})
                       (catch Throwable _ nil))))]

      (cond (nil? pid) (vis/notify! "Add this session to a project first - groups live inside one"
                                    :level :warn
                                    :ttl-ms copy-success-ttl-ms)
            (= :new verb)
            (sidebar-row-menu!
              screen
              {:kind :project-set :set :groups :project {"id" pid} :initial-action :new}
              nil)
            (nil? group)
            (vis/notify! "This session is in no group" :level :warn :ttl-ms copy-success-ttl-ms)
            :else (sidebar-row-menu! screen
                                     {:kind :project-group
                                      :project {"id" pid}
                                      :group group
                                      :label (str (get group "name"))
                                      :initial-action (if (and (= :archive-group verb)
                                                               (get group "archived_at"))
                                                        :unarchive-group
                                                        verb)}
                                     nil)))))

(defn- toggle-project-sidebar!
  []
  (let [open? (not (get-in @state/app-db [:project-sidebar :open?]))]
    (state/dispatch [:project-sidebar {:open? open? :focused? open? :index 0 :adding nil}])
    (when open? (refresh-projects!))))

(defn- sidebar-dialog-region
  "The `dlg/*dialog-region*` for dialogs opened from the project sidebar: the
   rail's columns, anchored under the row of `entry` while that row is visible."
  [entry]
  (let [db
        @state/app-db

        rows
        (long (or (get-in db [:layout :rows]) 0))

        {:keys [row height]}
        (:bounds entry)]

    {:width (fn [cols rows]
              (or (:width (projects/geometry @state/app-db cols rows)) cols))
     :anchor-row (or (some->> (:index entry)
                              (projects/entry-row db rows))
                     (when row (+ (long row) (long (or height 1)) -1)))}))

(defn- sidebar-menu!
  "The sidebar menu: every sidebar command inside the rail, the same list on every
   row. Return the chosen command, or nil. A command's own key chooses it, and the
   help keys close the menu."
  [screen]
  (with-dialog-lock #(dlg/list-dialog! screen
                                       "Sidebar menu"
                                       (mapv (fn [{:keys [id label] :as command}]
                                               (cond-> {:id id
                                                        :label label
                                                        :hint (keymap/sidebar-key-label command)}
                                                 (:key command)
                                                 (assoc :key (:key command))

                                                 (= :help id)
                                                 (assoc :ctrl-key keymap/sidebar-help-key)))
                                             keymap/sidebar-commands)
                                       {:enter-label "run" :min-width 64})))

(defn- project-sidebar-key!
  "Apply a rail action, returning whether it consumed the key. `keys!` opens the
   sidebar menu; its chosen command runs as if its key was typed."
  [key select! add! refresh! menu! open-session! & [new-folder! keys!]]
  (when (and (instance? MouseAction key)
             (= MouseActionType/MOVE (.getActionType ^MouseAction key))
             (.updateHovered projects/hit-map ^MouseAction key))
    (state/dispatch [:bump-render-version]))
  ;; A press in the rail moves the keys there before its action runs (#359).
  (when-let [focus (projects/click-focus @state/app-db key)]
    (state/dispatch [:project-sidebar focus]))
  (when-let [[action value detail] (projects/key-action @state/app-db key)]
    (case action
      :help
      (if (or (:help-open? @state/app-db) (nil? keys!))
        (state/dispatch [:toggle-help])
        (when-let [{:keys [id] :as command} (keys!)]
          (case id
            (:help :rows :jump :fold)
            nil

            :areas
            (cycle-focus! @state/app-db)

            :hide
            (state/dispatch [:project-sidebar {:open? false :focused? false :adding nil}])

            (do (state/dispatch [:project-sidebar {:focused? true}])
                (project-sidebar-key! (case id
                                        :open
                                        (KeyStroke. KeyType/Enter)

                                        :back
                                        (KeyStroke. KeyType/Escape)

                                        (KeyStroke. ^Character (:key command) false false))
                                      select!
                                      add!
                                      refresh!
                                      menu!
                                      open-session!
                                      new-folder!
                                      keys!)))))

      :toggle-session
      (state/dispatch [:project-session-select-toggle value detail])

      :pick-project
      (state/dispatch [:project-select-toggle value])

      :search
      (state/dispatch [:project-search-open])

      :search-close
      (state/dispatch [:project-search-close])

      :search-change
      (if (= (:text value) (get-in @state/app-db [:project-sidebar :search :text]))
        (state/dispatch [:project-sidebar
                         {:search (merge (get-in @state/app-db [:project-sidebar :search]) value)}])
        (search-projects! value))

      :search-page
      (let [search (get-in @state/app-db [:project-sidebar :search])
            offset (max 0
                        (+ (long (or (:offset search) 0))
                           (* (long (or (:page-size search) (project-search-page-size)))
                              (if (= value :next) 1 -1))))
            request-id (str (java.util.UUID/randomUUID))]

        (when (seq (:matches search))
          (state/dispatch [:project-search-page request-id offset])
          (show-project-search-page! request-id (:matches search) offset)))

      :menu
      (menu! value)

      :select
      (do (state/dispatch [:project-sidebar {:adding nil}]) (select! value))

      :toggle-project
      (when-let [project (some #(when (= value (str (get % "id"))) %)
                               (get-in @state/app-db [:project-sidebar :items]))]
        (select! project))

      :toggle-group
      (let [sidebar (:project-sidebar @state/app-db)
            path [:group-folds value]
            folded (get-in sidebar path #{})]

        (state/dispatch [:project-sidebar
                         {:group-folds
                          (assoc (:group-folds sidebar)
                            value ((if (contains? folded detail) disj conj) folded detail))}]))

      :toggle-groups
      (let [sidebar (:project-sidebar @state/app-db)]
        (state/dispatch [:project-sidebar
                         {:groups-folded? (update (:groups-folded? sidebar) value not)}]))

      :toggle-sessions
      (let [sidebar (:project-sidebar @state/app-db)]
        (state/dispatch [:project-sidebar
                         {:sessions-folded? (update (:sessions-folded? sidebar) value not)}]))

      :page
      (do (state/dispatch [:project-page-turn value detail]) (load-project-page! value))

      :group-page
      (do (state/dispatch [:project-group-turn value detail]) (load-project-page! value))

      :group-shelf
      (do (state/dispatch [:project-shelf-more value detail]) (load-project-page! value))

      :details
      (when-let [entry (some #(when (= value (str (get-in % [:session "id"]))) %)
                             (projects/sidebar-entries @state/app-db))]
        (menu! (assoc entry :show-details? true)))

      :session
      (let [before (:active-tab-id @state/app-db)]
        ;; Invalidate a slower project lookup before focusing this exact session.
        ;; Enter hands the keys to the chat; a mouse press keeps them in the rail.
        (state/dispatch [:project-sidebar
                         (cond-> {:opening nil :request-id nil :adding nil}
                           (not (instance? MouseAction key))
                           (assoc :focused? false))])
        (state/dispatch [:select-tab-by-session value])
        (if (= before (:active-tab-id @state/app-db))
          (when open-session! (open-session! value))
          (refresh! false)))

      :add
      ;; Adding happens IN the rail: `+` opens its own field on the row under the
      ;; header instead of taking the screen away for a modal.
      (do (state/dispatch [:project-sidebar {:focused? true :index 0}])
          (store-add-field! (or (get-in @state/app-db [:project-sidebar :adding])
                                (projects/add-field))))

      :adding
      (store-add-field! value)

      :add-commit
      (when-not (get-in @state/app-db [:project-sidebar :saving?])
        (let [moving (get-in @state/app-db [:project-sidebar :adding :moving])]
          (state/dispatch [:project-sidebar {:adding nil}])
          (if moving (move-project! moving value) (add! value))))

      :add-folder
      (when (and new-folder! (not (get-in @state/app-db [:project-sidebar :saving?])))
        (when-let [field (get-in @state/app-db [:project-sidebar :adding])]
          (new-folder! field)))

      :refresh
      (refresh-projects!)

      :hide
      (state/dispatch [:project-sidebar {:open? false :focused? false :adding nil}])

      (:blur :blur-pass)
      (state/dispatch [:project-sidebar {:focused? false :adding nil}])

      :focus
      (state/dispatch [:project-sidebar {:focused? true}])

      :move
      (let [sidebar (:project-sidebar @state/app-db)]
        (state/dispatch [:project-sidebar
                         {:focused? true
                          :index (max 0
                                      (min (count (projects/sidebar-entries @state/app-db))
                                           (+ (long (or (:index sidebar) 0)) (long value))))}]))

      ;; Left inside a fold: select the fold row, then fold it with the same key.
      :fold-parent
      (do (state/dispatch [:project-sidebar
                           {:focused? true
                            :index (+ (long (or (get-in @state/app-db [:project-sidebar :index]) 0))
                                      (long value))}])
          (project-sidebar-key! (KeyStroke. KeyType/ArrowLeft false false)
                                select!
                                add!
                                refresh!
                                menu!
                                open-session!
                                new-folder!
                                keys!))

      nil)
    (not= :blur-pass action)))

(defn- persist-tabs-once!
  "Snapshot every open project's order atomically, then persist off the input thread.
   A background build stays assigned to its own project even after focus changes."
  []
  (ensure-launch-project-id!)
  (let [db @state/app-db]
    (doseq [pid (distinct (keep :project-id (:tabs db)))]
      (persist-tabs-order!
        pid
        (mapv :id (:sessions (state/tab-session-snapshot (assoc db :active-project-id pid))))))))

(defn- persist-tabs!
  "Persist the current open-tab set into the launch PROJECT — no EDN sidecar.
   SERIALIZED and COALESCING: at most one persist worker runs at a time (so
   concurrent persists never last-writer-race the reorder into a transient
   reshuffle), and a burst of requests collapses into a single trailing pass
   instead of N `list-sessions` scans. Best effort and off the input thread — a
   gateway hiccup never breaks the UI. See `persist-tabs-once!` for the
   loose-joins / guest-never-stolen membership rules."
  []
  (reset! persist-tabs-pending* true)
  (when (compare-and-set! persist-tabs-running* false true)
    (vis/worker-future "tui-persist-tabs"
                       (fn []
                         (loop []

                           (reset! persist-tabs-pending* false)
                           (try (persist-tabs-once!) (catch Throwable _ nil))
                           (if @persist-tabs-pending*
                             (recur)
                             (do (reset! persist-tabs-running* false)
                                 ;; A request that slipped in AFTER we cleared pending but BEFORE
                                 ;; we released the run flag would otherwise be lost — re-claim.
                                 (when (and @persist-tabs-pending*
                                            (compare-and-set! persist-tabs-running* false true))
                                   (recur)))))))))

(defn- resolve-prefix!
  "C-x is a HYDRA, not a dead prefix: the moment `input/handle-key` arms it, the
   band (`keymap/prefix-spec` painted by `dlg/prefix-band!`) goes up over the
   transcript, the NEXT keystroke is read there, and `input/resolve-prefix-key`
   turns it into the very same `{:action :state}` a blind chord produced. A group
   key keeps the prefix and opens the band of that group, so the loop reads one
   more key. Every C-x binding — the keys the bands list, plus TAB and Backspace
   that they do not — still resolves in exactly one place.

   `r` is the `handle-key` result; anything that did not arm the prefix passes
   through untouched."
  [^TerminalScreen screen db r]
  (if-not (:prefix (:state r))
    r
    ;; The band offers the speed control only for a Codex session (#333), and View images
    ;; only when the session has a picture to show.
    (let [sid
          (get-in db [:session :id])

          db
          (assoc db
            :codex-session? (state/codex-session? db)
            :has-images? (boolean (seq (session-images (:messages db))))
            :has-recordings? (boolean (seq (recordings/session-recordings (:messages db))))
            :graphical-terminal? (timg/graphical-terminal?)
            :has-agents?
            (boolean (and sid (agent-team/enabled? sid) (seq (:agents (agent-team/summary sid)))))
            :has-background? (boolean (state/background-task-dock db)))]

      (loop [r r]
        (if-not (:prefix (:state r))
          r
          (let [group (:prefix-group (:state r))
                spec (if group (keymap/prefix-spec db group) (keymap/prefix-spec db))]

            (if-let [key (with-band-lock (band-top-row db spec)
                                         #(dlg/prefix-band! screen (session-band-anchor db) spec))]
              (if (and (nil? group)
                       (= :panel (focused-area db))
                       (get-in db [:live-panel :app])
                       (= KeyType/Character (.getKeyType ^KeyStroke key))
                       (= \? (.getCharacter ^KeyStroke key)))
                (do (app-pane-key! db (KeyStroke. \x true false))
                    (app-pane-key! db key)
                    {:action :continue :state (dissoc (:state r) :prefix :prefix-group)})
                (recur (input/resolve-prefix-key key (:state r))))
              {:action :continue :state (dissoc (:state r) :prefix :prefix-group)})))))))

(defn- terminal-ctrl-c-behaviour
  "Lanterna's 3-arg UnixTerminal constructor defaults to
   CTRL_C_KILLS_APPLICATION. In raw mode Ctrl+C is decoded as a
   KeyStroke, then UnixLikeTerminal calls System/exit from pollInput
   before our input handler can clear the draft. TRAP preserves the
   KeyStroke so `input/handle-key` owns the first-Ctrl+C contract."
  []
  UnixLikeTerminal$CtrlCBehaviour/TRAP)

(defn- create-terminal!
  [opts]
  (or
    (:html-terminal opts)
    (UnixTerminal. @vis/tty-in @vis/tty-out (Charset/defaultCharset) (terminal-ctrl-c-behaviour))))

(defn- windows-terminal?
  "Windows Terminal exports `WT_SESSION` to its shells, and into WSL through `WSLENV`."
  [env]
  (boolean (seq (get env "WT_SESSION"))))

(defn- configure-terminal-input!
  "Turns on mouse reporting and asks the terminal to report modified keys such as
   Shift+Enter, which `input/handle-key` treats as a line break. Windows Terminal gets
   win32-input-mode instead of the kitty keyboard protocol: its console host serves it
   to programs in WSL, which receive neither of the other reports, and it keeps AltGr
   letters (Polish a-ogonek, German @) as text, which released builds send as Alt chords under
   the kitty protocol (microsoft/terminal#19977, fixed after v1.25.1912.0).
   modifyOtherKeys is ignored by Windows Terminal and still reaches tmux. The terminal
   also detects its capabilities as opentui does, so wide text gets the width that the
   terminal draws."
  [terminal env]
  (when (instance? ANSITerminal terminal)
    (let [^ANSITerminal terminal terminal]
      (try (.setMouseCaptureMode terminal MouseCaptureMode/CLICK_RELEASE_DRAG_MOVE)
           (.setModifyOtherKeys terminal true)
           (if (windows-terminal? env)
             (.setWin32InputMode terminal true)
             (.setKittyKeyboardProtocol terminal true))
           (.setTerminalCapabilities terminal (TerminalCapabilities. ^java.util.Map env))
           (catch Throwable _ nil)))))

(defn- detect-system-color-scheme!
  "Ask `system-theme/detect` on another thread and wait `wait-ms` for the answer. An
   answer that comes later goes to `late!`. A tool of the operating system can hang,
   and the first frame must not wait for it."
  [env wait-ms late!]
  (let [answer
        (future (try (system-theme/detect env) (catch Throwable _ nil)))

        scheme
        (deref answer wait-ms ::late)]

    (if (= ::late scheme)
      (do (future (some-> @answer
                          late!))
          nil)
      scheme)))

(def ^:private color-scheme-poll-ms
  "How often the TUI asks for the color scheme when the terminal does not report its changes."
  3000)

(defn- poll-color-scheme-once!
  "One step of the poll for a terminal without color scheme reports (mode 2031). A theme
   that does not follow the system asks nothing. A terminal that answered at the start
   gets the query again from `ask-terminal!`: its answer comes with the input. Else
   `system-theme/detect` asks the operating system, and `apply!` gets a changed scheme."
  [env terminal-answers? ask-terminal! apply!]
  (let [theme-name (get-in @state/app-db [:settings :theme-name])]
    (when (t/follows-system? theme-name)
      (if terminal-answers?
        (do
          ;; The first answer can come after the start. Give the background back before the query.
          (when (compare-and-set! state/terminal-background-polled? false true)
            (state/sync-terminal-background! theme-name))
          (ask-terminal!))
        (when-let [scheme (system-theme/detect env)]
          (when (not= scheme @t/system-color-scheme) (apply! scheme)))))))

(defn- start-color-scheme-poll!
  "Run `poll-color-scheme-once!` each `color-scheme-poll-ms` until the TUI shuts down."
  [^ANSITerminal terminal ^TerminalCapabilities capabilities env apply!]
  (doto (Thread. ^Runnable
                 (fn []
                   (while (not (:shutdown? @state/app-db))
                     (try (Thread/sleep (long color-scheme-poll-ms))
                          (when-not (:shutdown? @state/app-db)
                            (poll-color-scheme-once! env
                                                     (some? (.getColorScheme capabilities))
                                                     #(.queryColorScheme terminal)
                                                     apply!))
                          (catch Throwable _ nil))))
                 "vis-tui-color-scheme-poll")
    (.setDaemon true)
    (.start)))

(defn- follow-system-color-scheme!
  "Give the `auto` theme the color scheme of the system, on a real terminal. The
   terminal comes first: it reports its scheme at the start and, with mode 2031, each
   later change. When the terminal reports nothing, `system-theme/detect` asks the
   environment and the operating system. Without an answer, the scheme is light. A
   terminal without mode 2031 gets a poll, so a later change still arrives."
  [terminal env]
  (when-let [^TerminalCapabilities capabilities (when (instance? ANSITerminal terminal)
                                                  (.getTerminalCapabilities ^ANSITerminal
                                                                            terminal))]
    (let [scheme (fn [reported]
                   (if (= TerminalCapabilities$ColorScheme/DARK reported) :dark :light))
          reported (fn []
                     (some-> (.getColorScheme capabilities)
                             scheme))
          apply! (fn [scheme]
                   (state/dispatch [:set-system-color-scheme scheme])
                   ;; The theme changes after the event. Paint with it.
                   (state/dispatch [:bump-render-version :full-frame]))
          ;; Only a theme that follows the system needs the answer for the first frame.
          wait-ms (if (t/follows-system? (get-in @state/app-db [:settings :theme-name])) 300 0)]

      (.setColorSchemeListener capabilities
                               (reify
                                 java.util.function.Consumer
                                   (accept [_ reported] (apply! (scheme reported)))))
      (let [polled? (not (.hasColorSchemeReports capabilities))]
        (reset! state/terminal-background-polled? (boolean (and polled? (reported))))
        (state/dispatch
          [:set-system-color-scheme
           (or (reported)
               (detect-system-color-scheme! env wait-ms #(when-not (reported) (apply! %)))
               :light)])
        (when polled? (start-color-scheme-poll! terminal capabilities env apply!))))))

(defn- probe-terminal-cell-size!
  "Ask a GRAPHICAL terminal for its REAL cell pixel size and feed it into
   `timg/set-cell-dimensions!`, so an inline-image box reserves the EXACT rows x
   cols the picture occupies. The box sizer otherwise runs on a hardcoded 9x18
   cell guess; Kitty fits the image into the reserved `cxr` box PRESERVING aspect
   ratio, so when that guess is off the picture letterboxes INSIDE the reserved
   rows and reads as \"too small / detached from the card\".

   Queries `CSI 16 t` (cell size in px) with `CSI 14 t`/`CSI 18 t`
   (text-area px / cells) as a fallback, then reads the replies straight off the
   tty. Runs in the startup window AFTER `.startScreen` (raw mode on) but BEFORE
   the render + input loops exist, so it owns the tty exclusively. Once dimensions
   are known it keeps draining until the reply stream is briefly quiet: multiplexers
   may deliver the three replies separately, and a leftover reply would otherwise
   become composer text. Best-effort and time-bounded; never throws."
  []
  (when (timg/graphical-terminal?)
    (try
      (let [^java.io.OutputStream out
            @vis/tty-out

            ^java.io.InputStream in
            @vis/tty-in]

        (when (and out in)
          (.write out (.getBytes "\u001b[16t\u001b[14t\u001b[18t" "UTF-8"))
          (.flush out)
          (let [deadline
                (+ (System/currentTimeMillis) 150)

                buf
                (StringBuilder.)

                tmp
                (byte-array 512)

                report
                (loop [last-read-at nil]
                  (let [now (System/currentTimeMillis)
                        avail (long (try (.available in) (catch Throwable _ 0)))
                        n (when (pos? avail) (.read in tmp 0 (int (min avail 512))))
                        last-read-at (if (and n (pos? n))
                                       (do (.append buf (String. tmp 0 (int n) "UTF-8")) now)
                                       last-read-at)
                        parsed (timg/parse-cell-size-report (.toString buf))]

                    (cond (and parsed last-read-at (>= (- now last-read-at) 25)) parsed
                          (< now deadline) (do (Thread/sleep 5) (recur last-read-at))
                          :else parsed)))]

            (when-let [{:keys [w h]} report]
              (timg/set-cell-dimensions! w h)
              (tel/log! {:level :debug :id ::cell-size :data {:w w :h h}}
                        "Detected terminal cell pixel size for inline-image box sizing.")))))
      (catch Throwable _ nil))))

(defn- enable-terminal-state!
  [opts]
  (when-not (:html? opts)
    (state/sync-terminal-background! (get-in @state/app-db [:settings :theme-name]))))

(defn- disable-terminal-state!
  [opts]
  (when-not (:html? opts)
    (try (input/reset-default-bg! @vis/tty-out)
         (input/reset-cursor-color! @vis/tty-out)
         (catch Throwable _ nil))))

;; Encrypted SSH key passphrase prompt — retired.
;;
;; git auth (ssh keys, credential helpers, passphrase prompts) is now handled
;; entirely by the user's own `git` binary and its ssh-agent / askpass config,
;; so the TUI no longer registers an in-app passphrase provider. Kept as a
;; no-op returning nil so the screen lifecycle (which vresets a cleanup thunk
;; from this call) stays unchanged.
(defn- install-ssh-passphrase-prompt!
  "No-op: the host `git` binary owns credential prompting now. Returns nil
   (no cleanup thunk to run)."
  [^TerminalScreen _screen]
  nil)

(defn- pre-resolve-session-id!
  "Resolve an optional session id in the post-first-frame startup worker.
   Reconcile orphaned :running turns FIRST (via the gateway) so the rebuilt
   history carries no stale :running turns."
  [opts]
  (when-let [cid (:session-id opts)]
    (vis/gateway-reconcile-running-turns!)
    (or (chat/resume-session cid)
        (throw (ex-info (format-session-not-found cid) {:vis/user-error true :id cid})))))

(defn- authenticated-provider-config
  "Return a runtime provider config when OAuth presets are already authenticated.
   Their credentials live outside config, so a missing config file is not a missing provider."
  []
  (try (when-let [providers (seq (vis/authenticated-preset-providers))]
         {:providers (vec providers)})
       (catch Throwable _ nil)))

(defn- make-startup-session
  "Resolve or create the one session that initially occupies the editor.

   Called only by the worker armed from `start-render-thread!`'s first-frame
   callback. Every gateway lookup stays behind that paint boundary."
  [opts resolve-requested-session config]
  (cond (:session-id opts) (resolve-requested-session)
        ;; --continue: reopen the most-recent :tui session.
        (:continue opts) (if-let [latest (first (remove empty-untitled-session?
                                                  (tui-session-summaries
                                                    {:limit startup-session-window})))]
                           (or (chat/resume-session (:id latest)) (chat/make-session config))
                           (chat/make-session config))
        ;; --resume starts fresh; the session picker opens after this session binds.
        (:resume opts) (chat/make-session config)
        ;; Source or extension flags: these options apply only to a new session.
        (:launch opts) (chat/make-session config)
        ;; A project IS a tab set. Eagerly resume only its most-recent member;
        ;; the rest become name-only tabs after the UI is live.
        :else (let [members
                    (project-member-sessions (ensure-launch-project-id!))

                    _
                    (reset! launch-member-ids* (into #{} (map #(str (get % "id"))) members))

                    preferred
                    (most-recent-session-ids members)]

                (or (some chat/resume-session preferred)
                    (some-> (latest-project-session-id)
                            chat/resume-session)
                    (chat/make-session config)))))

(defn- process-start-ms
  "Epoch milliseconds when the OS started this process, or now when the OS does not say."
  ^long []
  (let [^java.util.Optional start (.startInstant (.info (java.lang.ProcessHandle/current)))]
    (if (.isPresent start)
      (.toEpochMilli ^java.time.Instant (.get start))
      (System/currentTimeMillis))))

(defn- chat-mouse-overlay!
  "Handle a mouse event while the help or task overlay is open."
  [ctx locals]
  (let [{:keys [screen click-action-fired? mouse-selection-anchor mouse-selection-focus
                mouse-selection-source open-agent! show-model-picker! show-reasoning-picker!]}
        ctx

        {:keys [db key wheel-delta ^MouseActionType atype selection-copy?]}
        locals

        mx
        (int (:mx locals))

        my
        (int (:my locals))

        overlay-ranges
        (get-in db [:layout :overlay-selectable-ranges])

        f2-only?
        (and (:tasks-open? db) (not (:help-open? db)))

        over-panel?
        (and f2-only?
             selection-copy?
             (selection/point-in-ranges? (selection/point mx my) overlay-ranges))]

    (cond
      ;; Mouse-wheel scrolls the F2 panel body.
      (and wheel-delta (not (zero? (long wheel-delta))))
      (do (state/dispatch [(if (:help-open? db) :help-scroll-by :ctx-scroll-by)
                           (* (long scroll/wheel-step-rows) (long wheel-delta))])
          (state/dispatch [:bump-render-version])
          ::recur)
      ;; F2 text selection — arm on a press inside the panel body.
      ;; Anchors live in SCREEN coords; the paint path uses an
      ;; identity viewport for :overlay selections so screen==doc.
      (and over-panel?
           (= atype MouseActionType/CLICK_DOWN)
           (not (.lookup interactions/hit-map mx my)))
      (let [p (selection/point mx my)]
        (vreset! mouse-selection-anchor p)
        (vreset! mouse-selection-focus p)
        (vreset! mouse-selection-source :overlay)
        (vreset! click-action-fired? true)
        (state/dispatch [:set-mouse-selection {:anchor p :focus p :source :overlay}])
        (state/dispatch [:bump-render-version])
        ::recur)
      ;; F2 drag — extend the active overlay selection.
      (and f2-only?
           selection-copy?
           (= atype MouseActionType/DRAG)
           (= :overlay @mouse-selection-source)
           (some? @mouse-selection-anchor))
      (let [p (selection/point mx my)]
        (vreset! mouse-selection-focus p)
        (state/dispatch [:set-mouse-selection
                         {:anchor @mouse-selection-anchor :focus p :source :overlay}])
        (state/dispatch [:bump-render-version])
        ::recur)
      ;; Release — finish an F2 selection (copy), else fall back
      ;; to the dedicated close-button dismissal + hover.
      (= atype MouseActionType/CLICK_RELEASE)
      (let [anchor
            @mouse-selection-anchor

            focus
            (or @mouse-selection-focus anchor)

            overlay-sel?
            (= :overlay @mouse-selection-source)

            already-handled?
            @click-action-fired?]

        (vreset! click-action-fired? false)
        (vreset! mouse-selection-anchor nil)
        (vreset! mouse-selection-focus nil)
        (vreset! mouse-selection-source nil)
        (if (and overlay-sel? anchor (not= anchor focus))
          (let [payload (selection/selected-text (get-in db [:layout :screen-cells])
                                                 {:anchor anchor :focus focus :source :overlay}
                                                 overlay-ranges)]
            (state/dispatch [:clear-mouse-selection])
            (when-not (str/blank? payload) (copy-selection! payload)))
          (do
            (state/dispatch [:clear-mouse-selection])
            (when-let [hit (and (not already-handled?) (.lookup interactions/hit-map mx my))]
              (case (:kind hit)
                :table
                (open-table-viewer! screen hit)

                :toggle-help
                (state/dispatch [:toggle-help])

                :toggle-tasks
                (state/dispatch [:toggle-tasks])

                :toggle-fact-files
                (do (state/dispatch [:toggle-fact-files (:fact-key hit)])
                    (state/dispatch [:bump-render-version]))

                :search-case
                (state/dispatch [:search-toggle-case])

                :search-prev
                (state/dispatch [:search-prev])

                :search-next
                (state/dispatch [:search-next])

                :search-close
                (state/dispatch [:search-clear])

                :header-help
                (state/dispatch [:toggle-help])

                :agent-dock-toggle
                (toggle-agent-dock!)

                :agent-timeline-toggle
                (toggle-agent-timeline!)

                :agent-open
                (open-agent! (:text hit))

                :header-tasks
                (state/dispatch [:toggle-tasks])

                :header-search
                (state/dispatch [:search-open])

                :footer-model
                (show-model-picker!)

                :footer-reasoning
                (show-reasoning-picker!)

                :footer-thinking
                (state/dispatch [:toggle-thinking-summary])

                ;; "↓ latest" chip → re-arm FOLLOW + repaint
                ;; (the click twin of C-l / Ctrl+End).
                :jump-bottom
                (do (state/dispatch [:scroll-to-bottom]) (state/dispatch [:bump-render-version]))

                nil))))
        ::recur)
      (= atype MouseActionType/MOVE) (do (when (.updateHovered interactions/hit-map
                                                               ^MouseAction key)
                                           (state/dispatch [:bump-render-version]))
                                         ::recur)
      :else ::recur)))

(defn- chat-mouse-release!
  "Handle a mouse button release in the chat view."
  [ctx locals]
  (let [{:keys [screen scrollbar-drag-offset click-action-fired? mouse-control-press
                mouse-selection-anchor mouse-selection-focus mouse-selection-source
                mouse-selection-line? fork-session! switch-session! open-agent! show-model-picker!
                show-reasoning-picker!]}
        ctx

        {:keys [db cols selection-copy? transcript-selectable-ranges transcript-bubble-copy-regions
                transcript-disclosure-copy-regions input-selectable-ranges selection-viewport]}
        locals

        mx
        (int (:mx locals))

        my
        (int (:my locals))

        was-dragging?
        (some? @scrollbar-drag-offset)

        already-handled?
        @click-action-fired?

        anchor
        @mouse-selection-anchor

        line-selection?
        @mouse-selection-line?

        screen-point
        (selection/point mx my)

        control-press
        @mouse-control-press

        release-hit
        (if control-press
          (when (and (= screen-point (:point control-press))
                     (or (nil? @mouse-selection-focus) (= anchor @mouse-selection-focus)))
            (:hit control-press))
          (.lookup interactions/hit-map mx my))

        focus
        (release-selection-focus anchor
                                 @mouse-selection-focus
                                 line-selection?
                                 screen-point
                                 selection-viewport)

        source
        @mouse-selection-source]

    (vreset! scrollbar-drag-offset nil)
    (vreset! click-action-fired? false)
    (vreset! mouse-control-press nil)
    (vreset! mouse-selection-anchor nil)
    (vreset! mouse-selection-focus nil)
    (vreset! mouse-selection-source nil)
    (vreset! mouse-selection-line? false)
    (if (and selection-copy? anchor)
      (let [sel
            {:anchor anchor :focus focus :source source}

            simple-click?
            (if control-press (some? release-hit) (= anchor (:focus sel)))

            ;; A simple click on a disclosure toggle control
            ;; must TOGGLE, never copy — the toggle row also
            ;; sits inside the whole-bubble copy rectangle, so
            ;; resolve it FIRST and gate the copy hits on it.
            ;; The rule under an Activity band is the same
            ;; gesture: it PAGES the record, it never copies.
            control-hit
            (when (and simple-click? (not= source :input))
              (let [h release-hit]
                (when (contains? #{:toggle-details :activity-page :activity-search} (:kind h)) h)))

            disclosure-hit
            (when (and simple-click? (not= source :input) (not control-hit))
              (if control-press
                (when (= :copy-disclosure (:kind release-hit)) release-hit)
                (bubble-copy-hit screen-point transcript-disclosure-copy-regions)))

            bubble-hit
            (when (and simple-click? (not= source :input) (not control-hit) (not disclosure-hit))
              (bubble-copy-hit screen-point transcript-bubble-copy-regions))

            screen-sel
            (selection/document->screen-selection sel selection-viewport)

            ;; Transcript copy always rebuilds from the
            ;; VIRTUAL DOCUMENT, not the visible screen
            ;; cells, so a drag that auto-scrolled earlier
            ;; rows off-screen still copies them in full.
            ;; `transcript-document-copy-lines` substitutes
            ;; the live-painted projection for a pending
            ;; bubble's visible rows (see `visible-projected`),
            ;; so a streaming bubble inside the range copies
            ;; what the user sees instead of the placeholder IR.
            screen-cell-text
            (fn []
              (selection/selected-text (get-in db [:layout :screen-cells])
                                       screen-sel
                                       (selectable-ranges-for-source source
                                                                     transcript-selectable-ranges
                                                                     input-selectable-ranges)))

            doc-text
            (if (= source :transcript)
              (selected-transcript-text (:messages db)
                                        (:layout db)
                                        cols
                                        (:settings db)
                                        {:session-id (get-in db [:session :id])
                                         :detail-expansions (:detail-expansions db)}
                                        sel)
              (screen-cell-text))

            payload
            (selection-copy-payload source doc-text screen-cell-text)]

        (state/dispatch [:clear-mouse-selection])
        (cond (= :activity-page (:kind control-hit))
              (state/dispatch [:activity-page (:session-id control-hit) (:history-id control-hit)
                               (:after control-hit) (:revision control-hit) (:query control-hit)])
              (= :activity-search (:kind control-hit)) (prompt-activity-search! screen control-hit)
              control-hit (state/dispatch [:toggle-detail (:session-id control-hit)
                                           (:node-id control-hit) (:collapsed? control-hit)])
              disclosure-hit (copy-disclosure! disclosure-hit)
              bubble-hit (copy-bubble-hit! bubble-hit)
              (and (not simple-click?) (not (str/blank? payload))) (copy-selection! payload)))
      (when (and (not was-dragging?) (not already-handled?))
        (if-let [hit release-hit]
          (case (:kind hit)
            :table
            (open-table-viewer! screen hit)

            :attachment-remove
            (state/dispatch [:remove-attachment (:attachment-id hit)])

            :attachment-inspect
            (inspect-attachment! (:attachment hit))

            :fork-at-turn
            (fork-session! (:session-id hit) (:turn-id hit) "Forked session at turn")

            :copy-id
            (copy-session-id! (:text hit))

            :toast-dismiss
            (vis/dismiss-notification! (:text hit))

            :toast-next
            (vis/page-notifications! (:text hit) 1)

            :toast-link
            (open-toast-link! (:target hit))

            :search-case
            (state/dispatch [:search-toggle-case])

            :search-prev
            (state/dispatch [:search-prev])

            :search-next
            (state/dispatch [:search-next])

            :search-close
            (state/dispatch [:search-clear])

            :toggle-tasks
            (state/dispatch [:toggle-tasks])

            :toggle-help
            (state/dispatch [:toggle-help])

            :header-help
            (state/dispatch [:toggle-help])

            :agent-dock-toggle
            (toggle-agent-dock!)

            :agent-timeline-toggle
            (toggle-agent-timeline!)

            :agent-open
            (open-agent! (:text hit))

            :header-tasks
            (state/dispatch [:toggle-tasks])

            :header-search
            (state/dispatch [:search-open])

            :footer-model
            (show-model-picker!)

            :footer-reasoning
            (show-reasoning-picker!)

            :footer-thinking
            (state/dispatch [:toggle-thinking-summary])

            :jump-bottom
            (do (state/dispatch [:scroll-to-bottom]) (state/dispatch [:bump-render-version]))

            :switch-session
            (switch-session! {:action :switch :id (:text hit)})

            ;; new expanded = current collapsed (flip).
            :toggle-details
            (state/dispatch [:toggle-detail (:session-id hit) (:node-id hit) (:collapsed? hit)])

            :copy-disclosure
            (copy-disclosure! hit)

            :activity-page
            (state/dispatch [:activity-page (:session-id hit) (:history-id hit) (:after hit)
                             (:revision hit) (:query hit)])

            :activity-search
            (prompt-activity-search! screen hit)

            :preview-switcher
            (state/dispatch [:select-preview-mode (:session-id hit) (:node-id hit) (:mode hit)])

            ;; Live-band controls share one activation function so
            ;; CLICK_DOWN and release-only terminals cannot drift.
            :live-expand
            (activate-live-region! db hit)

            (:live-reopen :live-viewer-close)
            (activate-live-region! db hit)

            :live-minimize
            (activate-live-region! db hit)

            :live-restore
            (activate-live-region! db hit)

            (:live-log-search :live-log-page)
            (activate-live-region! db hit)

            (:live-activate :live-media)
            (activate-live-region! db hit)

            :live-select
            (activate-live-region! db hit)

            (:live-panel-toggle :live-panel-tab)
            (activate-live-region! db hit)

            :app-log
            (open-pane-log! screen)

            :live-menu
            (choose-live-menu! screen db hit)

            :live-edit
            (edit-live-input! screen db hit)

            :artifact
            (open-artifact-hit! screen (:session-id hit) (:artifact hit))

            :image
            (open-image-hit! screen hit)

            (open-click-target! screen hit))
          (let [point (selection/point mx my)
                disclosure-hit (bubble-copy-hit point transcript-disclosure-copy-regions)]

            (cond disclosure-hit (copy-disclosure! disclosure-hit)
                  :else (when-let [bubble-hit (bubble-copy-hit point
                                                               transcript-bubble-copy-regions)]
                          (copy-bubble-hit! bubble-hit)))))))
    ::recur))

(defn- chat-mouse-press!
  "Handle a mouse button press in the chat view."
  [ctx locals]
  (let [{:keys [screen click-action-fired? mouse-control-press mouse-selection-anchor
                mouse-selection-focus mouse-selection-source mouse-selection-line?
                last-selection-click fork-session! switch-session! open-agent! show-model-picker!
                show-reasoning-picker!]}
        ctx

        {:keys [db cols selection-copy? transcript-selectable-ranges input-selectable-ranges
                selection-viewport]}
        locals

        mx
        (int (:mx locals))

        my
        (int (:my locals))

        hit
        (.lookup interactions/hit-map mx my)

        control?
        (contains? #{:toggle-details :activity-page :activity-search :copy-disclosure} (:kind hit))]

    (when control? (vreset! mouse-control-press {:hit hit :point (selection/point mx my)}))
    (if (and hit (not control?))
      (do
        ;; Tell the matching CLICK_RELEASE in
        ;; the same gesture pair to skip the
        ;; fallback fire - we just handled it.
        (vreset! click-action-fired? true)
        (vreset! last-selection-click nil)
        (vreset! mouse-selection-line? false)
        (case (:kind hit)
          ;; Copy the full session ID and report success through shared notifications.
          :attachment-remove
          (state/dispatch [:remove-attachment (:attachment-id hit)])

          :attachment-inspect
          (inspect-attachment! (:attachment hit))

          :fork-at-turn
          (fork-session! (:session-id hit) (:turn-id hit) "Forked session at turn")

          ;; Queue controls: one row's `→`, or the header's
          ;; `→ Send now` (see state/:queue-send-now).
          :queue-send-now
          (state/dispatch [:queue-send-now nil (:turn-id hit) (:deliver hit)])

          :queue-send-all-now
          (state/dispatch [:queue-send-all-now nil])

          ;; The queue frame's `edit` control opens the C-x e focus.
          :queue-edit
          (state/dispatch [:queue-focus])

          :copy-id
          (copy-session-id! (:text hit))

          :toast-dismiss
          (vis/dismiss-notification! (:text hit))

          :toast-next
          (vis/page-notifications! (:text hit) 1)

          :toast-link
          (open-toast-link! (:target hit))

          :toggle-tasks
          (state/dispatch [:toggle-tasks])

          :toggle-help
          (state/dispatch [:toggle-help])

          ;; F1/F2 header BUTTON chips (`button!`-painted).
          ;; CLICK_DOWN sets `click-action-fired?` for ANY
          ;; hit, which makes the matching CLICK_RELEASE skip
          ;; its own dispatch — so without these two branches
          ;; the chips fell through to `open-click-target!`
          ;; (a no-op) and never toggled their panel.
          :header-help
          (state/dispatch [:toggle-help])

          :agent-dock-toggle
          (toggle-agent-dock!)

          :agent-timeline-toggle
          (toggle-agent-timeline!)

          :agent-open
          (open-agent! (:text hit))

          :header-tasks
          (state/dispatch [:toggle-tasks])

          :header-search
          (state/dispatch [:search-open])

          :footer-model
          (show-model-picker!)

          :footer-reasoning
          (show-reasoning-picker!)

          :footer-thinking
          (state/dispatch [:toggle-thinking-summary])

          ;; "↓ latest" chip → re-arm FOLLOW + repaint. MUST be
          ;; here on CLICK_DOWN (the gesture's first event swallows
          ;; the click via `click-action-fired?`), else it falls to
          ;; the no-op `open-click-target!` default and feels dead.
          :jump-bottom
          (do (state/dispatch [:scroll-to-bottom]) (state/dispatch [:bump-render-version]))

          ;; Find-bar buttons: same CLICK_DOWN swallow as the
          ;; header chips above - without these the matching
          ;; CLICK_RELEASE skips (already-handled?) and the
          ;; prev/next/close glyphs never fire (dead during a
          ;; live render that keeps the region freshly registered).
          :search-case
          (state/dispatch [:search-toggle-case])

          :search-prev
          (state/dispatch [:search-prev])

          :search-next
          (state/dispatch [:search-next])

          :search-close
          (state/dispatch [:search-clear])

          :switch-session
          (switch-session! {:action :switch :id (:text hit)})

          :toggle-details
          (state/dispatch [:toggle-detail (:session-id hit) (:node-id hit) (:collapsed? hit)])

          :activity-page
          (state/dispatch [:activity-page (:session-id hit) (:history-id hit) (:after hit)
                           (:revision hit) (:query hit)])

          :activity-search
          (prompt-activity-search! screen hit)

          :preview-switcher
          (state/dispatch [:select-preview-mode (:session-id hit) (:node-id hit) (:mode hit)])

          :live-expand
          (activate-live-region! db hit)

          (:live-reopen :live-viewer-close)
          (activate-live-region! db hit)

          :live-minimize
          (activate-live-region! db hit)

          :live-restore
          (activate-live-region! db hit)

          (:live-log-search :live-log-page)
          (activate-live-region! db hit)

          (:live-activate :live-media)
          (activate-live-region! db hit)

          :live-select
          (activate-live-region! db hit)

          (:live-panel-toggle :live-panel-tab)
          (activate-live-region! db hit)

          :app-log
          (open-pane-log! screen)

            :live-menu
            (choose-live-menu! screen db hit)

            :live-edit
            (edit-live-input! screen db hit)

          :artifact
          (open-artifact-hit! screen (:session-id hit) (:artifact hit))

          :image
          (open-image-hit! screen hit)

          ;; Default: hand any direct-open hit to
          ;; the OS opener on a side thread - a
          ;; slow `xdg-open` cannot freeze the
          ;; input loop's redraw cadence.
          (open-click-target! screen hit)))
      (when selection-copy?
        (let [screen-anchor
              (selection/point mx my)

              source
              (selection/source-at-point screen-anchor
                                         transcript-selectable-ranges
                                         input-selectable-ranges
                                         ;; Column-forgiving START: a press anywhere
                                         ;; horizontally on a selectable transcript row
                                         ;; (its left gutter, indent, or right padding)
                                         ;; begins a selection. Links/copy-ids/scrollbar
                                         ;; are already intercepted before this branch, and
                                         ;; the selection itself stays clipped to the
                                         ;; content band. Without this, dragging from a
                                         ;; bubble's left margin silently no-ops.
                                         {:row-padding 2 :col-padding cols})]

          (if-not source
            (do (vreset! last-selection-click nil) (vreset! mouse-selection-line? false))
            (let [now-ms
                  (System/currentTimeMillis)

                  source-ranges
                  (selectable-ranges-for-source source
                                                transcript-selectable-ranges
                                                input-selectable-ranges)

                  line-sel
                  (when (and (not control?)
                             (selection/double-click? @last-selection-click
                                                      now-ms
                                                      source
                                                      screen-anchor
                                                      mouse-double-click-ms))
                    (selection/line-selection-at-point screen-anchor
                                                       source-ranges
                                                       selection-viewport))

                  doc-anchor
                  (or (:anchor line-sel)
                      (selection/screen->document-point screen-anchor selection-viewport))

                  doc-focus
                  (or (:focus line-sel) doc-anchor)]

              (vreset! last-selection-click
                       (when-not (or control? line-sel)
                         {:source source :point screen-anchor :time-ms now-ms}))
              (vreset! mouse-selection-anchor doc-anchor)
              (vreset! mouse-selection-focus (:focus line-sel))
              (vreset! mouse-selection-source source)
              (vreset! mouse-selection-line? (boolean line-sel))
              (state/dispatch [:set-mouse-selection
                               {:anchor doc-anchor :focus doc-focus :source source}])))))))
  ::recur)

(defn- chat-mouse-key!
  "Handle one mouse event of the chat view."
  [ctx locals]
  (let [{:keys [screen scrollbar-drag-offset mouse-control-press mouse-selection-anchor
                mouse-selection-focus mouse-selection-source mouse-selection-line? scroll-momentum
                last-wheel-at-ms live-scroll-momentum last-live-wheel-at-ms dock-scroll-momentum
                last-dock-wheel-at-ms]}
        ctx

        {:keys [db cols total-h inner-h messages-top key wheel-delta drag-events]}
        locals

        ^MouseAction ma
        key

        atype
        (.getActionType ma)

        pos
        (.getPosition ma)

        mx
        (.getColumn pos)

        my
        (.getRow pos)

        _
        (when-not (or (= atype MouseActionType/MOVE) (= atype MouseActionType/DRAG))
          ;; Mouse motion is high-volume diagnostic data; keep it at debug level.
          (try (let [hit-kind (some-> (.lookup interactions/hit-map mx my)
                                      :kind)]
                 (tel/log!
                   {:level :debug
                    :id ::mouse-event
                    :data {:type (str atype) :mx mx :my my :cols cols :hit hit-kind}
                    :msg
                    (str "tui mouse " atype " at (" mx "," my ")" " cols=" cols " hit=" hit-kind)}))
               (catch Throwable _ nil)))

        bar-top
        messages-top

        track-h
        (+ (long inner-h) (long render/MESSAGE_MARGIN_TOP) (long render/MESSAGE_MARGIN_BOTTOM))

        scroll-position
        (scrollbar-position (:scroll db) (max 0 (- (long total-h) (long inner-h))))

        ^ScrollBar$Geometry geom
        (ScrollBar/geometry (int total-h)
                            (int inner-h)
                            (int track-h)
                            (Integer/valueOf (int scroll-position)))

        ^ScrollBar$DragResult scrollbar-drag
        (when (transcript-bar-owns-press? db my (some? @scrollbar-drag-offset))
          (ScrollBar/dragStep ma
                              Direction/VERTICAL
                              (TerminalPosition. (int (- (long cols) 2)) (int bar-top))
                              (int track-h)
                              (int total-h)
                              (int inner-h)
                              (Integer/valueOf (int scroll-position))
                              (when (some? @scrollbar-drag-offset)
                                (Integer/valueOf (int @scrollbar-drag-offset)))
                              (int render/MESSAGE_MARGIN_RIGHT)))

        selection-copy?
        (true? (get-in db [:settings :mouse-selection-copy]))

        transcript-selectable-ranges
        (get-in db [:layout :transcript-selectable-ranges])

        transcript-bubble-copy-regions
        (get-in db [:layout :transcript-bubble-copy-regions])

        transcript-disclosure-copy-regions
        (get-in db [:layout :transcript-disclosure-copy-regions])

        input-selectable-ranges
        (get-in db [:layout :input-selectable-ranges])

        selection-viewport
        {:viewport-top (+ (long messages-top) (long render/MESSAGE_MARGIN_TOP))
         :eff-scroll (get-in db [:layout :eff-scroll])}

        slash-suggestions
        (slash-suggestions-for-db screen db)

        ;; Truthy when this wheel belongs to a live pane rather than the
        ;; transcript beneath it. The branch smooths and scales its OWN
        ;; delta, so what is wanted here is only the verdict.
        live-wheel?
        (some? (live-view-wheel-event db my wheel-delta))

        ;; The session whose agent dock is under the pointer of this wheel.
        dock-wheel-sid
        (when-not (zero? (long (or wheel-delta 0))) (:dock (.lookup interactions/hit-map mx my)))]

    (when (= atype MouseActionType/CLICK_DOWN) (vreset! mouse-control-press nil))
    (cond
      ;; F1 help / F2 task overlay is open: it LOCKS the
      ;; screen. Route the wheel to the F2 panel's own
      ;; :ctx-scroll and SWALLOW every other mouse event so
      ;; clicks / drag never leak through to the tabs, input,
      ;; or scrollbar painted behind the overlay (which made
      ;; the dialog feel unfocusable - no scroll, no click).
      (or (:tasks-open? db) (:help-open? db)) (chat-mouse-overlay! ctx
                                                                   {:db db
                                                                    :key key
                                                                    :wheel-delta wheel-delta
                                                                    :atype atype
                                                                    :mx mx
                                                                    :my my
                                                                    :selection-copy?
                                                                    selection-copy?})
      (and (seq slash-suggestions) (neg? (long (or wheel-delta 0))))
      (do (state/dispatch [:move-slash-command-selection (long wheel-delta)
                           (count slash-suggestions)])
          ::recur)
      (and (seq slash-suggestions) (pos? (long (or wheel-delta 0))))
      (do (state/dispatch [:move-slash-command-selection (long wheel-delta)
                           (count slash-suggestions)])
          ::recur)
      (app-pane-map-mouse! db key mx my atype) ::recur
      (and (not (zero? (long (or wheel-delta 0)))) (app-pane-wheel! db key mx my)) ::recur
      ;; The wheel over the agent dock scrolls its agent table with its own
      ;; momentum. At an end of the table the wheel stops there.
      dock-wheel-sid
      (let [{:keys [eff]} (smooth-wheel! dock-scroll-momentum last-dock-wheel-at-ms wheel-delta)]
        (when (and eff (agent-team/scroll-dock! dock-wheel-sid (running-turn-id db) eff))
          (state/dispatch [:bump-render-version :full-frame]))
        ::recur)
      ;; The wheel over the live-view band scrolls the PANE. The band is
      ;; painted ON TOP of the transcript, so the rows under the pointer
      ;; are the pane's rows. The gesture is smoothed through the BAND's
      ;; own momentum (a trackpad's inertia tail flips sign here exactly
      ;; as it does over the transcript) and stepped by the pane's own
      ;; height, so crossing the boundary changes neither the speed nor
      ;; the smoothing.
      live-wheel?
      (let [{:keys [eff]}
            (smooth-wheel! live-scroll-momentum last-live-wheel-at-ms wheel-delta)

            pane-event
            (when eff (live-view-wheel-event db my (long eff)))]

        (when pane-event (state/dispatch pane-event) (state/dispatch [:bump-render-version]))
        ::recur)
      ;; Smooth the raw wheel-delta through the transcript's momentum so a
      ;; sign-flipping inertia tail can't dispatch a reverse tick (the
      ;; "scroll fighting me" bounce). An absorbed tick (effective nil)
      ;; just updates momentum and recurs without scrolling.
      (not (zero? (long (or wheel-delta 0))))
      (let [raw
            (long wheel-delta)

            {:keys [old-mom new-mom eff]}
            (smooth-wheel! scroll-momentum last-wheel-at-ms raw)

            ly
            (:layout db)

            pre-offset
            (long (or (:eff-scroll ly) 0))

            pre-mode
            (-> (:scroll db)
                :mode)

            step
            (scroll/wheel-step inner-h)]

        ;; Wheel-momentum diagnostic. Fires on every wheel
        ;; dispatch: the raw delta, the momentum transition,
        ;; the effective delta (nil = absorbed tick), the
        ;; direction/amount dispatched, and the committed
        ;; offset BEFORE the scroll. At `:debug` the default
        ;; `:info`-min file handler drops it; flip min-level
        ;; to `:debug` to investigate scroll fighting.
        (tel/log!
          {:level :debug
           :id ::wheel-dispatch
           :data {:raw raw
                  :old-mom old-mom
                  :new-mom new-mom
                  :eff eff
                  :absorbed? (nil? eff)
                  :step step
                  :pre-offset pre-offset
                  :pre-mode (str pre-mode)}
           :msg (str "wheel raw="
                     raw
                     " mom "
                     old-mom
                     "->"
                     new-mom
                     " eff="
                     eff
                     (when (nil? eff) " (absorbed)")
                     " step=" step
                     " pre-offset=" pre-offset
                     " mode=" pre-mode)})
        (when eff
          (if (neg? (long eff))
            (state/dispatch [:scroll-up (* (long step) (Math/abs (long eff))) total-h inner-h])
            (state/dispatch [:scroll-down (* (long step) (long eff)) total-h inner-h])))
        ::recur)
      ;; Lanterna owns thumb/track hit geometry and grip-preserving drag.
      (and (= atype MouseActionType/CLICK_DOWN) scrollbar-drag)
      (do (when-let [grip (.gripOffset scrollbar-drag)]
            (vreset! scrollbar-drag-offset (long grip)))
          (when-let [offset (.scrollPosition scrollbar-drag)]
            (state/dispatch [:scrollbar-to (long offset)
                             (long (.maximumPosition ^ScrollBar$Geometry geom))]))
          ::recur)
      (and (= atype MouseActionType/DRAG) scrollbar-drag (some? (.scrollPosition scrollbar-drag)))
      (do (state/dispatch [:scrollbar-to (long (.scrollPosition scrollbar-drag))
                           (long (.maximumPosition ^ScrollBar$Geometry geom))])
          ::recur)
      (and selection-copy?
           (= atype MouseActionType/DRAG)
           (some? @mouse-selection-anchor)
           ;; A double-click pre-expands the whole clicked line
           ;; at click-down (`mouse-selection-line?`). Terminals
           ;; commonly emit jitter DRAGs during the second tap;
           ;; honouring them here would drag the stored focus off
           ;; the line and copy MORE than the one line the user
           ;; asked for. Keep the pre-expanded line stable.
           (not @mouse-selection-line?))
      (let [screen-focus
            (selection/point mx my)

            doc-focus
            (selection/screen->document-point screen-focus selection-viewport)

            source
            @mouse-selection-source]

        (vreset! mouse-selection-focus doc-focus)
        (state/dispatch [:set-mouse-selection
                         {:anchor @mouse-selection-anchor :focus doc-focus :source source}])
        ;; Horizontal drags must not pause follow and move the selected row.
        (when (and (not= source :input)
                   (> (long total-h) (long inner-h))
                   (not= (:row @mouse-selection-anchor) (:row doc-focus)))
          (when-let [{:keys [direction amount]} (selection/auto-scroll-step
                                                  screen-focus
                                                  {:top bar-top
                                                   :bottom (+ (long bar-top) (long inner-h))
                                                   :edge-size 6
                                                   :max-step 6})]
            (let [amount (coalesced-drag-scroll-amount amount drag-events)]
              (case direction
                :up
                (state/dispatch [:scroll-up amount total-h inner-h])

                :down
                (state/dispatch [:scroll-down amount total-h inner-h])

                nil))))
        ::recur)
      ;; A click in the side pane app focuses the pane and moves the app cursor there.
      ;; A release can also open media, unless a transcript selection drag ends there.
      (and (= atype MouseActionType/CLICK_DOWN) (app-pane-click! db mx my)) ::recur
      (and (= atype MouseActionType/CLICK_RELEASE)
           (nil? @mouse-selection-anchor)
           (when-let [{:keys [row]} (app-pane-point db mx my)]
              (when row
                (let [{:keys [bounds rows]} (:geom (current-app-pane))
                      entry (nth rows row nil)
                      cell (app-surface/mouse-cell entry bounds mx)]
                  (when (= :media-open (:kind (app-surface/focused-entry entry cell)))
                    (app-pane-key! db key))))
              true))
      ::recur
      ;; Treat release as a fallback click only when no drag or matching handled
      ;; press exists, avoiding double actions on normal terminals.
      (= atype MouseActionType/CLICK_RELEASE)
      (chat-mouse-release! ctx
                           {:db db
                            :cols cols
                            :mx mx
                            :my my
                            :selection-copy? selection-copy?
                            :transcript-selectable-ranges transcript-selectable-ranges
                            :transcript-bubble-copy-regions transcript-bubble-copy-regions
                            :transcript-disclosure-copy-regions transcript-disclosure-copy-regions
                            :input-selectable-ranges input-selectable-ranges
                            :selection-viewport selection-viewport})
      ;; MOVE - hover. We want the chat link-chrome
      ;; rows to highlight when the user hovers over
      ;; them. Look up the click region under the
      ;; cursor; if it changed, update the hover
      ;; pointer and bump the render version so the
      ;; renderer repaints the highlighted row. The
      ;; bump is gated by Lanterna reporting a changed hover target,
      ;; so a cursor twitch inside the same chrome row does not repaint.
      (= atype MouseActionType/MOVE) (do (when (.updateHovered interactions/hit-map
                                                               ^MouseAction key)
                                           (state/dispatch [:bump-render-version]))
                                         ::recur)
      ;; CLICK_DOWN that didn't grab the scrollbar:
      ;; if it landed on a registered click region
      ;; (a markdown link / image / file-link
      ;; chrome row), hand the URL to the OS opener
      ;; on a side thread - a slow `xdg-open` cannot
      ;; freeze the input loop's redraw cadence.
      (= atype MouseActionType/CLICK_DOWN)
      (chat-mouse-press! ctx
                         {:db db
                          :cols cols
                          :mx mx
                          :my my
                          :selection-copy? selection-copy?
                          :transcript-selectable-ranges transcript-selectable-ranges
                          :input-selectable-ranges input-selectable-ranges
                          :selection-viewport selection-viewport})
      ;; Every other click - inside the input box,
      ;; on the footer, etc. - falls through here.
      ;; The scrollbar branch above already covers
      ;; the right-gutter \"click on track to jump\";
      ;; this `:else` is effectively the no-op tail.
      :else ::recur)))

(defn- chat-transcript-key-action!
  "Run a send, cancel, scroll or detail action of one keystroke."
  [ctx locals]
  (let [{:keys [screen show-sessions!]}
        ctx

        {:keys [total-h inner-h action state keybinding run-command!]}
        locals]

    (case action
      :send
      ;; If the slash overlay is visible, Enter was
      ;; handled above as completion, same as Tab.
      ;; Here Enter only runs an exact slash command
      ;; already present in the input, or submits a
      ;; normal message.
      (do (cond
            ;; A slash that requires an argument typed with
            ;; none: pop a text-input for it, then run the
            ;; slash with the value. Cancel (Esc) just clears
            ;; the editor.
            (prompt-arg-slash-for-input state)
            (let [{:keys [slash-text prompt]} (prompt-arg-slash-for-input state)]
              (when-not (:dialog-open? @state/app-db)
                (when-let [val (with-dialog-lock
                                 #(dlg/text-input-dialog! screen slash-text prompt))]
                  (when-not (str/blank? val)
                    (state/dispatch [:send-message (str slash-text " " (str/trim val))]))))
              (state/dispatch [:reset-input]))
            ;; UI-intent slash (for example /workspace → navigator): realize the intent
            ;; in the channel instead of dispatching to the
            ;; engine. Typed nested slashes never match
            ;; `exact-command`, so this resolves them by full
            ;; path against the engine registry.
            (navigator-slash-for-input state) (do (when-not (:dialog-open? @state/app-db)
                                                    (show-sessions!))
                                                  (state/dispatch [:reset-input]))
            (slash-command-for-input screen state) (let [cmd (slash-command-for-input screen state)]
                                                     (run-command! cmd (:slash/args cmd))
                                                     (state/dispatch [:reset-input]))
            :else (submit-input! @state/app-db state))
          ::recur)

      :cancel
      (cond (:help-open? @state/app-db) (do (state/dispatch [:toggle-help]) ::recur)
            (:tasks-open? @state/app-db) (do (state/dispatch [:toggle-tasks]) ::recur)
            ;; A live view is the newest thing in front of the human and the
            ;; finest-grained stop there is: Escape ARMS the VIEW's stop before
            ;; it reaches for the turn, because the run may have opened several
            ;; and want to keep going after one of them is stopped. Nothing ends
            ;; here — the band takes one row for the comment and Enter sends the
            ;; stop with it. The footer says which view it will hit.
            (arm-front-live-view! @state/app-db) ::recur
            (:loading? @state/app-db) (do (state/dispatch [:cancel-turn]) ::recur)
            ;; Not loading but a queued backlog is draining: Esc
            ;; drops the whole queue instead of no-op'ing while the
            ;; queue auto-drains into the gateway.
            (seq (:pending-sends @state/app-db))
            (let [n (count (:pending-sends @state/app-db))]
              (state/dispatch [:clear-pending-sends])
              (vis/notify! (str "Cleared " n " queued message" (when (> n 1) "s"))
                           :level :info
                           :ttl-ms copy-success-ttl-ms)
              ::recur)
            ;; Nothing here to stop, as far as THIS tab knows — which is
            ;; exactly when a cancel used to disappear without a trace.
            ;; `:cancel-turn` asks the daemon what the session is really
            ;; running and always answers the human.
            :else (do (state/dispatch [:cancel-turn]) ::recur))

      ;; PageUp / M-v (Emacs `scroll-down-command`): a FULL screen
      ;; back, keeping 2 lines of context overlap (Emacs's
      ;; `next-screen-context-lines` default) — not a 5-row nudge.
      :scroll-up
      (do (cond (:help-open? @state/app-db) (do (state/dispatch [:help-scroll-by -10])
                                                (state/dispatch [:bump-render-version]))
                (:tasks-open? @state/app-db) (do (state/dispatch [:ctx-scroll-by -10])
                                                 (state/dispatch [:bump-render-version]))
                :else (state/dispatch [:scroll-up (max 1 (- (long inner-h) 2)) total-h inner-h]))
          ::recur)

      ;; PageDown / C-v (Emacs `scroll-up-command`): a FULL screen forward.
      :scroll-down
      (do (cond (:help-open? @state/app-db) (do (state/dispatch [:help-scroll-by 10])
                                                (state/dispatch [:bump-render-version]))
                (:tasks-open? @state/app-db) (do (state/dispatch [:ctx-scroll-by 10])
                                                 (state/dispatch [:bump-render-version]))
                :else (state/dispatch [:scroll-down (max 1 (- (long inner-h) 2)) total-h inner-h]))
          ::recur)

      ;; C-l / C-x j / C-End / M-> (Emacs `end-of-buffer`): snap to
      ;; the newest content + repaint.
      :recenter
      (do (state/dispatch [:scroll-to-bottom]) (state/dispatch [:bump-render-version]) ::recur)

      ;; C-x TAB / C-x S-TAB — Emacs global fold cycle: toggle
      ;; every disclosure collapsed<->expanded in one keystroke.
      :toggle-all-details
      (do (state/dispatch [:toggle-all-details]) ::recur)

      ;; C-x t — vim-style jump labels: badge every visible
      ;; disclosure so a letter toggles that one fold.
      :toggle-detail-labels
      (do (if (:detail-labels-active? @state/app-db)
            (state/dispatch [:set-detail-labels false])
            (let [labels (interactions/assign-labels (.current interactions/hit-map))]
              (if (seq labels)
                (do (state/dispatch [:set-detail-labels true labels])
                    (vis/notify! "Jump to fold: press a highlighted letter · Esc / C-g to cancel"
                                 :level :info
                                 :ttl-ms 4000))
                (vis/notify! "No collapsible elements on screen to label."
                             :level :info
                             :ttl-ms 2000))))
          (state/dispatch [:bump-render-version])
          ::recur)

      ;; M-< (Emacs `beginning-of-buffer`): park at the very top.
      :scroll-to-top
      (do (state/dispatch [:scroll-to-top]) (state/dispatch [:bump-render-version]) ::recur)

      ;; C-x <key> of an extension binding: run its function, or its slash
      ;; command as if the human typed it. The draft stays as it is.
      :run-keybinding
      (do (run-keybinding! keybinding) ::recur)

      :continue
      ::recur)))

(defn- chat-keystroke!
  "Handle one keystroke that no earlier mode took."
  [ctx locals]
  (let [{:keys [screen switch-session! show-agent-team! open-agent-parent! open-agent-nth!
                show-session-metrics! show-sessions! show-model-picker! show-reasoning-picker!
                retry-startup! switch-project!]}
        ctx

        {:keys [db total-h inner-h key]}
        locals

        _
        (when (:queue-focus db) (state/dispatch [:queue-blur]))

        escaped-char
        (and (:loading? db) (input/escaped-typing-character key))

        {:keys [action state character queue-index agent-index keybinding]}
        (if escaped-char
          {:action :escaped-typing :state (:input db) :character escaped-char}
          (resolve-prefix! screen db (input/handle-key key (:input db))))]

    ;; Apply the editor state for EVERY action except
    ;; :clear-input. `handle-key` returns :clear-input with an
    ;; already-empty buffer whenever the draft is non-empty, but
    ;; Escape there may actually mean "cancel the running turn /
    ;; close an overlay" (see the :clear-input case below), and
    ;; the draft must survive that. Applying the empty state here
    ;; wiped a typed correction before we decided the Esc wasn't a
    ;; clear at all. The true clear-draft branch resets via
    ;; :reset-input, so nothing is lost by skipping it here.
    (when-not (= action :clear-input) (state/dispatch [:update-input state]))
    (let [run-command!
          ;; Palette maps are built-ins; typed slash suggestions return through the
          ;; canonical slash dispatcher.
          (fn [cmd & [args]]
            (let [cmd-id (if (map? cmd) (:id cmd) cmd)
                  args (or args (:slash/args cmd) "")
                  cmd-map (when (map? cmd) cmd)]

              (cond
                ;; A slash may declare a channel UI intent
                ;; instead of an engine round-trip. `:navigator`
                ;; opens the Ctrl+G session/workspace picker
                ;; (session == workspace), so `/workspace` and
                ;; `/workspace list` land in the SAME unified
                ;; list — no useless text bubble, and identical
                ;; live vs. resume.
                (= :navigator (get-in cmd-map [:slash/spec :slash/ui :kind]))
                (when-not (:dialog-open? @state/app-db) (show-sessions!))
                (and cmd-map (:slash/text cmd-map)) (when-not (:dialog-open? @state/app-db)
                                                      (let [text (cond-> (:slash/text cmd-map)
                                                                   (not (str/blank? args))
                                                                   (str " " (str/trim args)))]
                                                        (state/dispatch [:send-message text])
                                                        (state/dispatch [:reset-input])))
                :else
                (when-not (:dialog-open? @state/app-db)
                  (case cmd-id
                    :new-session
                    (let [seed (some-> (not-empty (str/trim (str args)))
                                       (input/expand-paste-placeholders (:pastes @state/app-db)))]
                      ;; Expand `[Pasted #N: ...]` against the ORIGINATING
                      ;; tab's `:pastes` BEFORE [:reset-input] clears that
                      ;; registry. The new session's `:pastes` is empty, so
                      ;; deferring expansion to its [:send-message] ships the
                      ;; cosmetic token to the provider instead of the pasted
                      ;; payload (the `/new-session` paste-loss bug).
                      (switch-session! {:action :new :seed-text seed}))

                    ;; Workspace operations are typed slash commands.
                    ;; They have no Ctrl+K palette case here.
                    :fork-session
                    (switch-session! {:action :fork})

                    :delete-session
                    (switch-session! {:action :delete})

                    :archive-session
                    (switch-session! {:action :archive})

                    :fork-at-turn
                    (switch-session! {:action :fork-at-turn})

                    :export-session
                    (export-session! screen (current-session-id))

                    :import-session
                    (import-session! screen nil #(switch-session! {:action :switch :id %}))

                    :toggle-agent-dock
                    (toggle-agent-dock!)

                    :toggle-agent-timeline
                    (toggle-agent-timeline!)

                    :background-tasks
                    (show-background-tasks! screen false)

                    :background-stop-all
                    (show-background-tasks! screen true)

                    :toggle-zen-mode
                    (toggle-zen-mode!)

                    :switch-session
                    (show-sessions!)

                    ;; In-session search owns F3 and its upper bar; provider choices live
                    ;; under Settings.
                    :providers
                    (do (with-dialog-lock #(open-settings-modal! screen "Providers"))
                        (retry-startup!))

                    ;; MCP servers live INSIDE Settings now: one
                    ;; toggle row per server (enable/disable, or
                    ;; kill/start for config-file ones) with the
                    ;; full manager one row below them.
                    :mcp
                    (with-dialog-lock #(open-settings-modal! screen "MCP servers"))

                    :settings
                    (do (with-dialog-lock #(open-settings-modal! screen)) (retry-startup!))

                    :session-settings
                    (with-dialog-lock #(open-scoped-settings-modal! screen "session"))

                    :group-settings
                    (with-dialog-lock #(open-scoped-settings-modal! screen "group"))

                    :project-settings
                    (with-dialog-lock #(open-scoped-settings-modal! screen "project"))

                    ;; App verbs reachable from the palette (Ctrl+P)
                    ;; in addition to their direct keys — the palette
                    ;; is the reliable, searchable entry point, so it
                    ;; runs the SAME actions the key dispatch does.
                    :cycle-model
                    (state/dispatch [:cycle-model])

                    :pick-model
                    (show-model-picker!)

                    :pick-reasoning
                    (show-reasoning-picker!)

                    :cycle-codex-speed
                    (state/dispatch [:cycle-codex-speed])

                    :cycle-verbosity
                    (state/dispatch [:cycle-verbosity])

                    :toggle-thinking-summary
                    (state/dispatch [:toggle-thinking-summary])

                    :agent-team
                    (show-agent-team!)

                    :agent-parent
                    (open-agent-parent!)

                    :live-panel
                    (open-live-panel!)

                    :session-apps
                    (open-session-apps! screen)

                    :automations
                    (open-automations! screen)

                    :focus-attachments
                    (state/dispatch [:focus-attachments])

                    :view-images
                    (open-session-images! screen)

                    :open-newest-image
                    (open-newest-image!)

                    :play-recording
                    (play-recording! screen)

                    :search-open
                    (state/dispatch [:search-open])

                    :toggle-help
                    (state/dispatch [:toggle-help])

                    :session-metrics
                    (show-session-metrics!)

                    :queue-send-all-now
                    (state/dispatch [:queue-send-all-now nil])

                    :queue-edit
                    (state/dispatch [:queue-focus])

                    :show-sessions
                    (show-sessions!)

                    :session-group
                    (move-session-to-group! screen (current-session-id))

                    :rename-session
                    (rename-current-session! screen)

                    (:group-new :group-rename :group-recolour :group-archive :group-delete)
                    (session-group-verb! screen (current-session-id) cmd-id)

                    :switch-project
                    (switch-project!)

                    :recenter
                    (state/dispatch [:scroll-to-bottom])

                    :toggle-all-details
                    (state/dispatch [:toggle-all-details])

                    :toggle-detail-labels
                    (state/dispatch [:set-detail-labels true
                                     (interactions/assign-labels (.current interactions/hit-map))])

                    :toggle-voice-recording
                    (try (voice-input/toggle-recording! {:app-db state/app-db})
                         (catch Throwable t
                           (vis/notify! (str "Voice toggle failed: " (or (ex-message t) (str t)))
                                        :level :error
                                        :ttl-ms status-error-ttl-ms)))

                    :toggle-voice-conversation
                    (state/dispatch [:toggle-voice-conversation])

                    :pick-file
                    (pick-attachments! screen)

                    ;; No :quit branch - the palette has no Quit
                    ;; entry; Ctrl+C is the only quit path.
                    nil)))))]
      (case action
        :escaped-typing
        ;; A terminal cannot distinguish fast `Esc` + letter from an
        ;; unbound Meta chord: both arrive as one Alt+character key.
        ;; During a foreground turn, prefer the useful interpretation:
        ;; cancel synchronously before retaining the swallowed letter.
        ;; That makes a following Enter observe :cancelling? and prevents
        ;; it from queueing a resend behind the turn being torn down.
        (do (when-not (:cancelling? @state/app-db) (state/dispatch [:cancel-turn]))
            (state/dispatch [:update-input (input/insert-char (:input @state/app-db) character)])
            ::recur)

        :quit
        (quit-tui!)

        :clear-input
        ;; Priority order while a turn is loading:
        ;;  1. cancel the turn (Esc/Ctrl+C is the user's
        ;;     only escape hatch from a stuck iteration)
        ;;  2. clear the search overlay if active
        ;;  3. clear the input draft
        ;; The pre-fix behaviour skipped (1) whenever the
        ;; user had typed even one character into the
        ;; draft, which made hung turns unrecoverable
        ;; short of killing the JVM.
        (cond
          ;; An open inline `/` or `@` suggestion palette owns Esc
          ;; FIRST: close the picker (clear its trigger draft) rather
          ;; than cancelling the running turn. Otherwise pressing Esc to
          ;; dismiss the palette while a turn streams killed the turn.
          (suggestion-trigger-active? (:input @state/app-db)) (do (state/dispatch [:reset-input])
                                                                  ::recur)
          (:help-open? @state/app-db) (do (state/dispatch [:toggle-help]) ::recur)
          (:tasks-open? @state/app-db) (do (state/dispatch [:toggle-tasks]) ::recur)
          (:loading? @state/app-db) (do (state/dispatch [:cancel-turn]) ::recur)
          ;; Not loading, but a queued backlog is draining into the
          ;; gateway: Esc DROPS the whole queue (the user's "get rid
          ;; of it" escape hatch) rather than silently clearing only
          ;; the draft while the queue keeps auto-draining.
          (seq (:pending-sends @state/app-db))
          (let [n (count (:pending-sends @state/app-db))]
            (state/dispatch [:clear-pending-sends])
            (vis/notify! (str "Cleared " n " queued message" (when (> n 1) "s"))
                         :level :info
                         :ttl-ms copy-success-ttl-ms)
            ::recur)
          (get-in @state/app-db [:search :active?])
          (do (state/dispatch [:search-clear])
              (vis/notify! "Search cleared" :level :info :ttl-ms copy-success-ttl-ms)
              ::recur)
          :else (do (state/dispatch [:reset-input]) ::recur))

        :search-next
        (do (state/dispatch [:search-next])
            (when-let [s (:search @state/app-db)]
              (let [n (count (:hits s))]
                (when (pos? n)
                  (vis/notify! (str "Find \""
                                    (:query s)
                                    "\" — match "
                                    (inc (long (:index s)))
                                    "/"
                                    n
                                    "  (C-p prev, Esc clear)")
                               :level :info
                               :ttl-ms copy-success-ttl-ms))))
            ::recur)

        :search-prev
        (do (state/dispatch [:search-prev])
            (when-let [s (:search @state/app-db)]
              (let [n (count (:hits s))]
                (when (pos? n)
                  (vis/notify! (str "Find \""
                                    (:query s)
                                    "\" — match "
                                    (inc (long (:index s)))
                                    "/"
                                    n
                                    "  (C-n next, Esc clear)")
                               :level :info
                               :ttl-ms copy-success-ttl-ms))))
            ::recur)

        :search-open
        (do (state/dispatch [:search-open]) ::recur)

        :show-palette
        (do (when-not (:dialog-open? @state/app-db)
              ;; A palette invocation executes one command and closes. Slash roots remain
              ;; in typed suggestions, and illegal context actions are omitted.
              (when-let [cmd (with-dialog-lock
                               #(dlg/command-palette!
                                  screen
                                  (command-palette-extra-commands)
                                  {:has-turns? (boolean (seq (:messages @state/app-db)))
                                   :thinking-summary? (state/thinking-summary-configurable?
                                                        @state/app-db)}))]
                (run-command! cmd)))
            ::recur)

        :new-session
        ;; Clear the draft only after the user chooses the runtime.
        (do (when-not (:dialog-open? @state/app-db)
              (switch-session! {:action :new}))
            ::recur)

        :toggle-help
        (do (state/dispatch [:toggle-help]) ::recur)

        :focus-attachments
        (do (open-attachment-inspector! screen) ::recur)

        :view-images
        (do (open-session-images! screen) ::recur)

        :open-newest-image
        (do (open-newest-image!) ::recur)

        :play-recording
        (do (play-recording! screen) ::recur)

        :toggle-tasks
        (do (state/dispatch [:toggle-tasks]) ::recur)

        :history-up
        (do (if (:tasks-open? @state/app-db)
              (do (state/dispatch [:ctx-scroll-by -1]) (state/dispatch [:bump-render-version]))
              (state/dispatch [:history-up]))
            ::recur)

        :history-down
        (do (if (:tasks-open? @state/app-db)
              (do (state/dispatch [:ctx-scroll-by 1]) (state/dispatch [:bump-render-version]))
              (state/dispatch [:history-down]))
            ::recur)

        :pick-reasoning
        (do (show-reasoning-picker!) ::recur)

        :cycle-codex-speed
        (do (state/dispatch [:cycle-codex-speed]) ::recur)

        :cycle-verbosity
        (do (state/dispatch [:cycle-verbosity]) ::recur)

        :toggle-thinking-summary
        (do (state/dispatch [:toggle-thinking-summary]) ::recur)

        :cycle-model
        (do (state/dispatch [:cycle-model]) ::recur)

        :pick-model
        (do (show-model-picker!) ::recur)

        :toggle-voice-recording
        ;; Microphone capture belongs to this channel; the WAV is
        ;; transcribed by the one engine set in the gateway.
        (do (try (voice-input/toggle-recording! {:app-db state/app-db})
                 (catch Throwable t
                   (tel/log! {:level :error :id ::voice-toggle-failed :data {:ex t}})
                   (vis/notify! (str "Voice toggle failed: " (or (ex-message t) (str t)))
                                :level :error
                                :ttl-ms status-error-ttl-ms)))
            ::recur)

        :toggle-voice-conversation
        ;; The MODE (C-x b): while it is armed every answer on this
        ;; tab is spoken here and a transcription submits itself, so
        ;; the loop closes without a keystroke. Recording (C-x v) is
        ;; still one utterance and is unchanged.
        (do (state/dispatch [:toggle-voice-conversation]) ::recur)

        :session-metrics
        (do (show-session-metrics!) ::recur)

        ;; C-x V — open the side panel or move the focus.
        :live-panel
        (do (open-live-panel!) ::recur)

        ;; C-x b o — pick a session app or a global app and open it.
        :session-apps
        (do (open-session-apps! screen) ::recur)

        ;; C-x k — mark the whole queue for the running turn's
        ;; next step (the header's `→ Send now`).
        :queue-send-all-now
        (do (state/dispatch [:queue-send-all-now nil]) ::recur)

        ;; C-x e — the keys act on the Queued block until Esc.
        :queue-edit
        (do (state/dispatch [:queue-focus]) ::recur)

        ;; C-x 1-9 — send that queue row at the next step, or take
        ;; its mark back (the row's own button).
        :queue-send-nth
        (do (state/dispatch [:queue-send-nth nil queue-index]) ::recur)

        :show-sessions
        (do (show-sessions!) ::recur)

        ;; C-x D — delete the current session after a confirmation.
        :delete-session
        (do (switch-session! {:action :delete}) ::recur)

        ;; C-x A — archive the current session, or restore it.
        :archive-session
        (do (switch-session! {:action :archive}) ::recur)

        :fork-session
        (do (switch-session! {:action :fork}) ::recur)

        :fork-at-turn
        (do (switch-session! {:action :fork-at-turn}) ::recur)

        ;; C-x s e — choose a format, then write this session to a file.
        :export-session
        (do (export-session! screen (current-session-id)) ::recur)

        ;; C-x s i — type the path of a file, then open it as a new session.
        :import-session
        (do (import-session! screen nil #(switch-session! {:action :switch :id %})) ::recur)

        ;; C-x b a — show or hide the agent table of the dock.
        :toggle-agent-dock
        (do (toggle-agent-dock!) ::recur)

        ;; C-x b l — switch the agent dock between its table and its timeline.
        :toggle-agent-timeline
        (do (toggle-agent-timeline!) ::recur)

        ;; C-x b b and C-x b s — the background list, or its stop all question.
        :background-tasks
        (do (show-background-tasks! screen false) ::recur)

        :background-stop-all
        (do (show-background-tasks! screen true) ::recur)

        ;; C-x t — list, open and leave subagents.
        :agent-team
        (do (show-agent-team!) ::recur)

        :agent-parent
        (do (open-agent-parent!) ::recur)

        :agent-open-nth
        (do (open-agent-nth! agent-index) ::recur)

        ;; C-x Z — show or hide the header and the footer.
        :toggle-zen-mode
        (do (toggle-zen-mode!) ::recur)

        :session-group
        (do (move-session-to-group! screen (current-session-id)) ::recur)

        :rename-session
        (do (rename-current-session! screen) ::recur)

        ;; C-x g — the verbs of the group that holds this session.
        (:group-new :group-rename :group-recolour :group-settings :group-archive :group-delete)
        (do (session-group-verb! screen (current-session-id) action) ::recur)

        :switch-project
        (do (switch-project!) ::recur)

        ;; C-x o: opens Providers — a section INSIDE Settings
        ;; now, exactly like the app; also reachable via the
        ;; C-x p palette → "Providers".
        :providers
        (do (when-not (:dialog-open? @state/app-db)
              (with-dialog-lock #(open-settings-modal! screen "Providers")))
            (retry-startup!)
            ::recur)

        :pick-file
        (do (pick-attachments! screen) ::recur)

        (chat-transcript-key-action! ctx
                                     {:total-h total-h
                                      :inner-h inner-h
                                      :action action
                                      :state state
                                      :keybinding keybinding
                                      :run-command! run-command!})))))

(defn- chat-key-rest!
  "Handle a mouse event, a paste or a keystroke after the early modes."
  [ctx locals]
  (let [{:keys [screen paste-buffer ^InputCoalescer input-coalescer]}
        ctx

        {:keys [db cols total-h inner-h messages-top key wheel-delta drag-events]}
        locals]

    (cond
      ;; Mouse events: scrollbar grab/drag + wheel scroll.
      ;; Bypass `input/handle-key` entirely - those events
      ;; need access to the layout published by the render
      ;; thread, which `handle-key` doesn't see. Placed
      ;; BEFORE the paste-buffer clause so a stuck paste
      ;; bracket can't silently swallow mouse events (mouse
      ;; and paste are physically disjoint channels -
      ;; nothing in this branch can mutate paste state).
      (instance? MouseAction key) (chat-mouse-key! ctx
                                                   {:db db
                                                    :cols cols
                                                    :total-h total-h
                                                    :inner-h inner-h
                                                    :messages-top messages-top
                                                    :key key
                                                    :wheel-delta wheel-delta
                                                    :drag-events drag-events})
      ;; Paste-buffer accumulator runs AFTER the mouse
      ;; branch so a stuck paste bracket can't swallow
      ;; clicks. The buffer only collects character-bearing
      ;; KeyStrokes; a MouseAction would have matched above.
      (some? @paste-buffer) (do (when-let [text (.getText ^KeyStroke key)]
                                  (.append ^StringBuilder @paste-buffer ^String text))
                                ::recur)
      ;; Backspace after a paste placeholder removes the whole token and payload.
      ;; Active in-session search receives keys before draft editing.
      (and (instance? KeyStroke key) (get-in db [:search :active?]))
      (let [ks
            ^KeyStroke key

            ktype
            (.getKeyType ks)

            chr
            (when (= ktype KeyType/Character) (Character/toLowerCase (.getCharacter ks)))]

        (cond
          ;; Esc toggles the find mode OFF (drops query + highlight).
          (= ktype KeyType/Escape) (state/dispatch [:search-clear])
          ;; Ctrl+N / Ctrl+P walk matches (next / prev).
          (and chr (.isCtrlDown ks) (= chr \n)) (state/dispatch [:search-next])
          (and chr (.isCtrlDown ks) (= chr \p)) (state/dispatch [:search-prev])
          ;; Alt+C toggles case sensitivity (same as the find-bar Aa chip).
          (and chr (.isAltDown ks) (= chr \c)) (state/dispatch [:search-toggle-case])
          (= ktype KeyType/Enter) (state/dispatch [:search-next])
          (= ktype KeyType/Backspace)
          (state/dispatch [:search-set-query
                           (apply str (butlast (get-in @state/app-db [:search :query])))])
          ;; Plain (no ctrl/alt) printable → edit the query incrementally.
          (and chr (not (.isCtrlDown ks)) (not (.isAltDown ks)))
          (state/dispatch [:search-set-query
                           (str (get-in @state/app-db [:search :query]) (.getCharacter ks))])
          :else nil)
        ::recur)
      (and (instance? KeyStroke key)
           (= KeyType/Backspace (.getKeyType ^KeyStroke key))
           (input/placeholder-id-before-cursor (:input db)))
      (let [paste-id (input/placeholder-id-before-cursor (:input db))]
        (state/dispatch [:update-input (input/delete-placeholder-backward (:input db))])
        (when paste-id (state/dispatch [:remove-paste paste-id]))
        ::recur)
      (and (instance? KeyStroke key)
           (seq (slash-suggestions-for-db screen db))
           (#{KeyType/ArrowUp KeyType/ArrowDown KeyType/PageUp KeyType/PageDown KeyType/Enter
              KeyType/Tab KeyType/ReverseTab}
            (.getKeyType ^KeyStroke key)))
      (let [suggestions
            (slash-suggestions-for-db screen db)

            ktype
            (.getKeyType ^KeyStroke key)]

        (cond (= ktype KeyType/ArrowUp) (state/dispatch [:move-slash-command-selection -1
                                                         (count suggestions)])
              (= ktype KeyType/ArrowDown) (state/dispatch [:move-slash-command-selection 1
                                                           (count suggestions)])
              (= ktype KeyType/PageUp) (state/dispatch [:move-slash-command-selection -6
                                                        (count suggestions)])
              (= ktype KeyType/PageDown) (state/dispatch [:move-slash-command-selection 6
                                                          (count suggestions)])
              (= ktype KeyType/ReverseTab) (state/dispatch [:move-slash-command-selection -1
                                                            (count suggestions)])
              (or (= ktype KeyType/Enter) (= ktype KeyType/Tab))
              (when-let [suggestion (slash/selected-suggestion suggestions)]
                (if (:file/mention? suggestion)
                  (state/dispatch [:update-input
                                   (file-suggest/apply-mention (:input db)
                                                               (:file/path suggestion))])
                  (do (state/dispatch [:update-input
                                       (input-state-from-text (slash/completion-text suggestion))])
                      ;; Enter = complete AND run in one keystroke: replay it
                      ;; through Lanterna's input queue so the next iteration
                      ;; routes it through the normal `:send` path. Tab stays
                      ;; completion-only so the user can keep typing arguments.
                      (when (= ktype KeyType/Enter) (.replay input-coalescer key))))))
        ::recur)
      ;; C-x i moves keyboard focus onto the rail without modifying the draft.
      ;; Arrow keys inspect adjacent metadata rows, Enter opens the selected
      ;; file, Delete/Backspace removes only that item, and Esc returns focus.
      (and (instance? KeyStroke key) (:attachment-focus? db))
      (let [ks
            ^KeyStroke key

            ktype
            (.getKeyType ks)

            attachments
            (:attachments db)

            idx
            (min (long (or (:attachment-index db) 0)) (max 0 (dec (count attachments))))]

        (cond (#{KeyType/ArrowLeft KeyType/ArrowUp} ktype) (state/dispatch [:move-attachment-focus
                                                                            -1])
              (#{KeyType/ArrowRight KeyType/ArrowDown KeyType/Tab} ktype)
              (state/dispatch [:move-attachment-focus 1])
              (#{KeyType/Delete KeyType/Backspace} ktype)
              (when-let [attachment (nth attachments idx nil)]
                (state/dispatch [:remove-attachment (:id attachment)]))
              (= KeyType/Enter ktype) (when-let [attachment (nth attachments idx nil)]
                                        (inspect-attachment! attachment))
              (= KeyType/Escape ktype) (state/dispatch [:blur-attachments]))
        ::recur)
      ;; C-x e focuses the queue. Its keys act on the Queued block; Esc
      ;; returns to the prompt. Any other key ends the focus and goes on.
      (and (instance? KeyStroke key) (queue-focus-view db) (input/queue-focus-event key))
      (do (state/dispatch (input/queue-focus-event key)) ::recur)
      ;; Vim-style jump labels own the keyboard while active: a
      ;; letter opens the card or toggles the fold under its badge;
      ;; other key cancels. Sits above the fall-through so the
      ;; label keys never reach the draft or the app-verb dispatch.
      (and (instance? KeyStroke key) (:detail-labels-active? db))
      (do (activate-detail-label! screen db key) ::recur)
      :else (chat-keystroke! ctx {:db db :total-h total-h :inner-h inner-h :key key}))))

(defn- chat-input-step!
  "Read and handle one input event. Answer ::recur to read the next one."
  [ctx]
  (let [{:keys [screen paste-buffer ^InputCoalescer input-coalescer input-timing scroll-momentum
                last-wheel-at-ms live-scroll-momentum last-live-wheel-at-ms dock-scroll-momentum
                last-dock-wheel-at-ms hydrate-pending-tab! startup-pending? settle-startup!
                sidebar-key!]}
        ctx]
    (finish-input-timing! input-timing @state/app-db)
    ;; The worker is polled only while startup is pending, keeping the
    ;; input thread live without a cross-thread terminal read.
    (settle-startup!)
    ;; Hydrate a pending pre-allocated tab after startup has settled.
    (hydrate-pending-tab!)
    ;; A press of a node with `reveals` shows its app once that app is open.
    (reveal-app! screen)
    ;; The transcript shows the apps of this tab, so read each one that is behind.
    (app-surface/refresh-gaps! (current-session-id))
    ;; Layout fields are populated by the render thread after the first paint. Until
    ;; then, scroll handlers fall back to safe defaults and act as a no-op. Pure
    ;; poll - no rendering on this thread anymore. The
    ;; render thread handles all screen output.
    (let [raw-key (read-chat-input! screen input-coalescer)
          ;; A click may arrive after refresh but before layout publication.
          ;; Wait for that paint only for mouse geometry, never while polling
          ;; or handling ordinary typing.
          db (if (instance? MouseAction raw-key)
               (do (.lock ^ReentrantLock draw-lock)
                   (try @state/app-db (finally (.unlock ^ReentrantLock draw-lock))))
               @state/app-db)
          {:keys [cols total-h inner-h messages-top]} (:layout db)
          cols (or cols 0)
          total-h (or total-h 0)
          inner-h (or inner-h 0)
          messages-top (or messages-top 0)
          ;; C-g is Emacs `keyboard-quit`, and it is Esc EVERYWHERE: rewriting it
          ;; once here hands canonical Lanterna input to every app mode.
          physical-key (input/normalize-abort-key raw-key)
          key (projects/chat-key physical-key (long (or (:chat-left (:layout db)) 0)))
          wheel-delta (some-> (ScrollBar/wheelStep ^KeyStroke key)
                              long)
          drag-events (when (instance? MouseAction key) (long (.getCount ^MouseAction key)))]

      (when-not @paste-buffer (begin-input-timing! input-timing key db))
      (cond
        (:shutdown? db) nil
         (live-dialog-key! screen db key) ::recur
        (and (not @paste-buffer)
             (project-sidebar-key-allowed? db (or (:screen-cols (:layout db)) cols) physical-key)
             (sidebar-key! physical-key))
        ::recur
        ;; C-o gives the keyboard to the next open area from every area. With
        ;; only the chat open it does nothing; after C-x it stays C-x C-o.
        (and (not @paste-buffer)
             (not (overlay-locked? db))
             (not (:prefix (:input db)))
             (keymap/focus-key? key)
             (cycle-focus! db))
        ::recur
        ;; Forms retain ordinary typing; C-x still reaches global navigation.
        (human-input-owns-key? db key) (do (human-input-key! db key) ::recur)
        ;; An app in the side pane takes every key while it holds the keyboard.
        (and (app-pane-owns-key? db key) (app-pane-key! db key)) ::recur
        ;; The side panel takes its navigation keys only after C-x V gave it focus.
        (and (get-in db [:live-panel :open?])
             (get-in db [:live-panel :focused?])
             (live-panel-key! screen db key))
        ::recur
        (live-log-search-key! db key) ::recur
        (and (instance? KeyStroke key)
             (= KeyType/F4 (.getKeyType ^KeyStroke key))
             (not (overlay-locked? db))
             (not @paste-buffer)
             (transcript-map! screen db)) ::recur
        ;; An ARMED stop swallows it next: the human is typing the
        ;; comment that travels with the interrupt, so no stroke of it
        ;; may reach the chat editor. A form outranks it — the form owns
        ;; the band, so the form owns the keyboard.
        (and (some? key) (lv/stopping (lv/interruptible (viewer-panes db))))
        (do (live-stop-key! db key) ::recur)
        (and (:live-viewer-id db)
             (not (overlay-locked? db))
             (not @paste-buffer)
             (live-board-move-key! (viewer-panes db) key)) ::recur
        (and (:live-viewer-id db)
             (instance? KeyStroke key)
             (= KeyType/Escape (.getKeyType ^KeyStroke key)))
        (do (state/dispatch [:live-viewer-close]) (state/dispatch [:bump-render-version]) ::recur)
        (and (some? key)
             (= KeyType/F3 (.getKeyType ^KeyStroke key))
             (not (overlay-locked? db))
             (not @paste-buffer))
        (do (live-controls! screen db) ::recur)
        (nil? key)
        (do (release-wheel-momentum! scroll-momentum last-wheel-at-ms :transcript)
            (release-wheel-momentum! live-scroll-momentum last-live-wheel-at-ms :live-view)
            (release-wheel-momentum! dock-scroll-momentum last-dock-wheel-at-ms :agent-dock)
            ;; Idle wait. During deferred startup, wake every 16ms to bind
            ;; its result (and keep accepting keystrokes). Once settled and
            ;; no wheel gesture is coasting, return to the zero-CPU blocking
            ;; read used by the steady-state editor.
            (if (and (not (startup-pending?))
                     (not (:app-reveal @state/app-db))
                     (zero? (long @scroll-momentum))
                     (zero? (long @live-scroll-momentum)))
              (.inputPending input-coalescer
                             (reify
                               java.util.function.Supplier
                                 (get [_] (.readInput ^TerminalScreen screen))))
              (Thread/sleep 16))
            ::recur)
        ;; Bracketed paste buffers characters from START through END before normal
        ;; key dispatch; mouse events bypass this state machine.
        (= KeyType/PasteStart (.getKeyType ^KeyStroke key))
        (do (vreset! paste-buffer (StringBuilder.)) ::recur)
        (= KeyType/PasteEnd (.getKeyType ^KeyStroke key))
        (let [^StringBuilder sb @paste-buffer]
          (when sb
            (let [pasted (.toString sb)
                  current (:attachments @state/app-db)
                  workspace-root (try (str (workspace/cwd)) (catch Throwable _ nil))
                  result
                  (cond
                    ;; The rail's add field claims a pasted path
                    ;; before attachment intake can.
                    (get-in @state/app-db [:project-sidebar :adding]) {:handled? false
                                                                       :source :project-rail}
                    (.isEmpty pasted)
                    (if-let [image (input/read-clipboard-image!)]
                      (attachment-intake/clipboard-image (attachment-capabilities!) current image)
                      {:handled? false :source :clipboard})
                    (attachment-intake/dropped-files pasted workspace-root)
                    (attachment-intake/file-drop (attachment-capabilities!)
                                                 current
                                                 pasted
                                                 workspace-root)
                    :else {:handled? false :source :drop})]

              (vreset! paste-buffer nil)
              (if (:handled? result)
                (apply-attachment-intake! result)
                (insert-pasted-text! pasted))))
          ::recur)
        :else (chat-key-rest! ctx
                              {:db db
                               :cols cols
                               :total-h total-h
                               :inner-h inner-h
                               :messages-top messages-top
                               :key key
                               :wheel-delta wheel-delta
                               :drag-events drag-events})))))

(defn run-chat!
  "Start the fullscreen chat TUI. Blocks until user quits.
   Optional `opts` map:
     :session-id     uuid-string  - resume a specific session
     :resume         true         - resume the latest :tui session
     :html-terminal  HtmlTerminal - use a transport owned by the gateway"
  ([] (run-chat! {}))
  ([opts]
   ;; Keep explicit-session resolution as a thunk. Calling it here used to start
   ;; and await a cold gateway before Lanterna owned the terminal, leaving the
   ;; user with no frame. The first-frame callback below starts the worker.
   (let [opts
         (assoc opts :html? (some? (:html-terminal opts)))

         resolve-requested-session
         #(pre-resolve-session-id! opts)

         ;; Each startup phase as milliseconds after the OS started this process.
         startup-origin
         (process-start-ms)

         startup-marks
         (atom [])

         mark-startup!
         (fn [phase]
           (swap! startup-marks conj [phase (- (System/currentTimeMillis) startup-origin)]))]

     (mark-startup! :run-chat)
     (state/init!)
     ;; Subscribe to host notifications so any (vis/notify! ...) push, dismiss
     ;; or expiry - from anywhere: this channel's click handler, an extension,
     ;; the iteration loop - wakes the render thread immediately. The toasts
     ;; read `(vis/notifications)` on every paint, so a full frame is enough;
     ;; no app-db copy.
     (vis/watch-notifications! :tui-screen
                               (fn [_snapshot]
                                 (state/dispatch [:bump-render-version :full-frame])))
     ;; A completed async footer refresh must repaint even while the user is idle.
     (vis/watch-router! :tui-screen #(state/dispatch [:bump-render-version]))
     (vis/add-channel-event-listener! :tui :tui-screen handle-channel-event!)
     ;; Load persisted config. Ask live only providers without a current verdict:
     ;; a full router read probes every provider and held the first frame ~0.4-0.8 s.
     (let [c (vis/load-config {:probe :changed})]
       (state/dispatch [:set-config c]))
     ;; Hydrate toggles before first paint, persist later changes, and wake render on
     ;; each update.
     (try (vis/toggles-hydrate-from-config! (or (vis/load-config-raw) {}))
          ;; `state/init!` (above) already projected registry DEFAULTS into
          ;; `:settings`, and hydration mutates the toggles AFTER that and
          ;; BEFORE the auto-persist listener below exists — so no resync
          ;; fires for the hydrated values. Refresh the cached projection
          ;; ONCE here, otherwise the footer keeps showing the default (e.g.
          ;; reasoning `balanced`) while the real toggle holds the persisted
          ;; value, and the first Ctrl+X r cycle appears to "do nothing"
          ;; (it advances the toggle, but only up to the already-shown value).
          (state/dispatch [:resync-toggle-settings])
          (catch Throwable t
            (tel/log! {:level :warn :id ::toggles-hydrate-failed :data {:error (ex-message t)}}
                      "Toggle hydration from config failed; defaults stand.")))
     (mark-startup! :config)
     (let [terminal
           (create-terminal! opts)

           _
           (configure-terminal-input! terminal (System/getenv))

           _
           (if (instance? HtmlTerminal terminal)
             (do (reset! active-html-terminal terminal) (timg/set-backend! :html))
             (do (reset! active-html-terminal nil) (timg/set-backend! :native)))

           screen
           (TerminalScreen. terminal)

           ;; Render thread handle is held in a volatile so the `finally`
           ;; clause can join it. (Locals from the `try` body aren't in
           ;; scope inside `finally`.)
           render-thread
           (volatile! nil)

           session-live-listeners
           (volatile! {})

           ;; Background bubble pre-warm is owned by `virtual/rewarm!` -
           ;; one managed worker process-wide; see its ns comment for the
           ;; invalidation events that restart it.
           provider-limits-thread
           (volatile! nil)

           workspace-refresh-thread
           (volatile! nil)

           project-refresh-cleanup
           (volatile! nil)

           agent-team-cleanup
           (volatile! nil)

           terminal-signal-cleanup
           (volatile! nil)

           ;; Toggle listeners are process-global. Keep the disposal thunk so a
           ;; closed TUI cannot keep invalidating the next TUI's transcript.
           toggle-listener-dispose
           (volatile! nil)

           ;; Gateway work is armed now but starts only from the first successful
           ;; render callback. The task remains visible to settle + teardown.
           startup-build-id
           (str (java.util.UUID/randomUUID))

           startup-task
           (volatile! nil)

           startup-retried?
           (atom false)

           start-startup!
           (fn []
             (when (nil? @startup-task)
               (when-let [config (:config @state/app-db)]
                 (vreset!
                   startup-task
                   (vis/worker-future
                     "tui-startup-session"
                     (fn []
                       (try (let [{:keys [id] :as startup-session}
                                  (make-startup-session opts resolve-requested-session config)
                                  _ (mark-startup! :session)
                                  workspace (if (contains? startup-session :workspace)
                                              (:workspace startup-session)
                                              (session-workspace id))]
                              (mark-startup! :workspace)
                              {:session startup-session :workspace workspace})
                            (catch Throwable e {:error e}))))))))

           gateway-slash-load
           (volatile! nil)]

       (.startScreen screen)
       (follow-system-color-scheme! terminal (System/getenv))
       (mark-startup! :screen)
       (vreset! toggle-listener-dispose
                (vis/toggle-add-listener!
                  (fn [event]
                    (try (vis/save-toggles! (vis/toggles-snapshot))
                         (catch Throwable t
                           (tel/log! {:level :warn
                                      :id ::toggle-persist-failed
                                      :data {:error (ex-message t)}}
                                     "Toggle persistence failed; in-memory value still applies.")))
                    ;; Carry the flipped toggle's id: render-neutral ids (the
                    ;; provider request knobs) must NOT bust the height caches,
                    ;; or every reasoning-effort cycle re-lays out the transcript.
                    (state/dispatch [:resync-toggle-settings (:id event)])
                    (state/dispatch [:bump-render-version]))))
       ;; Native graphical terminals report real cell pixels; the browser backend
       ;; measures its own CSS cell and needs no tty probe.
       (when-not (:html? opts) (probe-terminal-cell-size!))
       ;; `:close-tab` fires this when the LAST view of an idle session closes:
       ;; invoke + drop that session's SSE live subscription bundle (host title +
       ;; queue-sync/attach stream) so a closed tab stops holding a live
       ;; subscription. Paired with `:release-session-runtime` (state.clj), which
       ;; stops the daemon-side runtime. Idempotent + best-effort.
       (state/reg-fx :release-session-listener
                     (fn [sid]
                       (let [sid (str sid)]
                         (when-let [cleanup (get @session-live-listeners sid)]
                           (vswap! session-live-listeners dissoc sid)
                           (try (cleanup) (catch Throwable _ nil))))))
       (state/reg-fx
         :load-older-history
         ;; Lazy scroll-up paging. The session opened on its NEWEST turns only, and
         ;; the reader is near the top of what is loaded, or waits there
         ;; (`state/older-history-request`).
         ;;
         ;; Fetch ONE older page on a worker (never the input or render thread),
         ;; MEASURE it with the same warm the painter's height cache reads, and
         ;; splice it in with that exact row shift — `virtual/layout` deliberately
         ;; skips its own anchoring on the frame the message COUNT changes, so the
         ;; shift has to be handed to it or the viewport jumps a page backwards.
         ;; Warming here also means the newly reachable bubbles are already hot.
         (fn [sid offset]
           (vis/worker-future
             "tui-load-older-history"
             (fn []
               (try (let [page (chat/older-history sid offset)]
                      (if (or (nil? page) (:failed page))
                        (state/dispatch [:older-history-loading sid false])
                        (let [size (screen-size screen)
                              bubble-w (max 1 (- (.getColumns size) render/MESSAGE_SIDE_PAD))
                              settings (or (:settings @state/app-db) {})
                              shift (virtual/warm-heights! (:messages page)
                                                           bubble-w
                                                           settings
                                                           {:session-id sid
                                                            :detail-expansions (:detail-expansions
                                                                                 @state/app-db)})]

                          (state/dispatch [:prepend-history sid page shift])
                          (state/dispatch [:bump-render-version]))))
                    (catch Throwable _ (state/dispatch [:older-history-loading sid false])))))))
       (state/reg-fx
         :load-activity-page
         ;; Read one transport page on a worker. Automatic reads accumulate in
         ;; state; searches retain their explicit window and retry behavior.
         (fn [sid history-id after revision query & [automatic?]]
           (vis/worker-future
             "tui-load-activity-page"
             (fn []
               (try (let [page (chat/activity-page sid
                                                   history-id
                                                   {:after after :revision revision :query query})]
                      (if (or (nil? page) (:failed page))
                        (state/dispatch [:activity-page-failed sid history-id after
                                         (boolean (:stale page)) query
                                         {:revision revision :automatic? automatic?}])
                        (state/dispatch
                          [:activity-page-loaded sid history-id page
                           {:after after :revision revision :query query :automatic? automatic?}])))
                    (catch Throwable _
                      (state/dispatch [:activity-page-failed sid history-id after false query
                                       {:revision revision :automatic? automatic?}])))
               (state/dispatch [:bump-render-version])))))
       (let [ssh-passphrase-cleanup (volatile! nil)]
         (try
           (when-not (:html? opts)
             (vreset! terminal-signal-cleanup (register-terminal-interrupt-handlers!)))
           (vreset! ssh-passphrase-cleanup (install-ssh-passphrase-prompt! screen))
           ;; A missing config file does not imply a missing provider: OAuth preset
           ;; credentials live outside config. Use those immediately; only onboard when
           ;; neither persisted nor authenticated runtime providers are available.
           (when-not (:config @state/app-db)
             (when-let [c (or (authenticated-provider-config)
                              (when-not (:dialog-open? @state/app-db)
                                (with-dialog-lock #(do
                                                     ;; There is NO welcome screen: a missing provider
                                                     ;; lands DIRECTLY in Settings parked on `Providers`
                                                     ;; — the very dialog C-x o and the palette open. It
                                                     ;; persists what it saves and dispatches
                                                     ;; `:set-config`, so the freshest config is read
                                                     (open-settings-modal! screen "Providers")
                                                     (let [c (or (:config @state/app-db)
                                                                 (vis/load-config))]
                                                       (when (seq (:providers c)) c))))))]
               (state/dispatch [:set-config c])
               (state/dispatch [:force-provider-limits-refresh])))
           ;; Install an optimistic tab before the render thread starts. It is a
           ;; complete editor surface, not a splash: typing works immediately and
           ;; Enter queues prompts until the deferred gateway session binds.
           (when (:config @state/app-db) (state/dispatch [:init-building-tab startup-build-id]))
           (vreset! render-thread
                    (start-render-thread!
                      screen
                      (fn []
                        (mark-startup! :first-frame)
                        (start-startup!)
                        ;; These pollers can touch the gateway/router, so they share
                        ;; the same strict AFTER-FIRST-FRAME boundary.
                        (vreset! provider-limits-thread (start-provider-limits-thread!))
                        (vreset! workspace-refresh-thread (start-workspace-refresh-thread!))
                        (vreset! project-refresh-cleanup (start-projects-refresh!))
                        (vreset! agent-team-cleanup
                                 (agent-team/start-refresh! #(get-in @state/app-db [:session :id])
                                                            #(state/dispatch [:bump-render-version
                                                                              :full-frame]))))))
           ;; Prewarm the local slash-command machinery off the hot path. Gateway
           ;; and Python rows are fetched only after the startup session binds.
           (future (try (slash-suggestions-for-input screen (input-state-from-text "/"))
                        (catch Throwable _ nil)))
           ;; Store the row where the thumb was grabbed so dragging preserves that offset.
           ;; Clicks outside the thumb do not jump the scrollbar.
           (enable-terminal-state! opts)
           (let [scrollbar-drag-offset (volatile! nil)
                 ;; `click-action-fired?` is set to true when the
                 ;; CLICK_DOWN branch already handled a click region
                 ;; (copy / link / image). The CLICK_RELEASE branch
                 ;; reads it to decide whether to fire the fallback
                 ;; release-only path - needed for terminals that
                 ;; deliver clicks as a single CLICK_RELEASE event
                 ;; (X10-style mouse mode, some SSH-tunnelled
                 ;; setups). Without this guard a normal
                 ;; DOWN+RELEASE pair would double-fire (open the link twice, copy twice).
                 click-action-fired? (volatile! false)
                 ;; Keep deferred controls attached to the press across transcript reflow.
                 mouse-control-press (volatile! nil)
                 ;; App-side drag selection. Native terminal selection is
                 ;; unavailable while mouse reporting is enabled, so Vis tracks
                 ;; drag coordinates, highlights the range during render, then
                 ;; copies the visible text when the button is released.
                 mouse-selection-anchor (volatile! nil)
                 mouse-selection-focus (volatile! nil)
                 mouse-selection-source (volatile! nil)
                 mouse-selection-line? (volatile! false)
                 last-selection-click (volatile! nil)
                 ;; `paste-buffer` accumulates every keystroke received
                 ;; between `paste-start?` and `paste-end?`. We treat
                 ;; the whole block as one paste - newlines included -
                 ;; so a multi-line clipboard payload doesn't fire
                 ;; `KeyType/Enter` -> send mid-paste. The buffer is
                 ;; kept in a StringBuilder so accumulation stays
                 ;; allocation-cheap even for kilobyte pastes.
                 paste-buffer (volatile! nil)
                 ;; Lanterna owns queued lookahead and pointer burst coalescing. The same
                 ;; input queue also retains application-replayed keys without a Vis stash.
                 input-coalescer (InputCoalescer.)
                 input-timing (volatile! nil)
                 ;; Running wheel momentum per scrollable surface. Lanterna owns the
                 ;; inertia-tail smoothing and hold window; Vis stores only each surface's
                 ;; independent state and last-event time so crossing an edge cannot leak one
                 ;; pane's gesture into another.
                 scroll-momentum (volatile! 0)
                 last-wheel-at-ms (volatile! 0)
                 live-scroll-momentum (volatile! 0)
                 last-live-wheel-at-ms (volatile! 0)
                 dock-scroll-momentum (volatile! 0)
                 last-dock-wheel-at-ms (volatile! 0)
                 warm-session-render!
                 (fn [{:keys [id history]}]
                   (virtual/stop-rewarm!)
                   (when (seq history)
                     (let [size (screen-size screen)
                           cols (.getColumns size)
                           bubble-w (max 1 (- cols render/MESSAGE_SIDE_PAD))
                           settings (or (:settings @state/app-db) {})
                           warm-opts {:session-id id
                                      :detail-expansions (:detail-expansions @state/app-db)
                                      ;; See init-path warm-opts: settle total-h
                                      ;; via render bumps as the background warm
                                      ;; lands, so a session/workspace switch
                                      ;; doesn't jump the thumb on first scroll.
                                      :on-warm #(state/dispatch [:bump-render-version])}]

                       (virtual/pre-warm-recent! history
                                                 bubble-w
                                                 settings
                                                 (assoc warm-opts
                                                   :count prewarm-sync-tail-count
                                                   :budget-ms prewarm-sync-budget-ms))
                       (virtual/rewarm! history bubble-w settings warm-opts))))
                 ;; Open (or focus) a TAB for this session. Unlike the old
                 ;; in-place install, this NEVER resets the active tab — so a
                 ;; turn streaming in another tab keeps running. Each open
                 ;; session keeps its own title listener (so background
                 ;; auto-titles land live); prewarm re-binds to the front tab.
                 ensure-session-live!
                 (fn [id & [cursor]]
                   (let [sid (str id)]
                     (when-not (get @session-live-listeners sid)
                       (vswap! session-live-listeners assoc sid (subscribe-session-live! id cursor)))))
                 open-session-tab!
                 (fn [{:keys [id history] :as session-result} _ & [background?]]
                   (when id
                     (state/dispatch [:open-session-tab
                                      (select-keys session-result tab-session-keys) history
                                      (if (contains? session-result :workspace)
                                        (:workspace session-result)
                                        (session-workspace id)) background?])
                     (when-let [title (:title session-result)]
                       (state/dispatch [:set-title title id]))
                     (attach-session! session-result)
                     (ensure-session-live! id (:event-cursor session-result))
                     (warm-session-render! session-result)
                     (persist-tabs!)))
                 ;; PENDING (name-only, pre-allocated — see restore-project-tabs!)
                 ;; tabs hydrate on FIRST FOCUS: one transcript fetch on a worker,
                 ;; then the normal open path (`:open-session-tab`'s pending
                 ;; branch) binds + focuses it. The volatile guards duplicate
                 ;; fetches while one is in flight; polled from the input loop.
                 hydrating-tabs* (volatile! #{})
                 hydrate-pending-tab!
                 (fn []
                   (let [db @state/app-db
                         active-id (:active-tab-id db)
                         entry (when active-id (some #(when (= (:id %) active-id) %) (:tabs db)))
                         tab-id (:id entry)
                         sid (:session-id entry)]

                     (when (and (:pending? entry) sid (not (contains? @hydrating-tabs* tab-id)))
                       (vswap! hydrating-tabs* conj tab-id)
                       ;; Spinner + Enter-queues-into-:pending-sends while it loads.
                       (state/dispatch [:mark-tab-loading tab-id true])
                       (vis/worker-future
                         "tui-hydrate-pending-tab"
                         (fn []
                           (try (if-let [sr (try (chat/resume-session sid) (catch Throwable _ nil))]
                                  (open-session-tab! sr false true)
                                  (do (state/dispatch [:tab-hydration-failed tab-id])
                                      (vis/notify! "Session no longer exists"
                                                   :level :warn
                                                   :ttl-ms copy-success-ttl-ms)))
                                (finally (vswap! hydrating-tabs* disj tab-id))))))))
                 build-new-session!
                 ;; Ctrl+N / `+` / `/new-session`. NEVER blocks the input thread on
                 ;; the cold env/runtime build: a warm pool session opens instantly,
                 ;; and on a pool MISS we open an optimistic "Starting…" placeholder
                 ;; tab now and bind the real session once the background build lands
                 ;; (chat/make-session-async). Text typed meanwhile queues into the
                 ;; tab's `:pending-sends` and drains the moment it is bound.
                 (fn [config seed-text & [opts]]
                   (let [seed (some-> seed-text
                                      str/trim
                                      not-empty)
                         db @state/app-db
                         ;; A session STARTED in a group joins it as the gateway mints
                         ;; it, and the group carries the project with it. Without a
                         ;; place, the new session joins the group or the project of
                         ;; the session the user started from.
                         source-sid (current-session-id)
                         build-id (or (:build-id opts) (str (java.util.UUID/randomUUID)))]

                     (when-not (:build-id opts) (state/dispatch [:open-building-tab build-id]))
                     (when seed (state/dispatch [:send-message seed]))
                     (vis/worker-future
                       "tui-new-session-bind"
                       (fn []
                         (try (let [{:keys [id history group-id project-id runtime-id event-cursor] :as session}
                                    (create-tab-session! config db opts source-sid)]
                                (state/dispatch [:bind-built-session build-id
                                                 {:id id :group-id group-id :project-id project-id
                                                  :runtime-id runtime-id}
                                                 history (if (contains? session :workspace)
                                                           (:workspace session)
                                                           (session-workspace id))])
                                (ensure-session-live! id event-cursor)
                                (persist-tabs!))
                              (catch Throwable e
                                (vis/notify! (str "Failed to open new session: " (ex-message e))
                                             :level :error
                                             :ttl-ms copy-success-ttl-ms)))))))
                 start-new-session!
                 (fn [config seed-text & [opts]]
                   (try (when-not opts (state/dispatch [:reset-input]))
                        (build-new-session! config seed-text opts)
                        (catch Exception e
                          (vis/notify! (ex-message e) :level :error :ttl-ms copy-success-ttl-ms))))
                 refresh-active-tab-impl! (fn []
                                            (let [db @state/app-db]
                                              (when-let [id (current-session-id)]
                                                (refresh-session-metadata! id)
                                                (ensure-session-live! id)
                                                (warm-session-render! {:id id
                                                                       :history (:messages db)})))
                                            (persist-tabs!))
                 ;; Tab/workspace switches only need to REPAINT — already done by the
                 ;; `:select-tab-index` dispatch's render-version bump. The title
                 ;; refresh + bubble warm + persist are settle-after work; running them
                 ;; inline made every switch block the INPUT THREAD on a gateway title
                 ;; fetch + a <=200ms warm-worker join + a <=120ms sync warm. Offload to
                 ;; ONE coalescing worker (a held Tab collapses to a single trailing
                 ;; pass) so switching is instant regardless of gateway load / history
                 ;; size. The worker reads app-db fresh, so it always refreshes the tab
                 ;; that is active WHEN it runs.
                 refresh-active-tab!
                 (fn [_]
                   (reset! refresh-active-tab-pending* true)
                   (when (compare-and-set! refresh-active-tab-running* false true)
                     (vis/worker-future
                       "tui-refresh-active-tab"
                       (fn []
                         (loop []

                           (reset! refresh-active-tab-pending* false)
                           (try (refresh-active-tab-impl!) (catch Throwable _ nil))
                           (if @refresh-active-tab-pending*
                             (recur)
                             (do (reset! refresh-active-tab-running* false)
                                 (when (and
                                         @refresh-active-tab-pending*
                                         (compare-and-set! refresh-active-tab-running* false true))
                                   (recur)))))))))
                 fork-session!
                 (fn [source-id through-turn-id success-message]
                   (try (if-let [forked (vis/fork-session! source-id through-turn-id)]
                          (if-let [session-result (chat/resume-session (get forked "id"))]
                            (do (open-session-tab! session-result false)
                                ;; Show the fork in its group now, also when this
                                ;; client misses the gateway's `session.created` frame.
                                (when (get-in @state/app-db [:project-sidebar :open?])
                                  (refresh-created-projects! [forked]))
                                (vis/notify! success-message
                                             :level :success
                                             :ttl-ms copy-success-ttl-ms))
                            (vis/notify! "Forked, but failed to reload session"
                                         :level :warn
                                         :ttl-ms copy-success-ttl-ms))
                          (vis/notify! "Could not fork session"
                                       :level :warn
                                       :ttl-ms copy-success-ttl-ms))
                        (catch Throwable error
                          (vis/notify! (or (ex-message error) "Could not fork session")
                                       :level :warn
                                       :ttl-ms copy-success-ttl-ms))))
                 switch-session!
                 (fn [choice]
                   ;; No `:loading?` guard: opening or focusing a tab never
                   ;; disturbs a turn running in another tab, so there's
                   ;; nothing to wait for. Every action lands on a tab.
                   (cond
                     (= :new (:action choice)) (when-let [config (:config @state/app-db)]
                                                 (start-new-session! config (:seed-text choice)))
                     (= :fork (:action choice))
                     (if-let [current-id (or (:id choice) (current-session-id))]
                       (fork-session! current-id nil "Forked current session")
                       (vis/notify! "No current session to fork"
                                    :level :warn
                                    :ttl-ms copy-success-ttl-ms))
                     (= :fork-at-turn (:action choice))
                     (if-let [current-id (or (:id choice) (current-session-id))]
                       (let [turns (try (vis/fork-points current-id) (catch Throwable _ nil))]
                         (if (seq turns)
                           (when-let [turn-id (:turn-id (with-dialog-lock
                                                          #(dlg/searchable-select!
                                                             screen
                                                             "Fork session at…"
                                                             (dlg/fork-turn-items turns)
                                                             {:placeholder "Filter turns…"
                                                              :enter-label "fork here"})))]
                             (fork-session! current-id turn-id "Forked session at turn"))
                           (vis/notify! "No turns to fork from yet"
                                        :level :warn
                                        :ttl-ms copy-success-ttl-ms)))
                       (vis/notify! "No current session to fork"
                                    :level :warn
                                    :ttl-ms copy-success-ttl-ms))
                     ;; C-x D deletes the CURRENT session; the picker's C-d names its row.
                     (= :delete (:action choice))
                     (if-let [target-id (or (:id choice) (current-session-id))]
                       (when (with-dialog-lock
                               #(dlg/confirm-dialog!
                                  screen
                                  "Delete session"
                                  "Permanently delete this session? This cannot be undone."))
                         (try (vis/gateway-close-session! target-id)
                              ;; The stream may already have removed this tab. Use the
                              ;; same idempotent path, never close its new neighbor.
                              (state/dispatch [:session-deleted (str target-id)])
                              (vis/notify! "Deleted session"
                                           :level :success
                                           :ttl-ms copy-success-ttl-ms)
                              (catch Throwable t
                                (vis/notify! (str "Could not delete session: " (ex-message t))
                                             :level :warn
                                             :ttl-ms copy-success-ttl-ms))))
                       (vis/notify! "No current session to delete"
                                    :level :warn
                                    :ttl-ms copy-success-ttl-ms))
                     ;; C-x A archives the CURRENT session, or restores an archived one,
                     ;; like `A` on a sidebar row. The gateway refuses a running session.
                     (= :archive (:action choice))
                     (if-let [target-id (current-session-id)]
                       (let [away? (nil? (get-in @state/app-db [:session :archived-at]))]
                         (try
                           (let [result (vis/gateway-set-session-archived! target-id away?)]
                             (state/dispatch [:session-archive-changed target-id
                                              (get result "archived_at")])
                             (refresh-projects!)
                             (vis/notify! (if away? "Archived session" "Unarchived session")
                                          :level :success
                                          :ttl-ms copy-success-ttl-ms))
                           (catch Throwable t
                             (vis/notify!
                               (if (= 409 (:http-status (ex-data t)))
                                 "This session is still active. Archive it once its turn is done."
                                 (str "Could not " (if away? "archive" "unarchive")
                                      " session: " (ex-message t)))
                               :level :warn
                               :ttl-ms copy-success-ttl-ms))))
                       (vis/notify! "No current session to archive"
                                    :level :warn
                                    :ttl-ms copy-success-ttl-ms))
                     ;; Ctrl+S in the navigator → the human's STAR. The gateway owns
                     ;; the mark and allocates its rank, so the PATCH is the whole
                     ;; write: reopening the list paints the row the gateway echoed.
                     (= :favorite (:action choice))
                     (when-let [target-id (:id choice)]
                       (let [favorite? (boolean (:favorite? choice))]
                         (try (vis/gateway-set-session-favorite! target-id favorite?)
                              (vis/notify! (if favorite? "Starred session" "Unstarred session")
                                           :level :success
                                           :ttl-ms copy-success-ttl-ms)
                              (catch Throwable t
                                (vis/notify! (str (if favorite?
                                                    "Could not star session: "
                                                    "Could not unstar session: ")
                                                  (ex-message t))
                                             :level :warn
                                             :ttl-ms copy-success-ttl-ms)))))
                     ;; Ctrl+O in the navigator → move a session into a GROUP
                     ;; inside its project. Pick an existing group, make a new
                     ;; one, or leave the session ungrouped.
                     (= :group (:action choice)) (move-session-to-group! screen (:id choice))
                     ;; Ctrl+X in the navigator → export the row's session to a file.
                     (= :export (:action choice)) (export-session! screen (:id choice))
                     ;; Ctrl+B in the navigator → move a session into a
                     ;; persistent Project. Pick an existing one,
                     ;; make a new one, or remove it from its project.
                     (= :project (:action choice))
                     (when-let [target-id (:id choice)]
                       (let [projects (try (vis/gateway-list-projects) (catch Throwable _ nil))
                             items (vec (concat (mapv (fn [pr]
                                                        {:id (get pr "id")
                                                         :label (str (projects/project-label pr)
                                                                     "  ("
                                                                     (get pr "session_count")
                                                                     ")")})
                                                      projects)
                                                [{:id ::new-project :label "New project…"}
                                                 {:id ::remove-project
                                                  :label "Remove from project"}]))
                             pick (with-dialog-lock #(dlg/searchable-select!
                                                       screen
                                                       "Move session to project…"
                                                       items
                                                       {:placeholder "Type to filter projects…"
                                                        :enter-label "move"}))]

                         (when pick
                           (let [pid (cond (= ::new-project (:id pick))
                                           (let [nm (with-dialog-lock #(dlg/text-input-dialog!
                                                                         screen
                                                                         "New project"
                                                                         "Project name"))]
                                             (when-not (str/blank? (str nm))
                                               (get (try (vis/gateway-create-project! {:name nm})
                                                         (catch Throwable _ nil))
                                                    "id")))
                                           (= ::remove-project (:id pick)) nil
                                           :else (:id pick))]
                             (when (or (= ::remove-project (:id pick)) pid)
                               (try (vis/gateway-assign-project! target-id pid)
                                    (catch Throwable _ nil))
                               (vis/notify! (if pid
                                              "Moved session to project"
                                              "Removed session from project")
                                            :level :success
                                            :ttl-ms copy-success-ttl-ms))))))
                     ;; Shift/Alt+↑/↓ in the navigator → move THIS project
                     ;; session up/down within its project's manual order
                     ;; (movable tabs), persisted cross-channel via the gateway.
                     (= :reorder (:action choice))
                     (when-let [target-id (:id choice)]
                       (let [pid (some-> (try (vis/gateway-soul (str target-id))
                                              (catch Throwable _ nil))
                                         (get "project_id"))
                             ordered (when pid
                                       (mapv #(str (get % "id")) (project-member-sessions pid)))
                             idx (when ordered (.indexOf ^java.util.List ordered (str target-id)))
                             swap-with (when (and idx (>= (long idx) 0))
                                         (case (:dir choice)
                                           :up
                                           (when (> (long idx) 0) (dec (long idx)))

                                           :down
                                           (when (< (long idx) (dec (count ordered)))
                                             (inc (long idx)))

                                           nil))
                             reordered (when swap-with
                                         (assoc ordered
                                           idx (nth ordered swap-with)
                                           swap-with (nth ordered idx)))]

                         (when (and pid reordered)
                           (try (vis/gateway-reorder-project-sessions! pid reordered)
                                (catch Throwable _ nil))
                           (vis/notify! "Reordered session"
                                        :level :success
                                        :ttl-ms copy-success-ttl-ms))))
                     (= :switch (:action choice))
                     ;; A retained tab focuses locally. New sessions resume normally.
                     ;; A running turn in another tab keeps running.
                     (select-session-target! (:id choice) open-session-tab! refresh-active-tab!)))
                 show-agent-team! (fn []
                                    (when (and (agent-team/enabled? (current-session-id))
                                               (not (:dialog-open? @state/app-db)))
                                      (when-let [id (with-dialog-lock #(agent-team/show!
                                                                         screen
                                                                         (current-session-id)
                                                                         (get-in @state/app-db
                                                                                 [:session :agent
                                                                                  :parent-id])))]
                                        (switch-session! {:action :switch :id id}))))
                 ;; C-x t b: back from a subagent session to the session that started it.
                 open-agent-parent! (fn []
                                      (if-let [id (not-empty (str (get-in @state/app-db
                                                                          [:session :agent
                                                                           :parent-id])))]
                                        (switch-session! {:action :switch :id id})
                                        (vis/notify! "This session has no parent session"
                                                     :level :warn
                                                     :ttl-ms copy-success-ttl-ms)))
                 ;; C-x t 1-9: open the subagent that shows this digit in the dock.
                 ;; A task that did not start has no session yet: the toast says what it waits for.
                 open-agent-nth!
                 (fn [n]
                   (let [row (agent-team/dock-row (current-session-id)
                                                  (running-turn-id @state/app-db)
                                                  n)]
                     (cond (nil? row) (vis/notify! (str "No subagent " n " in the dock")
                                                   :level :warn
                                                   :ttl-ms copy-success-ttl-ms)
                           (:pending? row) (vis/notify! (str "Subagent " n
                                                             " did not start: " (:now row))
                                                        :level :info
                                                        :ttl-ms copy-success-ttl-ms)
                           :else (switch-session! {:action :switch :id (:session-id row)}))))
                 ;; A click on a subagent row opens its session at once.
                 open-agent! (fn [child-id]
                               (when-not (:dialog-open? @state/app-db)
                                 (switch-session! {:action :switch :id child-id})))
                 show-session-metrics! (fn []
                                         (when-not (:dialog-open? @state/app-db)
                                           (with-dialog-lock #(dlg/session-metrics-dialog!
                                                                screen
                                                                (current-session-id)
                                                                (merge (:session @state/app-db)
                                                                       (:session-model-pref
                                                                         @state/app-db))))))
                 show-sessions!
                 (fn show-sessions! []
                   (when-not (:dialog-open? @state/app-db)
                     (when-let [choice (show-session-picker!
                                         screen
                                         (current-session-id)
                                         @state/app-db
                                         (fn [choice]
                                           (when (and (= :switch (:action choice))
                                                      (retained-session? @state/app-db
                                                                         (:id choice)))
                                             (switch-session! choice))))]
                       (switch-session! choice)
                       ;; Refresh after mutations so pruning can continue.
                       (when (#{:delete :favorite :project :reorder} (:action choice))
                         ;; Read the head page first, so the picker opens on the changed rows.
                         (refresh-picker-after-change! (current-session-id))
                         (show-sessions!)))))
                 ;; Per-session model PICKER (C-x o + palette "Choose Model…").
                 ;; Mirrors the web footer chooser: a searchable list of every
                 ;; configured model (active one marked) plus a "* router
                 ;; default" reset. The choice flows through [:set-model …],
                 ;; the SAME per-session pref the C-x m cycle writes.
                 show-model-picker! (fn []
                                      (pick-session-model! screen))
                 ;; Reasoning PICKER (C-x r, the footer chip and the palette): the simplified
                 ;; modes, or every thinking level of the model when they are off.
                 show-reasoning-picker! (fn []
                                          (pick-session-reasoning! screen))
                 rearm-startup! (fn []
                                  ;; A provider may have appeared since the last attempt, so reload the
                                  ;; config the worker reads before arming the same deferred startup.
                                  (let [c (vis/load-config)]
                                    (state/dispatch [:set-config c])
                                    (state/dispatch [:force-provider-limits-refresh]))
                                  (vreset! startup-task nil)
                                  (start-startup!))
                 startup-pending? (fn []
                                    (let [task @startup-task]
                                      (and (:config @state/app-db)
                                           (not= ::settled task)
                                           ;; Startup gave up on a missing provider: the screen stays live
                                           ;; and reads input the cheap blocking way until the user retries.
                                           (not= ::no-provider task))))
                 settle-startup!
                 (fn []
                   (let [task @startup-task]
                     (when (and (some? task) (not (keyword? task)) (realized? task))
                       ;; Claim this result once; the 16ms pending loop may revisit us
                       ;; while a dialog or local warm-up is settling the session.
                       (vreset! startup-task ::settling)
                       (let [{:keys [session workspace error]} @task]
                         (cond session
                               (let [{:keys [id history title event-cursor] :as startup-session} session]
                                 (state/dispatch [:bind-built-session startup-build-id
                                                  (select-keys startup-session tab-session-keys)
                                                  history workspace])
                                 (when title (state/dispatch [:set-title title id]))
                                 (attach-session! startup-session)
                                 (ensure-session-live! id event-cursor)
                                 (warm-session-render! startup-session)
                                 (mark-startup! :bound)
                                 (tel/log! {:level :info
                                            :id ::startup-phases
                                            :data {:phases @startup-marks
                                                   :session-id (str id)
                                                   :history (count history)}}
                                           (str "TUI startup bound its session at "
                                                (second (peek @startup-marks))
                                                " ms"))
                                 ;; The UI is fully bound now. All follow-up work is either
                                 ;; local or already asynchronous.
                                 (vreset! startup-task ::settled)
                                 (when-not (contains? @launch-member-ids* (str id)) (persist-tabs!))
                                 (add-watch state/app-db ::slash-catalog load-slashes-on-session-change!)
                                 (vreset! gateway-slash-load
                                          (start-deferred-gateway-slash-load! id))
                                 (when (and (:resume opts) (not (:dialog-open? @state/app-db)))
                                   (show-sessions!)))
                               (and error (vis-config/no-provider-ex error))
                               (if (compare-and-set! startup-retried? false true)
                                 (do
                                   ;; The dialog must own input on THIS thread. Once it saves,
                                   ;; re-arm the same deferred worker exactly once.
                                   (with-dialog-lock #(open-settings-modal! screen "Providers"))
                                   (rearm-startup!))
                                 ;; Still no usable provider. Startup stops here instead of
                                 ;; taking the application down: the screen stays open so the
                                 ;; user can configure a provider and get a session afterwards.
                                 (do (vreset! startup-task ::no-provider)
                                     (vis/notify!
                                       (str "No provider is configured yet. Press "
                                            (keymap/label-for :providers)
                                            " to add "
                                            "one, and this session starts right after you save it.")
                                       :level :warn
                                       :ttl-ms nil)))
                               :else (do (vreset! startup-task ::settled)
                                         (throw (or error
                                                    (ex-info
                                                      "TUI startup worker returned no session"
                                                      {})))))))))
                 retry-startup!
                 (fn []
                   ;; Runs after a provider dialog closes. Only a startup that gave up on a
                   ;; missing provider retries; a session already bound is never rebuilt.
                   (when (and (= ::no-provider @startup-task) (nil? (:session @state/app-db)))
                     (when-not (some #(= startup-build-id (:build-id %)) (:tabs @state/app-db))
                       ;; The tab waiting for this session was closed meanwhile; open a
                       ;; fresh one so the bind has a home instead of an orphan session.
                       (state/dispatch [:open-building-tab startup-build-id]))
                     (rearm-startup!)))
                 select-project! #(request-project! % nil)
                 add-project! #(add-project! % select-project!)
                 switch-project! toggle-project-sidebar!
                 sidebar-key!
                 #(project-sidebar-key!
                    %
                    select-project!
                    add-project!
                    refresh-active-tab!
                    (fn [entry]
                      (binding [dlg/*dialog-region* (sidebar-dialog-region entry)
                                frame/*column-offset* 0]

                        (sidebar-row-menu!
                          screen
                          entry
                          (fn [gid root pid]
                            (start-new-session! (:config @state/app-db)
                                                nil
                                                {:root root :group-id gid :project-id pid}))
                          (fn [project]
                            (choose-project! project
                                             (fn [sid]
                                               (switch-session! {:action :switch :id sid}))
                                             (fn [root build-id]
                                               (start-new-session! (:config @state/app-db)
                                                                   nil
                                                                   {:root root
                                                                    :build-id build-id}))))
                          (fn [sid]
                            (switch-session! {:action :switch :id sid})))))
                    (fn [sid]
                      (vis/worker-future "tui-open-saved-session"
                                         (fn []
                                           (switch-session! {:action :switch :id sid}))))
                    (fn [field]
                      (binding [dlg/*dialog-region* (sidebar-dialog-region nil)
                                frame/*column-offset* 0]

                        (create-project-folder! screen field add-project!)))
                    (fn []
                      (binding [dlg/*dialog-region* (sidebar-dialog-region (projects/focused-entry
                                                                             @state/app-db))
                                frame/*column-offset* 0]

                        (sidebar-menu! screen))))
                 chat-ctx {:screen screen
                           :scrollbar-drag-offset scrollbar-drag-offset
                           :click-action-fired? click-action-fired?
                           :mouse-control-press mouse-control-press
                           :mouse-selection-anchor mouse-selection-anchor
                           :mouse-selection-focus mouse-selection-focus
                           :mouse-selection-source mouse-selection-source
                           :mouse-selection-line? mouse-selection-line?
                           :last-selection-click last-selection-click
                           :paste-buffer paste-buffer
                           :input-coalescer input-coalescer
                           :input-timing input-timing
                           :scroll-momentum scroll-momentum
                           :last-wheel-at-ms last-wheel-at-ms
                           :live-scroll-momentum live-scroll-momentum
                           :last-live-wheel-at-ms last-live-wheel-at-ms
                           :dock-scroll-momentum dock-scroll-momentum
                           :last-dock-wheel-at-ms last-dock-wheel-at-ms
                           :hydrate-pending-tab! hydrate-pending-tab!
                           :fork-session! fork-session!
                           :switch-session! switch-session!
                           :show-agent-team! show-agent-team!
                           :open-agent-parent! open-agent-parent!
                           :open-agent-nth! open-agent-nth!
                           :open-agent! open-agent!
                           :show-session-metrics! show-session-metrics!
                           :show-sessions! show-sessions!
                           :show-model-picker! show-model-picker!
                           :show-reasoning-picker! show-reasoning-picker!
                           :startup-pending? startup-pending?
                           :settle-startup! settle-startup!
                           :retry-startup! retry-startup!
                           :switch-project! switch-project!
                           :sidebar-key! sidebar-key!}]

             ;; Startup settlement opens the optional picker or restores the project
             ;; only after the gateway-backed session has been bound.
             (loop []

               (let [step (chat-input-step! chat-ctx)]
                 (if (identical? ::recur step) (recur) step))))
           (finally
             ;; Restore process-level INT/TSTP handling before teardown. If the
             ;; user hits Ctrl+C during cleanup, let the JVM/default handler win
             ;; instead of re-entering the TUI dispatcher.
             (when-let [cleanup @terminal-signal-cleanup]
               (try (cleanup) (catch Throwable _ nil)))
             ;; Restore application-specific tty state.
             (disable-terminal-state! opts)
             ;; Drop the notifications watcher so the next TUI session
             ;; doesn't accumulate stale hooks (the screen is short-lived
             ;; relative to the JVM - leaving stale watchers around would
             ;; eventually hold references to dead atoms).
             (try (vis/unwatch-notifications! :tui-screen) (catch Throwable _ nil))
             (try (vis/unwatch-router! :tui-screen) (catch Throwable _ nil))
             (remove-watch state/app-db ::slash-catalog)
             (swap! state/app-db dissoc :slash-catalogs)
             (try (vis/remove-channel-event-listener! :tui :tui-screen) (catch Throwable _ nil))
             (when-let [dispose! @toggle-listener-dispose]
               (try (dispose!) (catch Throwable _ nil)))
             ;; Tell the render thread to exit and wake it so the wait
             ;; finishes immediately. Daemon thread, so the join is
             ;; optional - doing it anyway lets the final paint (or the
             ;; no-op when shutdown? was already true) finish before we
             ;; tear down the screen.
             (state/dispatch [:shutdown])
             (when-let [cleanup @project-refresh-cleanup]
               (try (cleanup) (catch Throwable _ nil)))
             (when-let [cleanup @agent-team-cleanup]
               (cleanup))
             (when-let [task @startup-task]
               (when-not (keyword? task) (try (future-cancel task) (catch Throwable _ nil))))
             ;; Cancel the pre-warm worker BEFORE joining the render thread.
             (virtual/stop-rewarm!)
             (when-let [t @render-thread]
               (try (.join ^Thread t 500) (catch Throwable _ nil)))
             (retain-visible-history-media! nil {} (constantly true))
             (when-let [task @gateway-slash-load]
               (try (future-cancel task) (catch Throwable _ nil)))
             (when-let [t @provider-limits-thread]
               (try (.join ^Thread t 500) (catch Throwable _ nil)))
             (when-let [t @workspace-refresh-thread]
               (try (.join ^Thread t 500) (catch Throwable _ nil)))
             (doseq [[_ cleanup] @session-live-listeners]
               (try (cleanup) (catch Throwable _ nil)))
             (release-workspace-sessions!)
             (when-let [cleanup @ssh-passphrase-cleanup]
               (try (cleanup) (catch Throwable _ nil)))
             (try (.stopScreen screen)
                  (finally (when (instance? HtmlTerminal terminal) (.close ^HtmlTerminal terminal))
                           (reset! active-html-terminal nil)
                           (timg/set-backend! :native))))))))))

;;; ── CLI argument parsing for the TUI channel ─────────────────────────
(def ^:private tui-usage
  "vis-agent [--runtime python|babashka] tui [--gateway HOST[:PORT]] [--gateway-token TOKEN] [--session-id ID | --resume | --continue] [--no-global] [--no-project] [--vanilla] [--extensions LIST] [--tools LIST] [--debug]")

(defn- missing-value? [v] (or (nil? v) (str/starts-with? v "--")))

(defn- flag-value
  [flag more usage]
  (let [v (first more)]
    (when (missing-value? v)
      (throw (ex-info (str flag " requires a value" "\nUsage: " usage) {:vis/user-error true})))
    v))

(defn- parse-args
  [args]
  (loop [args
         (seq args)

         opts
         {}]

    (if-not args
      opts
      (let [arg
            (first args)

            more
            (next args)]

        (case arg
          "--runtime"
          (recur (next more) (assoc opts :runtime (flag-value arg more tui-usage)))

          "--session-id"
          (let [v (flag-value arg more tui-usage)]
            (recur (next more) (assoc opts :session-id v)))

          ("--resume" "-r")
          (recur more (assoc opts :resume true))

          ("--continue" "-c")
          (recur more (assoc opts :continue true))

          "--no-global"
          (recur more (assoc opts :no-global true))

          "--no-project"
          (recur more (assoc opts :no-project true))

          "--vanilla"
          (recur more
                 (assoc opts
                   :no-global true
                   :no-project true))

          "--extensions"
          (let [v (flag-value arg more tui-usage)]
            (recur (next more) (assoc opts :extensions v)))

          "--tools"
          (let [v (flag-value arg more tui-usage)]
            (recur (next more) (assoc opts :tools v)))

          ("--debug" "--verbose" "-v")
          (recur more (assoc opts :debug true))

          (throw (ex-info (str "unknown flag: " arg "\nUsage: " tui-usage)
                          {:vis/user-error true})))))))

(defn- name-list
  "Split a comma-separated flag value. The single name `none` gives an empty list."
  [s]
  (let [names (into [] (comp (map str/trim) (remove str/blank?)) (str/split (str s) #","))]
    (if (= ["none"] names) [] names)))

(defn- launch-session-options
  "Build the new-session options from the launch flags and environment.
   These options apply to each session that this client creates; an existing
   session keeps its runtime, sources and extensions. With
   `--session-id`, `--resume` or `--continue`, the `--tools` flag also replaces the
   tool list of the first saved session that this client opens (`:open-tools`)."
  [{:keys [runtime no-global no-project extensions tools session-id resume continue]} env]
  (when (and (or no-global no-project extensions) (or session-id resume continue))
    (throw (ex-info
             (str
               "--no-global, --no-project, --vanilla and --extensions apply only to a new session."
               " Do not use them with --session-id, --resume or --continue."
               "\nUsage: " tui-usage)
             {:vis/user-error true})))
  (let [env-value
        (fn [k]
          (let [v (get env k)]
            (when-not (str/blank? v) v)))

        sources
        (cond (or no-global no-project) (cond-> []
                                          (not no-global)
                                          (conj "global")

                                          (not no-project)
                                          (conj "project"))
              (env-value "VIS_SOURCES") (name-list (env-value "VIS_SOURCES")))

        extensions
        (some-> (or extensions (env-value "VIS_EXTENSIONS"))
                name-list)

        session-tools
        (some-> (or tools (env-value "VIS_TOOLS"))
                name-list)

        runtime-id
        (some-> (or runtime (get env "VIS_RUNTIME")) contract-config/assert-runtime-id!)]

    (cond-> {}
      runtime-id
      (assoc :runtime-id runtime-id)

      sources
      (assoc :sources sources)

      extensions
      (assoc :extensions extensions)

      session-tools
      (assoc :tools session-tools)

      ;; Only the flag changes a saved session; `VIS_TOOLS` stays for new sessions.
      (and tools (or session-id resume continue))
      (assoc :open-tools (name-list tools)))))

(defn- redirect-stdio-to-log!
  "Lanterna writes to /dev/tty directly. Everything else (Telemere, SLF4J,
   library prints, JVM warnings) MUST be redirected to this process's role- and
   start-time-labelled file under `~/.vis/logs/` before any other code runs -
   otherwise stray bytes corrupt the screen."
  []
  (vis-paths/set-log-role! :tui)
  (tel/remove-handler! :default/console)
  ;; A stream that reopens the path follows the log rotation. A FileOutputStream
  ;; would keep writing to the rotated part after the rotation deletes it.
  (let [log-stream
        (tty/log-output-stream (vis-paths/log-file))

        log-ps
        (java.io.PrintStream. ^java.io.OutputStream log-stream true "UTF-8")

        log-w
        (java.io.OutputStreamWriter. log-ps)]

    (System/setOut log-ps)
    (System/setErr log-ps)
    (alter-var-root #'*out* (constantly log-w))
    (alter-var-root #'*err* (constantly log-w))))

(defn- print-session-id-on-exit!
  "Print the session id after the terminal releases its output surface."
  []
  (when-let [id (current-session-id)]
    (let [^java.io.PrintStream out vis/original-stdout]
      (.print out "\rResume with:\n")
      (.print out (str "vis-agent tui --session-id " id "\n"))
      (.flush out))))

(defn- run-channel-main!
  [args]
  (redirect-stdio-to-log!)
  (vis/init!)
  (let [exit-code (atom 0)]
    (try (let [opts (parse-args args)
               launch (launch-session-options opts (System/getenv))]

           (when (:debug opts) (vis/debug-logs!))
           (chat/set-launch-session-options! launch)
           (run-chat! (cond-> opts
                        (seq launch)
                        (assoc :launch launch))))
         (print-session-id-on-exit!)
         (catch Throwable t
           (if-let [ue (loop [c t]
                         (cond (nil? c) nil
                               (:vis/user-error (ex-data c)) c
                               :else (recur (.getCause c))))]
             (do (if-let [panel (seq (:vis/panel (ex-data ue)))]
                   (doseq [line panel]
                     (.println ^java.io.PrintStream vis/original-stdout ^String (str line)))
                   (.println ^java.io.PrintStream vis/original-stdout
                             (str "vis-agent: " (.getMessage ^Throwable ue))))
                 (reset! exit-code 2))
             (do (.println ^java.io.PrintStream vis/original-stdout
                           (str "vis-agent: fatal error - " (.getMessage t)))
                 (.printStackTrace t (java.io.PrintStream. ^java.io.OutputStream @vis/tty-out true))
                 (throw t))))
         (finally (vis/shutdown!) (try (shutdown-agents) (catch Throwable _ nil))))
    (when (pos? (long @exit-code)) (System/exit (int @exit-code)))))

(defn channel-main "Native terminal channel entry point." [args] (run-channel-main! args))

;;; The process entry point lives in com.blockether.vis.tui.main.
;;; Keep this namespace as the heavyweight runtime implementation the entry
;;; point loads once the terminal actually runs.
