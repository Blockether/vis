(ns com.blockether.vis.internal.loop.python-exec
  "Execution of one model-written block in the session's persistent Python
   interpreter.

   Rejects blocks that are not code, runs a block with timing and Activity
   reporting, interrupts and unwinds a runaway block, and retires a worker that
   does not unwind. `policy-reload-epoch` counts `/reload`s; an environment built
   under an older epoch is replaced unless the reload left its policy unchanged."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.activity.block :as activity-block]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as attachment-storage]
            [com.blockether.vis.internal.config.runtime-settings :as rt]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.renderer :as ctx-renderer]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.sandbox.jail :as process-jail]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.materializer :as live]
            [taoensso.telemere :as tel]))

(defonce ^:private history-owner-fn
  ;; Slot: the gateway wiring sets the process stamp that owns durable Activity history.
  (atom (constantly nil)))

(defn set-history-owner-fn!
  "Set the function that returns this process as owner of durable Activity history."
  [f]
  (reset! history-owner-fn f))

(def ^:private BARE_STRING_RE #"^\s*\"[^\"]*\"\s*$")

(def ^:private MARKDOWN_FENCE_RE #"^\s*`{3,}[A-Za-z0-9_-]*\s*$")

(defn- bare-string-code-block? [expr] (boolean (re-matches BARE_STRING_RE (str expr))))

(defn- markdown-fence-line? [line] (boolean (re-matches MARKDOWN_FENCE_RE (str line))))

(defn- markdown-fence-block?
  [expr]
  (let [lines (->> (str/split-lines (str expr))
                   (map str/trim)
                   (remove str/blank?))]
    (boolean (and (seq lines) (every? markdown-fence-line? lines)))))

(defn- comment-only-block?
  [python-context ^String expr]
  (try (zero? (long (env/count-top-level-forms python-context (str/trim expr))))
       (catch Throwable _ false)))

(defn literal-code-block-error
  [python-context expr]
  (cond
    (bare-string-code-block? expr)
    "Your py3 code is just a bare string literal. To ANSWER, reply with plain text and DON'T call py3 — never pass a quoted string as the program."
    (markdown-fence-block? expr)
    "A Markdown fence (` ```… `) leaked into your py3 code. Pass ONLY executable Python statements — no fence markers."
    (comment-only-block? python-context expr)
    "Your py3 code is only `#` comments with no executable statement. Add a statement to run, or reply with plain text instead of calling py3."))

;; The engine is full-Python: a block's source is the program verbatim and
;; passes through to eval untouched — no parsing, unwrapping, or reformatting.

(defn- python-op-error
  "Map a throwable from the Python eval path to the op-error shape. A turn cancel
   is a normal, terse interruption — never the JVM stack that happened to be
   waiting when Cancel landed. What the INTERPRETER raised carries its own
   `Type: message` text and goes through env/map-python-error (proper
   :python/syntax|runtime|host phase + location); anything else falls back to
   extension/ex->op-error."
  [python-context e code cancel-token]
  (if (cancellation/cancelled? cancel-token)
    {:message "Python execution was interrupted" :type :vis/interrupted}
    (try (if (= "com.blockether.vispython.VisPythonException" (.getName (class e)))
           (env/map-python-error python-context (ex-message e) code)
           (extension/ex->op-error e {:form-source code}))
         (catch Throwable _ {:message (or (ex-message e) (.getName (class e)))}))))

;; ONE persistent interpreter per session. The Python sandbox is created ONCE
;; (`create-environment`) and reused across every turn, so the model's globals
;; (defs, imports, variables) carry across calls and turns NATURALLY, REPL-style.
;; (A FRESH process — after an idle timeout, a settings change or a gateway
;; restart — re-creates the saved helpers, imports and variables from the
;; session snapshot and prints nothing about it.)

(def ^:private INTERRUPT_UNWIND_MS
  "How long an acknowledged interrupt gets to unwind before its session worker
   is killed. The same window lets a timeout recover partial stdout."
  2000)

(defn- interrupt-guest!
  "Cancel whatever is EXECUTING in `python-context` right now, at a bytecode
   boundary. Protocol failures propagate: unlike a normal false reply, they mean
   the session worker itself cannot be trusted or reused."
  [python-context await-unwind?]
  (boolean (when python-context
             (if await-unwind?
               (env/interrupt-guest! python-context false)
               (env/interrupt-guest! python-context)))))

(defn retire-python-context-once!
  "Kill one abandoned environment's Python process at most once. Process teardown
   does not enter the interpreter, so it is safe even while the turn thread still
   owns the environment lock."
  [python-context environment reason error]
  (let [retired
        (:python-context-retired-atom environment)

        first-retirement?
        (if retired (compare-and-set! retired false true) true)]

    (when (and python-context first-retirement?)
      (let [discarded? (contains? #{:discarded-invocation :unconfirmed-unwind} reason)
            detail (if discarded?
                     "the gateway stopped its Python process to discard the changes from an unsuccessful block"
                     (str "its Python process did not stop (" reason "), so the gateway killed it"))]
        (env/log-sandbox-stop! (:session-id environment) :worker-retired detail)
        (try (case reason
               :discarded-invocation (env/retire-python-context! python-context detail false)
               :unconfirmed-unwind (env/retire-python-context! python-context "block unwind was not confirmed" true)
               (env/retire-python-context! python-context))
             (catch Throwable _ nil))
        (tel/log! {:level :warn
                   :id ::python-worker-retired
                   :error error
                   :data {:python-context python-context :reason reason}}
                  (if discarded?
                    "Retired the Python process to discard block changes"
                    "Python execution did not stop; retired its session process"))))
    (boolean first-retirement?)))

(defn- retire-python-worker!
  [python-context exec-future environment reason error]
  (retire-python-context-once! python-context environment reason error)
  (try (.cancel ^java.util.concurrent.Future exec-future true) (catch Throwable _ nil))
  false)

(defn- watch-python-unwind!
  "Reclaim a worker unless both the block and its actual guest calls unwind.
   A cancelled host future is not proof that its trusted extension left C."
  [python-context exec-future environment pending-replies await-unwind?]
  (cancellation/worker-future
    "vis-python-interrupt-unwind"
    (fn []
      (let [deadline (+ (System/nanoTime) (* (long INTERRUPT_UNWIND_MS) 1000000))]
        (try (when-not (every? (fn [completion]
                                 (try (not= ::pending
                                            (deref
                                              completion
                                              (max 0 (quot (- deadline (System/nanoTime)) 1000000))
                                              ::pending))
                                      (catch InterruptedException error (throw error))
                                      (catch Throwable _ (not await-unwind?))))
                               (cons exec-future pending-replies))
               (retire-python-worker! python-context
                                      exec-future
                                      environment
                                      :interrupt-unwind-timeout
                                      nil))
             (catch InterruptedException _ (.interrupt (Thread/currentThread))))))))

(defn- interrupt-block!
  "Interrupt the guest without ever leaving cancellation parked on its control
   plane. A normal false is the race where the block already finished. A worker
   that cannot answer, or cannot unwind an accepted interrupt, is killed and its
   environment retired so later work gets one fresh process."
  [python-context exec-future environment & {:keys [await-unwind?]}]
  (let [pending-replies
        (env/pending-guest-replies python-context (not await-unwind?))

        landed?
        (try (interrupt-guest! python-context await-unwind?)
             (catch Throwable t
               (retire-python-worker! python-context
                                      exec-future
                                      environment
                                      :interrupt-control-timeout
                                      t)))]

    ;; A false reply with no pending calls can also mean the block has not sent
    ;; its request yet. On the wall, do not cancel the caller before this wait.
    (when (or await-unwind? landed? (seq pending-replies))
      (let [unwind (watch-python-unwind! python-context exec-future environment
                                        pending-replies await-unwind?)]
        ;; A timeout must settle retirement before another block or model request.
        ;; User cancellation keeps its non-blocking control path.
        (when await-unwind? @unwind)))
    (when-not landed?
      (try (.cancel ^java.util.concurrent.Future exec-future true) (catch Throwable _ nil)))
    (boolean landed?)))

(defn- unwound-stdout
  "What an INTERRUPTED or FAILED block printed before it ended, or nil.

   A block that unwinds in Python returns its normal captured stdout. Code parked
   inside C cannot return before its worker is retired, so the runtime also mirrors
   each write to the host and this drains that fallback after the wait."
  [python-context exec-future]
  (or (try (let [result
                 (.get ^java.util.concurrent.Future exec-future
                       (long INTERRUPT_UNWIND_MS)
                       java.util.concurrent.TimeUnit/MILLISECONDS)

                 out
                 (:stdout result)]

             (when (and (string? out) (seq out)) out))
           (catch Throwable _ nil))
      (env/take-partial-block-stdout! python-context)))

(defn- timeout-error
  "The error of a block that reached its time limit. The model reads that the stop
   is the normal limit for one block, not a fault, that extension calls have no
   limit (they park the wall, see [[rt/park-blocking-wall]]), and which Python
   state the next block starts from: `:kept`, `:discarded`, `:restarted` or `:retired`."
  [timeout-ms python-state]
  (let [ms
        (long timeout-ms)

        limit
        (if (and (pos? ms) (zero? (rem ms 1000))) (str (quot ms 1000) "s") (str ms " ms"))

        no-response
        "The block was waiting in native code and did not respond to the stop, so "

        restored
        (str "Imports, functions, classes and variables saved from "
             "earlier blocks are restored; open files, connections and values the snapshot "
             "could not save are gone, and the next block starts with a notice that names "
             "them. The block was not run again: check what it already did before you "
             "continue.")]

    (cond-> {:message
             (str
               "Time limit reached: Vis stopped this block after "
               limit
               ". This is the normal time limit for one py3 block, not a fault. "
               "Extension calls have no time limit and do not count toward it. "
               (case python-state
                 :kept
                 "Python state is kept."

                 :discarded
                 (str "Vis discarded the changes of this block and restarted Python. " restored)

                 :restarted
                 (str no-response "Vis restarted Python. " restored)

                 :retired
                 (str no-response "Vis shut down its Python process.")))}
      (= :retired python-state)
      (assoc :type ::env/context-retired))))

(defn attachment-descriptor
  "One `session_attachment` row as the compact DESCRIPTOR `list_attachments()` and
   `get_attachment(id)` hand the model: identity, provenance and shape, and never
   any bytes.

   PROVENANCE STARTS AT THE TURN. Every row carries `session_turn_soul_id`, so
   every descriptor carries `:turn-id` — a user image and a tool artifact are
   placed the same way and a rail can be grouped by turn without a second
   lookup. `:iteration-id` / `:tool-call-id` are the FINER grain only a tool
   artifact has, so a user image omits both instead of carrying nils that say
   nothing.

   `:is-pending` is false here by construction: a stored row is stored. The
   sandbox reader answers the same key `true` for an artifact the RUNNING block
   just attached, which is not in the database yet."
  [a]
  (cond-> {:id (:id a)
           :source (:source a)
           :filename (:filename a)
           ;; VERSION: same filename in this session = one artifact
           ;; iterated. The rail is a set of version CHAINS, not loose files.
           :version (:version a)
           :media-type (:media-type a)
           :kind (:kind a)
           :size (:size a)
           :position (:position a)
           :turn-id (:turn-soul-id a)
           :is-pending false
           :audience (attachments/attachment-audience a)}
    (= :tool (:source a))
    (assoc :iteration-id
      (:iteration-id a) :tool-call-id
      (:tool-call-id a))

    (:view-id a)
    (assoc :view-id (:view-id a))

    ;; A file larger than the attachment limit stays on disk: the model reads its
    ;; path here and opens the file itself (#450).
    (attachment-storage/reference-path (:storage-uri a))
    (assoc :storage
      "reference" :path
      (attachment-storage/reference-path (:storage-uri a)))))

(defn- envelope-with-settled-views
  "Fold the semantic live views a Python block ABANDONED onto its envelope.

   These are user-authored `vis.views.open` views, whose close verdict is a documented
   model result. Their records ride as `:attachments`, while the picture they ended
   on is appended to stdout because the interrupted block never returned that result
   itself."
  [envelope swept]
  (if-not swept
    envelope
    (let [document (str/join "\n\n"
                             (mapv (fn [verdict]
                                     (live/->markdown (:view verdict) {:result verdict}))
                                   (:verdicts swept)))]
      (cond-> envelope
        (seq (:attachments swept))
        (update :attachments (fnil into []) (:attachments swept))

        (not (str/blank? document))
        (update :stdout
                (fn [printed]
                  (if (str/blank? (str printed)) document (str printed "\n\n" document))))))))

(defn- envelope-with-task-notices
  [envelope]
  (let [ended (for [{:keys [id name]} (:task-ended-notices envelope)]
                (str "[Vis] " name " ended. If the result is unread, find Task " id " in asyncio.all_tasks()."))
        detached (for [{:keys [task reason]} (:task-detach-notices envelope)
                       :let [{:keys [id name]} task
                             child (or (:id reason) (:title reason) (:session-id reason))]]
                   (str "[Vis] " name " runs in the background. " child " asks: "
                        (pr-str (util/redact-secret-text (:question reason)))
                        ". Reply, then await the same Task (" id ")."))]
    (cond-> (dissoc envelope :task-ended-notices :task-detach-notices)
      (or (seq ended) (seq detached))
      (update :stdout #(str/join "\n" (concat ended (when-not (str/blank? %) [%]) detached))))))

(defn- envelope-with-human-stops
  "Append one host line to stdout for each live view that a person stopped in this block.
   The stop and its note go to the extension that drove the view, and the block's own
   prints can drop them. This line makes sure that the model reads them."
  [envelope stops]
  (if-not (seq stops)
    envelope
    (let [notice (str/join "\n" (mapv #(str "[Vis] " (view/human-stop-text %)) stops))]
      (update envelope
              :stdout
              (fn [printed]
                (if (str/blank? (str printed)) notice (str printed "\n\n" notice)))))))

(defn- activity-store
  "Durable Activity history for a block that belongs to a saved conversation."
  [env]
  (let [db
        (:db-info env)

        sid
        (:session-id env)]

    (when (and db sid)
      (let [history-id (str (random-uuid))
            owner (@history-owner-fn)]
        {:history-id history-id
         :apply! #(persistance/db-activity-apply! db sid history-id (assoc % :history-owner owner))
         :settle! #(persistance/db-activity-settle! db history-id %1 %2 %3)
         :page #(persistance/db-activity-page db sid history-id {})}))))

(def ^:private BUSY_NOTICE_MS
  "Time that a block computes with its wall running before channels show it. A
   tool call parks the wall, and this time starts again when the call returns."
  30000)

(def ^:private BUSY_POLL_MS
  "Interval of the busy monitor. While a block is busy, each poll sends a new
   notice with a new CPU sample. The event is not stored, so a channel that
   connects late gets the next notice."
  5000)

(defn- ps-cpu-ms
  "Total CPU time of process `pid` from `ps -o time=`, in milliseconds, or nil.
   The output is `[[dd-]hh:]mm:ss[.cc]`."
  [pid]
  (try (let [^java.util.List command
             ["ps" "-o" "time=" "-p" (str pid)]

             ^Process p
             (.start (ProcessBuilder. command))

             out
             (str/trim (slurp (.getInputStream p)))]

         (when-not (.waitFor p 2 java.util.concurrent.TimeUnit/SECONDS) (.destroyForcibly p))
         (when (re-matches #"(?:\d+-)?(?:\d+:)*\d+(?:\.\d+)?" out)
           (let [[days clock]
                 (if (str/includes? out "-") (str/split out #"-" 2) ["0" out])

                 parts
                 (str/split clock #":")

                 secs
                 (reduce (fn [acc part]
                           (+ (* 60.0 acc) (Double/parseDouble part)))
                         0.0
                         parts)]

             (Math/round (* 1000.0 (+ secs (* 86400.0 (Double/parseDouble days))))))))
       (catch Throwable t
         (tel/log! {:level :warn :id ::ps-cpu-sample-failed :data {:pid pid} :error t}
                   "Could not read process CPU time with ps.")
         nil)))

(defn- handle-cpu-ms
  [^java.lang.ProcessHandle handle]
  (let [^java.util.Optional cpu (.totalCpuDuration (.info handle))]
    (when (.isPresent cpu) (.toMillis ^java.time.Duration (.get cpu)))))

(defn- process-cpu-ms
  "Total CPU time of a process and its descendants, in milliseconds.
   For this process, count only its own CPU time.
   If Java cannot measure a process, read that process with `ps`.
   Return nil when any process has no measurement."
  [pid]
  (when pid
    (try (when-let [^java.lang.ProcessHandle handle (.orElse (java.lang.ProcessHandle/of (long pid))
                                                             nil)]
           (let [tree (if (= (long pid) (.pid (java.lang.ProcessHandle/current)))
                        [handle]
                        (with-open [children (.descendants handle)]
                          (into [handle] (.toList children))))
                 cpus (mapv (fn [^java.lang.ProcessHandle process]
                              (or (handle-cpu-ms process) (ps-cpu-ms (.pid process))))
                            tree)]

             (when (every? some? cpus) (reduce + cpus))))
         (catch Throwable t
           (tel/log! {:level :warn :id ::cpu-sample-failed :data {:pid pid} :error t}
                     "Could not read CPU time for the Python process tree.")
           nil))))

(defn- busy-notice
  "Busy notice for one block, or nil while the block is not busy.

   `deadline` is the epoch-ms deadline of the block wall, nil while a call parks
   it. The wall restarts its full `timeout-ms` after each park, so the busy time
   is the used part of that budget. The block is busy when its wall has run for
   [[BUSY_NOTICE_MS]]. `cpu-percent` is the CPU use of the worker since the last
   poll, or nil."
  [timeout-ms deadline now cpu-percent]
  (when deadline
    (let [left
          (max 0 (- (long deadline) (long now)))

          busy
          (- (long timeout-ms) left)]

      (when (>= busy (long BUSY_NOTICE_MS))
        (cond-> {:busy-ms busy :deadline-in-ms left}
          cpu-percent
          (assoc :cpu-percent cpu-percent))))))

(defn- cpu-percent
  "CPU use of the worker between two `[epoch-ms cpu-ms]` samples, in whole
   percent, or nil."
  [before after]
  (when (and before after)
    (let [[at used]
          before

          [now spent]
          after

          span
          (- (long now) (long at))]

      ;; A child can exit between samples and reduce the total. This is not idle CPU.
      (when (and (pos? span) (>= (long spent) (long used)))
        (Math/round (/ (* 100.0 (- (long spent) (long used))) (double span)))))))

(defn- start-busy-monitor!
  "Watch one running block and send each busy notice to `on-busy`. Answer a
   function that stops the watch.

   After a busy notice, the stop sends an empty notice, so channels drop the busy
   line. The stop waits for that notice, so it never arrives after the block
   result. A park sends nothing: the tool call that parks the wall shows its own
   line."
  [on-busy python-context deadline timeout-ms]
  (when (fn? on-busy)
    (let [stopped
          (promise)

          send!
          (fn [notice]
            (try (on-busy notice)
                 (catch Throwable t (tel/log! {:level :debug :id ::busy-notice-failed :error t}))))

          thread
          (Thread. ^Runnable
                   (fn []
                     (loop [shown?
                            false

                            sample
                            nil]

                       (if (deref stopped BUSY_POLL_MS false)
                         (when shown? (send! {}))
                         (let [now
                               (util/now-ms)

                               at
                               @deadline

                               ;; Sample only near the notice, so a short block starts no `ps`.
                               sampling?
                               (and at
                                    (<= (- (long BUSY_NOTICE_MS) (long BUSY_POLL_MS))
                                        (- (long timeout-ms) (- (long at) now))))

                               sample'
                               (when sampling?
                                 (some->> (process-cpu-ms (env/python-context-pid python-context))
                                          (vector now)))

                               notice
                               (busy-notice timeout-ms at now (cpu-percent sample sample'))]

                           (when notice (send! notice))
                           (recur (boolean (or notice shown?)) sample')))))
                   "vis-python-busy-monitor")]

      (.setDaemon thread true)
      (.start thread)
      (fn []
        (deliver stopped true)
        (.join thread 1000)))))

(defn- run-python-code
  "Run an agent code block through the embedded Python sandbox. Wraps the
   worker-future + cancellation + tool-event/render sinks + `*1`/`*e` recovery
   stack around `env/run-python-block` (whole-block; tools fire in order through
   their ProxyExecutable wrappers, which read the SAME dynamic sinks)."
  [python-context code & {:keys [tool-event-fn env]}]
  (let [thrown
        (atom nil)

        activity-block
        (activity-block/start! {:store (activity-store env)
                                :on-snapshot (:activity/on-snapshot env)
                                :on-late-snapshot (:activity/on-late-snapshot env)
                                :on-event tool-event-fn})

        cancel-token
        (:cancel-token env)

        attachment-reader
        (let [d
              (:db-info env)

              sid
              (:session-id env)

              model-attachments
              (fn []
                (persistance/db-list-session-attachments-meta d sid))]

          (when (and d sid)
            {:list (fn []
                     (try (mapv attachment-descriptor (model-attachments)) (catch Throwable _ [])))
             :read (fn [id]
                     ;; Never turn a UUID into cross-session read authority: prove it
                     ;; belongs to this active session and is not presentation-only
                     ;; before the indexed row lookup.
                     (when (some #(= (str id) (str (:id %))) (model-attachments))
                       (attachment-storage/hydrate (persistance/db-read-attachment d id))))
             :reinspect (fn [id]
                          (when-let [a (when (some #(= (str id) (str (:id %))) (model-attachments))
                                         (attachment-storage/hydrate
                                           (persistance/db-read-attachment d id)))]
                            (when (and (str/starts-with? (str (:media-type a)) "image/")
                                       ;; An externally stored image whose backend is unavailable
                                       ;; has metadata but no bytes. Do not acknowledge it then emit
                                       ;; an invalid `data:image/...;base64,` block next request.
                                       (not (str/blank? (str (:base64 a)))))
                              (mpl-capture/queue-reinspection! a)
                              a)))}))

        reinspection-sink
        (atom [])

        timeout-ms
        (long (rt/eval-timeout-ms-for-code rt/*eval-timeout-ms* code))

        ;; MOVABLE wall: an input View pause inside the block parks this clock
        ;; instead of dying at it, and a live view LIFTS it entirely for as long
        ;; as the human is watching (see rt/parkable-wall).
        {eval-deadline :deadline eval-park :park eval-hold :hold}
        (rt/parkable-wall (util/now-ms) timeout-ms)

        ;; Host callbacks inherit this token. Only this block can abandon its views.
        block-owner
        (atom false)

        ;; A view the block opened and never closed. Sweeping it is the run's last
        ;; act, so a wall or a cancel cannot leave a pane painting a picture that
        ;; will never move again. Never at the cost of the block's own answer.
        ;; The close lands HERE, on the loop thread, because the guest is unwinding and
        ;; can no longer reach the host — so the record a settled view files would go
        ;; to the collector this block has already drained: a row listed nowhere, and
        ;; the picture the human watched lost at the moment they stopped watching. The
        ;; sweep carries a collector of its own and hands back both halves — the rows
        ;; to store, and the verdict every view it closed ended on.
        sweep-abandoned!
        (fn [ending]
          (let [sink (atom [])]
            (try (when-let [verdicts (seq (binding [mpl-capture/*attachment-sink* sink]
                                            (view/close-abandoned! block-owner ending)))]
                   {:verdicts (vec verdicts) :attachments (mpl-capture/drain sink)})
                 (catch Throwable t
                   (tel/log! {:level :warn
                              :id ::abandoned-live-sweep-failed
                              :error t
                              :msg "Could not close the live views this block abandoned"})
                   nil))))

        exec-future
        (cancellation/worker-future
          "vis-python-eval"
          (fn []
            (try
              ;; THE session context, installed on the thread the guest actually runs
              ;; on. A sandbox SHIM bridge (`ls`, `attach`, …) reads the AMBIENT
              ;; context — only an extension SYMBOL installs its own around every
              ;; call — and this worker future starts bare, so without this the
              ;; block's shims ran session-less: `workspace/*filesystem-roots*` empty
              ;; (`ls` refusing a bound extra filesystem root that `cat`/`grep` on the
              ;; same path accept) and a nil environment reaching the `:fs/access`
              ;; gate that is supposed to hide a tree from the listing too.
              ;; #507: the provider of this tool call is bound for this block only. A
              ;; callback that keeps the environment map runs later and must not see it.
              (extension/with-context
                {:env (dissoc env :tool-call/provider)}
                (binding [extension/*tool-call-provider*
                          (:tool-call/provider env)

                          rt/*blocking-wall-park*
                          eval-park

                          rt/*blocking-wall-hold*
                          eval-hold

                          python-host/*hold-task-activity*
                          (partial activity-block/hold! activity-block)

                          extension/*tool-event-sink*
                          (fn [event] (activity-block/record! activity-block task/*task* event))

                          extension/*tool-event-context*
                          (:context activity-block)

                          extension/*activity-history-id*
                          (:history-id activity-block)

                          mpl-capture/*attachment-reader*
                          attachment-reader

                          mpl-capture/*attachment-reinspection-sink*
                          reinspection-sink

                          view/*block-owner*
                          block-owner

                          view/*task-view-home*
                          (:task-view-home env)]

                  ;; One persistent interpreter per session: globals (defs,
                  ;; imports, vars) carry across calls/turns NATURALLY.
                  (let [result
                        (extension/invoke-operation
                          :py3
                          (dissoc env :tool-call/provider)
                          (fn [{:keys [code]}]
                            (let [out (env/run-python-block python-context
                                                            code
                                                            {:form-cap (:form-cap env)
                                                              :origin (select-keys extension/*op-hook-context*
                                                                                   [:turn :iteration])})]
                              (if (:error out)
                                (extension/failure {:result out :error (:error out)})
                                (extension/success {:result out}))))
                          [{:code code}]
                          :run-after? #(not (or (cancellation/cancelled? cancel-token)
                                                (env/retired-context-error env))))

                        out
                        (or (:result result) {:forms [] :error (:error result)})]

                    (assoc (envelope-with-task-notices out)
                      :lru {}
                      :reinspect-attachments (mpl-capture/drain-reinspections reinspection-sink)))))
              (catch Throwable e
                (reset! thrown e)
                {:lru {} :forms [] :error (python-op-error python-context e code cancel-token)}))))

        dispose-cancel-hook
        (when cancel-token
          (cancellation/on-cancel! cancel-token
                                   (fn []
                                     ;; The documented cancel first: it unwinds guest
                                     ;; frames and every host wait that polls
                                     ;; `rt/guest-safepoint!`. A context that refuses
                                     ;; that interrupt is retired before the Java
                                     ;; interrupt can strand its GIL.
                                     (interrupt-block! python-context exec-future env))))

        ;; A block that computes for a long time without a tool call shows how long,
        ;; how hard and when its wall stops it (`python` turn progress).
        stop-busy-monitor!
        (start-busy-monitor! (:python/on-busy env) python-context eval-deadline timeout-ms)

        timeout-sentinel
        (Object.)

        raw-execution-result
        (try (rt/await-wall exec-future eval-deadline timeout-sentinel)
             (catch Throwable e
               (reset! thrown e)
               (interrupt-block! python-context exec-future env)
               {:lru {}
                ::unconfirmed-unwind? true
                :error (python-op-error python-context e code cancel-token)})
             (finally (when stop-busy-monitor! (stop-busy-monitor!))
                      (when dispose-cancel-hook
                        (try (dispose-cancel-hook) (catch Throwable _ nil)))))

        execution-result
        (if (and (cancellation/cancelled? cancel-token) (:error raw-execution-result))
          (assoc raw-execution-result
            :error {:message "Python execution was interrupted" :type :vis/interrupted})
          raw-execution-result)]

    (try
      (if (identical? timeout-sentinel execution-result)
        ;; Eval timeout: interrupt the guest at a bytecode boundary. A guest the
        ;; exception cannot reach retires its environment before the Java interrupt.
        (let [retired-before?
              (some? (env/retired-context-error env))

              _
              (interrupt-block! python-context exec-future env :await-unwind? true)

              retired?
              (some? (env/retired-context-error env))

              ;; The unwinding guest cannot reach the host any more, so its `with` never
              ;; closes: the wall that killed the block ends its views too, and the model
              ;; still reads the picture they held.
              ;;
              ;; What the block PRINTED before the wall is real work — progress lines of
              ;; a fetch loop, results already computed. An interrupted block unwinds
              ;; through its own outcome and hands that capture buffer back, so the
              ;; envelope is never a bare `Timeout` and nothing else: that is
              ;; unactionable, and the model re-runs the whole block blind.
              ;; A stop that lost the race to a block that just finished still finds
              ;; that block's outcome in the future.
              out
              (unwound-stdout python-context exec-future)

              ;; A block parked in native code did not respond to the stop, so its
              ;; worker was killed. The turn goes on in a fresh interpreter that the
              ;; next block builds. Only this block's own retirement renews, never a
              ;; cancelled turn's, and only after the old worker's stdout was drained
              ;; above, because renewal disposes it.
              restarted?
              (and retired?
                   (not retired-before?)
                   (not (cancellation/cancelled? cancel-token))
                   (env/renew-python-sandbox! env (partial cancellation/when-live! cancel-token)))

              envelope
              (cond-> {:lru {}
                       :error (timeout-error timeout-ms
                                             (cond restarted? :restarted
                                                   retired? :retired
                                                   ;; [[execute-code]] renews this context.
                                                   (:python-sandbox-factory env) :discarded
                                                   :else :kept))
                       :timeout? true}
                out
                (assoc :stdout out))

              activity-envelope
              (activity-block/settle! activity-block envelope)

              swept
              (sweep-abandoned! {:reason :timeout
                                 :error (str "the run watching this view was stopped at its "
                                             (/ timeout-ms 1000)
                                             "s wall")})]

          (-> (envelope-with-settled-views activity-envelope swept)
              (envelope-with-human-stops (view/take-human-stops! block-owner))))
        (let [;; A cancel unwinds the same way a wall does. An ordinary Python
              ;; exception does NOT — `with vis.views.open` closes on its way out — so this
              ;; finds nothing to sweep and says nothing.
              ;;
              ;; Cancellation may interrupt the host wait before the guest has returned
              ;; its outcome, and a host failure (a lost worker, an unreadable outcome)
              ;; never reads it. Recover the output exactly as the timeout path does, or
              ;; what the block printed before the failure disappears from the transcript.
              out
              (when (and (:error execution-result) (str/blank? (str (:stdout execution-result))))
                (unwound-stdout python-context exec-future))

              recovered-result
              (cond-> execution-result
                out
                (assoc :stdout out))

              activity-envelope
              (activity-block/settle! activity-block recovered-result)

              swept
              (when (:error recovered-result)
                (sweep-abandoned! {:reason :failed
                                   :error (or (:message (:error recovered-result))
                                              "the run that opened this view ended")}))]

          (-> (envelope-with-settled-views activity-envelope swept)
              (envelope-with-human-stops (view/take-human-stops! block-owner)))))
      ;; Stops that land after the block took them are not for a later block.
      (finally (reset! block-owner true) (view/take-human-stops! block-owner)))))

(defn- run-with-timing
  [python-context code _sandbox-ns timeout-ms start-time tool-event-fn env]
  (let [run!
        (fn []
          (run-python-code python-context code :tool-event-fn tool-event-fn :env env))

        execution-result
        (if timeout-ms
          (binding [rt/*eval-timeout-ms* (rt/clamp-eval-timeout-ms timeout-ms)]
            (run!))
          (run!))

        finished-time
        (util/now-ms)

        execution-time
        (- (long finished-time) (long start-time))]

    (cond-> execution-result
      true
      (assoc :execution-started-at-ms
        start-time :execution-finished-at-ms
        finished-time :duration-ms
        execution-time)

      (:timeout? execution-result)
      (assoc :timeout? true)

      (not (:timeout? execution-result))
      (assoc :timeout? false))))

(defonce
  ^{:doc
    "Monotonic `/reload` epoch. Every `/reload` bumps it (via a reload hook).
   The hook reads the policy of each live env again. An env with the same policy
   takes the new epoch and keeps its sandbox (#408). For the other envs, stale idle
   sandboxes close immediately and busy ones close after their turn. The next turn
   rebuilds the immutable security-policy snapshot from the freshly-reloaded vis.yml.
   The snapshot drives the Python session, egress proxy, and process jail at
   env-creation time, so it can only change by rebuilding the env, never by an
   in-place reseat."}
  policy-reload-epoch
  (atom 0))

(defonce ^:private snapshot-turn-runs (java.util.WeakHashMap.))

(defn- snapshot-turn-run [token]
  (if-let [flag (cancellation/cancellation-atom token)]
    (locking snapshot-turn-runs
      (or (.get ^java.util.WeakHashMap snapshot-turn-runs flag)
          (let [run (str (random-uuid))]
            (.put ^java.util.WeakHashMap snapshot-turn-runs flag run)
            run)))
    (str (random-uuid))))

(defn- admit-python-block!
  "Prepare one context under the turn lock. Admit it at the final grant read.
   A later publication applies to the next block and cannot replace this context."
  [{:keys [session-id grant-owner] :as environment}]
  (loop []

    (env/refresh-worker-grant! environment)
    (let [grant
          (when grant-owner (process-jail/worker-grant session-id grant-owner))

          python-context
          (env/python-context environment)

          sandbox-ns
          (env/sandbox-ns environment)

          opts
          (get-in environment [:sandbox-caps :network])

          granted
          (process-jail/live-jail session-id nil)]

      (when-let [policy-fn (:filesystem-policy-fn opts)]
        (env/refresh-confinement!
          python-context
          #(get (policy-fn) :read-write)
          (cond-> (select-keys opts [:jail-enabled? :write-limited? :write-rules])
            granted
            (merge {:write-limited? (boolean (:write-limited? granted))
                    :write-rules (:write-rules granted)}))
          policy-fn))
      ;; Replace any shadow binding with the current read-only context snapshot.
      (perf/timed :exec/bind-ctx
                  (when-let [snap (ctx-loop/session-snapshot environment)]
                    (env/bind-ctx! python-context (ctx-renderer/project-ctx snap))))
      ;; Publication and admission use the same atomic grant record. If it
      ;; changed during worker or audit setup, neither is used to dispatch.
      (if (or (not grant-owner)
              (and grant
                   (not (:stale? grant))
                   (identical? grant (process-jail/worker-grant session-id grant-owner))))
        [python-context sandbox-ns]
        (recur)))))

(defn execute-code
  "Run a single :code block through the Python sandbox.

   Optional kwargs:
     :timeout-ms - hard-cap eval time, clamped at the
                   rt/*eval-timeout-ms* bounds.

   Every call performs a real Python eval. There is no result cache:
   forms with side effects MUST run their bodies on every
   invocation, and forms without side effects re-run cheaply enough
   that caching them is not worth the correctness footgun."
  [environment code & {:keys [timeout-ms tool-event-fn]}]
  (binding [rt/*rlm-context* (merge rt/*rlm-context* {:rlm-phase :execute-code})]
    (let [[python-context sandbox-ns] (admit-python-block! environment)
          sid (:session-id environment)
          token (:cancel-token environment)
          turn-id (:session-turn-id (ctx-loop/read-turn-state environment))
          owner (when-not (cancellation/cancelled? token)
                  (env/begin-snapshot! python-context sid (snapshot-turn-run token)))
          start-time (util/now-ms)
          folds-before (long (or (get (some-> (:ctx-atom environment)
                                              deref)
                                      "engine_fold_count")
                                 0))
          exec (try
                 ;; The Python sandbox surfaces its own syntax/empty-block
                 ;; errors via env/run-python-block.
                 (run-with-timing python-context
                                  code
                                  sandbox-ns
                                  timeout-ms
                                  start-time
                                  tool-event-fn
                                  environment)
                 (catch Throwable e
                   {:lru {}
                    :error (try (extension/ex->op-error e {:form-source code})
                                (catch Throwable _
                                  {:message (or (ex-message e) (.getName (class e)))
                                   :type (-> e
                                             ex-data
                                             :type)}))
                    :execution-started-at-ms start-time
                    :execution-finished-at-ms (util/now-ms)
                    :duration-ms (- (util/now-ms) start-time)
                    :timeout? false}))
          timed-out? (:timeout? exec)
          cancelled? (cancellation/cancelled? token)
          failed? (some? (:error exec))
          discard? (or timed-out? cancelled? failed?)
          save (perf/timed :exec/persist-defs
                           (env/checkpoint-session-turn! python-context
                                                         sid
                                                         turn-id
                                                         owner
                                                         (partial cancellation/when-live! token)
                                                         (not discard?)))
          folds (- (long (or (get (some-> (:ctx-atom environment)
                                          deref)
                                  "engine_fold_count")
                             0))
                   folds-before)]

      (let [cancelled? (cancellation/cancelled? token)]
        (when (and (or discard? cancelled?)
                   (:python-sandbox-factory environment)
                   (= python-context (env/python-context-if-built environment)))
          ;; A cancelled wait can finish before the guest or its unwind watcher.
          (let [reason (if (or cancelled? (::unconfirmed-unwind? exec))
                         :unconfirmed-unwind
                         :discarded-invocation)]
            (retire-python-context-once! python-context environment reason nil))
          (env/renew-python-sandbox! environment (partial cancellation/when-live! token))))
      (when (:first-turn? save)
        (env/prune-turn-states!
          sid
          (fn []
            (let [ids (mapv (comp str :id)
                            (persistance/db-list-session-turns-meta (:db-info environment) sid))]
              (cond-> ids
                (not (some #{(str turn-id)} ids))
                (conj (str turn-id)))))
          env/turn-states-kept))
      (cond-> (assoc (dissoc exec ::unconfirmed-unwind?) :snapshot save)
        (and sid (contains? #{:refused :failed :unavailable} (:status save)))
        (update :stdout
                #(str %
                      (when (seq %) "\n")
                      "Python snapshot "
                      (name (:status save))
                      "; revision "
                      (or (:revision save) "none")
                      ".\n"))

        (pos? folds)
        (assoc :vis/fold-count folds)))))

;; get-locals (read sandbox vars)

(defn get-locals
  "User-defined sandbox vars surface. Live-vars introspection is cosmetic-off
   for the Python engine (the agent uses its own Python scope + stdlib), so this
   returns an empty map. Kept as a stable seam for the trailer/renderer callers."
  [_environment]
  {})
