(ns com.blockether.vis.internal.python.host
  "THE door from the sandbox back into Vis, and the only one.

   The embedded interpreter calls out through ONE function it was handed, so
   everything a block can ask the host for arrives here as two strings: the name
   of a tool and a JSON envelope of its arguments. What crosses is DATA - a tool
   takes plain values and answers plain values, because the boundary carries
   text and nothing else. A live object (an interpreter handle, a stream, a file)
   crossed it and never will; a handle the model holds is a PYTHON object built
   over calls that come back through here.

   One interpreter serves every session in this process, so the envelope names
   the session that called (`vis-python-runtime`'s `install`) and this registry
   answers per session: `bash` bound for two workspaces is two different
   functions under one name, and a session that never bound a name gets a
   refusal that says so instead of a neighbour's tool.

   The host is bound ONCE per process. Binding is idempotent because the
   interpreter is: a second `bind!` would replace a live upcall stub while a
   block sits inside it."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.runtime-settings :as rt]
            [com.blockether.vis.internal.runtime.guest-display :as display]
            [com.blockether.vis.internal.runtime.guest-pages :as pages]
            [com.blockether.vis-python-runtime :as runtime]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [taoensso.telemere :as tel]))

(def ^:dynamic *guest-thread?*
  "True while the host serves a call from a thread that the guest created.
   Such a call has no active extension call, so its doors can limit what it does."
  false)

(defonce
  ^:private
  ^{:doc
    "session id -> `{python-name fn}`: what THAT session may call back into.

   A process-wide table because the interpreter is process-wide; the session
   key is what keeps two sandboxes from reaching each other's bindings."}
  registry
  (atom {}))

(def ^:private door-session
  "The registry key every session shares, for the SHIM DOORS.

   No session is named this, so nothing but [[install-doors!]] writes it and
   `forget-session!` never takes it away."
  "__vis_doors__")

(defn- host-null-fault
  "The error text for a host tool that hit a Java `NullPointerException`.

   Left raw it reads like the model's OWN Python - a bare `Cannot invoke ...
   because ... is null` naming some private local - and the model retries the
   identical call forever. Say whose bug it is at the boundary, where the two
   sides are still distinguishable."
  [tool ^NullPointerException e]
  (str "internal tool fault: the vis tool `"
       tool
       "` hit a Java "
       "NullPointerException ("
       (.getMessage e)
       ") - a vis engine/tool bug, NOT "
       "your Python. Retrying the same call fails identically; take a different "
       "approach or report it to the user."))

(defonce ^:private page-stores (atom {}))

(defn session-pages
  "The page store of a Python interpreter context. Drop it with that context."
  [context]
  (or (get @page-stores context)
      (get (swap! page-stores #(if (contains? % context) % (assoc % context (pages/new-store)))) context)))

(defn seal-pages
  "Replace internal replay data with a token for the current host owner."
  [store owner value]
  (pages/seal store owner value))

(defn- shell-display
  [value]
  (if-let [text (display/shell-text (wire/->wire value))]
    {"__vis_display__" text "value" value}
    value))

(defn guest-display
  "Add display text without changing the tool's structured result."
  [value]
  (cond
    (get value "__vis_shell_task__")
    (if-let [text (display/shell-text (wire/->wire (get-in value ["__vis_shell_task__" "snapshot"])))]
      (assoc-in value ["__vis_shell_task__" "display"] text)
      value)

    (= "_bash_logs" (get-in value ["__vis_page__" "data" "op"]))
    (if-let [text (display/shell-text (wire/->wire (get-in value ["__vis_page__" "data"])))]
      (assoc-in value ["__vis_page__" "display"] text)
      value)

    :else (display/reply value)))

(defn- python-display
  [tool reply]
  (cond
    (= "_task_start" tool) (cond-> reply
                             (= :bash (get reply "kind")) (update "snapshot" shell-display))
    (contains? #{"_task_await" "_task_invoke"} tool) (cond-> reply
                             (get reply "snapshot") (update "snapshot" shell-display)
                             (get reply "value") (update "value" guest-display))
    (contains? #{"__vis_bash_snapshot__" "_bash_poll" "_bash_wait" "_bash_cancel" "_bash_type"} tool)
    (shell-display reply)
    :else (guest-display reply)))

(defn- envelope
  "JSON text of one reply: `{\"value\" ...}` or `{\"error\" ...}`.

   A value the encoder refuses is a FAILURE of that call and nothing else - the
   guest gets a catchable exception naming the tool, while a throw left to
   escape would take the block, the turn and the interpreter's opinion of this
   session with it."
  [tool reply]
  (try (wire/json-str (wire/->wire reply))
       (catch Throwable _
         (json/write-json-str {"error" (str "the vis tool `" tool
                                            "` answered a value this boundary "
                                            "cannot carry: only JSON data crosses it")}))))

(defn- failure-data
  "The JSON scalar fields of a host error. Do not send live objects or nested data."
  [t]
  (not-empty
    (into {}
          (keep (fn [[k v]]
                  (when (and (keyword? k)
                             (or (string? v) (boolean? v) (number? v) (keyword? v) (symbol? v)))
                    (when-some [value (wire/->wire v)]
                      [(wire/wire-key k) value]))))
          (ex-data t))))

(def ^:dynamic ^:private *interruptible-task?* false)

(defn failure-reply
  "Return the JSON tool error reply for a host exception."
  [t]
  (let [data (failure-data t)]
    (cond-> {"error" (or (ex-message t) (str t))}
      (or (:vis/task-cancelled (ex-data t))
          (and *interruptible-task?* (cancellation/preserve-interrupt! t)))
      (assoc "cancelled" true)

      data
      (assoc "error_data" data))))

(defn- answer
  "Run `f` on `args` and answer the reply map the guest reads."
  [tool f args]
  (try {"value" (apply f args)}
       (catch NullPointerException e {"error" (host-null-fault tool e)})
       (catch Throwable t (failure-reply t))))

(defonce ^:private frames (atom {}))

(def ^:dynamic *driver-call* nil)
(def ^:dynamic *caller* nil)
(def ^:dynamic *callback-call* nil)
(def ^:dynamic *task-origin* nil)
(def ^:dynamic *hold-task-activity* nil)

(defn conveying*
  "Publish this invocation's bindings for callbacks on another thread."
  [session call f]
  (let [key [session call]]
    (binding [*driver-call* key]
      (swap! frames assoc key (clojure.lang.Var/getThreadBindingFrame))
      (try (f) (finally (swap! frames dissoc key))))))

(defn active-call? [session call] (contains? @frames [session call]))

(defmacro conveying
  [session & body]
  `(conveying* ~session (task/call-id) (fn [] ~@body)))

(def ^:dynamic *door*
  "`[session thread]` while `thread` serves a host call that the driver of `session`
   waits for, else nil. The thread is part of the value because a `future` copies the
   bindings, and its later work is not that host call."
  nil)

(defn serving?
  "True when this thread serves a host call that the driver of `session` waits for.
   A driver call into `session` from here would wait for itself."
  [session]
  (let [[served thread] *door*]
    (and (some? served) (= served session) (identical? thread (Thread/currentThread)))))

(defn- answer-in-frame
  "[[answer]], under the binding frame the driver of `session` published.
   [[*guest-thread?*]] stays from the serving thread, because the driver's frame
   belongs to another call."
  [session call tool f args]
  (if-let [frame (get @frames [session call])]
    (let [held (clojure.lang.Var/getThreadBindingFrame)
          guest-thread? *guest-thread?*]

      (clojure.lang.Var/resetThreadBindingFrame frame)
      (try (binding [*guest-thread?* guest-thread?
                     ;; A thread that the guest created is not the call that the driver waits for.
                     *door* (when-not guest-thread? [session (Thread/currentThread)])
                     *caller* [session call]]

             (answer tool f args))
           (finally (clojure.lang.Var/resetThreadBindingFrame held))))
    (binding [*caller* [session call]] (answer tool f args))))

(defn- guest-records
  "`x` with each record that the guest sent read as a plain map of its fields.

   The guest sends a record as `{\"__vis_object__\" name \"__vis_attrs__\" fields}`.
   A Clojure tool reads only the fields, as before. The class name stays as
   `::record` metadata, so an extension worker gets it back (#427)."
  [x]
  (cond (map? x) (let [record-name
                       (get x "__vis_object__")

                       fields
                       (get x "__vis_attrs__")]

                   (if (and (= 2 (count x)) (string? record-name) (map? fields))
                     (with-meta (update-vals fields guest-records) {::record record-name})
                     (update-vals x guest-records)))
        (sequential? x) (mapv guest-records x)
        :else x))

(defn call-args
  "The argument vector a tool fn takes for Python `args` and `kwargs`.

   Clojure tools consume options maps; Python callables recover the marked
   kwargs before invocation. User positional maps never carry this metadata."
  [args kwargs]
  (cond-> (vec args)
    (seq kwargs)
    (conj (with-meta kwargs {::keyword-arguments true}))))

(defonce ^:private task-owners (atom {}))

(defn own-tasks! [context session]
  (swap! task-owners assoc context {:session (str (or session context)) :admission (atom true)
                                    :prior-shells (atom nil)})
  nil)

(defn task-session [context] (get-in @task-owners [context :session] context))

(defn task-admission [context] (get-in @task-owners [context :admission]))

(defn prior-shells [context] (some-> (get-in @task-owners [context :prior-shells]) deref))

(defn note-prior-shells!
  "Record the shell Tasks that a failed block must not stop."
  [context]
  (when-let [slot (get-in @task-owners [context :prior-shells])]
    (reset! slot (task/running-shell-ids (task-session context)))))

(defn council-arguments
  "Resolve Council task references against the calling session before a tool sees them."
  [session args]
  (letfn [(child [ref]
            (if-let [{:strs [kind id]} (and (map? ref) (get ref "__vis_handle__"))]
              (let [row (when (and (= "task" kind) (string? id)) (task/guest-task session id))]
                (when-not (and (= :subagent (:kind row)) (:child-session-id row))
                  (throw (ex-info "The subagent task does not belong to this session." {})))
                (str (:child-session-id row)))
              ref))]
    (if (vector? (first args))
      (update (vec args) 0 (fn [specs]
                             (mapv (fn [spec]
                                     (cond-> spec
                                       (and (map? spec) (contains? spec "child")) (update "child" child)
                                       (and (map? spec) (vector? (get spec "after"))) (update "after" #(mapv child %))))
                                   specs)))
      args)))

(defonce ^:private task-tools (atom {}))

(defn task-tool-spec
  "Return the Task options declared for a sandbox tool, or nil for a direct call."
  [{:keys [task? task-kind detachable?]}]
  (when (or task? task-kind)
    {:kind (or task-kind :tool) :detachable? (not= false detachable?)}))

(defn mark-task-tools!
  "Mark the sandbox bindings owned by a Python extension."
  [session entries]
  (swap! task-tools update session
         (fn [held]
           (reduce (fn [m {:keys [name] :as entry}]
                     (if-let [spec (task-tool-spec entry)]
                       (assoc m name spec)
                       (dissoc m name)))
                   held entries))))

(defn- task-name [kind binding-name args display]
  (if (= :mcp kind)
    (let [[server tool] args
          part #(str/replace (subs % 0 (min 80 (count %))) #"[^\p{L}\p{N}_]" "_")]
      (if (string? server)
        (cond-> (part server)
          (and (string? tool) (not (str/blank? tool))) (str "." (part tool)))
        "MCP call"))
    (str binding-name (or display "(...)"))))

(defn- task-label
  "What the row says runs: the tool with its first text argument, else the call."
  [binding-name args name]
  (if-let [text (when (string? (first args)) (first args))]
    (str binding-name " " text)
    name))

(defn- task-outcome [reply]
  (cond (get reply "cancelled") {:state :cancelled}
        (contains? reply "error") {:state :failed :error (get reply "error")
                                   :error-data (get reply "error_data")}
        :else {:state :done :value (get reply "value")}))

(defn task-reply
  "Encode the outcome shared by guest waits and the SDK shell door."
  [result]
  (cond-> {"state" (name (:state result))}
    (contains? result :value) (assoc "value" (:value result))
    (and (:snapshot result) (not (contains? result :value))) (assoc "snapshot" (:snapshot result))
    (:message result) (assoc "message" (:message result))
    (:cancelling result) (assoc "cancelling" (:cancelling result))
    (:error result) (assoc "error" (:error result))
    (:error-data result) (assoc "error_data" (:error-data result))))

(defn start-readiness-task!
  "Expose a host readiness observation as a sandbox Task. Cancellation ends only the observation."
  [{:keys [on-ready! cancel! end-result validation-events]}]
  (let [sid (task-session (first *caller*))]
    (try
      (let [{:keys [row complete!]}
            (task/start-manual! sid {:name (if validation-events "View validation" "view.changed()")
                                     :origin *task-origin*
                                     :guest-data (if validation-events
                                                   {:readiness :validation}
                                                   {:readiness :view :cancel-on-await false})
                                     :listed? (not validation-events)
                                     :detachable? false :external-settlement? true}
                                (fn [_] (cancel!)))]
        (on-ready! (fn [ready]
                     (complete! #(if (= "cancelled" ready)
                                    {:state :cancelled}
                                    {:state :done
                                     :value (if validation-events
                                              (when (= "validation" ready) (validation-events))
                                              (cond-> {:readiness ready}
                                                (and (= "closed" ready) end-result (realized? end-result))
                                                (assoc :result @end-result)))}))))
        (task/guest-task sid (:id row)))
      (catch Throwable e
        (cancel!)
        (throw e)))))

(defn await-guest-task
  "Wait for an authorized guest Task. The caller supplies its session and block."
  ([sid call id options]
   (await-guest-task sid call id options {:hold rt/*blocking-wall-hold*}))
  ([sid call id options wall]
   (let [token (when-let [token (get options "token")] [call token])
         opts (assoc wall :block call :token token
                          :timeout-ms (min 250 (max 0 (long (get options "timeout_ms" 0))))
                          :leave? (true? (get options "leave"))
                          :observation? (true? (get options "observation")))]
     (if-let [result (when (task/guest-task sid id) (task/await! sid id opts))]
       (do (task/observed! sid id)
           (if (true? (get options "read"))
             (task-reply result)
             {"state" (name (:state result))}))
       {"state" "missing"}))))

(defn start-guest-task!
  "Start an admitted sandbox tool as a Task of this session."
  [sid binding-name f args tool-spec display]
  (let [mcp? (= :mcp (:kind tool-spec))
        name (task-name (:kind tool-spec) binding-name args display)]
    (task/start! sid (assoc tool-spec :name name
                            :label (if mcp? name (task-label binding-name args name))
                            :public-name (when mcp? name)
                            :origin *task-origin* :hold-activity *hold-task-activity*
                            :cancel-on-request? (= "bash" binding-name))
                 #(binding [rt/*blocking-wall-park* nil
                            rt/*blocking-wall-hold* nil]
                    (if mcp?
                      (let [worker (Thread/currentThread)]
                        (task/install-interrupt! (fn [_] (.interrupt worker)))
                        (if (.isInterrupted worker)
                          {:state :cancelled}
                          (binding [*interruptible-task?* true]
                            (task-outcome (answer binding-name f args)))))
                      (task-outcome (answer binding-name f args)))))))

(defn- invoke-guest-task!
  [sid call binding-name f args spec display]
  (let [row (start-guest-task! sid binding-name f args (assoc spec :detachable? false) display)
        id (:id row)
        options {:block call :token [call id] :timeout-ms 250
                 :hold rt/*blocking-wall-hold*}]
    (try
      (let [result (loop []
                     (let [outcome (task/await! sid id options)]
                       (if (= :running (:state outcome)) (recur) outcome)))]
        (task/observed! sid id)
        (task/acknowledge! sid id)
        (task-reply result))
      (catch InterruptedException e
        (task/cancel! sid id :agent :cancel nil)
        (throw e))
      (finally (task/await! sid id (assoc options :leave? true))))))

(defn- task-call [session call tool f request]
  (let [[arg x] (get request "args")
        sid (task-session session)]
    (cond
      (contains? #{"_task_start" "_task_invoke"} tool)
      (if-let [tool-spec (and f (get-in @task-tools [session arg]))]
        (let [args (call-args (guest-records (get request "tool_args"))
                              (guest-records (get request "kwargs")))
              args (if (= "council.run" arg) (council-arguments sid args) args)
              display (get request "call_display")]
          (if (= "_task_invoke" tool)
            (invoke-guest-task! sid call arg f args tool-spec display)
            (let [row (start-guest-task! sid arg f args tool-spec display)]
              (wire/->wire (task/guest-task sid (:id row))))))
        (throw (ex-info (str "no Task tool named `" arg "` in this session") {})))

      ;; Wire keys, as in a tool result: a SubagentTask reads `child_id`, not `child-id`.
      ;; A checkpoint supplies one reference, including its registry lifetime key.
      (= tool "_task_list")
      (if arg
         (let [row (task/guest-task sid arg)]
           (when (and (string? x) (= x (:restore-key row))) (wire/->wire row)))
         (into [] (keep #(some-> (task/guest-task sid (:id %)) wire/->wire)) (task/tasks sid)))

      (= tool "_task_await_batch")
      (mapv (fn [[id options]] (await-guest-task sid call id (dissoc options "timeout_ms"))) arg)

      :else
      (let [owned? (task/guest-task sid arg)]
        (case tool
          "_task_await" (await-guest-task sid call arg x)
          "_task_snapshot" (when owned? (:record (task/status sid arg)))
          "_task_ack" (when owned? (task/acknowledge! sid arg))
          "_task_cancel" (boolean (and owned? (task/cancel! sid arg :agent :cancel x)))
          "_task_state" (if-let [row (when owned? (task/state sid arg))] (name (:state row)) "missing")
          "_task_cancelling" (if owned? (task/cancelling sid arg) 0)
          "_task_uncancel" (when owned? (task/uncancel! sid arg))
          "_task_rename" (when owned? (task/rename! sid arg (str x))))))))

(def ^:private task-ops
  #{"_task_start" "_task_invoke" "_task_await" "_task_ack" "_task_cancel" "_task_state" "_task_cancelling"
    "_task_uncancel" "_task_rename" "_task_list" "_task_snapshot" "_task_await_batch"})

(defn call-bound-tool
  "Replay a synchronous read through the current sandbox's own tool binding."
  [tool args]
  (if-let [f (get-in @registry [(first *caller*) tool])]
    (let [value (apply f args)]
      (if-let [row (and (map? value) (get value "__vis_page__"))]
        (if (= "_bash_logs" tool) (get row "data") (get row "text"))
        value))
    (throw (ex-info "The tool is not bound to this block." {:tool tool}))))

(defonce ^:private page-handlers (atom nil))

(defn install-page-handlers!
  "Install the Vars for first-page adaptation and page replay."
  [result-var call-var]
  (reset! page-handlers {:result result-var :call call-var}))

(defn page-result
  "Adapt the first result of a paged tool."
  [tool args value]
  (if-let [adapt (:result @page-handlers)]
    (adapt tool args value)
    (throw (IllegalStateException. "Guest page handlers are not installed."))))

(defn page-call
  "Replay a page through the same guest door as the Babashka worker."
  [ctx request]
  (if-let [replay (:call @page-handlers)]
    (replay ctx request)
    (throw (IllegalStateException. "Guest page handlers are not installed."))))

(defn- dispatch-call
  [caller call tool payload]
  (let [request
        (json/read-json payload)

        claimed
        (get request "session")

        session
        (if (str/blank? (str caller)) nil caller)

        args
        (call-args (guest-records (get request "args")) (guest-records (get request "kwargs")))

        task-op? (and session (not *guest-thread?*) (contains? task-ops tool))
        admission (task-admission session)
        start-tool (first (get request "args"))
        f (if task-op?
            (fn [] (task-call session call tool (get-in @registry [session start-tool]) request))
            (or (get-in @registry [session tool]) (get-in @registry [door-session tool])))
        f (if (and f (= tool "council.run"))
            (let [run f]
              (fn [& args] (apply run (council-arguments (task-session session) args))))
            f)]

    (when (and claimed session (not= claimed session))
      ;; A stale envelope never selects another session's closure or permissions.
      ;; Only the connection-bound caller decides which registered tool can run.
      (tel/log! {:level (if f :debug :warn)
                 :id ::session-mismatch
                 :data {:tool tool :caller session :claimed claimed :served? (some? f)}
                 :msg "a sandbox call named a session other than its own"}))
    (envelope tool
              (if f
                (let [call! (fn [& args]
                               (binding [task/*admission* (or admission task/*admission*)]
                                 (apply f args)))
                       reply (answer-in-frame session call tool call! (when-not task-op? args))]
                  (if (contains? reply "value")
                    (update reply "value" #(cond->> (python-display tool %)
                                            session (pages/seal (session-pages session) session)))
                    reply))
                {"error" (str "no vis tool named `" tool "` in this session")}))))

(defn dispatch
  "Serve one call from the sandbox: WHO called, `payload` in, reply JSON out.

   `caller` is the INTERPRETER's answer — the namespace the call was made from —
   and it is the only thing this authorizes against. The payload also carries a
   session, because the guest's envelope always did, but that field is written
   by the guest: a block that named a neighbour's session used to be served the
   neighbour's tools, with the neighbour's roots (measured: a confined block read
   a file its own policy had refused it one statement earlier). A mismatch is a
   forgery attempt and is recorded as one.

   THE host function itself, kept public so a test can measure the boundary
   without an interpreter. It never throws: a failure is a reply the guest
   raises as `RuntimeError`, because a host that throws here unwinds through the
   interpreter's upcall stub."
  ([caller tool payload]
   (let [[driver call] *driver-call*]
     (dispatch-call caller (or *callback-call* (when (= caller driver) call)) tool payload)))
  ([caller call tool payload]
   (dispatch-call caller call tool payload)))

(defonce ^:private
         ^{:doc "Whether THIS process has already handed the interpreter its host function."} bound
  (atom false))

(defn bind!
  "Make [[dispatch]] the host THIS process's interpreter calls back into, if this
   process has an interpreter to bind.

   Idempotent: the interpreter holds one upcall stub, and rebinding it while a
   block is inside a call would swap the target under a live frame. Answers
   whether a host is bound now.

   Two things this used to get wrong, both measured while loading a Python
   extension in a process that never started a sandbox. It marked itself done
   BEFORE the bind, so a bind that threw left the flag set and every later caller
   skipped it — the first extension in such a process failed to load and the rest
   only appeared to work. And it insisted on the interpreter existing at all:
   binding needs the cdylib resolved, which a process that only talks to the
   extension host has no reason to have fetched. A library that will not resolve
   is not an error here, it is a process with nothing to bind — the extension
   host binds its OWN interpreter in its own process, and the parent binds when
   it builds a sandbox."
  []
  (when-not @bound
    (locking bound
      (when-not @bound
        (try (runtime/bind-host-with-call! dispatch)
             (reset! bound true)
             (catch Throwable t
               (tel/log!
                 {:level :debug :id ::no-interpreter-to-bind :data {:error (ex-message t)}}))))))
  @bound)

(defn- install!
  "Register `tools` for `session` and bind each name in the guest with `bind-one`."
  [session tools bind-one]
  (bind!)
  (swap! registry update session merge tools)
  (mapv (fn [[nm _]]
          (bind-one session nm))
        tools))

(defn install-tools!
  "Bind `tools` - `{python-name fn}` - as `session`'s host tools and answer the
   names bound.

   Registration and installation are ONE step on purpose: a name the guest can
   call but the registry does not know is a refusal the model cannot act on.

   `bind-one` says WHERE the guest half is bound: this process's interpreter by
   default, or a session's own worker when the caller hands one in. The registry
   half is the parent's either way — a worker calls back here."
  ([session tools] (install-tools! session tools runtime/install-tool!))
  ([session tools bind-one] (install! session tools bind-one)))

(defn install-sync-tools!
  "Bind `tools` as `session`'s host tools that answer DIRECTLY, and answer the
   names bound.

   For Python the host runs, not the model: a sandbox tool hands back a thunk
   the block runner settles, and trusted code - an extension calling
   `vis.shells.start(...)` in the middle of a line - has no runner and no `await`.
   The installer is a PARAMETER because trusted Python does not run where the
   sandbox does: an extension session binds its names in the unconfined child
   process, a sandbox session in this one, and the registry that answers them is
   the same either way."
  ([session tools] (install-sync-tools! session tools runtime/install-sync-tool!))
  ([session tools install-one] (install! session tools install-one)))

(defn install-doors!
  "Install `tools` into `session` AND register them for every session.

   A shim door is ONE host capability, not a per-session closure, and Python is
   PROCESS state: `attach` and `ls` staple their entry points onto `builtins`, so
   a second session can find names the FIRST session built — holding proxies that
   still name it. The shared key is what keeps those doors answering after that
   session is gone."
  ([session tools] (install-doors! session tools runtime/install-sync-tool!))
  ([session tools install-one]
   (swap! registry update door-session merge tools)
   (install-sync-tools! session tools install-one)))

(defn forget-tools!
  "Drop `names` from `session`'s registry, answering nothing.

   For a tool that exists only for the length of ONE call — a host callback an
   adapter hands INTO Python — the registry is what makes the name callable, so
   forgetting it is what takes the capability back."
  [session names]
  (swap! registry update session #(apply dissoc % names))
  (swap! task-tools update session #(apply dissoc % names))
  nil)

(defn forget-session!
  "Drop `session`'s bindings, answering how many names went.

   The interpreter's namespace is closed by whoever owns the session; this is
   the host half, and leaving it behind would keep every closure a finished
   session captured."
  ([session] (forget-session! session false))
  ([session keep-task-owner?]
   (let [gone (count (get @registry session))]
     (swap! page-stores dissoc session)
     (swap! registry dissoc session)
     (swap! task-tools dissoc session)
     (when-not keep-task-owner? (swap! task-owners dissoc session))
     gone)))
