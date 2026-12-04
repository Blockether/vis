(ns com.blockether.vis.internal.extension.callbacks
  "Host adapters shared by extension SDKs. The runtime supplies the guest invocation."
  (:require [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel])
  (:import [java.util.concurrent ArrayBlockingQueue ThreadFactory ThreadPoolExecutor
            ThreadPoolExecutor$AbortPolicy TimeUnit]))

(defn keyword-arguments?
  "True for the options map that an SDK call sends as named arguments."
  [value]
  (::keyword-arguments (meta value)))

(defn call-args
  "Build the tool argument vector. Mark named arguments so a worker can recover
   them without mistaking a positional map for named arguments."
  [args kwargs]
  (cond-> (vec args)
    (seq kwargs)
    (conj (with-meta kwargs {::keyword-arguments true}))))

(defn stringify-deep
  "Deep-convert host data to the strings-only shape the `->py` boundary
   accepts, so a map carrying keyword keys AND keyword values (a svar
   provider, a config, a selection event, a tool result) can cross INTO a
   Python callback. Keyword/symbol keys and values become their name string
   (leading `:` stripped, namespace kept); scalars pass through. `->py` forbids
   keywords outright, so without this an enrich-models / on-selected / render
   arg would throw a boundary violation before the Python fn ever runs."
  [x]
  (letfn [(k->s [k]
            (cond (keyword? k) (subs (str k) 1)
                  (symbol? k) (str k)
                  (string? k) k
                  :else (str k)))]
    (cond (map? x) (into {}
                         (map (fn [[k v]]
                                [(k->s k) (stringify-deep v)]))
                         x)
          (sequential? x) (mapv stringify-deep x)
          (set? x) (mapv stringify-deep x)
          (keyword? x) (subs (str x) 1)
          (symbol? x) (str x)
          :else x)))

(defn slash-environment
  "The environment a slash callback runs in. A turn dispatches its slash command
   inside the session's extension context, so the callback inherits that whole
   environment, as a tool call does: the session's trusted worker and a
   `vis.ctx.workspace.root()` that follows its live workspace (#301).
   Without a bound environment for that session, the callback gets only the
   persistence handle and session id the dispatcher stamps onto the slash ctx
   (see `slash/dispatch`)."
  [sctx]
  (let [session-id
        (:session/id sctx)

        ambient
        extension/*current-environment*]

    (if (and (some? session-id)
             (= (str session-id)
                (some-> (:session-id ambient)
                        str)))
      ambient
      (cond-> {}
        (:db-info sctx)
        (assoc :db-info (:db-info sctx))

        session-id
        (assoc :session-id session-id)))))

(defn- op-name
  "Python spelling of an op: `\"patch\"` for a tool, `\"py3\"` for
   a host operation — the same string an `OpHook` registers with."
  [op-kw]
  (subs (str op-kw) 1))

(defn op-hook-coordinates
  [env {:keys [turn iteration call-id started-at-ms ended-at-ms]}]
  (let [session-id (or (:session-id env) (:session-id extension/*current-environment*))]
    (cond-> {}
      session-id
      (assoc "session_id" (str session-id))

      turn
      (assoc "turn" turn)

      iteration
      (assoc "iteration" iteration)

      call-id
      (assoc "call_id" call-id)

      started-at-ms
      (assoc "started_at" (/ (double started-at-ms) 1000.0))

      ended-at-ms
      (assoc "ended_at" (/ (double ended-at-ms) 1000.0)))))

(defn op-hook-payload
  "STRINGS-ONLY `{'op' 'args' ['result']}` payload for a Python op hook.

   Host tool args and results are ORDINARY Clojure data — keyword keys, keyword
   enum values, symbols — and `->py` rejects every one of those outright. An
   unstringified payload therefore threw a boundary violation INSIDE the hook,
   killing the very call the hook was only observing (a `:before` guard fails
   open, but an `:after` hook's throw surfaces on the tool). Every other Python
   callback adapter (render, enrich-models, on-selected) already crosses through
   `stringify-deep`; op hooks now do the same."
  ([op-kw args] (stringify-deep {"op" (op-name op-kw) "args" (vec args)}))
  ([op-kw args result] (stringify-deep {"op" (op-name op-kw) "args" (vec args) "result" result})))

(defn slash-result
  "The slash result of a Python callback's return: None, a text, a
   `vis.slash.ok(...)`/`vis.slash.error(...)` map or any other value."
  [ext-name res]
  (cond (nil? res) {:slash/status :ok :slash/title (str ext-name ": done")}
        (string? res) {:slash/status :ok :slash/title res}
        (map? res) (cond-> {:slash/status (if (= "error" (get res "status")) :error :ok)}
                     (get res "title")
                     (assoc :slash/title (str (get res "title")))

                     (string? (get res "body"))
                     (assoc :slash/body (get res "body"))

                     (some? (get res "data"))
                     (assoc :slash/data (get res "data")))
        :else {:slash/status :ok :slash/title (wire/json-str res)}))

(defn slim-environment
  "Build the public callback environment, without host handles or session internals."
  [env root project-root session-root]
  (cond-> {"cwd" root
           "workspace_root" root
           "project_root" project-root
           "session_id" (some-> (:session-id env)
                                str)
           "channel" (some-> (:channel env)
                             str)}
    session-root
    (assoc "session_root" session-root)))

(defn slash-payload
  "The public slash invocation: argument vector, raw text and session coordinates."
  [sctx {:strs [workspace_root project_root]}]
  {"channel" (some-> (:channel/id sctx)
                     name)
   "args" (mapv str (:command/argv sctx))
   "raw" (str (:command/raw sctx))
   "session_id" (some-> (:session/id sctx)
                        str)
   "workspace_root" workspace_root
   "project_root" project_root})

(defn slash-spec
  "Build the host spec of one slash command."
  [{:strs [name doc usage saveable]} run]
  (cond-> {:slash/name (str name) :slash/run-fn run}
    (string? doc)
    (assoc :slash/doc doc)

    (string? usage)
    (assoc :slash/usage usage)

    (true? saveable)
    (assoc :slash/saveable? true)))

(defn command-keybinding
  "Keep only the data fields that can appear in the host keybinding table."
  [binding]
  (into {}
        (keep (fn [k]
                (when-some [v (get binding k)]
                  [(keyword k) v])))
        ["key" "command" "action" "label" "group"]))

(defn- op-preview
  "What the call would write, when its op can say so before it runs (`patch` puts
   `:op/preview` in the env), or nil. A preview that fails is left out: the hook
   still decides, and the op itself reports what is wrong with the call."
  [env op-kw args]
  (when-let [preview (:op/preview env)]
    (try (preview args)
         (catch Throwable t
           (tel/log! {:level :warn :id ::op-preview-failed :data {:op op-kw :error (ex-message t)}})
           nil))))

(defn- run-repaired-op
  "Pass a repair through the operation's contract and report the actual source."
  [env op-kw args preview repair next-fn]
  (try (let [source
             (get repair "source")

             notes
             (get repair "notes")

             _
             (when-not (and (string? source)
                            (sequential? notes)
                            (seq notes)
                            (every? util/non-blank-string? notes))
               (throw (ex-info "A repair needs source text and non-empty notes." {})))

             repaired-args
             (case op-kw
               :patch
               (if-let [transform (:op/repair env)]
                 (transform args preview repair)
                 (throw (ex-info "This patch has no repair contract." {})))

               (throw (ex-info "This operation does not accept a repair." {})))]

         (next-fn repaired-args))
       (catch Throwable t
         (extension/failure {:result nil
                             :error {:message (ex-message t)
                                     :hint
                                     "Read the source and correct the edit before retrying."}}))))

(def ^:dynamic *call-env*
  "Environment variables that `before` op hooks added to the tool call running on
   this thread with `vis.hook.env`, as `{name value}`; a nil value unsets a name.
   `vis.ctx.env.call()` reads it, so the tool can give it to the processes it starts."
  nil)

(defn call-env
  "Return the hook environment and the session scratch variables for a tool call."
  [environment]
  (merge *call-env* (paths/scratch-env (:session/scratch environment))))

(defn guard-adapter
  "A `phase='before'` hook -> a host :around op hook. The callable
   receives `{'op', 'args'}`, plus `'preview'` (`{'path', 'before', 'after'}`)
   when the op can show what it would write. Returning `vis.hook.block(reason)`
   refuses the op with a failure envelope the model reads; its `hint`, when
   given, replaces the advice to ask the user. None allows it; `vis.hook.repair`
   submits source to the patch repair contract before the patch writes, and
   `vis.hook.env` allows it with more variables in `*call-env*`.
   A hook error fails OPEN (op runs) — a broken guard must not brick the
   loop."
  [ext-name runtime invoke on-error]
  (fn [env op-kw args next-fn]
    (let [preview
          (op-preview env op-kw args)

          payload
          (cond-> (merge (op-hook-payload op-kw args)
                         (op-hook-coordinates env extension/*op-hook-context*))
            preview
            (assoc "preview" (stringify-deep preview)))

          res
          (try (invoke env payload) (catch Throwable t (on-error op-kw t) nil))]

      (cond (and (map? res) (= "block" (get res "marker")))
            (let [hint (get res "hint")]
              (extension/failure
                {:result nil
                 :error {:message (str (or (get res "reason")
                                           (str "Blocked by a " runtime " extension hook")))
                         :hint (if (util/non-blank-string? hint)
                                 (str hint " Blocked by the '" ext-name "' " runtime " extension.")
                                 (str "Blocked by the '"
                                      ext-name
                                      "' "
                                      runtime
                                      " extension. Ask the user before retrying."))}}))
            (and (map? res) (= "repair" (get res "marker")))
            (run-repaired-op env op-kw args preview res next-fn)
            (and (map? res) (= "env" (get res "marker")))
            (binding [*call-env* (merge *call-env* (update-vals (get res "env") #(some-> % str)))]
              (next-fn args))
            :else (next-fn args)))))

(defn gate-adapter
  "A callback on a GATE op -> a host `:gate` hook. The callable receives that
   gate's own ctx, string-keyed (for `fs_access`: `{'operation', 'path'}`);
   returning `vis.hook.block(reason)` REFUSES with that sentence and returning None
   allows.

   A hook error fails CLOSED — the opposite of `guard-adapter` — because a
   boundary that opens when its guard breaks is not a boundary. That asymmetry is
   the whole reason a gate is its own shape."
  [ext-name invoke on-error]
  (fn [env op-kw gate-ctx]
    (try (let [payload
               (reduce-kv (fn [m k v]
                            (assoc m (name k) (str v)))
                          {}
                          gate-ctx)

               payload
               (merge payload
                      {"op" (op-name op-kw) "args" []}
                      (op-hook-coordinates env extension/*op-hook-context*))

               res
               (invoke env payload)]

           (when (and (map? res) (= "block" (get res "marker")))
             {:reason (str (or (get res "reason")
                               (str "Refused by the '" ext-name "' extension.")))}))
         (catch Throwable t
           (on-error op-kw t)
           {:reason (str "the '" ext-name
                         "' extension's " (name op-kw)
                         " guard failed, and a boundary fails closed: " (ex-message t))}))))

(defn hook-worker
  "Make a daemon worker with the same bounded FIFO queue for both SDKs."
  [ext-name on-stopped]
  (let [factory (reify
                  ThreadFactory
                    (newThread [_ task]
                      (doto (Thread. ^Runnable task (str "vis-op-hook-" ext-name))
                        (.setDaemon true))))]
    (proxy [ThreadPoolExecutor] [1 1 0 TimeUnit/MILLISECONDS (ArrayBlockingQueue. 256) factory
                                 (ThreadPoolExecutor$AbortPolicy.)]
      (terminated [] (on-stopped)))))

(defn automation-spec
  "Build an engine automation descriptor from SDK metadata and its run function."
  [spec run]
  {:key (str (get spec "key"))
   :name (str (or (get spec "name") (get spec "key")))
   :doc (str (get spec "doc"))
   :triggers (vec (get spec "triggers"))
   :session (if (= "persistent" (get spec "session")) "persistent" "temporary")
   :push (not (false? (get spec "push")))
   :enabled (not (false? (get spec "enabled")))
   :run run})

(defn network-filter
  "Adapt an SDK callback as a host egress network filter `(fn [ctx])`.
   Fires at BOTH phases: the callable receives the decrypted request
   `{'phase','method','host','path','headers'}` on the way out and the upstream
   response `{'phase','method','host','path','status','headers'}` on the way back
   (`'phase'` distinguishes them). Returning `vis.hook.block(reason)` DENIES (a denied
   response yields a 403 instead of the body), returning None allows it.
   FAIL-CLOSED: a hook error DENIES (a security filter must never fail open)."
  [ext-name call]
  (fn [c]
    (let [payload
          (cond-> {"phase" (some-> (:phase c)
                                   name)
                   "method" (some-> (:method c)
                                    str)
                   "host" (:host c)
                   "path" (:path c)
                   "headers" (or (:headers c) {})}
            (contains? c :status)
            (assoc "status" (:status c)))

          err
          (atom nil)

          res
          (try (call payload)
               (catch Throwable t
                 (let [e (extension/normalize-error t)]
                   (reset! err e)
                   (tel/log! {:level :warn
                              :id ::network-filter-failed
                              :data {:extension ext-name :error (:message e)}})
                   {"marker" "block"
                    "reason" (str "network filter error in '" ext-name "': " (:message e))})))]

      (if (and (map? res) (= "block" (get res "marker")))
        (cond-> {:allow? false :reason (str (or (get res "reason") "blocked by network filter"))}
          @err
          (assoc :error @err))
        {:allow? true}))))
