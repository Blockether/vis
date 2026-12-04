(ns com.blockether.vis.internal.python.extensions
  "Project-local Python extensions — trusted-context plug-ins.

   Vis extensions are normally Clojure libraries baked into the binary at
   build time. This namespace adds a second, fully dynamic authoring path:
   drop a `*.py` file into

     ~/.vis/extensions/           (global — every project)
     <project>/.vis/extensions/   (project-local — this project only)

   and it loads at startup (and on `/reload`) in BOTH the JVM and the
   native image — the extension is Python all the way down, so nothing here
   defines a class at runtime.

   Each file is first evaluated in a TRUSTED gateway-wide registration namespace.
   When one of its callables runs for a gateway session, the extension is realized
   again in the session's separate trusted worker. The sandbox has its own process,
   interpreter and host-call connection. Extension imports and native-library state
   are shared only with other trusted extensions in that session. Another session
   owns another pair of processes.

   The model can call an extension TOOL through the ordinary host wrapper, envelope-
   checked like any tool, but cannot choose the trusted identity or evaluate code in
   the extension namespace. The `blockether.vis` API exposes host capabilities;
   only sealed data crosses the boundary, never live Python or host objects.
   Startup, reload and calls with no owning session use the shared registration worker.

   A context is only a NAMESPACE in its owning embedded interpreter: opening one costs
   a dict, and closing one drops the extension's Python with it. Calls into an extension
   (tool, activation, prompt, slash, op hook) are serialized with `locking` on its
   session name, the same proven pattern as the printer context.

   The file's top-level `vis.Extension(...)` object registers through the
   ordinary `register-extension!` — from the registry's perspective a
   Python extension is indistinguishable from a Clojure one (activation,
   prompt assembly, slash dispatch, `vis-agent extension list` all just work).
   A file that fails to load becomes a load-failure warning (surfaced via
   `vis-agent doctor`), never a crash."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis-python-runtime :as runtime]
            [clojure.string :as str]
            [com.blockether.vis.internal.context.agents :as agents]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [com.blockether.vis.internal.format :as fmt]
            [com.blockether.vis.internal.sandbox.egress-proxy :as egress]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.package-store :as package-store]
            [com.blockether.vis.internal.foundation.harness.discovery :as discovery]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.extension.aggregate :as aggregate]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.contract.document :as contract-document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.internal.gateway.runtime :as gateway-runtime]
            [com.blockether.vis.contract.toggle :as toggle-contract]
            [com.blockether.vis.internal.channel.notifications :as notifications]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.context.prompt-templates :as prompt-templates]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.sandbox.policy :as security-policy]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.python.worker :as pyext]
            [com.blockether.vis.internal.python.worker-peer :as worker-peer]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.python.readiness :as readiness]
            [taoensso.telemere :as tel])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ArrayBlockingQueue ThreadFactory ThreadPoolExecutor ThreadPoolExecutor$AbortPolicy TimeUnit]
           [java.util.concurrent.atomic AtomicLong]
           [java.util.concurrent.locks Condition Lock ReentrantLock ReentrantReadWriteLock]))

(set! *warn-on-reflection* true)

;; The worker shares one SDK module. Each extension namespace holds its own
;; host doors and sets the SDK binding before it runs any extension code.

(defn- python-string-literal
  "Encode source as a Python string literal. JSON string syntax is almost the same,
   but JSON may escape a forward slash; Python preserves that unknown escape and
   the nested compile then sees a line-continuation backslash in ordinary code."
  [source]
  (str/replace (json/write-json-str source) "\\/" "/"))

(defn ^:no-doc classpath-src
  "The text of one Python source shipped on the classpath, by resource path.

   Both files this namespace executes travel inside the jar and inside the
   native image, so the ONLY way to reach them is the classpath — never a path
   on disk, which exists in a checkout and nowhere a user runs."
  [path]
  (if-let [url (io/resource path)]
    (slurp url)
    (throw (ex-info (str "python source missing from the classpath: " path)
                    {:type ::missing-python-source :path path}))))

;; Marshalling helpers

(defonce
  ^:private
  ^{:doc
    "Extension namespace -> worker key. Session extensions use a separate trusted
     interpreter; registry-only contexts use the shared registration worker."}
  context-workers
  (atom {}))

(def ^:private ^:dynamic *leased-worker*
  "The context and worker captured together at call admission."
  nil)

(defn- worker-for [sess]
  (if (and *leased-worker* (= sess (first *leased-worker*)))
    (second *leased-worker*)
    (get @context-workers sess pyext/shared-key)))

(defonce
  ^:private
  ^{:doc
    "Extension namespace -> the fn that opens it. A registration from a saved manifest
     opens its namespace at its first Python operation, not at load (#407)."}
  pending-contexts
  (atom {}))

(def ^:private ^:dynamic *opening*
  "The pending namespace that this thread opens now. Its own operations do not wait."
  nil)

(defn- pending-context? [sess] (contains? @pending-contexts sess))

(defn- open-pending!
  "Open `sess` when it is still pending. One caller opens it, and the others wait."
  [sess]
  (when-let [open (get @pending-contexts sess)]
    (when-not (= sess *opening*)
      (locking open
        (when (pending-context? sess)
          (binding [*opening* sess]
            (perf/timed :pyext/open-pending (open)))
          (swap! pending-contexts dissoc sess))))))

(defn- exec-in! [sess code] (open-pending! sess) (pyext/exec! (worker-for sess) sess code))

(defn- install-sync-tool-in!
  [sess tool-name]
  (open-pending! sess)
  (pyext/install-sync-tool! (worker-for sess) sess tool-name))

(def ^:private callable-key
  "The one key `extension_bootstrap.py` seals a Python callable under.

   A callable cannot cross into Clojure — JSON text crosses — so the injector
   keeps it in the session under an id and sends `{callable-key id}` in its
   place. [[unseal]] turns that marker back into something callable HERE."
  "__vis_callable__")

(defn- raised-message
  "What Python actually raised, without the frames of the machinery that carried
   it here.

   The interpreter wraps every failure in its own `vis-python: ` frame, and a
   failing HOST tool arrives as `VisToolError: <the host's own sentence>` — the
   engine put that sentence there, so handing it back doubled the label. An
   ordinary Python error keeps its class name, which is what classifies it."
  [^Throwable t]
  (-> (str (ex-message t))
      str/trim
      (str/replace #"^vis-python:\s+" "")
      (str/replace #"^VisToolError:\s+" "")))

(defn- run-in
  "Evaluate `expr` in extension session `sess`, answering its value as data.

   The interpreter renders the value as JSON text, so what comes back is exactly
   what a host tool result is: plain data with string keys, and nothing live."
  [sess expr]
  (open-pending! sess)
  (let [text (try (pyext/run (worker-for sess) sess expr)
                  (catch Throwable t
                    (let [message (raised-message t)]
                      (throw (ex-info message
                                      (cond-> {:type ::python-raised :session sess}
                                        (re-find #"^CancelledError(?::|$)" message)
                                        (assoc :vis/task-cancelled true))
                                      t)))))]
    (when (and text (not= "null" text)) (json/read-json text :key-fn identity))))

(defn- python-call-expr
  "Invoke sealed callable `cid` with separate positional and keyword JSON data.
   Only the JSON encoder decides how an argument is spelled in Python source."
  [cid args kwargs]
  (str "__vis_call__("
       (python-string-literal (str cid))
       ", "
       (python-string-literal (json/write-json-str (vec args)))
       ", "
       (python-string-literal (json/write-json-str kwargs))
       ")"))

(def ^:private host-callable-key
  "The one key a Clojure fn handed INTO Python crosses under, the mirror of
   [[callable-key]]."
  "__vis_callback__")

(defonce ^:private callback-seq (AtomicLong. 0))

(defn- sealed-args
  "Answer `[args names->fns]`: `args` with every Clojure fn replaced by a marker
   naming a host tool, and the tools that marker needs bound.

   An adapter may hand Python a CALLBACK — a provider's `auth(printer)` is the
   one the CLI depends on — but only JSON crosses this boundary, so the fn
   itself cannot. It is installed as an ordinary host tool under a fresh name
   instead, and the marker is how the injector finds it. The name is unique per
   call and forgotten after it, because a callback outliving its call would be a
   capability the extension kept."
  [args]
  (let [bound
        (volatile! {})

        seal
        (fn seal [v]
          (cond (fn? v)
                (let [nm (str "__vis_host_cb_" (.incrementAndGet ^AtomicLong callback-seq) "__")]
                  (vswap! bound assoc nm v)
                  {host-callable-key nm})
                (map? v) (let [fields (into {}
                                            (map (fn [[k x]]
                                                   [k (seal x)]))
                                            v)]
                           ;; A record the guest sent gets its class name back (#427).
                           (if-let [record-name (::python-host/record (meta v))]
                             {"__vis_object__" record-name "__vis_attrs__" fields}
                             fields))
                (sequential? v) (mapv seal v)
                :else v))]

    [(mapv seal args) @bound]))

(defn- release-callbacks!
  "Take back the callbacks `sealed-args` bound: the registry forgets the names,
   and the guest loses the globals they were bound to."
  [sess names]
  (python-host/forget-tools! sess names)
  (try (exec-in! sess
                 (str/join (map (fn [nm]
                                  (str "del " nm "\n"))
                                names)))
       (catch Throwable _ nil)))

(def ^:private callable-site-key ::callable-site)

(def ^:private registration-site
  "The site of a whole registration: the root that `unseal` extends."
  {:path [] :identity [] :twins []})

(defn- sealed-callable?
  "True when `x` is the sealed marker of one guest callable."
  [x]
  (and (map? x) (= 1 (count x)) (contains? x callable-key)))

(defn- sealed-shape
  "`x` with one placeholder for each sealed callable. Callable ids follow the seal
   order, so only this shape compares one declaration across two loads."
  [x]
  (cond (sealed-callable? x) ::callable
        (map? x) (into {}
                       (map (fn [[k v]]
                              [k (sealed-shape v)]))
                       x)
        (sequential? x) (mapv sealed-shape x)
        :else x))

(defn- element-label
  "The label of one registration list element across loads: its marker with its
   string `id` or `name`, else its whole declared shape (#415)."
  [shape]
  (or (when (map? shape)
        (some (fn [k]
                (let [v (get shape k)]
                  (when (string? v) [(get shape "marker") k v])))
              ["id" "name"]))
      [::shape shape]))

(defn- element-sites
  "The site of each element of list `xs` in a registration at `site`. Elements with
   the same label are twins. The identity step of an element is its label and its
   ordinal among its twins, and `:twins` adds their count. Its declaration is its
   sealed shape (#415). Twins match by their ordinal, so a reorder of twins is not
   visible."
  [site xs]
  (let [shapes
        (mapv sealed-shape xs)

        labels
        (mapv element-label shapes)

        counts
        (frequencies labels)]

    (loop [i
           0

           seen
           {}

           sites
           []]

      (if (= i (count xs))
        sites
        (let [label
              (labels i)

              ordinal
              (long (get seen label 0))]

          (recur (inc i)
                 (assoc seen label (inc ordinal))
                 (conj sites
                       {:path (conj (:path site) i)
                        :identity (conj (:identity site) [label ordinal])
                        :twins (conj (:twins site) (counts label))
                        :declaration (shapes i)})))))))

(defn- callable-site
  "The registration site of callable `f`, or nil."
  [f]
  (get (meta f) callable-site-key))

(defn- unseal
  "Answer `x` with every sealed callable marker replaced by a Clojure fn.

   With a `site`, `x` is a registration. Each of its callables then carries its site
   as metadata: the structural `:path`, an `:identity` that names each list element by
   `element-label` and ordinal, the `:twins` count at each list step, and the
   `:declaration` of the nearest list element. A session evaluates the same admitted
   registration in its own worker and uses the site to select the corresponding
   callable without registering the extension again."
  ([sess x] (unseal sess nil x))
  ([sess site x]
   (cond
     (sealed-callable? x)
     (let [cid (str (get x callable-key))]
       (cond-> (fn [args]
                 (let [keyword-arguments? (::python-host/keyword-arguments (meta (peek args)))
                       ;; Only the host wire can mark kwargs; positional maps stay data.
                       [sealed callbacks]
                       (sealed-args (if keyword-arguments? [(pop args) (peek args)] [args {}]))]

                   (when (seq callbacks)
                     (python-host/install-sync-tools! sess callbacks install-sync-tool-in!))
                   (try (unseal sess
                                (run-in sess (python-call-expr cid (first sealed) (second sealed))))
                        (finally (when (seq callbacks)
                                   (release-callbacks! sess (keys callbacks)))))))
         site
         (with-meta {callable-site-key site})))
     (map? x) (into {}
                    (map (fn [[k v]]
                           [k
                            (unseal sess
                                    (some-> site
                                            (update :path conj k)
                                            (update :identity conj k))
                                    v)]))
                    x)
     (sequential? x)
     (let [xs (vec x)]
       (mapv #(unseal sess %1 %2) (if site (element-sites site xs) (repeat nil)) xs))
     :else x)))

(defn- call-py
  "Call a Python callable of an extension with marshalled args, answering the
   data view of its result.

   `f` is what [[unseal]] made of the sealed callable: it already carries the
   session it belongs to, so this is only the arity the adapters call through —
   kept as one place because every adapter's defensiveness is written against
   it."
  [_sess f args]
  (f (vec args)))

(defn- plainify
  "Copy the `->clj` view of a Python value into plain Clojure maps and vectors.
   A map keeps its metadata: the class name of a record argument travels there
   (#427)."
  [x]
  (cond (map? x) (with-meta (into {}
                                  (map (fn [[k v]]
                                         [k (plainify v)]))
                                  x)
                   (meta x))
        (sequential? x) (mapv plainify x)
        (set? x) (mapv plainify x)
        :else x))

(defn- stringify-deep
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

(defn- host-tool-result
  "Unwrap a HOST tool envelope into the payload Python asked for.

   Host shell impls return either a plain result map or an
   `extension/success`/`failure` ENVELOPE — `{:result … :success? … :error …
   :metadata …}` — whose keyword keys `->py` rejects outright. Handing that
   straight back therefore killed every extension that shells out with
   `STRINGS-ONLY boundary violation: non-string-key :result`, blaming the
   extension for the framework's own payload. Python only ever wanted
   `:result`, deep-stringified; a failing envelope becomes an ordinary
   exception raised in the calling extension frame, where it can be caught.

   Non-envelope values (a plain map, a string) pass through `stringify-deep`
   unchanged, so a host callback that already returns wire data is unaffected."
  [envelope]
  (if (and (map? envelope) (contains? envelope :success?))
    (if (:success? envelope)
      (stringify-deep (:result envelope))
      (throw (ex-info (or (not-empty (str (:message (:error envelope)))) "host tool call failed")
                      {:type ::host-tool-failed :error (stringify-deep (:error envelope))})))
    (stringify-deep envelope)))

;; Durable state (`vis.state`) — backed by the `extension_aggregate` table
;; (one row per key, kind "py-state", :global scope), NOT the filesystem.
;; State is owned by the extension NAME and survives `/reload` and restarts.
;; The live session env reaches this code as THE ONE context
;; (`extension/*current-environment*`, installed by `extension/with-context`);
;; a context without :db-info (outside a session, or a session whose env
;; carries none) falls back to the process-wide shared DB connection (the same
;; the session store uses) — all :global scope needs. The store writes values as JSON.

(def ^:private state-kind "py-state")

(defn- as-own-extension
  "Call `f` as extension `label` when no callback bound an extension. A thread that
   the extension created has no callback, and its state is still its own."
  [label f]
  (if (extension/current-extension-id) (f) (extension/with-context {:ext {:ext/name label}} (f))))

(defn- state-env
  "State handle for `vis.state`: the session's OWN env when the current context
   carries a DB, else the process-wide shared connection. Tests confine
   `vis.state` to an in-memory DB by binding `extension/*current-environment*`."
  []
  (if (:db-info extension/*current-environment*)
    extension/*current-environment*
    {:db-info (persistance/db-shared-connection! (config/resolve-db-spec))}))

(defn- state-get*
  [k]
  (some-> (aggregate/extension-aggregate-get (state-env)
                                             {:key (str k) :kind state-kind :scope :global})
          :content))

(defn- state-put!*
  [k v]
  (aggregate/extension-aggregate-put!
    (state-env)
    {:key (str k) :kind state-kind :scope :global :content (plainify v)})
  nil)

(defn- state-del!*
  [k]
  (aggregate/extension-delete-aggregate! (state-env) {:key (str k) :kind state-kind :scope :global})
  nil)

(defn- state-keys*
  "Every key `vis.state` can hand back, sorted. A row whose content is nil reads
   as ABSENT through `state-get*` — JSON null and \"never written\" are one value at
   this boundary — so it is not a key the mapping has."
  []
  (->> (aggregate/extension-list-aggregates (state-env) {:kind state-kind :scope :global})
       (filter #(some? (:content %)))
       (keep :aggregate-key)
       (distinct)
       (sort)
       (vec)))

(defn ^:no-doc sdk-state!
  "Run a JSON KV operation for the current trusted extension."
  [op {:strs [key value values]}]
  (case op
    "state-get" (state-get* key)
    "state-set" (state-put!* key value)
    "state-delete" (state-del!* key)
    "state-keys" (state-keys*)
    "state-items" (mapv (fn [k] [k (state-get* k)]) (state-keys*))
    "state-update" (doseq [[k v] values] (state-put!* k v))
    "state-clear" (do (aggregate/extension-delete-aggregate! (state-env) {:kind state-kind :scope :global}) nil)
    "state-pop" (let [previous (state-get* key)]
                    (state-del!* key)
                    previous)))

;; Trusted extension context

;; Declared host environment (`vis.Extension(env=["NAME", ...])`)
;;
;; An extension DECLARES the environment variables it needs; the host resolves
;; them through `config/extension-env-status` (the `environment:` declaration for
;; a declared name, then the workspace's `.env`, then the process environment)
;; and injects ONLY those into the extension context. There is no blanket
;; passthrough of the HOST environment — that would hand every third-party
;; extension the user's AWS/Gerrit/GitHub credentials. The PROJECT's own
;; variables are the exception, and an explicit one: a name written under
;; `environment:` or in the workspace's `.env` belongs to the project the
;; extension is running in, so it is offered alongside the declared names.

(def ^:private env-name-rule
  (delay (let [{:strs [pattern maxLength]}
               (get-in (contract-document/schema-document "extension") ["properties" "env" "items"])]
           {:pattern (re-pattern pattern) :limit maxLength})))

(defn- env-name?
  [name]
  (let [{:keys [pattern limit]} @env-name-rule]
    (and (string? name) (<= (count name) limit) (re-matches pattern name))))

(defn- checked-env-names
  "Refuse invalid declarations. Do not include an invalid name in the error."
  [names]
  (when-not (or (nil? names) (and (sequential? names) (every? env-name? names)))
    (throw (ex-info "Extension env entries must be environment variable names."
                    {:type :extension/invalid-env})))
  (into [] (distinct) names))

(defn ^:no-doc resolve-declared-env
  "Values for the env var names an extension may see, resolved through the ONE
   funnel every surface uses (`config/extension-env-status`): this config's
   `environment:` declaration when the name has one — the process environment
   under another name, `.env`/`.env.local`, a keychain item or a helper command —
   and otherwise the process environment.

   Three sources of NAMES, unioned: what the extension DECLARED, what the user
   declared under `environment:`, and what the workspace's `.env` assigns. The
   last two are the project's own files, so they are an opt-in by construction; a
   host variable none of them names stays unreachable no matter what the
   extension asks for.

   Names that resolve to nothing are simply absent from the result (never an
   empty string, so an extension's `os.environ.get(...) or default` still works)."
  ([declared] (resolve-declared-env declared config/extension-env-value))
  ([declared value-of]
   (let [names (into (checked-env-names declared)
                     (comp (map str) (filter env-name?))
                     (concat (config/declared-environment-names)
                             (keys (config/workspace-environment-values))))]
     (into {}
           (keep (fn [n]
                   (when-let [v (value-of n)]
                     [n v])))
           (distinct names)))))

(defonce
  ^:private
  ^{:doc
    "Monotonic counter behind extension session names: a session is
                 named once and never reused, so a stale binding that still holds
                 an old name can be TOLD it is stale instead of reaching a
                 successor that happens to share the name."}
  context-seq
  (AtomicLong. 0))

(defonce
  ^:private
  ^{:doc
    "The extension namespace names currently open across their owning workers.
     A stale name could otherwise be recreated as an empty namespace by its interpreter,
     so the opener — not the interpreter — owns the liveness answer."}
  live-contexts
  (atom #{}))

(defn- context-name
  "A new extension namespace name for `label`. A name is never used again."
  [label]
  (str "vis_ext_" (.incrementAndGet ^AtomicLong context-seq)
       "_" (str/replace (str label) #"[^A-Za-z0-9_]" "_")))

(defonce ^:private bus-gates (atom {}))

(defn- with-bus-gate [ctx listener? f]
  (let [^ReentrantReadWriteLock gate
        (get-in (swap! bus-gates update ctx
                       (fn [entry]
                         (if entry (update entry :users inc)
                             {:gate (ReentrantReadWriteLock. true) :users 1})))
                [ctx :gate])
        ^Lock lock (if listener? (.writeLock gate) (.readLock gate))]
    (try (.lockInterruptibly lock)
         (try (f) (finally (.unlock lock)))
         (finally (swap! bus-gates
                         (fn [gates]
                           (if (= 1 (get-in gates [ctx :users]))
                             (dissoc gates ctx)
                             (update-in gates [ctx :users] dec))))))))

(defonce ^:private ^java.util.concurrent.ConcurrentHashMap evaluation-locks
  ;; trusted worker key -> monitor. One worker holds every extension namespace of a session.
  (java.util.concurrent.ConcurrentHashMap.))

(defn- evaluation-lock
  "The monitor that serializes extension evaluations in the worker of namespace `ctx`.
   Each evaluation puts its own SDK module in the shared `sys.modules`, so two evaluations
   in one interpreter must not interleave."
  [ctx]
  (.computeIfAbsent evaluation-locks
                    (get @context-workers ctx ctx)
                    (reify
                      java.util.function.Function
                        (apply [_ _] (Object.)))))

(defn- stop-trusted-worker!
  "Stop trusted worker `worker` and drop its evaluation monitor."
  [worker]
  (pyext/stop-worker! worker)
  (.remove evaluation-locks worker))

(defn- unused-worker?
  "True when no extension namespace uses trusted worker `worker`. The shared
   registration worker is always in use."
  [worker]
  (and (not= worker pyext/shared-key) (not-any? #{worker} (vals @context-workers))))

(defn- stop-unused-worker!
  "Stop trusted worker `worker` when no extension namespace uses it."
  [worker]
  (when (unused-worker? worker)
    (stop-trusted-worker! worker)))

(defn- open-context!
  "The body both `build-context` arities share.

   Private, and called directly rather than through the var, so a test that
   redefines `build-context` is not re-entered by its own one-argument arity
   (`with-redefs` swaps the var, and a self-call through it lands back in the
   stub — measured, as a 2-arg call into a 1-arg stub)."
  [worker label]
  (let [sess (context-name label)]
    (swap! context-workers assoc sess worker)
    (try (pyext/trust! worker sess true)
         (pyext/install-runtime! worker sess)
         (swap! live-contexts conj sess)
         sess
         (catch Throwable t
           (swap! context-workers dissoc sess)
           ;; A namespace that failed to open must not leave its started worker running.
           (stop-unused-worker! worker)
           (throw t)))))

(defn ^:no-doc build-context
  "Open one trusted extension namespace and answer its unique name.

   With one argument this is the gateway-wide registration namespace in the
   shared trusted worker. The explicit worker must be a trusted extension worker,
   never a session's sandbox process."
  ([label] (open-context! pyext/shared-key label))
  ([worker label] (open-context! worker label)))

(def ^:private log-levels {"trace" :trace "debug" :debug "info" :info "warn" :warn "error" :error})

(def ^:private notify-levels {"info" :info "success" :success "warn" :warn "error" :error})

(defn- char-count ^long [^String s] (.codePointCount s 0 (.length s)))

(defn- sdk-notice
  "The notice of one `vis.notify` call. An unknown level shows as info. A title, id
   or duration outside the `notification_payload` bounds throws, so the caller sees it."
  [text level title duration-ms notice-id]
  (let [{:keys [title-max-chars notice-id-max-chars] [low high] :duration-ms}
        gateway-contract/notification-limits

        title
        (some-> title
                str
                str/trim
                not-empty)

        notice-id
        (some-> notice-id
                str
                not-empty)]

    (when (and title (> (char-count title) (long title-max-chars)))
      (throw (ex-info (str "vis.notify: title is longer than " title-max-chars " characters")
                      {:error :notify-title :max title-max-chars})))
    (when (and notice-id (> (char-count notice-id) (long notice-id-max-chars)))
      (throw (ex-info
               (str "vis.notify: notice_id is longer than " notice-id-max-chars " characters")
               {:error :notify-notice-id :max notice-id-max-chars})))
    (when (and (some? duration-ms)
               (not (and (integer? duration-ms) (<= (long low) (long duration-ms) (long high)))))
      (throw (ex-info (str "vis.notify: duration_ms must be an integer from " low " to " high)
                      {:error :notify-duration :duration-ms duration-ms})))
    (cond-> {:text (str text) :level (get notify-levels (str level) :info)}
      title
      (assoc :title title)

      duration-ms
      (assoc :duration-ms (long duration-ms))

      notice-id
      (assoc :notice-id notice-id))))

(defn- notice-scope
  "The scope of one `vis.notify` call. Without a scope, a call with a session is a session
   notice and a call without one is global. A session scope without a session throws."
  [scope session-id]
  (let [scope (some-> scope
                      str
                      not-empty)]
    (cond
      (nil? scope) (if session-id "session" "global")
      (not (contains? gateway-contract/notification-scopes scope))
      (throw (ex-info (str "vis.notify: scope must be one of "
                           (str/join ", " (sort gateway-contract/notification-scopes)))
                      {:error :notify-scope :scope scope}))
      (and (= "session" scope) (nil? session-id))
      (throw
        (ex-info
          "vis.notify: scope=\"session\" needs a session; use scope=\"global\" outside a session"
          {:error :notify-scope :scope scope}))
      :else scope)))

;; Notification listeners — fired for each `vis.notify`. The gateway sends the notice to every
;; client of its session, or of every open session when no session is bound.
(defonce ^:private notification-listeners (atom {}))

(defn add-notification-listener!
  "Subscribe `f` to notifications. `f` receives `{:session-id :scope :text :level :extension}`
   and the optional `:title :duration-ms :notice-id`. `:scope` is \"session\" or \"global\";
   `:session-id` is nil for a global notice. Re-registering the same `listener-id` replaces
   the old listener."
  [listener-id f]
  (swap! notification-listeners assoc listener-id f)
  listener-id)

(defn- announce-notification!
  "Give one session notification to every listener. A failing listener is logged."
  [notice]
  (doseq [[id f] @notification-listeners]
    (try (f notice)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::notification-listener-failed
                      :data {:listener id :error (ex-message t)}})))))

(defn sdk-notify!
  "Publish the notification of an SDK caller."
  [owner session-id {:strs [text level title duration_ms notice_id scope]}]
  (let [notice (sdk-notice text level title duration_ms notice_id)
        scope (notice-scope scope session-id)]
    (notifications/notify! (:text notice) :level (:level notice))
    (announce-notification! (assoc notice :scope scope :extension owner
                                  :session-id (when (= "session" scope) session-id))))
  nil)

(def ^:private ^:dynamic *suspended-contexts*
  "Contexts whose Python waits in a `vis.tools` call further up this call chain.

   A context serves one driver call at a time, and a suspended caller keeps its
   turn until the tool returns, so a call back into one of them would never start."
  #{})

(defn- tool-candidates
  "`[python-name ext entry]` for each callable symbol of `session-env`'s active
   extensions, named as `py3` binds it."
  [session-env]
  (let [active (set (map :ext/name
                         (some-> (:active-extensions session-env)
                                 deref)))]
    (for [ext (some-> (:extensions session-env)
                      deref)
          :when (contains? active (:ext/name ext))
          entry (extension/ext-symbols ext)
          :when (and (contains? entry :ext.symbol/fn)
                     (if-let [on? (:config/tool-on? session-env)]
                       (on? session-env ext (:ext.symbol/symbol entry))
                       true))]

      [(env/sym->py-name (extension/symbol-binding ext (:ext.symbol/symbol entry))) ext entry])))

(defn- unknown-tool
  "The refusal for `tool`, naming active tools that share its first name segment."
  [tool names]
  (let [head
        (first (str/split tool #"[._]"))

        similar
        (->> names
             (filter #(str/starts-with? % head))
             sort
             (take 12))]

    (ex-info (str
               "vis.tools: no active tool is named `" tool
               "` in this session"
               (if (seq similar)
                 (str "; similar: " (str/join ", " similar))
                 "; pass the name py3 calls, such as `alias_name` or `alias.method`"))
             {:error :unknown-tool :tool tool})))

(defn ^:no-doc sdk-call-tool!
  "Run the tool `py3` binds as `tool` for a calling extension: a
   symbol by its name, or a handle of a sandbox shim through the
   `:ext.symbol/handles` of its door.

   The call runs in the bound session as the model's call would, with its own
   Activity, and answers deep-stringified data. `sess`, the calling context, is
   marked suspended until the tool returns, so a call back into it is refused."
  [sess tool args kwargs]
  (let [session-env extension/*current-environment*]
    (when-not (some-> (:extensions session-env)
                      deref)
      (throw (ex-info "vis.tools needs a bound Vis session" {:error :session-not-bound})))
    (let [usable (filter (fn [[_ _ entry]]
                           (extension/symbol-active? entry session-env))
                         (tool-candidates session-env))
          ;; A door of a sandbox shim has no name of its own: a block types its handles.
          named (remove (fn [[_ _ entry]]
                          (:ext.symbol/binding entry))
                        usable)
          [ext entry arguments] (or (some (fn [[nm ext entry]]
                                            (when (or (= tool nm)
                                                       (= tool (str (extension/symbol-binding
                                                                      ext (:ext.symbol/symbol entry)))))
                                               [ext entry python-host/call-args]))
                                          named)
                                    (some (fn [[_ ext entry]]
                                            (when-let [handles (:ext.symbol/handles entry)]
                                              (when-let [arguments ((:argv handles) tool)]
                                                [ext entry arguments])))
                                          usable)
                                    (throw (unknown-tool tool (map first named))))
          f (get (extension/wrap-extension ext session-env) (:ext.symbol/symbol entry))]

      (binding [*suspended-contexts* (conj *suspended-contexts* sess)
                 extension/*nested-tool-call?* true]
        (stringify-deep (apply f (arguments (plainify args) (plainify kwargs))))))))

(defn- put!
  "Record host callable `f` under the guest name `n`.

   The names are collected before any of them is installed because the injector
   reads EVERY one at module level: a member installed after the bootstrap ran
   is a `NameError` the extension author cannot explain."
  [g n f]
  (vswap! g assoc n f))

(defn- session-read
  "Run one canonical session read for `vis.<verb>` and answer its public data.
   It is the sandbox read without the `introspection` toggle: extensions are trusted
   code, and the toggle gates only the model's tools."
  [verb read arg]
  (let [env extension/*current-environment*]
    (when-not (and (:session-id env) (:db-info env))
      (throw (ex-info (str "vis." verb " needs a bound Vis session") {:error :session-not-bound})))
    (let [envelope (read env arg)]
      (when-not (:success? envelope)
        (throw (ex-info (str "vis." verb " failed") {:error :session-read-failed})))
      (wire/->wire (:result (extension/stamp-public-result-op envelope))))))

(defn ^:no-doc entry-project-path
  "The project of one extension entry inside `root` (#399): the nearest ancestor
   directory that holds a `.vis` directory, relative to `root`. Returns \"\" for
   `root` itself and nil for an entry outside `root`."
  [entry root]
  (when root
    (let [^java.nio.file.Path root
          (.toPath (.getCanonicalFile (io/file root)))

          ^java.nio.file.Path entry
          (.toPath (.getCanonicalFile (io/file entry)))]

      (when (and (.startsWith entry root) (not= entry root))
        (let [project (paths/nearest-ancestor (fn [^java.nio.file.Path dir]
                                                (or (= dir root)
                                                    (.isDirectory (io/file (.toFile dir) ".vis"))))
                                              (.getParent entry))]
          (if (or (nil? project) (= project root))
            ""
            (str (.relativize root ^java.nio.file.Path project))))))))

(defn ^:no-doc project-root-in
  "Map an extension's project path onto a session root (#399)."
  [root project-path]
  (if (str/blank? project-path) root (str (io/file root project-path))))

(defn- host-refusal
  "A gateway error envelope that the SDK raises as `GatewayError`."
  [status type message]
  {:status status
   :headers {"content-type" "application/json"}
   :content (.encodeToString (java.util.Base64/getEncoder)
                             (.getBytes ^String
                                        (wire/json-str {:error {:type type :message message}})
                                        java.nio.charset.StandardCharsets/UTF_8))})

(defn- created-by?
  "True when extension `ext-name` created session `sid`, as its origin records."
  [db ext-name sid]
  (let [origin (:origin (persistance/db-get-session db sid))]
    (and (= "extension" (get origin "kind")) (= ext-name (get origin "extension")))))

(defn- host-may-change?
  "True when extension `ext-name`, bound to session `bound`, may change session `sid`:
   the bound session itself, a managed child of it, or a session that this extension created."
  [db ext-name bound sid]
  (or (= (str bound) sid)
      (= (str bound)
         (some-> (persistance/db-agent-info db sid)
                 :parent_id
                 str))
      (created-by? db ext-name sid)))

(defonce ^:private host-exchange (atom nil))

(defn install-host-exchange!
  "Install the gateway exchange `(f frame extra)` that serves `__vis_host_request__`.
   The gateway server installs it, because this namespace cannot require the server."
  [f]
  (reset! host-exchange f)
  nil)

(def ^:private host-activities
  "The Activity `[operation label show-start?]` of each change through the host door.
   A read has no Activity of its own: a turn wait polls reads, and the calling tool
   already shows its Activity. A team call reaches progress only: the agent table shows
   the team."
  {[:post "/v1/sessions"] [:vis.sessions.create "Create session" false]
   [:post "/v1/sessions/actions/import"] [:vis.sessions.restore "Restore session" true]
   [:patch "/v1/sessions/:sid"] [:vis.session.update "Update session" false]
   [:delete "/v1/sessions/:sid"] [:vis.session.delete "Delete session" false]
   [:post "/v1/sessions/:sid/attachments"] [:vis.session.attach "Attach file" false]
   [:post "/v1/sessions/:sid/agents"] [:vis.council.spawn "Run subagents" false]
   [:post "/v1/sessions/:sid/agents/run"] [:vis.council.run "Run subagents" false]
   [:post "/v1/sessions/:sid/tasks/:task-id/cancel"] [:vis.task.cancel "Cancel Task" false]
   [:post "/v1/sessions/:sid/tasks/:task-id/acknowledge"] [:vis.task.acknowledge "Acknowledge Task" false]
   [:post "/v1/sessions/:sid/agents/answer"] [:vis.council.answer "Answer subagent" false]
   [:post "/v1/sessions/:sid/agents/deny"] [:vis.council.deny "Deny subagent request" false]
   [:post "/v1/sessions/:sid/agents/extend"] [:vis.council.extend "Extend subagent budget" false]
   [:post "/v1/sessions/:sid/agents/grant"] [:vis.council.grant "Grant files to subagent" false]
   [:post "/v1/sessions/:sid/agents/route"] [:vis.council.route "Route subagent message" false]
   [:post "/v1/sessions/:sid/council/entries"] [:vis.council.publish "Publish to Council" false]
   [:post "/v1/sessions/:sid/council/wake"] [:vis.council.wake "Wake session" false]
   [:post "/v1/sessions/:sid/forks"] [:vis.session.fork "Fork session" false]
   [:patch "/v1/sessions/:sid/model"] [:vis.session.set-model "Set session model" false]
   [:post "/v1/sessions/:sid/turns"] [:vis.session.run "Run session" false]
   [:patch "/v1/sessions/:sid/turns/:tid"] [:vis.turn.update "Update turn" false]
   [:post "/v1/speech"] [:vis.speech.speak "Speak text" true]
   [:delete "/v1/speech/jobs/:job-id"] [:vis.speech.cancel "Cancel speech" false]
   [:post "/v1/speech/model"] [:vis.speech.prepare "Prepare speech model" true]
   [:post "/v1/speech/voices"] [:vis.speech.add-voice "Add voice" false]
   [:patch "/v1/speech/voices/:voice-id"] [:vis.speech.update-voice "Update voice" false]
   [:delete "/v1/speech/voices/:voice-id"] [:vis.speech.remove-voice "Remove voice" false]
   [:post "/v1/voice"] [:vis.voice.transcribe "Transcribe audio" true]
   [:delete "/v1/voice/jobs/:job-id"] [:vis.voice.cancel "Cancel transcription" false]
   [:post "/v1/voice/model"] [:vis.voice.prepare "Prepare transcription model" true]
   [:delete "/v1/sessions/:sid/turns/:tid"] [:vis.turn.delete "Delete turn" false]
   [:post "/v1/sessions/:sid/turns/:tid/cancel"] [:vis.turn.cancel "Cancel turn" false]
   [:delete "/v1/sessions/:sid/views/input/:view-id"] [:vis.hitl.cancel "Cancel hitl" false]
   [:post "/v1/sessions/:sid/bash"] [:vis.bash.start "Start bash" false]
   [:post "/v1/sessions/:sid/bash/:bash-id/input"] [:vis.bash.type "Type bash" false]
   [:post "/v1/sessions/:sid/bash/:bash-id/stop"] [:vis.bash.stop "Stop bash" false]
   [:post "/v1/sessions/:sid/fs/actions/read"] [:vis.fs.read "Read fs" false]
   [:post "/v1/sessions/:sid/fs/actions/read_text"] [:vis.fs.read_text "Read text fs" false]
   [:post "/v1/sessions/:sid/fs/actions/write"] [:vis.fs.write "Write fs" false]
   [:post "/v1/sessions/:sid/fs/actions/list"] [:vis.fs.list "List fs" false]
   [:post "/v1/sessions/:sid/fs/actions/copy"] [:vis.fs.copy "Copy fs" false]
   [:post "/v1/sessions/:sid/fs/actions/move"] [:vis.fs.move "Move fs" false]
   [:post "/v1/sessions/:sid/fs/actions/remove"] [:vis.fs.remove "Remove fs" false]
   [:post "/v1/sessions/:sid/fs/actions/mkdir"] [:vis.fs.mkdir "Mkdir fs" false]
   [:post "/v1/sessions/:sid/fs/actions/stat"] [:vis.fs.stat "Stat fs" false]
   [:post "/v1/sessions/:sid/fs/actions/exists"] [:vis.fs.exists "Exists fs" false]
   [:put "/v1/state/:owner/:key"] [:vis.state.set "Set state" false]
   [:delete "/v1/state/:owner/:key"] [:vis.state.delete "Delete state" false]
   [:post "/v1/state/:owner/actions/clear"] [:vis.state.clear "Clear state" false]
   [:post "/v1/state/:owner/actions/update"] [:vis.state.update "Update state" false]
   [:post "/v1/state/:owner/actions/pop"] [:vis.state.pop "Pop state" false]
   [:post "/v1/secrets/:name/reveal"] [:vis.secrets.reveal "Reveal secrets" false]
   [:delete "/v1/secrets/:name/cache"] [:vis.secrets.forget "Forget secrets" false]
   [:post "/v1/notifications"] [:vis.notify.show "Show notify" false]
   [:post "/v1/apps"] [:vis.view.app-open "App open view" false]
   [:patch "/v1/apps/:view-id"] [:vis.view.app-update "App update view" false]
   [:delete "/v1/apps/:view-id"] [:vis.view.app-close "App close view" false]
   [:post "/v1/apps/:view-id/actions"] [:vis.view.app-action "App action view" false]
   [:post "/v1/apps/:view-id/close"] [:vis.view.app-close "Close app" false]
   [:post "/v1/apps/:view-id/reply"] [:vis.view.app-reply "Reply in app" false]
   [:post "/v1/apps/:view-id/submission"] [:vis.view.app-submission "Read app submission" false]
   [:post "/v1/apps/:view-id/archive"] [:vis.view.app-archive "Archive app" false]
   [:post "/v1/apps/:view-id/validated"] [:vis.view.app-validated "Validate app input" false]
   [:post "/v1/events"] [:vis.events.publish "Publish events" false]
   [:post "/v1/events/subscriptions"] [:vis.events.subscribe "Subscribe events" false]
   [:delete "/v1/events/subscriptions/:subscription-id"] [:vis.events.unsubscribe "Unsubscribe events" false]
   [:post "/v1/sessions/:sid/views/:view-id/actions"] [:vis.view.action "Action view" false]
   [:post "/v1/sessions/:sid/views/input"] [:vis.hitl.ask "Ask hitl" false]
   [:post "/v1/sessions/:sid/views/live"] [:vis.view.open "Open view" false]
   [:patch "/v1/sessions/:sid/views/live/:view-id"] [:vis.view.update "Update view" false]
   [:delete "/v1/sessions/:sid/views/live/:view-id"] [:vis.view.close "Close view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/close"] [:vis.view.close "Close view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/reply"] [:vis.view.reply "Reply in view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/submission"] [:vis.view.submission "Read view submission" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/archive"] [:vis.view.archive "Archive view" false]
   [:post "/v1/sessions/:sid/views/live/:view-id/validated"] [:vis.view.validated "Validate view input" false]})

(defn- host-failure
  "The error message of a refused host `reply`, or nil for a success."
  [{:keys [status content]}]
  (when (>= (long status) 400)
    (or (try (-> (.decode (java.util.Base64/getDecoder) (str content))
                 (String. java.nio.charset.StandardCharsets/UTF_8)
                 (json/read-json :key-fn identity)
                 (get-in ["error" "message"]))
             (catch Exception _ nil))
        (str "The host answered status " status))))

(defn- env-raw-root
  "The workspace root of extension context `env` as the env holds it, or nil."
  [env]
  (if-let [live (:workspace-atom env)]
    (:root @live)
    (or (get-in env [:workspace :root]) (:workspace/root env))))

(defn- env-root
  "The normalized workspace root of extension context `env`, or nil."
  [env]
  (workspace/normalize-root (env-raw-root env)))

(defn- host-request
  "Serve one SDK `frame` for extension `ext-name` through the installed gateway exchange.
   The `:extension` field of the contract operation decides the access:

   - No field: the route is refused.
   - `:background`: any thread may call it.
   - `:created`: a thread that the guest created may call it only in a session that this
     extension created.
   - `:callback`: only an active callback may call it.

   A change also needs [[host-may-change?]]. A new session records this extension as
   origin, and it starts in the bound session's root when the frame gives no root.
   A callback of a global extension has no bound session: it can create a session
   with a `root` and change only the sessions that it created.
   Each change has the Activity of [[host-activities]]."
  [ext-name bound-session frame]
  (let
    [env
     extension/*current-environment*

     bound
     (or (:session-id env) (:session-id bound-session))

     method
     (some-> (get frame "method")
             str/lower-case
             keyword)

     db
     (or (:db-info env)
         (:db-info bound-session)
         ;; Without a bound session, a change checks the origin in the shared store.
         (when (and (nil? bound) (not= :get method))
           (persistance/db-shared-connection! (config/resolve-db-spec))))

     [route {:keys [sid]}]
     (gateway-contract/match-route (get frame "route"))

     access
     (get-in route [:operations method :extension])

     read?
     (= :get method)

     owner-route?
     (true? (get-in route [:operations method "sdk_owner"]))

     create?
     (and (= :post method) (= "/v1/sessions" (:path route)))

     frame
     (let [root (when create? (env-root env))]
       (cond-> frame
         (and root (map? (get frame "body")) (nil? (get-in frame ["body" "root"])))
         (assoc-in ["body" "root"] root)

         (and root (not (contains? frame "body")))
         (assoc "body" {"root" root})))

     local-exchange
     (:host-exchange env)

     exchange
     (if local-exchange (partial local-exchange env method (:path route)) @host-exchange)

     answer
     #(cond
        (nil? exchange) (throw (ex-info "Vis host requests need a running Vis gateway"
                                        {:error :host-exchange-unavailable}))
        (nil? access)
        (host-refusal 403 "forbidden-route" "An extension cannot call this gateway route")
        (and python-host/*guest-thread?* (= :callback access))
        (host-refusal
          403
          "forbidden-route"
          "A thread that the extension created cannot call this route; use an extension callback")
        (and python-host/*guest-thread?*
             (= :created access)
             (not (and sid db (created-by? db ext-name sid))))
        (host-refusal
          403
          "forbidden-session"
          "A thread that the extension created can send turns only in sessions that the extension created")
        (and (not read?)
             (not owner-route?)
             (nil? bound)
             (not sid)
             (not (and create? (not (str/blank? (str (get-in frame ["body" "root"])))))))
        (host-refusal
          403
          "session-not-bound"
          "A change through the host needs a bound Vis session, or a new session with a root")
        (and (or (not read?) owner-route?) sid
              (not (and db (host-may-change? db ext-name bound sid))))
        (host-refusal
          403
          "forbidden-session"
          "An extension can change only its session, its subagents and its own sessions")
        :else (exchange frame
                        (cond-> {}
                           owner-route? (assoc :vis.host/owner ext-name :vis.host/session (some-> bound str))
                           create?
                          (assoc :vis.host/origin
                            (cond-> {"kind" "extension" "extension" ext-name}
                              bound
                              (assoc "session_id" (str bound)))))))]

    (if-let [[operation label show-start?] (get host-activities [method (:path route)])]
      (extension/observe-host-call ext-name operation label show-start? host-failure answer)
      (answer))))

(def ^:dynamic *call-env*
  "Environment variables that `before` op hooks added to the tool call running on
   this thread with `vis.hook.env`, as `{name value}`; a nil value unsets a name.
   `vis.ctx.env.call()` reads it, so the tool can give it to the processes it starts."
  nil)

(defn sdk-call-env
  "Return the hook environment and the session scratch variables for a tool call."
  [environment]
  (merge *call-env* (paths/scratch-env (:session/scratch environment))))

(declare loaded)

(defn- context-extension-name
  "The name of the extension that registered in context `ctx`, else `label`."
  [ctx label]
  (or (some (fn [[_ entry]]
              (when (= ctx (:context entry)) (:ext-name entry)))
            @loaded)
      label))

(defn- callback-env
  "The env of an extension callback that the host starts later: the env at
   registration over `bound-session`, with session `sid` when one is given. Without a
   DB of its own, the callback uses the shared connection."
  [bound-session env sid]
  (let [merged (merge bound-session env)]
    (cond-> merged
      sid
      (assoc :session-id sid)

      (nil? (:db-info merged))
      (assoc :db-info (persistance/db-shared-connection! (config/resolve-db-spec))))))

(defn- call-session
  "The session of the call that runs now, as a string, or nil: the session of the
   current env, else the bound session. A global app has none."
  [bound-session]
  (some-> (or (:session-id extension/*current-environment*) (:session-id bound-session))
          str))

(defn ^:no-doc extension-setting-home-root
  "Capture the root of the registration for calls without a workspace."
  [environment]
  (or (workspace/normalize-root (:workspace/root environment)) (workspace/cwd-root)))

(defn ^:no-doc extension-setting-root
  "Use the live workspace when present, else the root of the registration."
  [home-root]
  (if workspace/*workspace-root* (workspace/cwd-root) home-root))

(defn ^:no-doc resolve-extension-setting
  "Read a setting for the current extension and session. The fallback can be an
   external value that a Python storage callback read in the guest."
  [root project-path label bound-session id default]
  (let [spec
        (toggles/target-toggle-spec root id)

        ;; The door needs no value from external storage, so it calls no `read`.
        rows
        (fn [db target]
          (binding [scoped/*read-external?* false]
            (scoped/settings db target)))

        ;; Only the extension that declares a secret setting reads its value.
        hidden?
        (and (:secret? spec)
             (not= (str (:owner spec)) (str (or (extension/current-extension-id) label))))

        ;; #399: a session or group value that the user set for this session.
        user-choice?
        (fn []
          (let [env
                extension/*current-environment*

                db
                (or (:db-info env) (:db-info bound-session))

                session-id
                (or (:session-id env) (:session-id bound-session))

                target
                (when (and db session-id)
                  (try (scoped/target db "session" (str session-id))
                       (catch clojure.lang.ExceptionInfo _ nil)))]

            (when target
              (some #(and (= id (:id %)) (contains? #{"group" "session"} (:source %)))
                    (rows db target)))))

        ;; #399: an extension of a nested project reads that project's own
        ;; configuration, as a session at that project does. An invocation
        ;; override or a value that the user set for the session still wins.
        nested
        (when (and spec
                   (not (:read-fn spec))
                   ;; A project file sets only the keys that allow the project scope.
                   (contains? (set (:scopes spec)) "project")
                   (not (str/blank? project-path))
                   (not (contains? toggles/*invocation-overrides* id))
                   (not (user-choice?)))
          (let [raw
                (binding [workspace/*workspace-root* (project-root-in root project-path)]
                  (config/load-project-tiers-raw))

                values
                (toggles/with-current-ids (get raw "toggles"))]

            (when (contains? values id) (toggles/wire-value root id (get values id)))))]

    (cond (or (nil? spec) hidden?) default
          ;; #477: `default` is the value that the extension read in its own storage.
          ;; It gets the type of the setting, as in Settings. Else the default applies.
          (:read-fn spec) (get toggles/*invocation-overrides*
                               id
                               (:value (toggles/spec-value spec default) (:default spec)))
          nested (:value nested)
          ;; #380: without a session snapshot, a project extension's setting
          ;; resolves at project scope, as Settings shows it there, vis.yml included.
          (and (not (contains? toggles/*overrides* id))
               (not (identical? spec (toggles/toggle-spec id))))
          (:value (first (filter #(= id (:id %)) (rows nil {:scope "project" :root root}))))
          :else (toggles/value-of root id))))

(defn- host-sync-doors
  "The synchronous `__vis_host_*` callables an extension context receives as `{name fn}`.
   The bootstrap and inert checker derive their members from these bindings.

   `label` is the file's name — used only for log context; durable state lives in
   the `extension_aggregate` table, owned by the running extension's identity
   (see `*state-env*`)."
  [sess label bound-env]
  (let [g
        (volatile! {})

        bound-session
        (select-keys bound-env [:session-id :db-info])

        page-store
        (python-host/session-pages sess)

        page-owner
        #(vector sess (call-session bound-session))

        ;; #380: the project that loaded this extension, for host calls without a binding.
        home-root
        (extension-setting-home-root bound-env)

        ;; #399: this extension's project inside the session root, "" for the root.
        project-path
        (::project-path bound-env)

        session-root
        (fn [api]
          (let [env extension/*current-environment*]
            (when-not (:session-id env)
              (throw (ex-info (str api " needs a bound Vis session") {:error :session-not-bound})))
            (or (env-root env)
                (throw (ex-info (str api " needs a session workspace")
                                {:error :workspace-root-unavailable})))))

        ;; #399: a relative `cwd` of a session-bound shell starts at the project root.
        project-shell-opts
        (fn [opts]
          (let [cwd (str (or (get opts "cwd") ""))]
            (if (and (not (str/blank? project-path))
                     (:session-id extension/*current-environment*)
                     (not (str/starts-with? cwd "~"))
                     (not (.isAbsolute (io/file cwd))))
              (assoc opts
                "cwd" (str (io/file (project-root-in (session-root "vis.shells.start") project-path) cwd)))
              opts)))

        shell-capabilities
        (atom {})

        shell-session
        (fn [] (or (call-session bound-session) sess))

        shell-origin
        (fn [kind]
          (if (call-session bound-session)
            (wire/json-str [kind home-root project-path (or (extension/current-extension-id) label)])
            (str kind ":" sess)))

        shell-env
        (fn [kind] (assoc extension/*current-environment* :session-id (shell-session)
                          :shell-origin (shell-origin kind) :shell-options-fn project-shell-opts))

        admit-shell
        (fn [value origin]
          (if-let [token (get-in value ["__vis_shell_task__" "token"])]
            (let [row (get value "__vis_shell_task__")
                  sid (call-session bound-session)]
              (swap! shell-capabilities assoc token
                     {:session (or sid sess) :task-id (get row "id") :token token
                      :origin origin :id (get-in row ["snapshot" "id"])})
              (cond-> value
                (and sid @host-exchange) (assoc-in ["__vis_shell_task__" "session_id"] sid)))
            value))

        signal-streams (atom {})

        ;; #326: a project extension's setting is known only where its project runs.
        setting-root
        #(extension-setting-root home-root)]

    (put! g
          "__vis_host_contract_problems__"
          (fn [document definition payload]
            (when-not (re-matches #"[a-z][a-z0-9_-]*" document)
              (throw (ex-info "Unknown contract schema" {})))
            (let [value (json/read-json payload :key-fn identity)
                  errors (contract-document/explain-json document definition value)]
              (if errors (contract-document/explain-lines errors value) []))))
    (put! g "__vis_host_setting_declarations__"
          (fn [specs]
            (mapv (fn [spec]
                    (let [storage (select-keys spec ["read" "write"])
                          spec (dissoc (merge {"scopes" toggle-contract/default-scopes} spec)
                                       "read" "write")]
                      (doseq [[rule data] [["setting_storage_callbacks" storage]
                                           ["python_setting_choices" spec]]]
                        (when-let [problems (contract-document/explain-json "toggle" rule data)]
                          (throw (ex-info (str "Invalid setting " (get spec "id") ": "
                                               (contract-document/joined-lines
                                                 (contract-document/explain-lines problems data)))
                                          {:type :settings/invalid-declaration}))))
                      (let [value (cond-> (wire/->engine spec)
                                    (get spec "type") (update :type keyword))]
                        (when-not (toggle-contract/contribution-valid? value)
                          (throw (ex-info (toggle-contract/contribution-message "Invalid setting" value)
                                          {:type :settings/invalid-declaration}))))
                      spec))
                  specs)))
    (put! g "__vis_host_setting__"
          (fn [id default]
            (resolve-extension-setting (setting-root) project-path label bound-session id default)))
    (put! g
          "__vis_host_setting_root__"
          (fn []
            ;; #477: the directory that the host gives to `read` and `write` of a setting.
            (project-root-in (setting-root) project-path)))
    (put! g
          "__vis_host_workspace_root__"
          (fn []
            (session-root "vis.ctx.workspace.root")))
    (put! g
          "__vis_host_workspace_files__"
          (fn []
            ;; #396: one host listing that every language guard of the session shares.
            (workspace/workspace-files (session-root "vis.ctx.workspace.files"))))
    (put! g
          "__vis_host_project_root__"
          (fn []
            (project-root-in (session-root "vis.ctx.project.root") project-path)))
    (put! g
          "__vis_host_python_environment__"
          (fn []
            ;; #379: tools that start project Python follow the project's `python.environment`.
            (if (python-runtime/shared-environment?) "shared" "project")))
    (put! g
          "__vis_host_python_dependency_sync__"
          (fn []
            ;; A prepared environment must not change: py tools then install nothing.
            (python-runtime/dependency-sync)))
    (put! g
          "__vis_host_python_runtime__"
          (fn []
            ;; #479: an extension reaches this Vis's Python without a `PATH` search.
            (python-runtime/locations)))
    (put! g
          "__vis_host_read_session__"
          (fn [target]
            (python-host/guest-display (session-read "read_session" introspection/read-session target))))
    (put! g
          "__vis_host_request__"
          (fn [frame]
            ;; One SDK exchange as JSON in and JSON out: `{status headers content}`.
            (wire/json-str
              (host-request (or (extension/current-extension-id) (context-extension-name sess label))
                             bound-session
                             (json/read-json (str frame) :key-fn identity)))))
    (put! g
          "__vis_host_call_env__"
          (fn [] (sdk-call-env extension/*current-environment*)))
    (put! g "__vis_host_is_detached__"
          (fn [] (and (not python-host/*guest-thread?*) (task/detached?))))
    (put! g
          "__vis_host_tool_call_provider__"
          (fn []
            ;; #507: the served provider of the model tool call that runs now, else nil.
            ;; The bound session is no source: it knows only the selected model. A thread
            ;; that the extension started is no part of the call, so it gets nil.
            (when-not python-host/*guest-thread?*
              extension/*tool-call-provider*)))
    (put! g
          "__vis_host_bound_session__"
          (fn [] (call-session bound-session)))
    (put! g
          "__vis_host_state_get__"
          (fn [k]
            (as-own-extension label #(sdk-state! "state-get" {"key" k}))))
    (put! g
          "__vis_host_state_put__"
          (fn [k v]
            (as-own-extension label #(sdk-state! "state-set" {"key" k "value" v}))))
    (put! g
          "__vis_host_state_del__"
          (fn [k]
            (as-own-extension label #(sdk-state! "state-delete" {"key" k}))))
    (put! g
          "__vis_host_state_keys__"
          (fn []
            (as-own-extension label #(sdk-state! "state-keys" nil))))
    (put! g
          "__vis_host_log__"
          (fn [level msg & _]
            (let [lvl (get log-levels (str level) :info)
                  owner (or (extension/current-extension-id) (context-extension-name sess label))]
              (tel/log! {:level lvl :id ::extension-log :data {:extension owner} :msg (str msg)}))
            nil))
    (put! g
          "__vis_host_notify__"
          (fn [text level title duration-ms notice-id scope]
            (sdk-notify! (or (:ext/name extension/*current-extension*) label)
                         (call-session bound-session)
                         {"text" text "level" level "title" title "duration_ms" duration-ms
                          "notice_id" notice-id "scope" scope})))
    (put! g
          "__vis_host_call_tool__"
          (fn [tool args kwargs]
            (let [tool (str tool)
                  value (sdk-call-tool! sess tool args kwargs)]
              (if (= "bash" tool)
                (admit-shell value "tool")
                (python-host/seal-pages page-store (page-owner)
                  (python-host/guest-display
                    (python-host/page-result tool (python-host/call-args (plainify args) (plainify kwargs)) value)))))))
    (put! g
          "__vis_host_page_call__"
          (fn [request]
            (python-host/page-call
               {:environment extension/*current-environment*
                :language :python
                :session (page-owner)
                :page-store page-store
                :python-tool (fn [tool args] (sdk-call-tool! sess tool args {}))}
               request)))
    (put! g
          "__vis_host_shell__"
          (fn [opts]
            (admit-shell (host-tool-result
                           (shell/task-result
                             (shell/trusted-extension-shell (shell-env "trusted-extension") opts)))
                         (shell-origin "trusted-extension"))))
    (put! g
          "__vis_host_jailed_shell__"
          (fn [opts]
            (admit-shell (host-tool-result
                           (shell/task-result
                             (shell/jailed-shell (shell-env "jailed-extension") opts)))
                         (shell-origin "jailed-extension"))))
    (put! g
          "__vis_host_shell_task__"
          (fn [token op opts]
            (if (= "_task_await_batch" op)
              (let [capabilities @shell-capabilities]
                (mapv (fn [[id _]]
                        (if-let [capability (get capabilities id)]
                          (shell/sdk-task-op capability "await" {"timeout_ms" 0})
                          {"state" "missing"}))
                      opts))
              (if-let [capability (get @shell-capabilities token)]
                (shell/sdk-task-op capability op opts)
                (throw (ex-info "This extension does not own that bash Task." {:op op}))))))
    (put! g
          "__vis_host_request_input__"
          ;; Typed input View pause: one JSON request object in, one JSON
          ;; answer object out. BLOCKS this extension call until the human
          ;; answers, cancels, or the request times out.
          ;;
          ;; A validator is a FUNCTION, so it cannot be part of that JSON:
          ;; `ask()` also hands over `{field name -> how many validators}`
          ;; and one Python callable, which the injector SEALS - what arrives
          ;; here is its marker, and `unseal` makes it callable again - and
          ;; which is re-entered on the SUBMITTING thread when the human
          ;; confirms. Only a field name, an index and the value being judged
          ;; cross, as JSON, so the verdict path has no marshalling surprises.
          (fn [request-json validators-json runner]
            (let [validator
                  (unseal sess runner)

                  run
                  (when (fn? validator)
                    (fn [field-name index value values]
                      (let [verdict (validator [(str field-name) (long index)
                                                (json/write-json-str value)
                                                (json/write-json-str values)])]
                        (when (some? verdict) (json/read-json (str verdict) :key-fn identity)))))]

              (view/request-json! request-json validators-json run))))
    (put! g
          "__vis_host_activity__"
          (fn [blocks]
            (extension/publish-activity! blocks)))
    (put! g
          "__vis_host_live__"
          ;; Pushes return immediately; a timed state read waits for change or close.
          ;; This door makes the extension the owner of the panel views it opens.
          ;; `listener` is the optional sealed `on_event` callable: each
          ;; human event runs it as an extension callback with the view session bound.
          (fn [envelope & [listener]]
            (when (and python-host/*guest-thread?*
                       (= "open"
                          (get (try (json/read-json (str envelope)) (catch Throwable _ nil)) "op")))
              (throw (ex-info (str "A thread that the extension created cannot open a live view;"
                                   " use an extension callback")
                              {:type :vis/forbidden-route})))
            (let [env
                  extension/*current-environment*

                  ;; A registration namespace outside each session has the file as its
                  ;; label, so an app that it opens takes the name of its extension.
                  owner
                  (context-extension-name sess label)

                  f
                  (when (some? listener) (unseal sess listener))

                  callback
                  (when (fn? f)
                    (fn [event sid]
                      (extension/with-context
                        {:ext {:ext/name owner} :env (callback-env bound-session env sid)}
                        (python-host/conveying sess (f [(wire/->wire event)])))))]

              (view/live-json! envelope {:extension owner :context sess :listener callback}))))
    (put! g
          "__vis_host_bus_publish__"
          ;; `vis.bus`: the topics belong to the extension of this namespace, and a
          ;; session signal to the session of the call.
          (fn [topic data-json scope]
            (bus/publish-json! {:owner (context-extension-name sess label)
                                :session (call-session bound-session)}
                               topic
                               (str data-json)
                               (str scope))))
    (put! g
          "__vis_host_bus_subscribe__"
          ;; `listener` is the sealed callable of the subscriber. Each signal runs it as
          ;; an extension callback, like the `on_event` of a live view.
          (fn [pattern listener scope]
            (let [owner (context-extension-name sess label)
                  env extension/*current-environment*
                  f (unseal sess listener)
                  id (promise)]
              (when-not (fn? f)
                (throw (ex-info "vis.bus.subscribe needs a function" {:error :bus-listener})))
              (deliver id
                       (bus/subscribe!
                         {:owner owner
                          :context sess
                          :session (call-session bound-session)
                          :scope (some-> scope
                                         str)}
                         pattern
                         (fn [signal]
                           (extension/with-context
                             {:ext {:ext/name owner} :env (callback-env bound-session env nil)}
                             ;; A callback of this namespace can close the subscription
                             ;; while the signal waits for the namespace. So check again,
                             ;; and no delivery starts after `close()` returns.
                             (with-bus-gate sess true
                               #(python-host/conveying
                                  sess
                                  (when (bus/open? @id)
                                    (f [{"topic" (get signal "topic")
                                         "data_json" (bus/data-json signal)
                                         "scope" (get signal "scope")
                                         "published_at_ms" (get signal "published_at_ms")}]))))))))
              @id)))
    (put! g "__vis_host_stream_open__"
          (fn [path _ query]
            (when-not (= path "/v1/events")
              (throw (ex-info "Unknown extension event stream" {:path path})))
            (let [owner (or (extension/current-extension-id) (context-extension-name sess label))
                  queue (ArrayBlockingQueue. (int (:backlog gateway-contract/bus-limits)))
                  id (bus/subscribe! {:owner owner :context sess :session (call-session bound-session)
                                      :scope (get query "scope")}
                                     (get query "topic")
                                     (fn [signal] (.offer queue signal)))]
              (swap! signal-streams assoc id {:owner owner :queue queue})
              id)))
    (put! g "__vis_host_stream_poll__"
          (fn [id millis]
            (when-let [^ArrayBlockingQueue queue (get-in @signal-streams [id :queue])]
              (if-let [signal (.poll queue (long millis) TimeUnit/MILLISECONDS)]
                [(assoc (dissoc signal "data") "data_json" (bus/data-json signal))]
                []))))
    (put! g "__vis_host_stream_close__"
          (fn [id]
            (let [[before _] (swap-vals! signal-streams dissoc id)]
              (when-let [owner (get-in before [id :owner])]
                (bus/unsubscribe! owner id)))
            nil))
    (put! g
          "__vis_host_bus_unsubscribe__"
          (fn [id]
            (bus/unsubscribe! (context-extension-name sess label) (str id))))
    (put! g
          "__vis_host_reveal_secret__"
          (fn [handle]
            (view/reveal-secret (str handle))))
    (put! g
          "__vis_host_forget_secret__"
          (fn [handle]
            (boolean (view/forget-secret! (str handle)))))
    ;; DECLARED ENV: one JSON list of names in, one JSON object of the values
    ;; the host could resolve out. Backed by `resolve-declared-env`, so an
    ;; undeclared name is unreachable no matter what the extension asks for.
    (put! g
          "__vis_host_declare_env__"
          (fn [names-json]
            (let [names
                  (json/read-json (str names-json) :key-fn identity)

                  resolved
                  (resolve-declared-env names)]

              ;; Log NAMES only -- env values are secrets and never appear in logs.
              (tel/log! {:level :debug
                         :id ::declared-env
                         :data {:ext label
                                :declared (vec (map str (or names [])))
                                :resolved (vec (sort (keys resolved)))}
                         :msg (str "extension '"
                                   label
                                   "' declared env: "
                                   (str/join ", " (sort (keys resolved)))
                                   " resolved")})
              (json/write-json-str resolved))))
    (put! g
          "__vis_host_has_attachment_store__"
          #(boolean (or mpl-capture/*attachment-reader* mpl-capture/*attachment-sink*)))
    (doseq [[n f] (shim-attach/extension-host-doors)]
      (put! g n f))
    @g))

(defn- with-async-doors
  [doors]
  (let [pending (atom {})]
    (assoc doors
        "__vis_host_async_start__"
        (fn [member args]
          (let [door (or (get doors (str "__vis_host_" member "__"))
                         (throw (ex-info "Unknown extension host member" {:member member})))
                id (task/call-id)
                result (future (try {"value" (apply door args)}
                                    (catch Exception ex {"error" (ex-message ex)})))]
            (swap! pending assoc id result)
            id))
        "__vis_host_async_poll__"
        (fn [id]
          (when-let [result (get @pending id)]
            (when (realized? result)
              (swap! pending dissoc id)
              @result)))
        "__vis_host_async_cancel__"
        (fn [id]
          (let [[before _] (swap-vals! pending dissoc id)]
            (when-let [result (get before id)] (future-cancel result)))
          nil))))

(defn ^:no-doc host-doors
  "The sync and async doors of an extension context."
  [sess label bound-env]
  (with-async-doors (host-sync-doors sess label bound-env)))

(defn ^:no-doc bind-host!
  "Install [[host-doors]] into `sess`, so the bootstrap finds every one of them
   at module level."
  ([sess label] (bind-host! sess label nil))
  ([sess label bound-env]
   (python-host/install-sync-tools! sess (host-doors sess label bound-env) install-sync-tool-in!)
   sess))

(defn ^:no-doc bind-test-host!
  "Install the ordinary trusted-extension host, except that a test may not mount a
   live view into the session running those tests. Unit tests supply an in-memory
   host when they need to exercise live envelopes; accidentally reaching this
   callback fails the test at the boundary instead of publishing test work to a
   human channel and filing its record as a conversation artifact."
  [sess label]
  (let [refuse (fn [& _]
                 (throw (ex-info "Live views are not available while running tests; use an in-memory test host"
                                 {:type :vis/test-live-refused})))]
    (python-host/install-sync-tools!
      sess
      (with-async-doors (assoc (host-sync-doors sess label nil) "__vis_host_live__" refuse))
      install-sync-tool-in!))
  sess)

(defn ^:no-doc host-member-names
  "Names from the actual host bindings, without invoking a host operation."
  []
  (sort (keys (host-doors nil nil nil))))

(def ^:no-doc bootstrap-python
  "Bind the shared SDK to this extension namespace and install its callback entry point."
  (str "_vis_door_names = " (json/write-json-str (vec (host-member-names)))
       "\n" (classpath-src "vis-host-python/extension_bootstrap.py")))

(defn ^:no-doc bind-inert-host!
  "Install every host member as a REFUSAL, so the `blockether.vis` module can be BUILT without
   any of it being usable.

   `vis-agent extension check` needs the real module -- it reads the builders and
   the exported names straight out of it -- but a static check runs nobody's side
   effects. A stub that throws is how the checker stays honest about what it did
   not run: a form is judged by the engine on the Clojure side, never by
   executing the extension.

   `overrides` may hand back members by name: the checker binds
   `__vis_host_request_input__` to a judge that normalizes the request and
   settles it `undeliverable`, and `__vis_host_live__` to one that normalizes a
   view and mounts nothing, so a form is judged by asking for it and a view by
   opening it while nobody is asked and nothing is shown."
  ([sess] (bind-inert-host! sess nil))
  ([sess overrides]
   (python-host/install-sync-tools!
     sess
     (into {}
           (map (fn [member]
                  [member
                   (or (get overrides member)
                       (fn [& _]
                         (throw (ex-info
                                  (str "host call " member " is not available while checking")
                                  {:type :vis/extension-check-inert :member member}))))]))
           (host-member-names))
     install-sync-tool-in!)
   sess))

(defonce ^:private loaded
  ;; [project-root canonical-path] -> admitted source, context and extension descriptor
  (atom {}))

(defonce
  ^:private
  ^{:doc
    "`[sandbox-worker-key extension-name]` -> one realized registration in
           the session's separate trusted extension worker. The gateway registry
           never points at these rows; wrappers select them for the owning session."}
  session-contexts
  (atom {}))

(def ^:private ^ThreadLocal unlock-actions
  ;; Thread -> actions that wait until the thread releases `session-contexts`.
  (ThreadLocal.))

(defn- run-unlock-actions!
  "Run the actions that this thread put off while it held `session-contexts`."
  []
  (when-let [^java.util.ArrayList actions (.get unlock-actions)]
    (.remove unlock-actions)
    (doseq [f actions]
      (try (f)
           (catch Throwable t
             (tel/log! {:level :warn
                        :id ::unlock-action-failed
                        :data {:error (ex-message t)}
                        :msg "Python extension cleanup failed"}))))))

(defn- after-session-unlock!
  "Run `f` when this thread does not hold `session-contexts`. Each extension call
   needs that lock, so a view lock, a task or a worker process must not be awaited
   while it is held: one slow close then stops the full gateway."
  [f]
  (if (Thread/holdsLock session-contexts)
    (let [^java.util.ArrayList actions (or (.get unlock-actions)
                                           (let [actions (java.util.ArrayList.)]
                                             (.set unlock-actions actions)
                                             actions))]
      (.add actions f))
    (f))
  nil)

(defmacro ^:private with-session-contexts
  "Hold `session-contexts` for `body`. When the outermost hold ends, run the
   actions that [[after-session-unlock!]] put off."
  [& body]
  `(let [outer?# (not (Thread/holdsLock session-contexts))]
     (try (locking session-contexts ~@body)
          (finally (when outer?# (run-unlock-actions!))))))

(defonce ^:private context-lifecycle
  ;; Context -> snapshot and admitted calls. Guarded by session-contexts.
  (atom {}))

(defn- context-project-root
  "The project directory of the extension of `ctx` inside the session root `root` (#399)."
  [ctx root]
  (project-root-in root (:project-path (get @context-lifecycle ctx))))

(defonce ^:private stale-workers
  ;; Trusted workers whose process still runs code that a reload replaced (#475).
  ;; Guarded by session-contexts.
  (atom #{}))

(declare retire-stale-workers-soon!)

(defonce ^:private loading-snapshots
  ;; Frozen roots retained by active scans, including not-yet-loaded siblings.
  ;; Guarded by session-contexts, like context retirement.
  (atom #{}))

(defonce ^:private context-builds
  ;; [sandbox-worker-key extension-name] -> build reservation, including its snapshot pin.
  ;; Guarded by session-contexts.
  (atom {}))

(defn- delete-tree!
  [^File dir]
  (when (and dir (.exists dir))
    (doseq [^File f (reverse (file-seq dir))]
      (.delete f))))

(defn- delete-unused-snapshot!
  "Remove `snapshot` if no scan, loaded entry, context or build owns it. Call with
   `session-contexts` held."
  [snapshot]
  (when (and snapshot
             (not (contains? @loading-snapshots snapshot))
             (not-any? #(= snapshot (:snapshot %)) (vals @loaded))
             (not-any? #(= snapshot (:snapshot %)) (vals @context-lifecycle))
             (not-any? #(= snapshot (:snapshot %)) (vals @context-builds)))
    (delete-tree! (io/file snapshot))))

(defn- discard-context!
  ([ctx] (discard-context! ctx true))
  ([ctx close-in-worker?]
   (with-session-contexts
     (when ctx
       (let [{:keys [calls snapshot]} (get @context-lifecycle ctx)]
         (if (and close-in-worker? (pos? (long (or calls 0))))
           (swap! context-lifecycle assoc-in [ctx :closing?] true)
           (let [worker (worker-for ctx)
                 ;; A pending namespace was never opened in its worker.
                 opened? (not (pending-context? ctx))]

             (bus/forget-context! ctx)
             (swap! pending-contexts dissoc ctx)
             (swap! live-contexts disj ctx)
             (swap! context-workers dissoc ctx)
             (swap! context-lifecycle dissoc ctx)
             (delete-unused-snapshot! snapshot)
             ;; An owned live view and the Tasks end with the context that made them.
             ;; These wait on view locks, Task owners and worker processes.
             (after-session-unlock!
               (fn []
                 (try (task/sweep! ctx :session-close) (catch Throwable _ nil))
                 (try (view/close-owned-by! ctx) (catch Throwable _ nil))
                 (try (python-host/forget-session! ctx) (catch Throwable _ nil))
                 (when (and close-in-worker? opened? (pyext/worker-live? worker))
                   (try (pyext/close-session! worker ctx) (catch Throwable _ nil)))
                 (when (with-session-contexts (unused-worker? worker))
                   (stop-trusted-worker! worker)))))))))
   nil))

(defn- context-retired?
  "True when `ctx` is closed or closing, so no new call may start in it."
  [ctx]
  (or (not (contains? @live-contexts ctx)) (get-in @context-lifecycle [ctx :closing?])))

(defn- acquire-context!
  [ctx]
  (when (context-retired? ctx)
    (throw (ex-info "Python extension context was retired before the call started"
                    {:type ::context-retired})))
  (swap! context-lifecycle update-in [ctx :calls] (fnil inc 0)))

(defn- release-context!
  [ctx]
  (let [worker (worker-for ctx)]
    (with-session-contexts
      (when (contains? @context-lifecycle ctx)
        (let [state (swap! context-lifecycle update-in [ctx :calls] dec)]
          (when (and (zero? (long (get-in state [ctx :calls]))) (get-in state [ctx :closing?]))
            (discard-context! ctx)))))
    (when (contains? @stale-workers worker) (retire-stale-workers-soon!))))

(defn- release-settled-context!
  "Caller cancellation can precede the guest reply. Keep its lease until the
   worker actually replies or exits, so a reload cannot revoke live callbacks."
  [ctx]
  (let [pending (remove realized? (pyext/pending-replies (worker-for ctx)))]
    (if (seq pending)
      (future (doseq [reply pending]
                @reply)
              (release-context! ctx))
      (release-context! ctx))))

(defn- cached-exec-python
  "Python that executes `source` in the dict that the Python expression `namespace`
   gives. `vis_code` compiles the source once for each worker and keeps the code in
   the bytecode cache (#407).
   The source crosses as JSON text: a Python string literal reads an escaped
   surrogate pair as two characters, while `json.loads` rejoins it. `flags` is a
   Python expression for the compiler flags."
  [source filename flags namespace]
  (str "__import__('vis_runtime').exec_source("
       namespace
       ", __import__('json').loads("
       (python-string-literal (json/write-json-str source))
       "), "
       (python-string-literal filename)
       ", flags="
       flags
       ")"))

(defn- postponed-annotations-python
  "Python that executes extension `source` as if the file began with
   `from __future__ import annotations`. Python 3.14 otherwise defers annotations
   into functions that the SDK does not evaluate, so `doc()` lost every type.
   The runtime owns the source module and closes it with its session."
  [source]
  (str "__vis_load_extension__("
       "__import__('json').loads("
       (python-string-literal (json/write-json-str source))
       "), __file__, "
       "{'__vis_ext_dir__': __vis_ext_dir__, **__import__('json').loads("
       (python-string-literal (json/write-json-str (python-runtime/version-globals)))
       ")})"))

(defn- evaluate-extension!
  "Evaluate admitted extension `source` in the open namespace `ctx`.
   `entry-path` is the canonical source entry file exposed through Python's
   conventional module globals. Returns the sealed registration data."
  [ctx label ^File snap entry-path source packages bound-env]
  (let [frozen-home
        (.getCanonicalPath (.getParentFile snap))

        monitor
        (evaluation-lock ctx)]

    (bind-host! ctx label bound-env)
    (locking monitor
      (extension/with-context
        {:ext {:ext/name label} :env (or bound-env {:workspace/root (workspace/cwd-root)})}
        (python-host/conveying
          ctx
          ;; Drop cached copies of packages that this extension supplies. Keep the shared SDK.
          (exec-in!
            ctx
            (str "import sys as __vis_pathsys__\n"
                 "import os as __vis_pathos__\n"
                 "__vis_extension_label__ = " (python-string-literal label) "\n"
                 "__vis_ext_dir__ = "
                 (python-string-literal (.getCanonicalPath snap))
                 "\n"
                 "__vis_frozen_home__ = "
                 (python-string-literal frozen-home)
                 "\n"
                 "__file__ = "
                 (python-string-literal entry-path)
                 "\n"
                 "__cached__ = None\n"
                 "__vis_source_sha__ = "
                 (python-string-literal (util/sha256-hex source))
                 "\n"
                 "if __vis_ext_dir__ not in __vis_pathsys__.path:\n"
                 "    __vis_pathsys__.path.insert(0, __vis_ext_dir__)\n"
                 "__vis_packages__ = "
                 (python-string-literal (or packages (runtime/packages-dir)))
                 "\nimport package_paths as __vis_package_paths__\n"
                 ;; The site and its .pth path lines follow the extension directory (#226).
                 "__vis_package_paths__.refresh(__vis_packages__, reload=True, at=1)\n"
                 ;; An extension may own a module below `blockether`. The SDK loader fixed
                 ;; `blockether.__path__` before these paths: add their portions after the SDK,
                 ;; and drop the portions of older snapshots.
                 "__vis_ns__ = __vis_pathsys__.modules.get('blockether')\n"
                 "if __vis_ns__ is not None and hasattr(__vis_ns__, '__path__'):\n"
                 "    __vis_ns__.__path__ = __import__('pkgutil').extend_path(\n"
                 "        [__vis_p__ for __vis_p__ in __vis_ns__.__path__\n"
                 "         if not __vis_p__.startswith(__vis_frozen_home__)], 'blockether')\n"
                 "__vis_pathsys__.path[:] = [__vis_p__ for __vis_p__ in __vis_pathsys__.path\n"
                 "                          if not __vis_p__.startswith(__vis_frozen_home__)\n"
                 "                          or __vis_pathos__.path.isdir(__vis_p__)]\n"
                 "for __vis_name__, __vis_mod__ in list(__vis_pathsys__.modules.items()):\n"
                 "    __vis_file__ = getattr(__vis_mod__, '__file__', None) or ''\n"
                 "    __vis_top__ = __vis_pathos__.path.join(__vis_ext_dir__,\n"
                 "                                           __vis_name__.partition('.')[0])\n"
                 "    if (__vis_file__.startswith(__vis_frozen_home__)\n"
                 "            and (__vis_pathos__.path.exists(__vis_top__)\n"
                 "                 or __vis_pathos__.path.exists(__vis_top__ + '.py'))):\n"
                 "        del __vis_pathsys__.modules[__vis_name__]\n"
                 ;; A module that this site provides but another site loaded first must load
                 ;; again from this site: each extension gets the versions that it installed.
                 "__vis_site__ = __vis_pathos__.path.realpath(__vis_packages__)\n"
                 "try:\n"
                 "    __vis_tops__ = {__vis_e__.name.removesuffix('.py')\n"
                 "                    for __vis_e__ in __vis_pathos__.scandir(__vis_site__)\n"
                 "                    if __vis_e__.is_dir() or __vis_e__.name.endswith('.py')}\n"
                 "except OSError:\n"
                 "    __vis_tops__ = set()\n"
                 "for __vis_name__, __vis_mod__ in list(__vis_pathsys__.modules.items()):\n"
                 "    __vis_file__ = getattr(__vis_mod__, '__file__', None) or ''\n"
                 "    if (__vis_file__ and __vis_name__.partition('.')[0] in __vis_tops__\n"
                  "            and __vis_name__ != 'blockether'\n"
                  "            and not __vis_name__.startswith('blockether.vis')\n"
                 "            and not __vis_pathos__.path.realpath(__vis_file__).startswith(\n"
                 "                __vis_site__ + __vis_pathos__.sep)):\n"
                 "        del __vis_pathsys__.modules[__vis_name__]\n"))
          (exec-in! ctx bootstrap-python)
          (exec-in! ctx (postponed-annotations-python source)))))
    (let [sealed (run-in ctx "__vis_registration__()")]
      ;; The load opened every view key that the extension still uses.
      (view/close-unclaimed-stale! label)
      sealed)))

(defn- context-opener
  "The fn that opens pending namespace `ctx` in `worker`. It evaluates the extension.
   When that evaluation registers other data than `sealed`, the namespace closes,
   `stale!` runs and the operation fails."
  [worker ctx label ^File snap entry-path source packages bound-env sealed stale!]
  (fn []
    (try (pyext/trust! worker ctx true)
         (pyext/install-runtime! worker ctx)
         (when-not (= sealed
                      (evaluate-extension! ctx label snap entry-path source packages bound-env))
           (throw (ex-info (str "Python extension " label
                                " registered other data than its saved manifest."
                                " It loads again at the next session or /reload.")
                           {:type ::stale-manifest :file entry-path})))
         (catch Throwable t
           (swap! pending-contexts dissoc ctx)
           (stale!)
           (discard-context! ctx)
           (throw t)))))

(defn- initialize-extension-context!
  "Evaluate admitted extension `source` in a new trusted namespace of `worker`.
   Returns the sealed and the unsealed registration without touching the Clojure
   registry."
  [worker label ^File snap entry-path source packages bound-env]
  (let [ctx (build-context worker label)]
    (swap! context-lifecycle assoc
      ctx
      {:snapshot (.getCanonicalPath snap) :calls 0 :project-path (::project-path bound-env)})
    (try (let [sealed (evaluate-extension! ctx label snap entry-path source packages bound-env)]
           ;; The registry keeps a registration namespace when its worker restarts (#475).
           (when (= worker pyext/shared-key)
             (swap! context-lifecycle assoc-in
               [ctx :reopen]
               (context-opener worker
                               ctx
                               label
                               snap
                               entry-path
                               source
                               packages
                               bound-env
                               sealed
                               (fn []))))
           {:context ctx :sealed sealed :registration (unseal ctx registration-site sealed)})
         (catch Throwable t (discard-context! ctx) (throw t)))))

(defn- deferred-extension-context!
  "Register `sealed`, the saved registration of an admitted extension, under a pending
   namespace of `worker`. The first Python operation in the namespace evaluates the
   extension (#407). When that evaluation registers other data, the namespace closes,
   `stale!` runs and the operation fails. Returns the unsealed registration."
  [worker label ^File snap entry-path source packages bound-env sealed stale!]
  (let [ctx
        (context-name label)

        open
        (context-opener worker ctx label snap entry-path source packages bound-env sealed stale!)]

    (swap! context-workers assoc ctx worker)
    (swap! context-lifecycle assoc
      ctx
      {:snapshot (.getCanonicalPath snap)
       :calls 0
       :project-path (::project-path bound-env)
       :reopen open})
    (swap! pending-contexts assoc ctx open)
    (swap! live-contexts conj ctx)
    {:context ctx :registration (unseal ctx registration-site sealed)}))

(defn- source-entry
  [ext-name source-ctx]
  (some (fn [[_ entry]]
          (when (and (= ext-name (:ext-name entry)) (identical? source-ctx (:context entry)))
            entry))
        @loaded))

(defn- replacement-entry
  "The loaded entry that replaced a retired registration of `ext-name`: the one in
   the calling workspace, else the global one. A session keeps the hooks it had
   before a reload, so its calls must follow the new registration."
  [ext-name env]
  ;; A call without a session env, such as a provider token lookup, uses the bound
  ;; workspace, like the provider registry (#445).
  (let [root (or (workspace/workspace-root env)
                 (workspace/normalize-root workspace/*workspace-root*))]
    (some (fn [scope]
            (some (fn [[_ entry]]
                    (when (and (= ext-name (:ext-name entry)) (= scope (:project-root entry)))
                      entry))
                  @loaded))
          (distinct [root nil]))))

(defn- mark-stale-workers!
  "Mark the trusted workers that ran the code of the `retired` registrations: the worker
   of each opened registration, and the worker of each session that realized one."
  [retired]
  (let [retired (into #{} (remove nil?) retired)]
    (with-session-contexts
      (swap! stale-workers into
        (concat (keep #(when (and (contains? @live-contexts %) (not (pending-context? %)))
                         (worker-for %))
                      retired)
                (keep #(when (retired (:source-context %)) (worker-for (:context %)))
                      (vals @session-contexts)))))))

(defn- worker-busy?
  "True while trusted `worker` runs a call, owes a reply or builds a session context."
  [worker]
  (boolean (or (some (fn [[ctx {:keys [calls]}]]
                       (and (pos? (long (or calls 0))) (= worker (worker-for ctx))))
                     @context-lifecycle)
               (some #(= (:session worker) (first %)) (keys @context-builds))
               (some (complement realized?) (pyext/pending-replies worker)))))

(defn- restart-worker!
  "Stop the process of trusted `worker`, and with it each thread, timer and lock of the
   code that it ran. The processes that it started keep running. A registration namespace
   opens again at its next Python operation. Each other namespace closes, and its session
   builds it again at the next call. Call with `session-contexts` held."
  [worker]
  (binding [pyext/*keep-children?* true]
    (stop-trusted-worker! worker))
  (doseq [ctx (filterv #(and (= worker (worker-for %)) (not (pending-context? %))) @live-contexts)]
    (if-let [reopen (get-in @context-lifecycle [ctx :reopen])]
      ;; The Python that drove an owned live view is gone.
      (do (after-session-unlock! #(view/close-owned-by! ctx))
          (bus/forget-context! ctx)
          (swap! pending-contexts assoc ctx reopen))
      (do (swap! session-contexts #(into {}
                                         (remove (fn [[_ row]]
                                                   (= ctx (:context row))))
                                         %))
          (discard-context! ctx false)))))

(defn- retire-stale-workers!
  "Restart each stale trusted worker that is not busy (#475). A busy worker stays stale,
   and the end of its call tries again. Call with the load lock held, because a load
   evaluates registrations in the shared worker."
  []
  (with-session-contexts
    (doseq [worker
            @stale-workers

            :when (not (worker-busy? worker))]

      (swap! stale-workers disj worker)
      (restart-worker! worker)
      (tel/log! {:level :info
                 :id ::worker-restarted
                 :data {:shared? (= worker pyext/shared-key)}
                 :msg "Restarted a Python extension worker that ran code a reload replaced"}))))

(defn- usable-context
  "The cached session context for `cache-key`, unless a reload replaced its source
   and no call holds it. Call with `session-contexts` held."
  [cache-key source-ctx]
  (when-let [cached (get @session-contexts cache-key)]
    (when (or (identical? source-ctx (:source-context cached))
              (pos? (long (or (get-in @context-lifecycle [(:context cached) :calls]) 0))))
      cached)))

(defn- install-built-context!
  "Publish a built `row` for `cache-key`, unless the session closed during the build."
  [cache-key row]
  (with-session-contexts
    (let [closed?
          (get-in @context-builds [cache-key :closed?])

          old
          (get @session-contexts cache-key)]

      (if (env/with-context-disposal-lock!
            #(when-not (or closed? (env/python-context-disposed? (first cache-key)))
               (swap! session-contexts assoc cache-key row)))
        (do (discard-context! (:context old))
            row)
        (do (discard-context! (:context row) false)
            (throw (ex-info "Python extension session is no longer running" {:type ::session-closed})))))))

(defn- session-context!
  "Answer the session context for `cache-key`, and call `build!` when it is missing.

   The build starts a worker and loads the extension source. It runs outside
   `session-contexts`, so the extensions of one session start in parallel (#396).
   One build runs for each key. Other callers for that key wait for it."
  [cache-key {source-ctx :context :keys [snapshot]} build!]
  (loop []

    (let [[step value] (with-session-contexts
                         (when (or (env/python-context-disposed? (first cache-key))
                                   (pyext/extension-session-closed? (first cache-key)))
                           (throw (ex-info "Python extension session is no longer running"
                                           {:type ::session-closed})))
                         (if-let [cached (usable-context cache-key source-ctx)]
                           [:ready cached]
                           (if-let [build (get @context-builds cache-key)]
                             [:wait (:done build)]
                             (let [done (promise)]
                               (when (and snapshot (not (.isDirectory (io/file snapshot))))
                                 (throw (ex-info "Python extension registration was replaced before the call started"
                                                 {:type ::context-retired})))
                               (swap! context-builds assoc cache-key {:done done :snapshot snapshot})
                               [:build done]))))]
      (case step
        :ready
        value

        :wait
        (do (perf/timed :pyext/context-wait @value) (recur))

        :build
        (try (install-built-context!
               cache-key
               (assoc (perf/timed :pyext/context-build (build!)) :source-context source-ctx))
             (finally (with-session-contexts
                        (swap! context-builds dissoc cache-key)
                        (delete-unused-snapshot! snapshot))
                      (deliver value true)
                      ;; A build kept a stale worker busy; the caller builds again after it.
                      (when (some #(= (first cache-key) (:session %)) @stale-workers)
                        (retire-stale-workers-soon!))))))))

(defn- registration-callables
  "The callables of unsealed `registration` by the `:identity` of their site. Each
   identity occurs once in a registration (#415)."
  [registration]
  (into {}
        (keep #(when-let [site (and (fn? %) (callable-site %))] [(:identity site) %]))
        (tree-seq coll? seq registration)))

(defn- context-builder
  "Build `entry`'s session context in the trusted extension worker of sandbox `worker`.
   The context also holds its callables by identity, so a call does not walk the
   registration."
  [worker ext-name entry env]
  #(let [row
         (initialize-extension-context! (pyext/extension-worker-key worker)
                                        (str ext-name)
                                        (io/file (:snapshot entry))
                                        (:path entry)
                                        (:source entry)
                                        (:packages entry)
                                        (assoc env ::project-path (:project-path entry)))]
     (assoc row :callables (registration-callables (:registration row)))))

(defn- session-callable
  "The callable of session context `local` for the registry callable at `site`.

   A session evaluates the registration in its own environment, and a reload can
   replace it (#415). So only the callable with the same identity answers, at any
   path. From another registration, its twin count and its declaration must also be
   the same. A missing or changed callable fails before guest code runs, with
   `::callable-refused`."
  [ext-name source-ctx site local]
  (let [target
        (get (:callables local) (:identity site))

        other
        (callable-site target)

        ;; One registration can show other docs or another count of twins in another
        ;; environment. So only a registration that replaced the caller's compares them.
        replaced?
        (not (identical? source-ctx (:source-context local)))

        reason
        (cond (or (nil? target) (and replaced? (not= (:twins site) (:twins other)))) :removed
              (and replaced? (not= (:declaration site) (:declaration other))) :changed)]

    (when reason
      (throw (ex-info (str "Python extension `"
                           ext-name
                           (if (= :removed reason)
                             "` has no matching callable in this session. Vis did not run it."
                             (str "` changed this callable in a reload. Vis did not run it."
                                  " Use it again in a new turn.")))
                      {:type ::callable-refused :extension ext-name :reason reason})))
    target))

(def ^:private ^:dynamic *op-hook-source-entry*
  "The admitted registration of an async hook, even if the catalog replaced it."
  nil)

(defn- session-call-target
  "Resolve a registry callable to the invoking session's trusted extension
   worker, never its sandbox. Calls with no worker-backed session use the
   gateway-wide trusted registration namespace."
  [ext-name env source-ctx source-f]
  (let [effective-env
        (or (not-empty env) extension/*current-environment*)

        ;; The sandbox key identifies the owning session; extension code is never
        ;; installed in that process. Its trusted worker is created on demand.
        worker
        (env/python-context effective-env)

        site
        (callable-site source-f)]

    (when (and worker site (not (pyext/worker-live? worker)))
      (throw (ex-info "Python extension session is no longer running" {:type ::session-closed})))
    (cond (and (nil? worker) site (context-retired? source-ctx))
          ;; A call with no session worker, such as a provider token lookup, follows the
          ;; registration that replaced a retired one (#445).
          (if-let [entry (replacement-entry ext-name effective-env)]
            [(:context entry)
             (session-callable ext-name
                               source-ctx
                               site
                               {:source-context (:context entry) :callables (:callables entry)})]
            (throw (ex-info "Python extension registration was replaced before the call started"
                            {:type ::context-retired})))
          (not (and worker site)) [source-ctx source-f]
          :else
          (if-let [entry (or (when (and (= source-ctx (:context *op-hook-source-entry*))
                                         (= ext-name (:ext-name *op-hook-source-entry*)))
                                *op-hook-source-entry*)
                              (source-entry ext-name source-ctx)
                             (replacement-entry ext-name effective-env))]
            (let [local (session-context! [worker ext-name]
                                          entry
                                          (context-builder worker ext-name entry effective-env))]
              [(:context local) (session-callable ext-name source-ctx site local)])
            (throw (ex-info "Python extension registration was replaced before the call started"
                            {:type ::context-retired}))))))

;; Adapters — Python callables wrapped as the Clojure fns the extension
;; registry expects. Every adapter is defensive: a closed context (after
;; `/reload`) or a Python error surfaces as a failure envelope / logged
;; warning, never an unhandled throw into the engine.

(defn- slim-env
  "The read-only env dict Python activation/prompt callables receive.
   Deliberately small and documented — never the raw host env map (which
   carries atoms, contexts and other host-only handles). STRING keys —
   it crosses the strings-only boundary. `cwd` and `workspace_root` name the
   session root; `project_root` names the extension's project in it (#399).
   `session_root` is the value of `vis.ctx.workspace.root()` in this env. It is absent
   where that call fails: without a session or without a session workspace."
  [env ctx]
  (let [root
        (or (workspace/workspace-root env) (workspace/cwd-root))

        session-root
        (when (:session-id env)
          (some-> (env-raw-root env)
                  workspace/workspace-root))]

    (cond-> {"cwd" root
             "workspace_root" root
             "project_root" (context-project-root ctx root)
             "session_id" (some-> (:session-id env)
                                  str)
             "channel" (some-> (:channel env)
                               str)}
      session-root
      (assoc "session_root" session-root))))

(defn- call-py-ext
  "Lease a session-owned context through the complete call, including host cleanup."
  [ext-name env ctx f args]
  (let [effective-env
        (or (not-empty env) extension/*current-environment*)

        [call-ctx call-f worker]
        (loop [attempt 1]
          (let [[target target-f] (session-call-target ext-name effective-env ctx f)
                leased
                (with-session-contexts
                  (when-let [waits-on (cond (contains? *suspended-contexts* target) "vis.tools"
                                            (python-host/serving? target) "host")]
                    (throw (ex-info (str "Extension `" ext-name
                                         "` is waiting on this " waits-on
                                         " call; " "calling back into it would never return")
                                    {:type ::tool-call-cycle :extension ext-name})))
                  ;; A reload can retire the target before this lease. Resolve it again.
                  (try (acquire-context! target)
                       [target target-f (worker-for target)]
                       (catch clojure.lang.ExceptionInfo e
                         (when-not (and (< attempt 3) (= ::context-retired (:type (ex-data e))))
                           (throw e)))))]

            (or leased (recur (inc attempt)))))]

    ;; A hook belongs to its Python extension, not the tool it observes. Only a
    ;; call of a tool of this extension keeps the symbol: its form names the tool.
    (binding [*leased-worker* [call-ctx worker]]
      (try (extension/with-context
             {:ext {:ext/name ext-name}
              :symbol (when (= ext-name (extension/current-extension-id)) extension/*current-symbol*)
              :env effective-env}
             (with-bus-gate call-ctx false
               (fn []
                 (let [call (task/call-id)]
                   (python-host/conveying* call-ctx call
                     (fn []
                       (task/install-interrupt! (pyext/call-interrupter (worker-for call-ctx) call-ctx call))
                       (perf/timed :pyext/call (call-py call-ctx call-f args))))))))
           (catch Throwable t
             ;; A reload must not replay an operation which already ran and failed.
             (throw (ex-info (ex-message t) (assoc (ex-data t) ::call-started true) t)))
           (finally (try (release-settled-context! call-ctx)
                         (catch Throwable _
                           (tel/log! {:level :warn
                                      :id ::context-cleanup-failed
                                      :data {:extension ext-name}}))))))))

(defn- sctx->env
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

(defn- op-hook-coordinates
  [env {:keys [turn iteration call-id started-at-ms ended-at-ms]}]
  (let [session-id (or (:session-id env) (:session-id extension/*current-environment*))]
    (cond-> {}
      session-id (assoc "session_id" (str session-id))
      turn (assoc "turn" turn)
      iteration (assoc "iteration" iteration)
      call-id (assoc "call_id" call-id)
      started-at-ms (assoc "started_at" (/ (double started-at-ms) 1000.0))
      ended-at-ms (assoc "ended_at" (/ (double ended-at-ms) 1000.0)))))

(defn- op-hook-payload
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

(def ^:private ^:dynamic *healing-symbol*
  "True while a healed retry is in flight, so one torn-down context triggers at
   most ONE rebuild + retry instead of recursing through fresh adapters."
  false)

(defn- context-dead?
  "True when `ctx` can no longer run guest code - its session was closed
   underneath callables that were captured over it.

   ASKED of the loader, not of the interpreter. A session is a NAME in the one
   embedded interpreter, and a name nobody knows is not an error there - it is a
   fresh empty namespace, which would answer every later call with `NameError`
   instead of saying the extension is gone. So the opener keeps the set: a name
   this namespace has closed is dead, and an ordinary Python error leaves the
   session alive, so it never triggers healing."
  [ctx]
  (or (nil? ctx) (not (contains? @live-contexts ctx))))

(declare live-symbol-fn)

(defn- tool-adapter
  "Observed-tool fn for one Python-backed symbol. Return value = success
   payload; a raised Python exception = failure envelope (message + trace
   via `normalize-error`) - Python authors never construct envelopes.

   SELF-HEALING (issue #103): a sandbox binding - and every cached session env
   row - captures THIS closure over the context that was alive at load time. A
   `/reload` (or any other rebuild) closes that context, and nothing re-binds
   the already-captured fns, so every later call died until the whole session
   was restarted. On a failure we ASK the context whether it is still alive
   (`context-dead?`); only when it is gone do we re-resolve the freshest fn for
   `[ext-name sym]` - rebuilding the file's context when the registry itself is
   stale - and retry the call ONCE. A live context means a genuine Python error,
   which stays a plain failure envelope."
  [ext-name sym ctx pyfn]
  (fn [& args]
    (let [argv (vec args)]
      (try (extension/success {:result (call-py-ext ext-name nil ctx pyfn argv)})
           (catch Throwable t
             (when (:vis/task-cancelled (ex-data t)) (throw t))
             (if-let [fresh (and (not *healing-symbol*)
                                 (not (::call-started (ex-data t)))
                                 ;; A reload removed or changed a refused callable (#415).
                                 ;; Its name must not run the new version in its place.
                                 (not= ::callable-refused (:type (ex-data t)))
                                 (context-dead? ctx)
                                 (live-symbol-fn ext-name sym ctx))]
               (binding [*healing-symbol* true]
                 (apply fresh argv))
               (extension/failure
                 {:result nil :throwable t :metadata {:extension ext-name :tool (str sym)}})))))))

(defn- activation-adapter
  [ext-name ctx pyfn]
  (fn [env]
    (try (boolean (call-py-ext ext-name env ctx pyfn [(slim-env env ctx)]))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::activation-failed
                      :data {:extension ext-name :error (ex-message t)}})
           false))))

(defn- prompt-adapter
  [ext-name ctx pyfn]
  (fn [env]
    (try (let [r (call-py-ext ext-name env ctx pyfn [(slim-env env ctx)])]
           (when (string? r) r))
         (catch Throwable t
           (tel/log!
             {:level :warn :id ::prompt-failed :data {:extension ext-name :error (ex-message t)}})
           nil))))

(defn- planned-stop?
  "True when `t` only says that Vis stopped the worker or retired the context of a
   call on purpose: for example, a failed block retires the session worker to discard
   its changes. The next call runs in a new worker, so this is not a fault."
  [t]
  (or (worker-peer/lifecycle-stop? t)
      (boolean (some #(#{::context-retired ::env/context-retired} (:type (ex-data %)))
                     (take-while some? (iterate ex-cause t))))))

(defn- log-callback-failure!
  "Log the failure `t` of an extension callback with `id` and `data`. A planned stop
   (see [[planned-stop?]]) is logged at debug level, every other failure as a warning."
  [id data t]
  (tel/log! {:level (if (planned-stop? t) :debug :warn)
             :id id
             :data (assoc data :error (extension/callback-error t))}))

(defn- ctx-adapter
  "`:ext/ctx-fn` for a Python `vis.Extension(ctx=...)` callable. Runs per turn
   during ctx render: hands the Python fn the `slim-env` dict and folds the
   dict it returns into the model's `session` bag (deep-merged with every
   other extension's slice). The returned map MUST be STRING-keyed all the way
   down — the same contract as a Clojure `:ext/ctx-fn` (Python dict keys are
   strings, so this holds naturally). Non-map / error => empty contribution;
   bad optional context never blocks a turn."
  [ext-name ctx pyfn]
  (fn [env]
    (try (let [r (call-py-ext ext-name env ctx pyfn [(slim-env env ctx)])]
           (if (map? r) (plainify r) {}))
         (catch Throwable t
           (log-callback-failure! ::ctx-failed {:extension ext-name} t)
           {}))))

(defn- py-result->slash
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

(defn- app-hook-adapter
  "`:ext/app-hook-fn` for the `app_hook` callable that `extension_bootstrap.py` adds to
   each registration. Vis calls it in the session of an app of the extension. The
   callable receives `{'hook', 'key', 'view_id', 'session_id', 'workspace_root',
   'project_root'}`: it finds the function that `hook` names in the loaded code and
   calls it with the other keys. Its return is ignored. An error goes to the caller."
  [ext-name ctx pyfn]
  (fn [env {:keys [key view-id hook]}]
    (let [{:strs [workspace_root project_root session_id]} (slim-env env ctx)]
      (call-py-ext ext-name
                   env
                   ctx
                   pyfn
                   [{"hook" (str hook)
                     "key" (str key)
                     "view_id" (str view-id)
                     "session_id" session_id
                     "workspace_root" workspace_root
                     "project_root" project_root}])
      nil)))

(defn- slash-adapter
  "`:slash/run-fn` for one `vis.SlashCommand(...)` entry. The Python callable
   receives `{'channel', 'args', 'raw', 'session_id', 'workspace_root',
   'project_root'}` and returns `vis.slash.ok(...)` / `vis.slash.error(...)` (or a plain string / None)."
  [ext-name ctx pyfn]
  (fn [sctx]
    ;; The payload crosses INTO Python (string keys); the response crossed
    ;; BACK via `->clj` (string keys as well).
    (let [env
          (sctx->env sctx)

          {:strs [workspace_root project_root]}
          (slim-env env ctx)

          payload
          {"channel" (some-> (:channel/id sctx)
                             name)
           "args" (mapv str (:command/argv sctx))
           "raw" (str (:command/raw sctx))
           "session_id" (some-> (:session/id sctx)
                                str)
           "workspace_root" workspace_root
           "project_root" project_root}

          res
          (call-py-ext ext-name env ctx pyfn [payload])]

      (py-result->slash ext-name res))))

(defn- automation-adapter
  "The `:run` fn of one `vis.Automation(...)` entry. The runner calls it in the
   session of the run with `env` and the run payload. The Python callable receives
   that payload with `workspace_root` and `project_root`, and its raw return comes
   back: None, a text, `vis.slash.ok(...)` or `vis.slash.error(...)`."
  [ext-name ctx pyfn]
  (fn [env payload]
    (let [{:strs [workspace_root project_root]} (slim-env env ctx)]
      (call-py-ext ext-name
                   env
                   ctx
                   pyfn
                   [(assoc payload
                      "workspace_root" workspace_root
                      "project_root" project_root)]))))

(defn- ->automation-spec
  [ext-name ctx spec]
  {:key (str (get spec "key"))
   :name (str (or (get spec "name") (get spec "key")))
   :doc (str (get spec "doc"))
   :triggers (vec (get spec "triggers"))
   :session (if (= "persistent" (get spec "session")) "persistent" "temporary")
   :push (not (false? (get spec "push")))
   :enabled (not (false? (get spec "enabled")))
   :run (automation-adapter ext-name ctx (get spec "run"))})

(defn- keybinding-adapter
  "`:run-fn` for one `vis.Keybinding(run=...)` entry. The gateway calls it inside the
   session's extension context with `{:key :group :channel}`. The Python callable
   receives `{'key', 'group', 'channel', 'session_id', 'workspace_root',
   'project_root'}`. Its return reads like a slash command's: None, a text,
   `vis.slash.ok(...)` or `vis.slash.error(...)`; None gives no title. Returns the wire
   `keybinding_run_result`."
  [ext-name ctx pyfn]
  (fn [{:keys [key group channel]}]
    (let [env
          extension/*current-environment*

          {:strs [workspace_root project_root session_id]}
          (slim-env env ctx)

          res
          (call-py-ext ext-name
                       env
                       ctx
                       pyfn
                       [{"key" (str key)
                         "group" (some-> group
                                         str)
                         "channel" (some-> channel
                                           name)
                         "session_id" session_id
                         "workspace_root" workspace_root
                         "project_root" project_root}])

          ;; None shows nothing: the function tells the person with vis.notify.
          {:slash/keys [status title body]}
          (if (nil? res) {:slash/status :ok} (py-result->slash ext-name res))]

      (cond-> {"status" (name status)}
        title
        (assoc "title" title)

        body
        (assoc "body" body)))))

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

(defn- guard-adapter
  "Python `phase='before'` hook -> a host :around op hook. The callable
   receives `{'op', 'args'}`, plus `'preview'` (`{'path', 'before', 'after'}`)
   when the op can show what it would write. Returning `vis.hook.block(reason)`
   refuses the op with a failure envelope the model reads; its `hint`, when
   given, replaces the advice to ask the user. None allows it; `vis.hook.repair`
   submits source to the patch repair contract before the patch writes, and
   `vis.hook.env` allows it with more variables in `*call-env*`.
   A hook error fails OPEN (op runs) — a broken guard must not brick the
   loop."
  [ext-name ctx pyfn]
  (fn [env op-kw args next-fn]
    (let [preview
          (op-preview env op-kw args)

          payload
          (cond-> (merge (op-hook-payload op-kw args)
                          (op-hook-coordinates env extension/*op-hook-context*))
            preview
            (assoc "preview" (stringify-deep preview)))

          res
          (try (call-py-ext ext-name env ctx pyfn [payload])
               (catch Throwable t
                 (log-callback-failure! ::op-hook-failed {:extension ext-name :op op-kw} t)
                 nil))]

      (cond (and (map? res) (= "block" (get res "marker")))
            (let [hint (get res "hint")]
              (extension/failure
                {:result nil
                 :error {:message (str (or (get res "reason") "Blocked by a Python extension hook"))
                         :hint (if (util/non-blank-string? hint)
                                 (str hint " Blocked by the '" ext-name "' Python extension.")
                                 (str "Blocked by the '"
                                      ext-name
                                      "' Python extension. Ask the user before retrying."))}}))
            (and (map? res) (= "repair" (get res "marker")))
            (run-repaired-op env op-kw args preview res next-fn)
            (and (map? res) (= "env" (get res "marker")))
            (binding [*call-env* (merge *call-env*
                                        (update-vals (get res "env")
                                                     #(some-> %
                                                              str)))]
              (next-fn args))
            :else (next-fn args)))))

(defn- gate-adapter
  "Python hook on a GATE op -> a host `:gate` hook. The callable receives that
   gate's own ctx, string-keyed (for `fs_access`: `{'operation', 'path'}`);
   returning `vis.hook.block(reason)` REFUSES with that sentence and returning None
   allows.

   A hook error fails CLOSED — the opposite of `guard-adapter` — because a
   boundary that opens when its guard breaks is not a boundary. That asymmetry is
   the whole reason a gate is its own shape."
  [ext-name ctx pyfn]
  (fn [env op-kw gate-ctx]
    (try (let [payload
               (reduce-kv (fn [m k v]
                            (assoc m (name k) (str v)))
                          {}
                          gate-ctx)

               payload
               (merge payload {"op" (op-name op-kw) "args" []}
                      (op-hook-coordinates env extension/*op-hook-context*))

               res
               (call-py-ext ext-name env ctx pyfn [payload])]

           (when (and (map? res) (= "block" (get res "marker")))
             {:reason (str (or (get res "reason")
                               (str "Refused by the '" ext-name "' extension.")))}))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::gate-hook-failed
                      :data {:extension ext-name :op op-kw :error (ex-message t)}})
           {:reason (str "the '" ext-name
                         "' extension's " (name op-kw)
                         " guard failed, and a boundary fails closed: " (ex-message t))}))))

(defonce ^:private op-hook-workers (atom {}))

(defn- hook-worker
  [ext-name on-stopped]
  (let [factory (reify ThreadFactory
                  (newThread [_ task]
                    (doto (Thread. ^Runnable task (str "vis-op-hook-" ext-name))
                      (.setDaemon true))))]
    (proxy [ThreadPoolExecutor] [1 1 0 TimeUnit/MILLISECONDS
                                 (ArrayBlockingQueue. 256) factory (ThreadPoolExecutor$AbortPolicy.)]
      (terminated [] (on-stopped)))))

(defn- enqueue-op-hook!
  [ext-name ctx env op-kw args result pyfn after?]
  (let [env (or (not-empty env) extension/*current-environment*)
        coordinates (op-hook-coordinates env extension/*op-hook-context*)
        call-env *call-env*
        job (fn [source]
              (try (binding [*op-hook-source-entry* source
                             *call-env* call-env]
                     (let [event (if after?
                                   (op-hook-payload op-kw args (:result result))
                                   (op-hook-payload op-kw args))]
                       (call-py-ext ext-name env ctx pyfn [(merge event coordinates)])))
                   (catch Throwable t
                     (log-callback-failure! ::op-hook-failed
                                            {:extension ext-name :op op-kw :async? true}
                                            t))))
        dropped? (locking op-hook-workers
                   (when (and (contains? @live-contexts ctx)
                              (not (context-retired? ctx)))
                     (let [[worker burst source closed?]
                           (or (get @op-hook-workers ctx)
                               (when-let [source (source-entry ext-name ctx)]
                                 (let [row [(hook-worker ext-name
                                                         #(do (discard-context! ctx)
                                                              (swap! op-hook-workers dissoc ctx)))
                                            (volatile! false) source]]
                                   (swap! op-hook-workers assoc ctx row)
                                   row)))]
                       (when (and worker (not closed?))
                         (try (.execute ^ThreadPoolExecutor worker ^Runnable #(job source))
                              (vreset! burst false)
                              (catch java.util.concurrent.RejectedExecutionException _
                                (when-not @burst (vreset! burst true))))))))]
    (when dropped?
      (tel/log! {:level :warn
                 :id ::op-hook-dropped
                 :data {:extension ext-name :op op-kw :async? true}}))))

(defn- async-before-adapter
  [ext-name ctx pyfn]
  (fn [env op-kw args]
    (enqueue-op-hook! ext-name ctx env op-kw args nil pyfn false)
    args))

(defn- after-adapter
  "Observe an operation result without changing it."
  [ext-name ctx pyfn async?]
  (fn [env op-kw args result]
    (if async?
      (enqueue-op-hook! ext-name ctx env op-kw args result pyfn true)
      (try (call-py-ext ext-name env ctx pyfn
                       [(merge (op-hook-payload op-kw args (:result result))
                               (op-hook-coordinates env extension/*op-hook-context*))])
           (catch Throwable t
             (log-callback-failure! ::op-hook-failed {:extension ext-name :op op-kw} t))))
    result))

(defn- network-filter-adapter
  "Python `vis.NetworkFilter(fn)` -> a host egress network filter `(fn [ctx])`.
   Fires at BOTH phases: the callable receives the decrypted request
   `{'phase','method','host','path','headers'}` on the way out and the upstream
   response `{'phase','method','host','path','status','headers'}` on the way back
   (`'phase'` distinguishes them). Returning `vis.hook.block(reason)` DENIES (a denied
   response yields a 403 instead of the body), returning None allows it.
   FAIL-CLOSED: a hook error DENIES (a security filter must never fail open)."
  [ext-name ctx pyfn]
  (fn [c]
    (let [pyctx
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
          (try (call-py-ext ext-name nil ctx pyfn [pyctx])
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

;; Registration dict -> extension spec

(defn- symbol-name
  "The exact public sandbox name declared by the Python author."
  [spec]
  (clojure.core/symbol (str (get spec "name"))))

(defn- ->symbol-entry
  "Turn one Python callable registration into an ordinary observed tool entry."
  [ext-name ctx sym spec]
  (assoc (extension/python-symbol-entry sym spec (tool-adapter ext-name sym ctx (get spec "fn")))
         :ext.symbol/python-task? true
          :ext.symbol/detachable? (not= false (get spec "detachable"))))

(defn- ->symbol-entries
  "Expand a flat function or an object namespace into registry tool entries."
  [ext-name ctx spec]
  (if (= "namespace" (str (get spec "marker")))
    (let [namespace-name (str (get spec "name"))]
      (mapv (fn [method-spec]
              (->symbol-entry ext-name
                              ctx
                              (clojure.core/symbol
                                (str namespace-name "." (get method-spec "name")))
                              method-spec))
            (get spec "methods")))
    [(->symbol-entry ext-name ctx (symbol-name spec) spec)]))

(defn- ->slash-spec
  [ext-name ctx spec]
  (let [doc
        (get spec "doc")

        usage
        (get spec "usage")]

    (cond-> {:slash/name (str (get spec "name"))
             :slash/run-fn (slash-adapter ext-name ctx (get spec "run"))}
      (string? doc)
      (assoc :slash/doc doc)

      (string? usage)
      (assoc :slash/usage usage)

      (true? (get spec "saveable"))
      (assoc :slash/saveable? true))))

(defn- ->op-hook-entries
  [ext-name ctx spec]
  (let [before? (= "before" (get spec "phase"))
        async? (true? (get spec "is_async"))
        pyfn (get spec "fn")]
    (mapv (fn [op]
            (if-let [gate-kw (extension/gate-op op)]
              (do (when async?
                    (throw (ex-info "An operation gate cannot run asynchronously" {:op op})))
                  {:op gate-kw :phase :gate :fn (gate-adapter ext-name ctx pyfn)})
              (cond (not before?)
                    {:op (keyword op) :phase :after :fn (after-adapter ext-name ctx pyfn async?)}
                    async?
                    {:op (keyword op) :phase :before :fn (async-before-adapter ext-name ctx pyfn)}
                    :else
                    {:op (keyword op) :phase :around :fn (guard-adapter ext-name ctx pyfn)})))
          (get spec "ops"))))

;; ── Providers: DECODED against a declared shape, never walked ────────────────
;; A typed `vis.Provider(...)` declaration -> a canonical provider descriptor entry, and a
;; provider CALLABLE's return -> the map the host schema behind it already
;; declares. There is ONE mechanism: `decode`, driven by a per-contract table of
;; engine key -> the coercion that key's spec demands (`token-fields`,
;; `status-fields`, `limits-fields`, `preset-fields`). A key the table does not
;; name keeps its Python spelling through `wire/engine-key` — the gateway's own
;; `wire-key` inverse, so this namespace owns no second spelling rule — and its
;; VALUE UNTOUCHED.
;;
;; Nothing recurses into data we did not declare. That is the whole point: an
;; author's `llm_headers` / `extra_body` reach svar exactly as written, in the
;; same string-keyed shape a Clojure provider returns
;; (`catalog/agent-initiator-headers` answers `{"X-Initiator" "agent"}`), and
;; a key nobody declared can never be re-typed behind the author's back — which
;; is how `is_unlimited` once became `:unlimited?` and made every Python limits
;; report fail `provider-limits/::limit-row`.
;;
;; base-url/api-style/default-models in `:preset` flow through
;; `catalog/base-url` into svar's router, so a pure-Python provider
;; actually serves model calls once the user configures it.

(defn- as-str [v] (when (some? v) (str v)))

(defn- as-kw [v] (when (some? v) (clojure.core/keyword (str v))))

(defn- as-bool [v] (when (some? v) (boolean v)))

(defn- as-flag
  "A DECLARED Python boolean: true only when the author actually wrote `True`.

   Never truthiness. The value arrives as JSON, so anything that is not a real
   boolean - a string, a dict, a sealed callable - declared nothing."
  [v]
  (boolean (and (boolean? v) v)))

(defn- as-long [v] (when (number? v) (long v)))

(defn- as-num [v] (when (number? v) v))

(defn- as-strs [v] (when (sequential? v) (mapv str v)))

(defn- decode
  "Decode ONE map against `fields` (engine key -> 1-arg coercion). Every key is
   named through `wire/engine-key`; a key `fields` declares is coerced, and every
   other entry's value passes through as-is. One level, by declaration — this is
   deliberately not a walker."
  [fields m]
  (when (map? m)
    (reduce-kv (fn [acc k v]
                 (let [kk
                       (wire/engine-key k)

                       f
                       (get fields kk)]

                   (assoc acc kk (if f (f v) v))))
               {}
               (into {} m))))

(defn- decoder
  "`fields` as a coercion, for a declared SUBMAP."
  [fields]
  (fn [v]
    (decode fields v)))

(defn- decoder-rows
  "`fields` as a coercion, for a declared vector of submaps."
  [fields]
  (fn [v]
    (when (sequential? v) (mapv (decoder fields) v))))

(defn- decoded-result
  "A provider callable's return: decoded when it is a map, untouched otherwise
   (`get_token_fn` may answer a bare token string, `detect_fn` a credential)."
  [fields v]
  (if (map? v) (decode fields v) v))

(defn- as-api-style
  "A provider's wire dialect - in a `preset`, or in the credential a
   `get_token_fn` issues - resolved through the ONE vocabulary
   (`config-validation/api-style-aliases`) and REFUSED when it names no dialect.

   svar `case`s the api-style and every value it does not recognise falls
   through to `/chat/completions`, so keywordizing the author's string verbatim
   made `\"openai_responses\"` mean chat completions — a Responses endpoint served
   on the wrong wire, silently. Forgiving on every accepted spelling, loud on
   anything else."
  [v]
  (when (some? v)
    (let [raw (str v)]
      (or (config-validation/normalize-api-style raw)
          (throw (ex-info (str "provider api_style " (wire/json-str raw)
                               " names no wire dialect - use one of "
                               (str/join ", " config-validation/api-style-values))
                          {:api-style raw :accepted config-validation/api-style-values}))))))

(def ^:private token-fields
  "`get_token_fn` / `refresh_token_fn` / `detect_fn` -> the credential map
   `config/->svar-provider` and `loop/hydrate-provider-credentials` destructure.
   `api-style` is the wire the ISSUED endpoint speaks, checked exactly like a
   preset's: an extension that mints its own `api_url` is the only thing that
   knows the dialect, and a config `api_style` still wins over it.
   `llm-headers` is deliberately NOT declared: a header map is string-keyed on
   the wire and stays exactly as the author wrote it."
  {:token as-str :api-url as-str :responses-path as-str :api-style as-api-style :source as-kw})

(def ^:private status-fields
  "`status_fn` -> the shared connection verdict (`providers/safe-provider-status`,
   the status dot, the status dialog, routing)."
  {:is-authenticated as-bool
   :error as-str
   :source as-kw
   :provider-id as-kw
   :status as-kw
   :base-url as-str
   :label as-str
   :config-path as-str})

(def ^:private window-fields
  "`provider-limits/::window`."
  {:kind as-kw :unit as-kw :size as-long :resets-at-ms as-long})

(def ^:private limit-row-fields
  "`provider-limits/::limit-row`, key for key."
  {:id as-kw
   :label as-str
   :scope as-kw
   :kind as-kw
   :precision as-kw
   :source as-kw
   :is-unlimited as-bool
   :subject (decoder {})
   :window (decoder window-fields)
   :used as-num
   :limit as-num
   :remaining as-num
   :note as-str})

(def ^:private limits-fields
  "`limits_fn` -> `provider-limits/::report`. The host backfills the rest."
  {:provider-id as-kw
   :status as-kw
   :fetched-at-ms as-long
   :static (decoder {:rpm as-long :tpm as-long})
   :dynamic (decoder {:limits (decoder-rows limit-row-fields) :note as-str})
   :error (decoder {:type as-kw :message as-str :data (decoder {})})})

(def ^:private preset-fields
  "The preset keys the host owns. ONE spelling per key: a Python author writes
   snake_case, the same as every other wire surface. Every OTHER preset key —
   `extra_body`, `responses_path`, `context`, `llm_headers` — is named and passed
   through verbatim, exactly the extra preset keys
   `catalog/template` merges over svar's catalog for a first-party
   provider."
  {:base-url as-str :api-style as-api-style :default-models as-strs :is-hidden as-bool})

(defn- call-not-started?
  "True when `t` stopped a call before guest code ran: the context was retired, the
   session closed, or a reload removed or changed the callable."
  [t]
  (let [data (ex-data t)]
    (and (not (::call-started data))
         (contains? #{::context-retired ::session-closed ::callable-refused} (:type data)))))

(defn- provider-fn-adapter
  "Wrap a Python provider callable as a Clojure provider fn. Args marshal in; the
   result is plainified and DECODED against `fields`, the shape that slot's host
   schema declares. A raised Python error is logged and surfaces as nil so a
   broken provider fn never bricks router build / auth.

   A `credential?` callable that did not start gave no credential verdict. It throws
   `:provider/credential-unavailable`, so Vis does not start a sign-in for it (#445)."
  [ext-name ctx pyfn fields credential?]
  (fn [& args]
    (try (decoded-result fields (plainify (call-py-ext ext-name nil ctx pyfn (vec args))))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           (when (and credential? (call-not-started? t))
             (throw (ex-info (str "Python extension `" ext-name
                                  "` could not read its provider credential: " (ex-message t))
                             {:type :provider/credential-unavailable :extension ext-name}
                             t)))
           nil))))

(def ^:private auth-success-results
  ;; The silent-success signals the TUI/CLI recognize (channel_tui provider.clj,
  ;; `auth-fn-success-results`): coerce a Python string return to its keyword so
  ;; the "success is silent" rule fires. Bounded map — no keyword minting from
  ;; arbitrary data.
  {"ok" :ok "already-authenticated" :already-authenticated "authenticated" :authenticated})

(defn- auth-fn-adapter
  "Wrap a Python `auth(printer)` callable as `:provider/auth-fn`. The host hands
   in a Clojure `print!` fn; it is marshalled INTO Python as a callable the
   extension invokes to emit one instruction line. The return coerces a
   success-signal string to its keyword (so the silent-success path matches),
   passes `True`/`None` through, and leaves anything else as-is. A raised Python
   error propagates — the caller (TUI/CLI) frames it as an auth failure."
  [ext-name ctx pyfn]
  (fn [print!]
    (let [printer
          (fn [line]
            (print! (str line))
            nil)

          r
          (call-py-ext ext-name nil ctx pyfn [printer])]

      (if (string? r) (get auth-success-results r r) r))))

(defn- auth-prompt-fn-adapter
  "Wrap a Python `auth_prompt()` callable as `:provider/auth-prompt-fn` —
   `() -> guidance lines` shown in the API-key dialog body. Result coerces to a
   vector of strings (a bare string becomes a one-line vector); anything else,
   or an error, yields nil so a broken prompt never blocks the dialog."
  [ext-name ctx pyfn]
  (fn []
    (try (let [r (call-py-ext ext-name nil ctx pyfn [])]
           (cond (sequential? r) (mapv str r)
                 (string? r) [r]
                 :else nil))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           nil))))

(defn- as-pricing
  "A model row's DECLARED `pricing`: rates in USD per 1M tokens, keyed like svar's
   price table (`input_over_100k` -> `:input-over-100k`). The nested keys take the same
   `wire/engine-key` inverse as the row, because `decode` walks one level only and
   svar's `tier-rate` reads keyword keys. A rate that is not a non-negative number is
   REFUSED: a price that silently reads as zero hides the real cost of every turn."
  [v]
  (when (some? v)
    (when-not (map? v)
      (throw (ex-info (str "provider model pricing must be a dict of rates, got " (wire/json-str v))
                      {:type ::invalid-pricing :pricing v})))
    (not-empty (reduce-kv (fn [acc k rate]
                            (if (and (number? rate) (not (neg? (double rate))))
                              (assoc acc (wire/engine-key k) (double rate))
                              (throw (ex-info (str "provider model pricing rate " (wire/json-str k)
                                                   " must be a non-negative number, got " (wire/json-str
                                                                                            rate))
                                              {:type ::invalid-pricing :key k :rate rate}))))
                          {}
                          v))))

(defn- ->svar-model
  "One enriched model row from Python -> the shape svar's router reads. Keys take
   the mechanical `wire/engine-key` inverse; the handful svar itself spells with a
   trailing `?` then move through `config/svar-wire->runtime`, svar's OWN named
   table (`is_tool_calls_supported` -> `:tool-call?`). A foreign contract gets an explicit
   table at one seam — it never gets a convention applied to every other key.

   A declared `pricing` is also kept as `:declared-pricing`. svar's catalog gives
   every row a `:pricing`, so only this key tells the cost path that the provider
   itself set the price."
  [row]
  (let [m (reduce-kv (fn [m wire-k runtime-k]
                       (let [mechanical (wire/engine-key wire-k)]
                         (if (contains? m mechanical)
                           (assoc (dissoc m mechanical) runtime-k (get m mechanical))
                           m)))
                     (config/canonical-wire-keys
                       (decode {:pricing as-pricing :api-style as-api-style} row)
                       wire/engine-key)
                     config/svar-wire->runtime)]
    (cond-> m
      ;; svar reads image input on a model as `:vision?`.
      (contains? m :image-input?)
      (-> (assoc :vision? (boolean (:image-input? m)))
          (dissoc :image-input?))

      (:pricing m)
      (assoc :declared-pricing (:pricing m))

      (not (:pricing m))
      (dissoc :pricing))))

(defn- enrich-models-fn-adapter
  "Wrap a Python `enrich_models(provider, router_opts)` callable as
   `:provider/enrich-models-fn`. The host hands the svar-shaped provider and
   the router opts INTO Python as plain string-keyed dicts (`stringify-deep`);
   each returned model goes through `->svar-model`. A non-sequential return or
   any error yields nil, which the loop's `enrich-provider-models` treats as 'no
   enrichment' — the router still builds on svar's conservative defaults."
  [ext-name ctx pyfn]
  (fn [svar-provider router-opts]
    (try (let [r (call-py-ext ext-name
                              nil
                              ctx
                              pyfn
                              [(stringify-deep svar-provider) (stringify-deep router-opts)])]
           (when (sequential? r) (mapv ->svar-model r)))
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})
           nil))))

(defn- on-selected-fn-adapter
  "Wrap a Python `on_selected(event)` callable as `:provider/on-selected-fn` —
   a side-effect hook run after the active provider changes and config is
   persisted. The event `{:previous-provider :provider :config :source}` crosses
   INTO Python as a plain string-keyed dict (`stringify-deep`); the return is
   ignored (the contract is nil). Errors are logged and swallowed so a broken
   hook never blocks provider selection."
  [ext-name ctx pyfn]
  (fn [event]
    (try (call-py-ext ext-name nil ctx pyfn [(stringify-deep event)])
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-fn-failed
                      :data {:extension ext-name :error (ex-message t)}})))
    nil))

(defn- on-change-adapter
  "Wrap a Python `on_change(old, new, scope)` callable as a setting's `:on-change-fn`.
   Vis calls it once after a write changes the effective value. An error propagates,
   so the settings write reports it to the person and logs it."
  [ext-name ctx pyfn]
  (fn [{:keys [old new scope]}]
    (try (call-py-ext ext-name nil ctx pyfn [old new scope])
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::setting-change-failed
                      :data {:extension ext-name :error (ex-message t)}})
           (throw t)))
    nil))

(defn- storage-adapters
  "The spec keys of a setting whose value the extension keeps in its own storage: Python
   `read(root)` and `write(root, value)` as `:read-fn` and `:write-fn`. `state.yml` keeps
   no value of it, so `:persist?` is false. The host gives the root where the setting
   shows. Python gets the directory of the extension's own project in that root (#399)."
  [ext-name ctx setting]
  (let [call (fn [slot root & args]
               (call-py-ext ext-name
                            nil
                            ctx
                            (get setting slot)
                            (into [(context-project-root ctx root)] args)))]
    {:persist? false
     ;; A waiting context gives no answer. Its `value()` reads the storage itself.
     :read-fn #(try (call "read" %)
                    (catch clojure.lang.ExceptionInfo e
                      (when-not (= ::tool-call-cycle (:type (ex-data e))) (throw e))))
     :write-fn #(call "write" %1 %2)}))

(defn- ->provider-entry
  "`spec` is a Python `vis.Provider(...)` dict — STRING keys. Each callable slot
   is adapted with the field table its own host schema declares."
  [ext-name ctx spec]
  (let [adapt
        (fn [pk fields]
          (let [v (get spec pk)]
            (when (fn? v) (provider-fn-adapter ext-name ctx v fields (= "get_token_fn" pk)))))

        preset
        (decode preset-fields (get spec "preset"))]

    (cond-> {:provider/id (clojure.core/keyword (str (get spec "id")))
             :provider/label (str (get spec "label"))}
      (seq preset)
      (assoc :provider/preset preset)

      ;; MANAGED owns automatic binding/configuration. Authentication remains
      ;; independent: `auth-fn` may obtain the first credential on actual use.
      (as-flag (get spec "is_managed"))
      (assoc :provider/is-managed true)

      (adapt "get_token_fn" token-fields)
      (assoc :provider/get-token-fn (adapt "get_token_fn" token-fields))

      (adapt "detect_fn" token-fields)
      (assoc :provider/detect-fn (adapt "detect_fn" token-fields))

      (adapt "status_fn" status-fields)
      (assoc :provider/status-fn (adapt "status_fn" status-fields))

      (adapt "logout_fn" nil)
      (assoc :provider/logout-fn (adapt "logout_fn" nil))

      (adapt "limits_fn" limits-fields)
      (assoc :provider/limits-fn (adapt "limits_fn" limits-fields))

      (adapt "refresh_token_fn" token-fields)
      (assoc :provider/refresh-token-fn (adapt "refresh_token_fn" token-fields))

      (fn? (get spec "auth_fn"))
      (assoc :provider/auth-fn (auth-fn-adapter ext-name ctx (get spec "auth_fn")))

      (fn? (get spec "auth_prompt_fn"))
      (assoc :provider/auth-prompt-fn
        (auth-prompt-fn-adapter ext-name ctx (get spec "auth_prompt_fn")))

      (fn? (get spec "enrich_models_fn"))
      (assoc :provider/enrich-models-fn
        (enrich-models-fn-adapter ext-name ctx (get spec "enrich_models_fn")))

      (fn? (get spec "on_selected_fn"))
      (assoc :provider/on-selected-fn
        (on-selected-fn-adapter ext-name ctx (get spec "on_selected_fn"))))))

(declare close-context!)

(defn- registration->spec
  "`reg` is the registration dict of one Python `vis.Extension` — STRING keys."
  [ctx reg]
  (let [ext-name
        (str (get reg "name"))

        alias-sym
        (some-> (get reg "alias")
                str
                clojure.core/symbol)

        symbols
        (vec (mapcat #(->symbol-entries ext-name ctx %) (get reg "symbols")))

        slashes
        (mapv #(->slash-spec ext-name ctx %) (get reg "slash_commands"))

        automations
        (mapv #(->automation-spec ext-name ctx %) (get reg "automations"))

        keybindings
        (mapv (fn [binding]
                (cond-> (into {}
                              (keep (fn [k]
                                      (when-some [v (get binding k)]
                                        [(keyword k) v])))
                              ["key" "command" "action" "label" "group"])
                  (some? (get binding "run"))
                  (assoc :run
                    true :run-fn
                    (keybinding-adapter ext-name ctx (get binding "run")))))
              (get reg "keybindings"))

        session-app
        (when-let [app (get reg "session_app")]
          (cond-> {:key (get app "key") :title (get app "title") :hook (get app "open")}
            (get app "icon")
            (assoc :icon (get app "icon"))

            (get app "surfaces")
            (assoc :surfaces (update-keys (get app "surfaces") keyword))

            (get app "roles")
            (assoc :roles (vec (get app "roles")))))

        global-app
        (when-let [app (get reg "global_app")]
          (cond-> {:key (get app "key") :title (get app "title") :hook (get app "open")}
            (get app "icon")
            (assoc :icon (get app "icon"))))

        op-hooks
        (vec (mapcat #(->op-hook-entries ext-name ctx %) (get reg "op_hooks")))

        prompt
        (get reg "prompt")

        prompt-key
        (extension/prompt-key (get reg "prompt_audience"))

        ctx-fn
        (get reg "ctx")

        activation
        (get reg "activation")

        app-hook
        (get reg "app_hook")

        providers
        (mapv #(->provider-entry ext-name ctx %) (get reg "providers"))

        network-filters
        (mapv (fn [rf]
                (network-filter-adapter ext-name ctx (get rf "fn")))
              (get reg "network_filters"))

        declared-env
        (mapv (fn [n]
                {:name n :required? true})
              (checked-env-names (get reg "env")))

        grants
        (let [protected {:home (System/getProperty "user.home") :vis-home (config/config-dir)}]
          (mapv #(security-policy/extension-grant ext-name % protected) (get reg "grants")))]

    (cond-> {:ext/name ext-name
             :ext/description (str (get reg "description"))
             :ext/kind (str (or (get reg "kind") "python"))
             :ext/toggles (mapv (fn [setting]
                                  (cond-> {:id (get setting "id")
                                           :label (get setting "label")
                                           :default (get setting "default")
                                           :type (keyword (get setting "type"))
                                           :scopes (vec (get setting "scopes"))
                                           :persist? true}
                                    (get setting "description")
                                    (assoc :description (get setting "description"))

                                    (get setting "parent")
                                    (assoc :parent (get setting "parent"))

                                    (get setting "choices")
                                    (assoc :choices (vec (get setting "choices")))

                                    (true? (get setting "is_secret"))
                                    (assoc :secret? true)

                                    (fn? (get setting "read"))
                                    (merge (storage-adapters ext-name ctx setting))

                                    (fn? (get setting "on_change"))
                                    (assoc :on-change-fn
                                      (on-change-adapter ext-name ctx (get setting "on_change")))))
                                (get reg "settings"))
             :ext/source-nses ['com.blockether.vis.internal.python.extensions]
             :ext/engine (cond-> {:ext.engine/symbols symbols :ext.engine/exact-symbol-names? true}
                           alias-sym
                           (assoc :ext.engine/alias alias-sym))}
      (get reg "version")
      (assoc :ext/version (str (get reg "version")))

      (seq slashes)
      (assoc :ext/slash-commands slashes)

      (seq automations)
      (assoc :ext/automations automations)

      (seq keybindings)
      (assoc :ext/keybindings keybindings)

      session-app
      (assoc :ext/session-app session-app)

      global-app
      (assoc :ext/global-app global-app)

      (seq op-hooks)
      (assoc :ext/op-hooks op-hooks)

      (some #(true? (get % "is_async")) (get reg "op_hooks"))
      (assoc :ext/retire-op-hooks-fn #(close-context! ctx))

      (string? prompt)
      (assoc prompt-key prompt)

      (fn? prompt)
      (assoc prompt-key (prompt-adapter ext-name ctx prompt))

      (some? activation)
      (assoc :ext/activation-fn (activation-adapter ext-name ctx activation))

      (fn? ctx-fn)
      (assoc :ext/ctx-fn (ctx-adapter ext-name ctx ctx-fn))

      (fn? app-hook)
      (assoc :ext/app-hook-fn (app-hook-adapter ext-name ctx app-hook))

      (seq providers)
      (assoc :ext/providers providers)

      (seq network-filters)
      (assoc :ext/network-filters network-filters)

      (seq declared-env)
      (assoc :ext/env declared-env)

      (seq grants)
      (assoc :ext/grants grants))))

;; Loader

(defonce ^:private failures
  ;; [{:file :error}] from the most recent scan.
  (atom []))

(defonce ^:private last-fingerprint (atom {}))

(defn- scope-entries
  [project-root]
  (into {}
        (filter (fn [[_ entry]]
                  (= project-root (:project-root entry))))
        @loaded))

;; Change listeners — the seam live surfaces subscribe to so a `/reload`
;; propagates beyond the global registry. Each session env caches its own
;; `:extensions` rows (slash dispatch + sandbox bindings read those, not
;; the registry), and the TUI memoizes its slash palette — both re-sync
;; through this hook. Fired AFTER a changed (re)load completes.
(defonce ^:private change-listeners (atom {}))

(defn add-change-listener!
  "Subscribe `f` to Python-extension set changes. `f` receives
   `{:project-root root :extensions [<validated ext map> ...] :removed [<ext-name> ...]
   :complete? bool}` after every (re)load that changed anything. `:project-root` is nil
   for the global catalog; `:extensions` is that scope's full freshly-registered set and
   `:removed` the names that no longer exist in it. `:complete?` is true when no file
   or package of the scope failed without a last good version, so `:extensions` names
   every extension that the scope declares. Re-registering the same `listener-id`
   replaces the old listener. Returns `listener-id`."
  [listener-id f]
  (swap! change-listeners assoc listener-id f)
  listener-id)

(defn remove-change-listener!
  "Remove a listener registered with [[add-change-listener!]]. Returns nil."
  [listener-id]
  (swap! change-listeners dissoc listener-id)
  nil)

(defn- notify-change-listeners!
  [payload]
  (doseq [[id f] @change-listeners]
    (try (f payload)
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::change-listener-failed
                      :data {:listener id :error (ex-message t)}})))))

;; Reload listeners — fired ONCE when a requested reload finished every part: the `/reload`
;; slash and POST /v1/extensions/reload. The gateway tells every client to refresh what it
;; derived from extensions, such as providers and slash commands (#393).
(defonce ^:private reload-listeners (atom {}))

(defn add-reload-listener!
  "Subscribe `f` to finished reloads. `f` receives `{:reload-id id}`. Re-registering the same
   `listener-id` replaces the old listener. Returns `listener-id`."
  [listener-id f]
  (swap! reload-listeners assoc listener-id f)
  listener-id)

(defn announce-reload!
  "Tell every reload listener that a reload finished. Returns the new reload id."
  []
  (let [reload-id (str (random-uuid))]
    (doseq [[id f] @reload-listeners]
      (try (f {:reload-id reload-id})
           (catch Throwable t
             (tel/log! {:level :warn
                        :id ::reload-listener-failed
                        :data {:listener id :error (ex-message t)}}))))
    reload-id))

(defn load-failures
  "Load failures visible in a project, including global extensions; the current
   project by default, and global extensions alone for a nil `root`.
   Each row names the file, error, retained extension, stale? status,
   loaded/requested source fingerprints and readiness changes."
  ([] (load-failures (workspace/cwd-root)))
  ([root] (filterv #(or (nil? (:project-root %)) (= root (:project-root %))) @failures)))

(defn- installed-api-update-hint
  "Give the update command from the local receipt when a Vis SDK import fails."
  [path project-root error]
  (when (re-find #"^(?:vis-python: )?(?:(?:ModuleNotFoundError|ImportError): No module named 'blockether\.vis\.[\w.]+'|ImportError: cannot import name '\w+' from 'blockether\.vis(?:\.[\w.]+)?')"
                 (str error))
    (when-let [receipt (some (fn [dir]
                              (let [f (io/file dir "receipt.json")]
                                (when (.isFile f) f)))
                            (paths/ancestor-chain (.getParentFile (io/file path))))]
      (let [{:strs [repository_url subdirectory]}
            (try (json/read-json (slurp receipt) :key-fn identity)
                 (catch Exception _ nil))]
        (when-let [[_ source] (and (string? repository_url)
                                  (re-matches #"https://github\.com/([a-zA-Z0-9][a-zA-Z0-9-]{0,38}/[a-zA-Z0-9_.-]{1,100})" repository_url))]
          (when (or (nil? subdirectory)
                    (and (string? subdirectory) (not (re-find #"\p{Cntrl}" subdirectory))))
            (str " This installed release was made for an older Vis API. Run `vis-agent extension update "
                 source " --trust"
                 (if (seq subdirectory)
                   (str " --subdirectory "
                        (if (re-matches #"[A-Za-z0-9_./-]+" subdirectory)
                          subdirectory
                          (str "'" (str/replace subdirectory "'" "'\\''") "'")))
                   " --subdirectory .")
                 (when project-root " --project")
                 "`, then run /reload.")))))))

(defn- failure-summary
  "One line for a load failure. The prompt omits the source fingerprints: the model
   cannot act on them, and the user notice and the doctor check keep them."
  ([failure] (failure-summary failure true))
  ([{:keys [file error extension stale? loaded-fingerprint requested-fingerprint older-vis-api?]} fingerprints?]
    (paths/compact-path-text
      nil
      (util/redact-secret-text
        (-> (str "Python extension "
                 (or extension file)
                 (when (and extension file) (str " (" file ")"))
                 ": reload failed; "
                 (if stale? "last-known-good tools and docs are stale" "not loaded")
                 (when (and fingerprints? loaded-fingerprint)
                   (str "; loaded fingerprint " loaded-fingerprint))
                 (when (and fingerprints? requested-fingerprint)
                   (str "; requested fingerprint " requested-fingerprint))
                 ". "
                 error
                 (when-not older-vis-api?
                   " Fix the extension or its configuration, then run /reload to retry."))
            (str/replace #"\u001b\[[0-?]*[ -/]*[@-~]" "")
            (str/replace #"[\p{Cntrl}&&[^\n\t]]" ""))
        (keep (fn [[key value]]
                (when (util/secret-key? key) value))
              (System/getenv))))))

(defn loaded-python-extensions
  "Snapshot of the effective Python extensions in a project, the current one by
   default: `{<canonical-path> {:sha ... :ext-name ...}}` (context handle elided).
   Project declarations override global extensions with the same name. A nil
   `root` lists global extensions alone."
  ([] (loaded-python-extensions (workspace/cwd-root)))
  ([root]
   (let [local
         (when root (scope-entries root))

         local-names
         (set (map (comp :ext-name val) local))]

     (into {}
           (map (fn [[_ e]]
                  [(:path e) (dissoc e :context :ext)]))
           (concat (remove (fn [[_ e]]
                             (local-names (:ext-name e)))
                     (scope-entries nil))
                   local)))))

(defn ^:no-doc default-extension-dirs
  []
  [(config/global-extensions-dir) (io/file (workspace/cwd) ".vis" "extensions")])

(defn ^:no-doc test-file?
  "A `test_*.py` / `*_test.py` module — a Python test, never an extension entry."
  [^File f]
  (let [n (.getName f)]
    (and (str/ends-with? n ".py") (or (str/starts-with? n "test_") (str/ends-with? n "_test.py")))))

(defn ^:no-doc expand-entry-glob
  "Expand one glob `pattern` segment by segment (#399), in name order. A hidden name
   matches only a segment that starts with `.`, and `**` is refused. Returns the
   existing files and directories that match."
  [pattern]
  (let [file
        (io/file (paths/expand-home pattern))

        matcher-of
        (fn [segment]
          (when (str/includes? segment "**")
            (throw (ex-info
                     (str "Extension glob `" pattern "` uses `**`; name each directory level")
                     {:pattern pattern})))
          (.getPathMatcher (java.nio.file.FileSystems/getDefault) (str "glob:" segment)))]

    (reduce (fn [found segment]
              (if-not (re-find #"[*?\[]" segment)
                (filterv #(.exists ^File %) (map #(io/file ^File % ^String segment) found))
                (let [^java.nio.file.PathMatcher matcher
                      (matcher-of segment)

                      hidden?
                      (str/starts-with? segment ".")]

                  (vec (for [^File dir
                             found

                             :when (.isDirectory dir)
                             ^File child
                             (sort-by #(.getName ^File %) (.listFiles dir))

                             :let [n
                                   (.getName child)]
                             :when (and (or hidden? (not (str/starts-with? n ".")))
                                        (.matches matcher (.toPath (io/file n))))]

                         child)))))
            [(if (.isAbsolute file) (io/file "/") (io/file "."))]
            (remove str/blank? (str/split (.getPath file) #"/")))))

(defn- glob-entry-file
  "The extension entry of one glob match: a non-test `.py` file, the `extension.py`
   of a package directory, or the `current/extension.py` of an installed package."
  ^File [^File f]
  (cond (.isFile f) (when (and (str/ends-with? (.getName f) ".py") (not (test-file? f))) f)
        (.isDirectory f) (some #(when (.isFile ^File %) %)
                               [(io/file f "extension.py") (io/file f "current" "extension.py")])
        :else nil))

(defn- scope-glob-entries
  "Expand the glob entries of one catalog (#399) into `{:files :failures}`. Explicit
   `:entries` win; a default catalog reads them from YAML. A failed entry or a broken
   declaration becomes a failure and never stops the other entries."
  [{:keys [entries global project project-root] :as scope}]
  (let [failure
        (fn [name source error]
          {:file (str source)
           :extension name
           :project-root project-root
           :stale? false
           :error error})

        specs
        (if (contains? scope :entries)
          entries
          (when (or global project)
            (try (:entries (some #(when (= (if global "global" "project") (:scope %)) %)
                                 (config/extension-package-scopes)))
                 (catch Throwable t
                   [{:name "extensions" :source "vis.yml" :error (or (ex-message t) (str t))}]))))]

    (reduce (fn [acc {:keys [name source error]}]
              (if error
                (update acc :failures conj (failure name source error))
                (try (update acc :files into (keep glob-entry-file) (expand-entry-glob source))
                     (catch Throwable t
                       (update acc
                               :failures
                               conj
                               (failure name source (or (ex-message t) (str t))))))))
            {:files [] :failures []}
            specs)))

(defn- scan
  "Entry `.py` files across the extension dirs, global dir first then project
   dir (name order within a dir) so a project file registering the same
   extension name wins. Two entry conventions per dir:
     - a top-level `*.py` file is a single-file extension;
     - `<name>/current/extension.py` is the active PACKAGE entry. The installer
       links `current` to a version directory; inactive versions are never scanned.
       The package's own modules import via `load-file!`, never as separate entries.
   Test modules (`test_*.py` / `*_test.py`) are skipped — they are run by
   `test-python-extensions!`, not loaded. `entries` (glob matches, #399) come after
   the dirs. Deduped on canonical path."
  ([dirs] (scan dirs nil))
  ([dirs entries]
   (let [files (for [^File d (map io/file dirs)
                     :when (.isDirectory d)
                     ^File child (sort-by #(.getName ^File %) (.listFiles d))
                     :when (not (str/starts-with? (.getName child) "."))
                     ^File f (cond (and (.isFile child)
                                        (str/ends-with? (.getName child) ".py")
                                        (not (test-file? child)))
                                   [child]
                                   (.isDirectory child)
                                   (let [ep (io/file child "current" "extension.py")]
                                     (when (.isFile ep) [ep]))
                                   :else nil)]

                 f)]
     (->> (concat files entries)
          (reduce (fn [[seen acc] ^File f]
                    (let [p (.getCanonicalPath f)]
                      (if (seen p) [seen acc] [(conj seen p) (conj acc f)])))
                  [#{} []])
          second))))

(defn- import-root
  "The directory an extension file is served from - what `load-file!` freezes and
   puts on `sys.path`. The loader's fingerprint, the freeze and the heal guard
   all resolve it HERE, so one file can never be keyed under two roots."
  ^File [^File f]
  (.getParentFile (.getCanonicalFile f)))

(def ^:private ^:dynamic *package-context*
  "A volatile with the `extension-package` context of one scan, or nil outside a scan."
  nil)

(def ^:private package-python
  "Load the staged SDK for its contracts, then run `extension_package.py`.
   Cache the compiled source once per worker."
  (delay (str "__import__('vis_sdk').load()\n"
              (cached-exec-python (pyext/sdk-source "blockether/vis/extension_package.py")
                                  "blockether/vis/extension_package.py"
                                  "0"
                                  "globals()"))))

(def ^:private ^:dynamic *package-worker* nil)

(defn- package-context
  "Open a context with `extension_package.py` loaded."
  []
  (let [ctx (if *package-worker*
              (build-context *package-worker* "extension-package")
              (build-context "extension-package"))]
    (try (exec-in! ctx @package-python)
         (python-host/install-sync-tools! ctx
                                         {"_vis_prepare_package_directory" package-store/prepare-directory!}
                                         install-sync-tool-in!)
         ctx
         (catch Throwable t (discard-context! ctx) (throw t)))))

(defn- package-call
  "Run `expression` in an `extension-package` context. Inside `with-package-context`,
   the calls share one context; else each call opens and closes its own."
  [expression]
  (if-let [shared *package-context*]
    (let [ctx
          (or (when-let [ctx @shared]
                (if (context-dead? ctx) (do (discard-context! ctx) (vreset! shared nil) nil) ctx))
              (vreset! shared (package-context)))]
      (run-in ctx expression))
    (let [ctx (package-context)]
      (try (run-in ctx expression) (finally (discard-context! ctx))))))

(defn- with-package-context
  "Call `f` with one shared `extension-package` context, and close it after `f`.
   A scan with many package entries then opens one context, not one per entry."
  [f]
  (if *package-context*
    (f)
    (let [shared (volatile! nil)]
      (binding [*package-context* shared]
        (try (f)
             (finally (when-let [ctx @shared]
                        (discard-context! ctx))))))))

(def ^:no-doc evals-modules
  "The modules of the bundled SDK package `blockether.vis.evals` that its
   `_gateway` module uses, by file name. The native image has no resource
   listing, so this vector names each file."
  ["_gateway" "bench" "compare" "harbor" "labels" "leaderboard" "repeats" "stats"])

(defn evals-call
  "Run evaluation `operation` of the bundled SDK on the JSON data `body`.
   Answer the envelope of `blockether.vis.evals._gateway.handle`: a map with
   `\"result\"`, or with `\"error\"` when the body is not valid."
  [operation body]
  (let [sources
        (into {}
              (map (fn [module]
                     [module (pyext/sdk-source (str "blockether/vis/evals/" module ".py"))]))
              evals-modules)

        ctx
        (build-context "evals")]

    (try (exec-in! ctx (classpath-src "vis-host-python/vis_evals.py"))
         (run-in ctx
                 (str "evals_call("
                      (python-string-literal (json/write-json-str sources))
                      ", "
                      (python-string-literal operation)
                      ", "
                      (python-string-literal (json/write-json-str body))
                      ")"))
         (finally (discard-context! ctx)))))

(defn- package-version
  []
  (some-> (io/resource "vis/VERSION")
          slurp
          str/trim))

(def ^:private package-refusal
  "The Python errors that `extension_package.py` raises to refuse a request. Their
   sentence is for the person; the class name is not."
  #"^(?:ValueError|FileExistsError|TimeoutError):\s+")

(defn- package-operation
  [operation arguments]
  (try
    (package-call
      (str operation "(**json.loads(" (python-string-literal (json/write-json-str arguments)) "))"))
    (catch clojure.lang.ExceptionInfo e
      (let [message (str (ex-message e))]
        (if (and (= ::python-raised (:type (ex-data e))) (re-find package-refusal message))
          (throw (ex-info (str/replace-first message package-refusal "")
                          {:vis/user-error true :type ::package-refused}
                          e))
          (throw e))))))

(defn install-package!
  "Install a source; with save, persist its declaration and transfer management to sync.
   Preflight config before admission. Roll back the admitted source if saving fails."
  [source {:keys [trust subdirectory revision version directory save project]}]
  (let [plan
        (when save (config/prepare-extension-save {:project project}))

        result
        (package-operation "install"
                           {:source source
                            :directory directory
                            :trust (boolean trust)
                            :subdirectory (or subdirectory "")
                            :revision revision
                            :version version
                            :save (boolean save)
                            :vis_version (package-version)})]

    (if-not save
      result
      (try
        (let [path (config/save-extension-declaration! plan
                                                       (get result "name")
                                                       (get result "declaration"))]
          (-> result
              (dissoc "save_state")
              (assoc "saved_config" path
                     "next"
                     (str "Saved to "
                          path
                          ". "
                          (get result "next")
                          ". Manage this package through its declaration and extension sync."))))
        (catch Exception error
          (try
            (package-operation "rollback_saved_install"
                               {:directory directory
                                :name (get result "name")
                                :save_state (get result "save_state")})
            (catch Exception rollback-error
              (.addSuppressed error rollback-error)
              (throw
                (ex-info
                  "Could not save configuration or roll back the installation; inspect both before retrying"
                  {:type ::save-rollback-failed}
                  error))))
          (throw error))))))

(defn package-versions
  "List approved releases and update availability for a GitHub repository slug or URL."
  [source {:keys [subdirectory directory]}]
  (package-operation "versions" {:source source :subdirectory subdirectory :directory directory}))

(defn- declared-pin
  "The pinned field of a declaration and the value that `result` activated, or nil
   when the declaration follows the latest release."
  [spec result]
  (cond (some? (get spec "revision")) ["revision" (get result "revision")]
        (not (contains? #{nil "latest"} (some-> (get spec "version") str))) ["version"
                                                                               (get result "version")]))

(defn- stale-pin
  "The pin of `spec` that differs from the release in `result`, or nil."
  [spec result]
  (when-let [[field value] (declared-pin spec result)]
    (when (and value (not= (str (get spec field)) value)) [field value])))

(defn- follow-declared-pin!
  "Keep an explicit update or rollback after the next sync, which restores each
   declared pin (#526). Vis owns a global pin in state.yml, so it moves to the
   activated release. A pin in a hand-written file stays, and `next` tells the person
   to change it."
  [directory result]
  (let [name
        (get result "name")

        canonical
        #(.getCanonicalPath (io/file (str %)))

        directory
        (canonical directory)]

    (when (and name (= directory (canonical (config/global-extensions-dir))))
      (config/update-machine-config!
        (fn [raw]
          (when-let [[field value] (stale-pin (get-in raw ["extensions" name]) result)]
            (assoc-in raw ["extensions" name field] value)))))
    (let [declared (some #(when (= directory (canonical (:directory %))) (get-in % [:packages name]))
                         (config/extension-package-scopes))]
      (if-let [[field] (stale-pin declared result)]
        (update result
                "next"
                str
                " Its YAML declaration pins "
                field
                " "
                (get declared field)
                ", so the next extension sync restores it. Change that pin to keep this release.")
        result))))

(defn remove-package!
  "Remove one active Python link. Do not remove its source or declaration."
  [name {:keys [directory]}]
  (package-operation "remove" {:name name :directory (str directory)}))

(defn update-package!
  "Activate a newer approved source. Set :no-pin-write to keep the shared declaration unchanged."
  [source {:keys [trust subdirectory version directory no-pin-write]}]
  (let [result (package-operation "update"
                                  {:source source
                                   :subdirectory subdirectory
                                   :directory directory
                                   :trust (boolean trust)
                                   :version version
                                   :vis_version (package-version)})]
    (if no-pin-write result (follow-declared-pin! directory result))))

(defn rollback-package!
  "Restore an older source. Set :no-pin-write to keep the shared declaration unchanged."
  [source {:keys [trust subdirectory version directory no-pin-write]}]
  (let [result (package-operation "rollback"
                                  {:source source
                                   :subdirectory subdirectory
                                   :directory directory
                                   :trust (boolean trust)
                                   :version version
                                   :vis_version (package-version)})]
    (if no-pin-write result (follow-declared-pin! directory result))))

(def ^:private ^:dynamic *background-load?*
  "True while this thread prepares a project that no session waits for."
  false)

(def ^:dynamic *interruptible-load-thread*
  "The turn thread whose load wait an interrupt can stop. Other threads keep waiting."
  nil)

(defonce ^:private load-holder
  ;; Nil, or the load that holds the load lock now, with the phase that it runs (#493).
  (atom nil))

(defn- sync-progress
  "The package and the step that the package sync of `lock-file` handles now, or nil.
   `extension_package.py` writes them into the lock file that its sync holds. The note of
   a crashed sync can show until the next sync locks the file and clears it."
  [^File lock-file]
  ;; The file is in the project folder: read a plain file only, and repeat no other text.
  (try (when (Files/isRegularFile (.toPath lock-file)
                                  (into-array java.nio.file.LinkOption
                                              [java.nio.file.LinkOption/NOFOLLOW_LINKS]))
         (with-open [in (java.io.FileInputStream. lock-file)]
           (let [note (.readNBytes in 201)]
             (when-let [[_ package step]
                        (when (<= (alength note) 200)
                          (re-matches #"([a-z0-9]+(?:-[a-z0-9]+)*) (source|catalog|git)"
                                      (String. note java.nio.charset.StandardCharsets/UTF_8)))]
               {:package package :package-step step}))))
       (catch java.io.IOException _ nil)))

(defn- holder-view
  "The load that holds the load lock, its running phase and the package that it handles,
   for the log of a load that waits."
  []
  (when-let [{:keys [since phase-since sync-lock] :as holder} @load-holder]
    (let [now (System/nanoTime)]
      (cond-> (assoc (select-keys holder
                                  [:project-root :session-id :background? :phase :detail :package
                                   :package-step])
                :held-ms (quot (- now (long since)) 1000000))
        phase-since
        (assoc :phase-ms (quot (- now (long phase-since)) 1000000))

        sync-lock
        (merge (sync-progress sync-lock))))))

(defn- holder-phase!
  "When this thread holds the load lock, replace its running phase with `phase`, a map
   of `:phase`, `:detail` and `:phase-since`. Return the phase that ran before."
  [phase]
  (let [thread (Thread/currentThread)
        [before _] (swap-vals! load-holder
                               (fn [holder]
                                 (if (identical? thread (:thread holder))
                                   (merge (dissoc holder :phase :detail :phase-since) phase)
                                   holder)))]

    (select-keys before [:phase :detail :phase-since])))

(defn- with-holder-note
  "Call `f`. When this thread holds the load lock, a load that waits reads `note` in
   that time: the package that this load handles, or the lock file of its package sync."
  [note f]
  (let [thread (Thread/currentThread)
        change (fn [g]
                 (swap! load-holder #(if (identical? thread (:thread %)) (g %) %)))]

    (change #(merge % note))
    (try (f) (finally (change #(apply dissoc % (keys note)))))))

(declare claim-package-snapshot!)

(def ^:private ^:dynamic *preparing-package* nil)

(defn- preparing-package!
  [name]
  (when *preparing-package* (reset! *preparing-package* {:stage :preparing :package name})))

(defn- prepare-package-environment!
  [result]
  (let [started (System/nanoTime)
        name (get result "name")
        package-dir (io/file (get result "path"))]
    (preparing-package! name)
    (-> (try (assoc result
               "prepared" true
               "site_packages" (str (with-holder-note {:package name :package-step "environment"}
                                      #(python-runtime/ensure-project! package-dir))))
             (catch Exception error
               (assoc result "status" "failed" "error" (.getMessage error))))
        (assoc-in ["timing" "environment_ms"] (quot (- (System/nanoTime) started) 1000000)))))

(defn- prepare-package-results!
  [scope dry-run results]
  (let [prepare? (fn [result]
                   (and (not dry-run)
                        (contains? #{"installed" "updated" "cached" "kept"} (get result "status"))))
        results (mapv #(assoc % "scope" scope) results)
        prepare (fn [result] (if (prepare? result) (prepare-package-environment! result) result))]
    (if *preparing-package*
      (do
        ;; Claim the selected versions before any environment waits for uv.
        (doseq [result results :when (prepare? result)]
          (claim-package-snapshot! (io/file (get result "path"))))
        (into []
              (mapcat (fn [[a b :as batch]]
                        (if (and b (prepare? a) (prepare? b))
                          (let [other (future (prepare b))]
                            (try [(prepare a) @other] (finally @other)))
                          (mapv prepare batch))))
              (partition-all 2 results)))
      (mapv prepare results))))

(defn sync-packages!
  "Explicitly reconcile YAML package scopes and prepare their uv environments.
   Never imports package entrypoints or reloads a live gateway. Dry-run is inert.
   `:frozen` keeps each installed package and reads no catalog for it (#493).
   A prepared result names its environment's `site_packages` for the loader to reuse."
  [{:keys [trust refresh prune dry-run project global frozen]}]
  (when (and project global)
    (throw (ex-info "Choose --project or --global, not both" {:vis/user-error true})))
  (let [scopes (cond->> (config/extension-package-scopes)
                 project (filter #(= "project" (:scope %)))
                 global (filter #(= "global" (:scope %))))]
    (into []
          (mapcat (fn [{:keys [scope directory packages]}]
                    (prepare-package-results!
                      scope dry-run
                      (with-holder-note
                        {:sync-lock (io/file directory ".sync-lock")}
                        #(package-operation "sync"
                                            {:configured packages
                                             :directory directory
                                             :trust (boolean trust)
                                             :refresh (boolean refresh)
                                             :prune (boolean prune)
                                             :dry_run (boolean dry-run)
                                             :frozen (boolean frozen)
                                             :source_cache (str (paths/vis-home) "/package-sources")
                                             :vis_version (package-version)})))))
          (filter #(or prune (seq (:packages %)) (.isFile (io/file (:directory %) ".sync.json")))
                  scopes))))

(defn prune-package-snapshots!
  "Remove old snapshots of each package in the extension folder `directory`, as
   `extension sync --prune` does, and answer one housekeeping row
   `{:id :root :deleted :bytes}`. The gateway janitor calls it for the global folder
   and for each project folder (#509). A package that fails goes to the log, and the
   other packages continue."
  [^File directory]
  (let [rows (with-holder-note {:sync-lock (io/file directory ".sync-lock")}
               #(package-operation "prune" {:directory (str directory)}))
        pruned (filter #(= "pruned" (get % "status")) rows)]
    (doseq [row rows
            :when (= "failed" (get row "status"))]
      (tel/log! {:level :warn
                 :id ::package-prune-failed
                 :data {:directory (str directory) :name (get row "name") :error (get row "error")}}))
    [{:id :extension-snapshots
      :root (str directory)
      :deleted (count pruned)
      :bytes (reduce + 0 (map #(long (get % "bytes" 0)) pruned))}]))

(defn- project-problem
  "Why an entry's `tool.vis.project` cannot be admitted, naming the resolved directory
   and the next step; nil when that directory holds `pyproject.toml` and `uv.lock`.
   A wrong location is fixed in the entry. A missing lock only needs generating:
   `/reload` then prepares the environment."
  [^File entry declared ^File base ^File dir]
  (let [shown
        (paths/abbreviate-home (.getPath dir))

        location
        (cond (not (.exists dir)) "does not exist"
              (not (.isDirectory dir)) "is not a directory"
              (not (.isFile (io/file dir "pyproject.toml"))) "has no pyproject.toml")

        lines
        (cond location
              [(str "tool.vis.project " shown " " location ".")
               (str "Check project = "
                    (wire/json-str (paths/abbreviate-home declared))
                    " in "
                    (.getName entry)
                    ".")
               (when-not (.isAbsolute (io/file declared))
                 (str "The path is relative to " (paths/abbreviate-home (.getPath base)) "."))]
              (not (.isFile (io/file dir "uv.lock")))
              [(str "tool.vis.project " shown " has no uv.lock.")
               (str "Run: vis-agent python uv lock --project " (paths/shell-path (.getPath dir)))
               "Then run /reload."])]

    (when lines (str/join "\n" (remove nil? lines)))))

(defn- extension-plan
  [^File f]
  (let [source
        (slurp f)

        root
        (import-root f)

        package?
        (and (= "extension.py" (.getName f)) (.isFile (io/file root "pyproject.toml")))

        metadata
        (cond package?
              (do (when (str/includes? source "# /// script")
                    (throw (ex-info "Package entries use pyproject.toml, not PEP 723 metadata" {})))
                  (package-call (str "inspect_source("
                                     (python-string-literal (str root))
                                     ", vis_version="
                                     (if-let [version (package-version)]
                                       (python-string-literal version)
                                       "None")
                                     ", python_version='.'.join(map(str, sys.version_info[:3])))")))
              (str/includes? source "# /// script")
              (let [ctx (build-context "extension-metadata")]
                (try (exec-in! ctx (classpath-src "vis-host-python/extension_metadata.py"))
                     (run-in ctx (str "extension_metadata(" (python-string-literal source) ")"))
                     (finally (discard-context! ctx))))
              :else {})

        extras
        (mapv (fn [path]
                (let [raw
                      (io/file path)

                      dir
                      (.getCanonicalFile (if (.isAbsolute raw) raw (io/file root path)))]

                  (when-not (.isDirectory dir)
                    (throw (ex-info "Extension source_paths must name existing directories"
                                    {:type ::invalid-source-path})))
                  (when (.startsWith (.toPath root) (.toPath dir))
                    (throw (ex-info "Extension source_paths cannot contain the extension directory"
                                    {:type ::invalid-source-path})))
                  dir))
              (get metadata "source_paths" []))

        project
        (if package?
          root
          (when-let [path (get metadata "project")]
            (let [raw (io/file path)
                  dir (.getCanonicalFile (if (.isAbsolute raw) raw (io/file root path)))]

              (when-let [problem (project-problem f path root dir)]
                (throw (ex-info problem {:type ::invalid-project})))
              dir)))]

    {:roots (into [root] (distinct extras))
     :dependencies (if package? [] (get metadata "dependencies" []))
     :automatic? package?
     :package-metadata (when package? metadata)
     :project project}))

(defn- plan-inputs
  "The parts of an extension plan beside its `.py` code that decide what a load installs:
   import roots, declared dependencies and the `pyproject.toml` and `uv.lock` of its project."
  [{:keys [roots dependencies project error]}]
  (when-not error
    {:roots (mapv #(.getCanonicalPath ^File %) roots)
     :dependencies dependencies
     :project (when project (.getCanonicalPath ^File project))
     :project-files (when project
                      (mapv (fn [file-name]
                              (let [file (io/file project file-name)]
                                (when (.isFile file)
                                  (util/sha256-hex (Files/readAllBytes (.toPath file))))))
                            ["pyproject.toml" "uv.lock"]))}))

(defn- package-sources
  "A digest of one package directory: its `dist-info` names and the `.py` sources of its
   editable roots. `package_paths` takes these roots from `.pth` path lines and from an
   editable `direct_url.json`. A sync or an editable edit changes them, not the extension
   file (#196, #393).

   The digest reads only the import sources of an editable install. `.pth` path lines and the
   `MAPPING` of a setuptools import-hook finder name them. A `direct_url.json` project counts
   only when no source of its distribution is inside it. `RECORD` names those sources. The
   walk skips virtual environments (#398), JavaScript dependencies and build output: a
   `target`, `build`, `dist`, `out`, `coverage` or `htmlcov` directory without
   `__init__.py` (#454)."
  [packages]
  (let [build-output
        #{"target" "build" "dist" "out" "coverage" "htmlcov"}

        skip?
        #(let [n (.getName ^File %)] (or (str/starts-with? n ".")
                                         (#{"__pycache__" "node_modules" "bower_components"} n)
                                         (.isFile (io/file ^File % "pyvenv.cfg"))
                                         (and (build-output n)
                                              (not (.isFile (io/file ^File % "__init__.py"))))))

        walk
        (fn walk [^File dir]
          (mapcat (fn [^File f]
                    (cond (.isDirectory f) (when-not (skip? f) (walk f))
                          (str/ends-with? (.getName f) ".py") [f]))
                  (sort (.listFiles dir))))

        entries
        (sort (.listFiles (io/file packages)))

        finder?
        #(let [n (.getName ^File %)] (and (str/starts-with? n "__editable__")
                                          (str/ends-with? n "_finder.py")))

        file-sources
        (fn [^File file]
          (let [text (delay (if (.isFile file) (try (slurp file) (catch Throwable _ "")) ""))]
            (cond (str/ends-with? (.getName file) ".pth")
                  (for [line (str/split-lines @text)
                        :let [line (str/trim line)]
                        :when (not (or (str/blank? line)
                                       (str/starts-with? line "#")
                                       (str/starts-with? line "import")))
                        :let [raw (io/file line)]]

                    (if (.isAbsolute raw) raw (io/file packages line)))
                  (finder? file)
                  (when-let [[_ mapping] (re-find #"(?m)^MAPPING\b[^=\n]*=\s*(\{[^\n]*\})" @text)]
                    (for [[_ single double]
                          (re-seq #"(?:'[^'\\]*'|\"[^\"\\]*\")\s*:\s*(?:'([^'\\]*)'|\"([^\"\\]*)\")"
                                  mapping)
                          :let [path (or single double)]
                          :when (and path (.isAbsolute (io/file path)))]

                      (io/file path))))))

        sources
        (mapcat file-sources entries)

        canonical-sources
        (fn [files]
          (for [^File source
                files

                :when (.exists source)]

            (.toPath (.getCanonicalFile source))))

        all-sources
        (canonical-sources sources)

        editable-urls
        (for [^File info
              entries

              :when (str/ends-with? (.getName info) ".dist-info")
              :let [file
                    (io/file info "direct_url.json")

                    data
                    (when (.isFile file)
                      (try (json/read-json (slurp file) :key-fn identity) (catch Throwable _ nil)))

                    url
                    (get data "url")]
              :when (and (map? data)
                         (get-in data ["dir_info" "editable"])
                         (string? url)
                         (str/starts-with? url "file:"))
              :let [^File dir
                    (try (io/file (java.net.URI. url)) (catch Throwable _ nil))

                    record
                    (io/file info "RECORD")

                    owned
                    (when (.isFile record)
                      (canonical-sources
                        (for [line
                              (str/split-lines (try (slurp record) (catch Throwable _ "")))

                              :let [path
                                    (first (str/split line #","))

                                    file
                                    (io/file packages (str path))]
                              :when (and (not (str/includes? (str path) "/"))
                                         (or (str/ends-with? (str path) ".pth") (finder? file)))
                              source
                              (file-sources file)]

                          source)))]
              :when (and dir
                         (.isDirectory dir)
                         ;; An install origin is not its import scope when a source lies inside it.
                         (let [^java.nio.file.Path root (.toPath (.getCanonicalFile dir))]
                           (not-any? #(.startsWith ^java.nio.file.Path % root)
                                     (if (.isFile record) owned all-sources))))]

          dir)

        roots
        (distinct (for [^File root
                        (concat sources editable-urls)

                        :when (or (.isDirectory root)
                                  (and (.isFile root) (str/ends-with? (.getName root) ".py")))]

                    (.getCanonicalFile root)))]

    (util/sha256-hex (util/canonical-json
                       [(vec (for [^File f
                                   entries

                                   :when (str/ends-with? (.getName f) ".dist-info")]

                               (.getName f)))
                        (vec (for [^File root
                                   roots

                                   ^File f
                                   (if (.isDirectory root) (walk root) [root])]

                               [(.getPath f)
                                (try (util/sha256-hex (slurp f))
                                     (catch Throwable _ ::unreadable-source))]))]))))

(defn- import-root-files
  "Every regular file under an extension's import root as `[rel-path file]`,
   sorted, `__pycache__` aside. The root is the directory `load-file!` puts on
   `sys.path`, so this is the whole body of code a lazy `import` inside a symbol
   can still reach at CALL time - long after the load.

   A symlinked subdirectory or module is FOLLOWED, because linking a package one
   is working on into `~/.vis/extensions` is how extensions get developed - but
   its `rel-path` stays lexically under the root. Resolving the file instead
   produced `../…` entries, which put the frozen copy OUTSIDE the snapshot (and
   `io/copy` truncates whatever it lands on) while leaving the module missing
   from the tree the extension actually imports. A directory already walked ends
   that branch, so a symlink cycle terminates. An installed extension below the root
   (`<name>/current/extension.py`) has its own import root and is not copied."
  [^File root]
  (let [root-path (.toPath (.getAbsoluteFile root))]
    (loop [[^File dir & more] [root]
           seen #{}
           out []]

      (if (nil? dir)
        (vec (sort-by first out))
        (let [k (.getCanonicalPath dir)]
          (if (or (seen k)
                  (contains? #{"__pycache__" ".git" ".venv" "venv" "node_modules"} (.getName dir))
                  ;; The automatic environment of each interpreter (`python/runtime.clj`).
                  (str/starts-with? (.getName dir) ".venv-")
                  (and (not= dir root) (.isFile (io/file dir "current" "extension.py"))))
            (recur more seen out)
            (let [children (vec (.listFiles dir))]
              (recur (into (vec more)
                           (filter (fn [^File f]
                                     (.isDirectory f)))
                           children)
                     (conj seen k)
                     (into out
                           (comp (filter (fn [^File f]
                                           (.isFile f)))
                                 (map (fn [^File f]
                                        [(str (.relativize root-path
                                                           (.toPath (.getAbsoluteFile f)))) f])))
                           children)))))))))

(defn- source-files
  "Merge import roots without silently replacing a module or data file."
  [roots]
  (let [roots
        (if (instance? File roots) [roots] roots)

        files
        (mapcat import-root-files roots)]

    (when (some (fn [[_ entries]]
                  (> (count entries) 1))
                (group-by first files))
      (throw (ex-info "Extension source_paths contain conflicting relative file names"
                      {:type ::source-collision})))
    (vec (sort-by first files))))

(defn- code-sha
  "One digest over every `.py` under the import root. An extension's identity is
   its WHOLE tree, never its entry file alone: `def run(): import helper` reads
   `helper.py` at CALL time, so entry-only identity let a module edited after the
   load execute in the trusted context with no `/reload` behind it."
  [root]
  (util/sha256-hex (str/join
                     "\n"
                     (keep (fn [[^String rel ^File f]]
                             (when (str/ends-with? rel ".py")
                               (str rel " " (util/sha256-hex (Files/readAllBytes (.toPath f))))))
                           (source-files root)))))

(defonce ^:private snapshot-home
  ;; ONE temp tree per process for every frozen import root, removed at exit.
  ;; Workers already admit the staged guest-module directory as boot-time read-only
  ;; code. Keep snapshots there too, not in an unrelated system temp directory
  ;; that a session worker's OS jail cannot read.
  ;;
  ;; The shutdown hook is the tidy exit and a kill never runs one, so the tree is
  ;; also CLAIMED for this process' lifetime: `housekeeping/sweep-stale!` reclaims
  ;; the snapshot trees whose claim no living process holds.
  (delay (let [d (.toFile (Files/createTempDirectory (.toPath (io/file (pyext/guest-source-dir)))
                                                     "vis-ext-code"
                                                     (make-array FileAttribute 0)))]
           (paths/claim-dir! d)
           (.addShutdownHook (Runtime/getRuntime)
                             (Thread. ^Runnable
                                      (fn []
                                        (delete-tree! d))))
           d)))

(defn- freeze-root!
  "FREEZE an import root: copy it into a private temp tree and hand THAT to
   `sys.path`. After this the extension's own imports resolve against the bytes
   this load admitted - a module edited or planted next to it afterwards is
   invisible until the next `/reload`, which is the whole freshness contract.

   Returns `{:dir <frozen dir> :code-sha <digest>}`; the digest is taken over the
   COPY, so an entry's `:code-sha` describes the bytes that actually ran."
  [roots]
  (let [files
        (source-files roots)

        dest
        (io/file @snapshot-home (str (java.util.UUID/randomUUID)))]

    (try (.mkdirs dest)
         (doseq [[rel ^File f] files]
           (let [t (io/file dest rel)]
             (io/make-parents t)
             (io/copy f t)))
         {:dir dest :code-sha (code-sha dest)}
         (catch Throwable t (delete-tree! dest) (throw t)))))

(def ^:private ^:dynamic *reload-phases*
  "Nil, or an atom of the timed phases of one reload (#422)."
  nil)

(defn- note-phase!
  "During a reload, record `phase` with its `detail`, its milliseconds and `extra` facts."
  [phase detail ms extra]
  (when-let [phases *reload-phases*]
    (swap! phases conj
      (cond-> (merge {:phase phase :ms ms} extra)
        detail
        (assoc :detail detail)))))

(defn- record-phase!
  "During a reload, record `phase` with its `detail` and the milliseconds since `started`."
  ([phase detail started] (record-phase! phase detail started nil))
  ([phase detail started extra]
   (note-phase! phase detail (quot (- (System/nanoTime) (long started)) 1000000) extra)))

(defn- timed-phase
  "Call `f`. During a reload, record how long `phase` took, also when `f` throws.
   A load that waits for this one can then log the phase that runs now."
  [phase detail f]
  (if *reload-phases*
    (let [started (System/nanoTime)
          before (holder-phase! (cond-> {:phase phase :phase-since started}
                                  detail
                                  (assoc :detail detail)))]

      (try (f) (finally (holder-phase! before) (record-phase! phase detail started))))
    (f)))

(defn- with-reload-phases
  "Call `f` with a phase record. The outermost call logs every phase and the total (#422)."
  [f]
  (if *reload-phases*
    (f)
    (binding [*reload-phases* (atom [])]
      (let [started (System/nanoTime)]
        (try (f)
             (finally (tel/log! {:level :info
                                 :id ::reload-phases
                                 :data {:project-root workspace/*workspace-root*
                                        :session-id (:session-id extension/*current-environment*)
                                        :background? *background-load?*
                                        :total-ms (quot (- (System/nanoTime) started) 1000000)
                                        :phases @*reload-phases*}})))))))

(defn- entry-label
  "A short name for an extension entry file: its package for `<package>/<version>/extension.py`."
  [^File f]
  (let [names (->> (paths/ancestor-chain (.getParentFile f))
                   (map #(.getName ^File %))
                   (remove #(or (= "current" %) (re-matches #"\d+\.[\w.+-]*" %))))]
    (if (= "extension.py" (.getName f))
      (or (first names) (.getName f))
      (str/replace (.getName f) #"\.py$" ""))))

(defn- shared-environment?
  "True when the project's `python.environment` selects shared packages for `project`.
   The setting covers uv projects inside the project tree only."
  [project-root ^File project]
  (boolean (and project-root
                (.startsWith (.toPath (.getCanonicalFile project))
                             (.toPath (.getCanonicalFile (io/file project-root))))
                (binding [workspace/*workspace-root* project-root]
                  (python-runtime/shared-environment?)))))

(defn- claim-package-snapshot!
  "Claim the managed package snapshot that `project` loads from, so that
   `extension sync --prune` in another process keeps it while this process runs
   (#444). Only a snapshot with an install receipt next to a `current` link gets a
   claim; a local source project gets no claim file."
  [^File project]
  (when-let [^File snapshot (paths/nearest-ancestor (fn [^File dir]
                                                      (and (.isFile (io/file dir "receipt.json"))
                                                           (some-> (.getParentFile dir)
                                                                   (io/file "current")
                                                                   .toPath
                                                                   Files/isSymbolicLink)))
                                                    (.getCanonicalFile project))]
    (try (paths/with-claim-lock (.getParentFile (.getParentFile snapshot))
                                #(paths/claim-dir! snapshot))
         (catch Throwable t
           (tel/log! {:level :debug
                      :id ::snapshot-claim-lock-failed
                      :data {:snapshot (.getPath snapshot) :error (ex-message t)}})
           (paths/claim-dir! snapshot)))))

(defn- prepare-root!
  "Snapshot sources and prepare dependencies for an admitted project catalog.
   Unmanaged explicit-directory scans prepare missing environments only when requested.
   A package environment this pass's sync already checked is reused, not checked again.
   A project with `python.environment: shared` prepares its uv projects in shared packages."
  [{:keys [roots dependencies project automatic? package-metadata sync-projects? site-packages
           project-root]}]
  (some-> project claim-package-snapshot!)
  (let [frozen (timed-phase :snapshot
                            (when-let [^File root (if (instance? File roots) roots (last roots))]
                              (.getName root))
                            #(freeze-root! roots))]
    (try (let [prepare? (or automatic? sync-projects?)
               packages (when project
                          (timed-phase :environment
                                       (.getName ^File project)
                                       #(or (get site-packages (.getCanonicalPath ^File project))
                                            (cond (shared-environment? project-root project)
                                                  (str ((if prepare?
                                                          python-runtime/ensure-shared-project!
                                                          python-runtime/prepared-shared-project)
                                                         project))
                                                  (or sync-projects?
                                                      (python-runtime/project-environment-exists?
                                                        project))
                                                  (str ((if prepare?
                                                          python-runtime/ensure-project!
                                                          python-runtime/prepared-project)
                                                         project))))))]

           (when (and (not project) (seq dependencies))
             (let [result (try (python-runtime/pip-install! {:target (runtime/packages-dir)
                                                             :upgrade? true}
                                                            dependencies)
                               (catch Throwable t
                                 (throw (python-runtime/installer-error "pip"
                                                                        :install
                                                                        (assoc (ex-data t)
                                                                          :out (.getMessage t))))))]
               (when-not (zero? (long (or (:exit result) 1)))
                 (throw (python-runtime/installer-error "pip" :install result)))))
           (assoc frozen
             :roots roots
             :packages packages
             :project-root project-root
             :package-metadata package-metadata))
         (catch Throwable t (delete-tree! (:dir frozen)) (throw t)))))

(defn ^:no-doc close-context!
  "Retire a registration after admitted calls drain. Session realizations remain
   owned by their sessions; another session's reload must not revoke them."
  [ctx]
  (when ctx
    (let [worker (locking op-hook-workers
                   (let [[worker :as row] (get @op-hook-workers ctx)]
                     (swap! op-hook-workers assoc ctx (assoc (vec (or row [nil nil nil])) 3 true))
                     worker))]
      (if worker
        (.shutdown ^ThreadPoolExecutor worker)
        (try (discard-context! ctx)
             (finally (swap! op-hook-workers dissoc ctx)))))))

(defn ^:no-doc drives-owned-view?
  "True when an extension namespace of sandbox `worker` drives an open owned live
   view or holds an open app. [[close-session-contexts!]] would close that view or
   disconnect that app."
  [worker]
  (boolean (some (fn [[[k _] row]]
                   (and (= worker k) (view/owner-context-open? (:context row))))
                 @session-contexts)))

(defn ^:no-doc close-session-contexts!
  "Stop the session's separate trusted extension worker and forget its namespaces.
   Teardown does not enter an interpreter that may be blocked in native code."
  [worker]
  (with-session-contexts
    (pyext/close-extension-admission! worker)
    ;; A build in progress publishes nothing for a closed session.
    (swap! context-builds (fn [builds]
                            (reduce-kv (fn [acc k build]
                                         (cond-> acc
                                           (= worker (first k))
                                           (assoc k (assoc build :closed? true))))
                                       builds
                                       builds)))
    (let [locals (into []
                       (filter (fn [[[k _] _]]
                                 (= worker k)))
                       @session-contexts)
          ;; Resolve the workers now: a discarded context no longer names its worker.
          workers (into [] (distinct) (cons (pyext/extension-worker-key worker)
                                            (map #(worker-for (:context (second %))) locals)))]
      ;; Teardown does not wait for a worker process while it holds the lock.
      (after-session-unlock! #(run! stop-trusted-worker! workers))
      (when (seq locals)
        (swap! session-contexts #(apply dissoc % (map first locals)))
        (doseq [[_ row] locals]
          (discard-context! (:context row) false)))))
  nil)

(defn prewarm-session-contexts!
  "Start the session contexts that the first block of sandbox `worker` calls, in the
   background. That block calls the context callback and operation hooks of each active
   Python extension, so their workers start while the sandbox builds (#396). A failure
   is only logged: the first real call builds the context again."
  [worker env active-extensions]
  (let [env (assoc env :python-context worker)]
    (doseq [ext active-extensions
            :when (or (:ext/ctx-fn ext) (seq (:ext/op-hooks ext)))
            :let [ext-name (:ext/name ext)
                  entry (replacement-entry ext-name env)]
            :when entry]

      (future (try (session-context! [worker ext-name] entry (context-builder worker ext-name entry env))
                   (catch Throwable t
                     (tel/log! {:level :debug
                                :id ::prewarm-failed
                                :data {:extension (str ext-name) :error (ex-message t)}})))))
    nil))

(def ^:private spare-warmup-python
  "Import the SDK in a spare extension worker before its first context."
  "import asyncio, dataclasses, inspect, types
__import__('vis_sdk').load()
")

(defn- spare-packages
  "The package keys of the spares to keep: the one shared extension worker of a session,
   while an extension is loaded (#407)."
  []
  (when (seq @loaded) [nil]))

(defn keep-spare-workers!
  "Keep a warm trusted worker ready for the next session's extension contexts (#407). A
   gateway calls this after its startup load. With `false`, stop the spares."
  ([] (keep-spare-workers! true))
  ([keep?]
   ;; Perf pass 2026-10-31: a spare that no loaded extension used held a 48 MB worker
   ;; for the life of the gateway.
   (pyext/keep-spares! (when keep? spare-warmup-python) (spare-packages))))

(defn prestart-shared-worker!
  "Start the shared trusted worker in the background and warm it: the runtime, the
   SDK body and `extension_package.py`. A gateway calls this before it opens its
   database, so the spawn is off the path of the first session. A global catalog
   without entries starts nothing, as before. Returns a future. A failure is logged,
   and the first extension load then starts the worker itself."
  []
  (future (try (let [scope {:dirs [(config/global-extensions-dir)] :global true}]
                 (when (seq (scan (:dirs scope) (:files (scope-glob-entries scope))))
                   (pyext/prestart-worker! pyext/shared-key
                                           (str spare-warmup-python @package-python))))
               (catch Throwable t
                 (tel/log! {:level :warn
                            :id ::prestart-failed
                            :data {:error (or (ex-message t) (str t))}
                            :msg "Could not start the shared Python worker early"})))))

(defonce ^:private registration-manifests?
  ;; True while the loader registers unchanged extensions from their saved manifests.
  (atom false))

(defn use-registration-manifests!
  "Register an unchanged extension from its saved manifest and evaluate it at the first
   Python operation in its registration namespace (#407). A gateway turns this on before
   its startup load. `/reload --all` always evaluates every file."
  [on?]
  (reset! registration-manifests? (boolean on?)))

(def ^:private manifest-host
  "The digest of the Python that turns an extension file into its registration data."
  (delay (util/sha256-hex (str bootstrap-python
                               (classpath-src "vis-host-python/vis_sdk.py")
                               (classpath-src "vis-host-python/vis_results.py")))))

(defn- manifest-file
  "The saved registration of the extension file `path` in `project-root`."
  ^File [project-root path]
  (io/file (.getParentFile (io/file (runtime/packages-dir)))
           "registrations"
           (str (util/sha256-hex (util/canonical-json [project-root path])) ".json")))

(defn- manifest-digest [inputs] (util/sha256-hex (util/canonical-json [@manifest-host inputs])))

(defn- read-manifest
  "`{:file :registration}` for the saved registration of `path`, when `inputs-for` gives
   the inputs that it was saved with. `inputs-for` takes the declared env of the manifest."
  [project-root path inputs-for]
  (let [f (manifest-file project-root path)]
    (when (.isFile f)
      (try (let [saved (json/read-json (slurp f) :key-fn identity)
                 sealed (get saved "registration")
                 declared (mapv (fn [n]
                                  {:name n})
                                (checked-env-names (get sealed "env")))]

             (when (and (map? sealed)
                        (= (get saved "inputs") (manifest-digest (inputs-for declared))))
               {:file f :registration sealed}))
           (catch Throwable _ nil)))))

(defn- write-manifest!
  "Save the sealed registration of `path` with a digest of its `inputs`, readable only by
   the owner. A failure costs only speed."
  [project-root path inputs sealed]
  (let [f
        (manifest-file project-root path)

        staged
        (io/file (.getParentFile f) (str (.getName f) "." (random-uuid) ".tmp"))]

    (try
      (io/make-parents f)
      (spit staged (json/write-json-str {"inputs" (manifest-digest inputs) "registration" sealed}))
      (try (java.nio.file.Files/setPosixFilePermissions
             (.toPath staged)
             (java.nio.file.attribute.PosixFilePermissions/fromString "rw-------"))
           (catch UnsupportedOperationException _ nil))
      (java.nio.file.Files/move (.toPath staged)
                                (.toPath f)
                                (into-array java.nio.file.CopyOption
                                            [java.nio.file.StandardCopyOption/ATOMIC_MOVE
                                             java.nio.file.StandardCopyOption/REPLACE_EXISTING]))
      (catch Throwable t
        (.delete staged)
        (tel/log!
          {:level :debug :id ::manifest-write-failed :data {:file path :error (ex-message t)}})))))

(defn- load-file!
  "Evaluate one extension file in a fresh trusted context and register the
   extension it declares. The import root - the file's own directory - is FROZEN
   into a private snapshot first and THAT is prepended to `sys.path`, so a
   sibling package/module (`my_ext.py` next to a `mypkg/` package, or its own
   `*_impl.py` helpers) imports with a plain `import mypkg` AND imports the bytes
   this load admitted. Pointed at the live directory instead, a lazy
   `import helper` inside a symbol would execute whatever the disk holds when the
   call finally runs - new code in the trusted context with no `/reload` anywhere
   in the chain.

   `frozen` reuses an already-frozen root: one freeze per root per load pass,
   and the heal path re-runs its entry against the root it was admitted with.

   `manifest` is the saved registration of an unchanged file. It registers the file
   without an evaluation, and the context opens at its first Python operation.

   Returns `{:path :sha :code-sha :snapshot :ext-name :context :sealed}`; throws (with
   the context closed) on any failure. `:sealed` is nil for a manifest."
  ([^File f] (load-file! f nil))
  ([^File f frozen] (load-file! f frozen nil))
  ([^File f frozen claimed] (load-file! f frozen claimed nil))
  ([^File f frozen claimed manifest]
   (let [path
         (.getCanonicalPath f)

         frozen
         (or frozen (prepare-root! (extension-plan f)))

         ^File snap
         (:dir frozen)

         source
         (slurp (io/file snap (.getName f)))

         sha
         (util/sha256-hex source)

         project-root
         (:project-root frozen)

         project-path
         (entry-project-path path project-root)

         bound-env
         (when project-root {:workspace/root project-root ::project-path project-path})

         initialized
         (if manifest
           (deferred-extension-context! pyext/shared-key
                                        (.getName f)
                                        snap
                                        path
                                        source
                                        (:packages frozen)
                                        bound-env
                                        (:registration manifest)
                                        #(io/delete-file (:file manifest) true))
           (initialize-extension-context! pyext/shared-key
                                          (.getName f)
                                          snap
                                          path
                                          source
                                          (:packages frozen)
                                          bound-env))

         ctx
         (:context initialized)]

     (try
       (let [reg (:registration initialized)]
         (when (nil? reg)
           (throw (ex-info (str "No Extension in " (.getName f))
                           {:type ::no-registration :file path})))
         (let [metadata (:package-metadata frozen)
               spec (registration->spec ctx reg)
               ;; #399: a glob entry never replaces another file's extension by name.
               _ (when-let [owner (when claimed (claimed (:ext/name spec)))]
                   (throw (ex-info (str "Extension `"
                                        (:ext/name spec)
                                        "` is already loaded from "
                                        owner
                                        "; give one of the two files another extension name")
                                   {:type ::name-conflict :extension (:ext/name spec) :file path})))
               _ (when (and metadata (not= (get metadata "name") (:ext/name spec)))
                   (throw (ex-info "Extension name must match normalized project.name" {})))
               spec (if metadata
                      (cond-> (assoc spec
                                :ext/version (get metadata "version")
                                :ext/kind (get metadata "category")
                                :ext/description (get metadata "description")
                                :ext/skills (discovery/read-package-skills snap metadata))
                        (get metadata "repository")
                        (assoc :ext/repository (get metadata "repository")))
                      spec)
               ;; The tier tag lets a session that does not read this tier turn the
               ;; extension off (see `scoped/engine-mode`).
               validated (if-let [root (:project-root frozen)]
                           (extension/project-extension (cond-> (assoc spec
                                                                  :ext/source-scope "project")
                                                          ;; #399: the nested project whose rules apply.
                                                          (seq project-path)
                                                          (assoc :ext/project-path project-path))
                                                        (keep :ext (vals (scope-entries root))))
                           (extension/register-extension! (assoc spec :ext/source-scope "global")))]

           (tel/log! {:level :info
                      :id ::loaded
                      :data {:file path :ext (:ext/name spec)}
                      :msg (str "Python extension '" (:ext/name spec) "' loaded from " path)})
           {:path path
            :project-root (:project-root frozen)
            :project-path project-path
            :sha sha
            :code-sha (:code-sha frozen)
            :roots (:roots frozen)
            :packages (:packages frozen)
            :package-metadata (:package-metadata frozen)
            :snapshot (.getCanonicalPath snap)
            :source source
            :ext-name (:ext/name spec)
            :ext validated
            :context ctx
            :callables (registration-callables (:registration initialized))
            :sealed (:sealed initialized)}))
       (catch Throwable t (close-context! ctx) (throw t))))))

(defn- live-symbol-fn
  "The CURRENTLY registered fn for `[ext-name sym]`, after `dead-ctx` was torn
   down underneath an already-captured binding (issue #103).

   `loaded` is the loader's own truth. When its entry for this extension still
   points at `dead-ctx` - or at another context that is itself gone - the
   registry is stale too: a cached session env, a sandbox binding and the
   registry can all hold the very same closed context. The file is then
   re-evaluated HERE, because `load-python-extensions!` would refuse: its
   fingerprint gate sees an unchanged file. Change listeners are notified so the
   other live surfaces pick the fresh rows up as well.

   The rebuild runs the bytes THIS PROCESS LOADED and no others: healing is the
   one re-execution with no human act behind it, so a file edited since the load
   is refused and waits for `/reload`.

   Returns nil when the extension is gone, its file changed, or the rebuild
   fails; the caller then reports the original failure."
  [ext-name sym dead-ctx]
  (try
    (when-let [[entry-key entry] (or (first (filter (fn [[_ e]]
                                                      (identical? dead-ctx (:context e)))
                                                    @loaded))
                                     (first (filter (fn [[_ e]]
                                                      (= ext-name (:ext-name e)))
                                                    (concat (scope-entries (workspace/cwd-root))
                                                            (scope-entries nil)))))]
      (let [entry
            (if-not (or (identical? dead-ctx (:context entry)) (context-dead? (:context entry)))
              entry
              ;; The rebuild re-executes the extension, and its whole import root
              ;; may have moved since this process loaded it — a heal is not a back
              ;; door for bytes nobody reloaded, and a sidecar module is as much the
              ;; extension as its entry file. A process serves exactly what its own
              ;; start or the last `/reload` loaded, so a changed tree heals into
              ;; nothing and the caller reports the original failure until the next
              ;; `/reload`.
              (if-not (= (:code-sha entry) (code-sha (:roots entry)))
                (do (tel/log! {:level :warn
                               :id ::heal-refused
                               :data {:extension ext-name :file (:path entry)}
                               :msg (str "Python extension '" ext-name
                                         "' changed on disk since it was loaded - not running the"
                                         " new version; run /reload to pick it up")})
                    nil)
                (let [rebuilt (load-file! (io/file (:path entry))
                                          (let [snap (io/file (:snapshot entry))]
                                            (when (.isDirectory snap)
                                              {:dir snap
                                               :project-root (:project-root entry)
                                               :code-sha (:code-sha entry)
                                               :roots (:roots entry)
                                               :packages (:packages entry)
                                               :package-metadata (:package-metadata entry)})))]
                  (swap! loaded assoc
                    entry-key
                    (assoc (dissoc rebuilt :sealed) :order (:order entry)))
                  (close-context! dead-ctx)
                  (tel/log! {:level :info
                             :id ::context-rebuilt
                             :data {:extension ext-name :file (:path entry) :symbol (str sym)}
                             :msg
                             (str "Rebuilt torn-down context for Python extension '" ext-name "'")})
                  (when-let [root (:project-root entry)]
                    (extension/set-project-extensions!
                      root
                      (keep :ext (sort-by :order (vals (scope-entries root))))))
                  (notify-change-listeners!
                    {:project-root (:project-root entry)
                     :extensions (vec (keep :ext (vals (scope-entries (:project-root entry)))))
                     :removed []})
                  rebuilt)))]
        (some (fn [e]
                (when (= sym (:ext.symbol/symbol e)) (:ext.symbol/fn e)))
              (get-in (:ext entry) [:ext/engine :ext.engine/symbols]))))
    (catch Throwable t
      (tel/log! {:level :warn
                 :id ::heal-failed
                 :data {:extension ext-name :symbol (str sym) :error (ex-message t)}
                 :msg (str "Could not recover Python extension '" ext-name "' - " (ex-message t))})
      nil)))

(declare register-loader-extension!)

(defn- release-scan-snapshots!
  "Release roots of a completed or superseded scan and remove unused snapshots."
  [snapshots old-snapshots]
  (with-session-contexts
    (swap! loading-snapshots #(apply disj % snapshots))
    (doseq [snapshot (distinct (concat old-snapshots snapshots))]
      (delete-unused-snapshot! snapshot))))

(defn- prepare-scope-scan!
  "Pin entry paths, plan their imports and prepare each distinct root before publication."
  [{:keys [dirs project-root sync-projects? site-packages preparation-failures force-scan?]
    :as scope}]
   (let [dirs
         (or dirs [])

         globbed
         (scope-glob-entries scope)

         glob-paths
         (set (map #(.getCanonicalPath ^File %) (:files globbed)))

         preparation-failures
         (into (vec preparation-failures) (:failures globbed))

         files
         (mapv #(.getCanonicalFile ^File %) (scan dirs (:files globbed)))

         blocked
         (into {} (map (juxt :file identity)) preparation-failures)

         plans
         (timed-phase :plans
                      nil
                      #(with-package-context
                         (fn []
                           (into {}
                                 (map (fn [f]
                                        [f
                                         (try (when-let [failure (get blocked
                                                                      (.getCanonicalPath ^File f))]
                                                (throw (ex-info (:error failure)
                                                                {:extension (:extension failure)})))
                                              (assoc (extension-plan f)
                                                :sync-projects? sync-projects?
                                                :site-packages site-packages
                                                :project-root project-root)
                                              (catch Throwable t {:error t}))])
                                      files)))))

         root-key
         (juxt :roots :dependencies :project :automatic?)

         code-sha-for
         (memoize (fn [roots]
                    (try (code-sha roots) (catch Throwable _ ::invalid-sources))))

         fp
         (timed-phase :fingerprint
                      nil
                      #(conj (mapv (fn [^File f]
                                     (let [{:keys [error roots]} (get plans f)]
                                       [(.getCanonicalPath f)
                                        (try (util/sha256-hex (slurp f))
                                             (catch Throwable _ ::unreadable-source))
                                        (if error ::invalid-sources (code-sha-for roots))]))
                                   files)
                             [::preparation preparation-failures]))

         prepared
         (atom {})]
     (try
       (when (or force-scan? (not= fp (get @last-fingerprint project-root)))
         (doseq [f files
                 :let [plan (get plans f)
                       key (root-key plan)]
                 :when (and (not (:error plan)) (not (contains? @prepared key)))]
           (preparing-package! (get-in plan [:package-metadata "name"]))
           (let [frozen (try (prepare-root! plan) (catch Throwable t {:error t}))]
             (when-let [^File dir (:dir frozen)]
               (with-session-contexts
                 (swap! loading-snapshots conj (.getCanonicalPath dir))))
             (swap! prepared assoc key frozen))))
       {:plans plans
        :files files
        :fp fp
        :glob-paths glob-paths
        :preparation-failures preparation-failures
        :snapshots (mapv #(.getCanonicalPath ^File %) (keep :dir (vals @prepared)))
        :frozen-for (fn [f]
                      (let [plan (get plans f)
                            frozen (get @prepared (root-key plan))]
                        (when-let [error (or (:error plan) (:error frozen))] (throw error))
                        frozen))}
       (catch Throwable t
         (release-scan-snapshots! (mapv #(.getCanonicalPath ^File %) (keep :dir (vals @prepared)))
                                  nil)
         (throw t)))))

(defn- package-entry-container
  "The directory shared by versioned entry points of one linked package."
  [path]
  (let [^File file (io/file path)
        ^File container (some-> file .getParentFile .getParentFile)]
    (when (and (= "extension.py" (.getName file)) container
               (Files/isSymbolicLink (.toPath (io/file container "current"))))
      (.getCanonicalPath container))))

(defn- last-good-entry
  [entries path package]
  (or (some (fn [entry] (when (= path (:path entry)) entry)) entries)
      (when package
        (some (fn [entry] (when (= package (get-in entry [:package-metadata "name"])) entry))
              entries))
      (when-let [container (package-entry-container path)]
        (some (fn [entry] (when (= container (package-entry-container (:path entry))) entry))
              entries))))

(defn- load-scope!
  "Register the prepared scope. Keep unchanged files and retain a failed file's last good entry."
  [{:keys [project-root all? force-scan? prepared-scan]}]
  (register-loader-extension!)
  (let [{:keys [files fp plans glob-paths preparation-failures frozen-for]}
        prepared-scan
        blocked (into {} (map (juxt :file identity)) preparation-failures)

         ;; One reload resolves each env name once: a name can run a keychain or helper.
         env-value
         (memoize config/extension-env-value)

         ;; One digest for each package directory and pass: many extensions share one.
         package-digest
         (memoize (fn [packages]
                    (package-sources (or packages (runtime/packages-dir)))))

         file-inputs
         (fn [^File f declared packages]
           (let [path
                 (.getCanonicalPath f)

                 [_ sha source-sha]
                 (some #(when (= path (first %)) %) fp)]

             {:sha sha
              :code-sha source-sha
              :plan (plan-inputs (get plans f))
              :environment (when-let [project (:project (get plans f))]
                             (try (shared-environment? project-root project)
                                  (catch Throwable _ ::unknown-environment)))
              :packages (package-digest packages)
              :env (util/sha256-hex (util/canonical-json (into (sorted-map)
                                                            (resolve-declared-env (map :name
                                                                                       declared)
                                                                                  env-value))))}))

         failed-before
         (into #{}
               (keep #(when (= project-root (:project-root %))
                        (.getCanonicalPath (io/file (:file %)))))
               @failures)

         ;; The saved registration of an unchanged file that loaded cleanly (#407).
         manifest
         (memoize
           (fn [^File f]
             (let [path (.getCanonicalPath f)]
               (when (and @registration-manifests? (not all?) (not (failed-before path)))
                 (when-let [frozen (try (frozen-for f)
                                        (catch Throwable _ nil))]
                   (read-manifest project-root path #(file-inputs f % (:packages frozen))))))))

         reloaded
         (atom 0)

         ;; Contexts that this scan replaced or removed. They close after publication.
         retired
         (atom [])]

     (if (and (not force-scan?) (= fp (get @last-fingerprint project-root)))
       {:loaded (count (scope-entries project-root))
        :reloaded 0
        :failed (count (filter #(= project-root (:project-root %)) @failures))
        :changed? false}
       (let [old-loaded
             (scope-entries project-root)

             old-names
             (set (map :ext-name (vals old-loaded)))

             scanned
             (set (map (fn [^File f]
                         (.getCanonicalPath f))
                       files))

             ;; #399: a name clash that involves a glob entry fails the later file.
             claimed
             (fn [path ext-name]
               (some (fn [[[_ opath] {oname :ext-name}]]
                       (when (and (= oname ext-name)
                                  (not= opath path)
                                  (scanned opath)
                                  (or (glob-paths path) (glob-paths opath)))
                         opath))
                     (scope-entries project-root)))]

         (try
           (swap! failures #(vec (remove (fn [failure]
                                           (= project-root (:project-root failure)))
                                   %)))
           ;; Build-then-swap, file by file. A file that reloads cleanly swaps in
           ;; (its PREVIOUS context is closed only after the new one is live); a
           ;; file that FAILS keeps its last-good entry — still registered, context
           ;; still open — untouched. So a failed reload never leaves the stale
           ;; old+dead mix issue #44 reported (old symbols bound to a CLOSED
           ;; namespace → every door gone, new symbols missing):
           ;; the live surface holds the working last-good module wholesale.
           ;; `vis-agent doctor` (a fresh process, no last-good) and a live `/reload`
           ;; run the SAME loader and diverge only in the fallback for a failed
           ;; load — nothing to fall back to vs. the retained last-good.
           (doseq [^File f files]
             (let [path (.getCanonicalPath f)
                   entry-key [project-root path]
                   previous (get @loaded entry-key)
                   prev-ctx (:context previous)]

               (if (and (not all?)
                        previous
                        (not (failed-before path))
                        (not (context-dead? prev-ctx))
                        (or (pending-context? prev-ctx) (pyext/worker-live? (worker-for prev-ctx)))
                        (= (:inputs previous)
                           (file-inputs f (get-in previous [:ext :ext/env]) (:packages previous))))
                 ;; Unchanged: keep the live entry; only its scan position can move.
                 (swap! loaded assoc-in [entry-key :order] (.indexOf ^java.util.List files f))
                 (try
                   (swap! reloaded inc)
                   (let [{:keys [ext-name] :as entry}
                         (as-> (timed-phase :register
                                            (entry-label f)
                                            #(load-file!
                                               f
                                               (or (frozen-for f)
                                                   (throw (ex-info "No prepared extension root"
                                                                   {:file path})))
                                               (partial claimed path)
                                               (manifest f)))
                           entry
                           (assoc entry
                             :order (.indexOf ^java.util.List files f)
                             :inputs
                             (file-inputs f (get-in entry [:ext :ext/env]) (:packages entry))))
                         sealed (:sealed entry)
                         entry (dissoc entry :sealed)]

                     (when (and @registration-manifests? sealed)
                       (write-manifest! project-root path (:inputs entry) sealed))
                     ;; A later file (project dir) registering the same extension
                     ;; name supersedes an earlier one at a DIFFERENT path — the
                     ;; registry already swapped the registration; close the
                     ;; superseded context so its adapters can't linger.
                     (doseq [[opath {oname :ext-name octx :context}] (scope-entries project-root)
                             :when (and (= oname ext-name) (not= opath entry-key))]

                       (swap! retired conj octx)
                       (swap! loaded dissoc opath))
                     (swap! loaded assoc entry-key entry)
                     (swap! retired conj prev-ctx))
                   (catch Throwable t
                     (let [hint (installed-api-update-hint path project-root (ex-message t))
                           error (if hint (str (ex-message t) "." hint) (ex-message t))
                           package (or (:extension (get blocked path))
                                       (get-in plans [f :package-metadata "name"]))
                           previous (last-good-entry (vals old-loaded) path package)
                           [_ sha source-sha] (some #(when (= path (first %)) %) fp)]

                       (tel/log! {:level :warn
                                  :id ::load-failed
                                  :data {:file (str f) :error error}
                                  :msg (str "Python extension failed to load: " f " — " error)})

                       (swap! failures conj
                         (merge (select-keys (ex-data t) [:changed-inputs :changed-distributions])
                                {:file (str f)
                                 :project-root project-root
                                 :error error
                                 :older-vis-api? (boolean hint)
                                 :extension (or (:extension (ex-data t)) (:ext-name previous))
                                 :stale? (boolean previous)
                                 :loaded-fingerprint
                                 (when previous
                                   (util/sha256-hex (util/canonical-json
                                                      (select-keys previous [:sha :code-sha]))))
                                 :requested-fingerprint
                                 (util/sha256-hex (util/canonical-json
                                                    {:sha sha :code-sha source-sha}))}))))))))
           ;; An install can fail before there is an entry to scan.
           (swap! failures into
             (for [failure preparation-failures
                   :when (not (scanned (:file failure)))]
               (cond-> failure
                 (last-good-entry (vals old-loaded) (:file failure) (:extension failure)) (assoc :stale? true))))
           ;; Keep a failed replacement's last good snapshot even when `current` moved.
           (let [retained (into #{} (keep (fn [{:keys [file stale? extension] :as failure}]
                                           (when (and stale? (= project-root (:project-root failure)))
                                             (:path (last-good-entry (vals old-loaded) file extension))))) @failures)]
             (doseq [[opath {:keys [ext-name path] :as e}]
                     (scope-entries project-root)
                     :when (and (not (scanned path)) (not (retained path)))]
               (when-not project-root
                 (try (extension/deregister-extension! ext-name) (catch Throwable _)))
               (swap! retired conj (:context e))
               (swap! loaded dissoc opath)))
                      (swap! last-fingerprint assoc project-root fp)
           ;; Propagate to live surfaces (cached session envs, TUI slash
           ;; palette). Without this a /reload only updates the GLOBAL
           ;; registry: new extensions stay invisible to running sessions
           ;; and stale env rows keep calling into the closed contexts.
           (let [entries
                 (sort-by :order (vals (scope-entries project-root)))

                 new-names
                 (set (map :ext-name entries))]

             (when project-root
               (extension/set-project-extensions! project-root (keep :ext entries)))
             (notify-change-listeners! {:project-root project-root
                                        :extensions (vec (keep :ext entries))
                                        :removed (vec (sort (remove new-names old-names)))
                                        :complete? (and (empty? preparation-failures)
                                                        (not-any? #(and (= project-root
                                                                           (:project-root %))
                                                                        (not (:stale? %)))
                                                                  @failures))}))
           {:loaded (count (scope-entries project-root))
            :reloaded @reloaded
            :failed (count (filter #(= project-root (:project-root %)) @failures))
            :changed? true}
           (finally
             ;; The code that this scan replaced still runs in these workers (#475).
             (mark-stale-workers! @retired)
             ;; Retire replaced contexts only after the catalog is published, so a registry
             ;; lookup never answers adapters of a closed context (#445).
             (doseq [ctx @retired]
               (try (close-context! ctx)
                    (catch Throwable t
                      (tel/log!
                        {:level :warn :id ::context-retire-failed :data {:error (ex-message t)}}))))
             (try (retire-stale-workers!)
                  (catch Throwable t
                    (tel/log!
                      {:level :warn :id ::worker-restart-failed :data {:error (ex-message t)}})))
             ;; A reload can unload the last extension: keep a spare only while one is loaded.
             (try (pyext/retain-spares! (spare-packages))
                  (catch Throwable t
                    (tel/log!
                      {:level :warn :id ::retain-spares-failed :data {:error (ex-message t)}})))
             (release-scan-snapshots! [] (keep :snapshot (vals old-loaded)))))))))

(defonce ^:private ^ReentrantLock ensure-load-lock (ReentrantLock.))

(defonce ^:private foreground-loads
  ;; Foreground loads that wait for `ensure-load-lock`. A background load yields to them.
  (AtomicLong. 0))

(defonce ^:private ^ReentrantLock foreground-gate
  ;; Guards the signal that the last waiting foreground load got the load lock.
  (ReentrantLock.))

(defonce ^:private ^Condition foreground-done (.newCondition foreground-gate))

(defn- await-foreground-loads!
  "Block until no foreground load waits for the load lock. A virtual thread parks here
   without a poll and without pinning its carrier."
  []
  (.lock foreground-gate)
  (try (while (pos? (.get ^AtomicLong foreground-loads)) (.await foreground-done))
       (finally (.unlock foreground-gate))))

(defn- end-foreground-wait!
  "Count one foreground load out of the wait, and wake the background loads after the last."
  []
  (.lock foreground-gate)
  (try (when (zero? (.decrementAndGet ^AtomicLong foreground-loads)) (.signalAll foreground-done))
       (finally (.unlock foreground-gate))))

(def ^:private load-lock-report-ms
  "A load that waits for the load lock logs the holder each time this much time passes."
  10000)

(defn- lock-load!
  "Take the load lock. An interrupt stops a waiting turn (#498). While the wait lasts,
   log at intervals the load that holds the lock and its running phase (#493)."
  []
  (let [requested (System/nanoTime)
        interruptible? (and (not *background-load?*)
                            (identical? *interruptible-load-thread* (Thread/currentThread)))]
    (loop [interrupted? false]
      (let [outcome (try (.tryLock ensure-load-lock (long load-lock-report-ms) TimeUnit/MILLISECONDS)
                         (catch InterruptedException e
                           (if interruptible? (throw e) ::interrupted)))]
        (cond (true? outcome) (when interrupted? (.interrupt (Thread/currentThread)))
              (= ::interrupted outcome) (recur true)
              :else (do (tel/log! {:level :warn
                                   :id ::load-lock-wait
                                   :data {:project-root workspace/*workspace-root*
                                          :session-id (:session-id extension/*current-environment*)
                                          :background? *background-load?*
                                          :waited-ms (quot (- (System/nanoTime) requested) 1000000)
                                          :holder (holder-view)}}
                                  "extension load waits for another load")
                        (recur interrupted?)))))))

(defn- holding-load-lock
  "Call `f` as the named holder of the load lock that this thread took, then release the lock."
  [f]
  (try (reset! load-holder
               {:thread (Thread/currentThread)
                :project-root workspace/*workspace-root*
                :session-id (:session-id extension/*current-environment*)
                :background? *background-load?*
                :since (System/nanoTime)})
       (f)
       (finally (reset! load-holder nil) (.unlock ensure-load-lock))))

(defn- with-load-lock
  "Call `f` while this thread holds the load lock. A background load lets each waiting
   foreground load go first, so a session does not wait behind other projects (#407)."
  [f]
  (if (.isHeldByCurrentThread ensure-load-lock)
    (f)
    (do (if *background-load?*
          (loop []

            (await-foreground-loads!)
            (lock-load!)
            (when (pos? (.get ^AtomicLong foreground-loads)) (.unlock ensure-load-lock) (recur)))
          (do (.incrementAndGet ^AtomicLong foreground-loads)
              (try (lock-load!) (finally (end-foreground-wait!)))))
        (holding-load-lock f))))

(defn- retire-stale-workers-soon!
  "Restart the stale trusted workers now, or after the load that runs now."
  []
  (let [retire (fn []
                 ;; A load that waits for this restart reads its name in the log.
                 (holder-phase! {:phase :retire-workers :phase-since (System/nanoTime)})
                 (retire-stale-workers!))]
    (cond (.isHeldByCurrentThread ensure-load-lock) nil
          (.tryLock ensure-load-lock) (holding-load-lock retire)
          :else (future (with-load-lock retire)))))

(defn- with-phased-load-lock
  "[[with-load-lock]] inside one phase record, logged once by the outermost call.
   A wait for another thread's load is the `:lock-wait` phase. It names the load that
   held the lock when the wait started."
  [f]
  (with-reload-phases (fn []
                        (if (.isHeldByCurrentThread ensure-load-lock)
                          (f)
                          (let [requested (System/nanoTime)
                                holder (holder-view)]

                            (with-load-lock (fn []
                                              (record-phase! :lock-wait
                                                             nil
                                                             requested
                                                             (when holder {:holder holder}))
                                              (f))))))))

(defn- note-package-results!
  "Record where the preparation of each declared package spent its time, and log each
   failure. The log of a slow load then names the package, its step and the cause (#493)."
  [results]
  (when-let [wait (some #(get-in % ["timing" "lock_wait_ms"]) results)]
    (when (pos? (long wait)) (note-phase! :package-lock-wait nil wait nil)))
  (doseq [result results
          :let [name (get result "name")
                {:strs [ms catalog_ms git_ms environment_ms] :as timing} (get result "timing")]]

    (when ms
      (note-phase! :package-source
                   name
                   ms
                   (cond-> {:status (get result "status")}
                     catalog_ms (assoc :catalog-ms catalog_ms)
                     git_ms (assoc :git-ms git_ms))))
    (when environment_ms (note-phase! :package-environment name environment_ms nil))
    (when (= "kept" (get result "status"))
      (tel/log! {:level :warn
                 :id ::package-kept
                 :data {:extension name
                        :version (get result "version")
                        :error (get result "error")}}
                "extension package kept its installed version; its changed declaration failed"))
    (when (= "failed" (get result "status"))
      (tel/log! {:level :warn
                 :id ::package-preparation-failed
                 :data {:extension name
                        :file (get result "file")
                        :error (get result "error")
                        :timing timing}}
                "extension package preparation failed"))))

;; Packages that the last load of each scope folder kept at their installed version,
;; as {folder {:project-root root :packages {name result}}}; a global folder has a nil
;; root. Only the publication of a prepared scope in `run-scope-flight!` writes it (#504).
(defonce ^:private kept-packages (atom {}))

(defn- kept-package-summaries
  "One line for each package of the current project and the global scope that runs its
   installed version because its declaration failed."
  []
  (let [root (workspace/cwd-root)]
    (sort (for [[folder {:keys [project-root packages]}] @kept-packages
                :when (or (nil? project-root) (= root project-root))
                [name {:strs [version error]}] packages]
            (str "Extension package '" name "' in " (paths/abbreviate-home folder)
                 " runs its installed version " version
                 "; its declared version failed: " (util/redact-secret-text (str error)))))))

;; Scopes (nil = global) whose declared packages this process prepared. A project
;; first loaded through the process-directory fallback is prepared once a session
;; opens it.
(defonce ^:private prepared-scopes (atom #{}))

(defn- prepare-scope-packages!
  "Prepare declared packages independently. Return their environments and failures;
   a failed package never prevents the rest of the catalog from loading. A load never
   updates an installed package: only an explicit sync looks for a newer release (#493)."
  [scope project-root]
  (let [directory
        (first (:dirs scope))

        results
        (try (sync-packages! (assoc (select-keys scope [:global :project])
                               :trust true
                               :frozen true))
             (catch Exception error
               ;; A scope failure must also leave doctor and /reload available.
               (mapv (fn [^File file]
                       {"file" (.getCanonicalPath file)
                        "status" "failed"
                        "error" (str "Could not prepare extension packages: "
                                     (or (ex-message error) (str error)))})
                     (or (seq (scan (:dirs scope))) [(io/file directory)]))))

        failed
        (filter #(= "failed" (get % "status")) results)]

    (note-package-results! results)
    {:kept-packages (let [by-name (into {}
                                        (for [result results
                                              :when (= "kept" (get result "status"))]
                                          [(get result "name") result]))]
                      [(str directory) (when (seq by-name) {:project-root project-root :packages by-name})])
     :site-packages (into {}
                          (for [result
                                results

                                :let [packages
                                      (get result "site_packages")]
                                :when (and packages (not= "failed" (get result "status")))]

                            [(.getCanonicalPath (io/file (get result "path"))) packages]))
     :preparation-failures
     (mapv (fn [result]
             (let [name (get result "name")]
               {:file (or (get result "file")
                          (.getCanonicalPath (io/file directory name "current" "extension.py")))
                :extension name
                :project-root project-root
                :stale? false
                :error (get result "error")}))
           failed)}))

(defn- ready-scope-result
  "Read one completed catalog without waiting for unrelated scope preparation."
  [{:keys [project-root] :as scope} explicit? fingerprints prepared]
  (let [prepare? (and (not explicit?) (or (:global scope) (some? workspace/*workspace-root*)))]
    (when (or (not prepare?) (contains? prepared project-root))
      (::scope-result (meta (get fingerprints project-root))))))

(defn- unmatched-op-hook-findings
  "Doctor rows for each op hook that names no loaded tool or host operation. A hook
   on a name that only a project or a session can add is information, not a warning."
  []
  (for [{:keys [extension op suggestion kind]} (distinct (extension/unmatched-op-hooks
                                                           (extension/registered-extensions)))
        :let [hook (str "Extension '" extension "' has an op hook on `" op "`, which ")]]
    (case kind
      :door
      {:level :warn
       :check-id ::op-hook-target
       :message (str hook "is a host verb and not a tool, so the hook never runs.")
       :remediation
       "Write the name that py3 calls, such as `linear.get_issue` for one tool of an MCP server or `linear.*` for all."}

      :scoped
      {:level :info
       :check-id ::op-hook-target
       :message
       (str
         hook
         "names no tool that is loaded now. The hook runs only in a session that has an MCP server with that name.")
       :remediation "If the name is a tool of an extension, load that extension or correct the name."}

      {:level :warn
       :check-id ::op-hook-target
       :message (str hook "names no loaded tool or host operation, so the hook never runs.")
       :remediation
       (if suggestion
         (str "Write `" suggestion "`, the name that py3 calls.")
         "Write the name that py3 calls, or load the extension that owns the tool.")})))

(defn- warn-unmatched-op-hooks!
  "Log each op hook that does not run now, after a load that changed the extensions."
  [{:keys [changed?]}]
  (when changed?
    (doseq [{:keys [level message remediation]} (unmatched-op-hook-findings)]
      (tel/log! {:level level :id ::op-hook-target :msg (str message " " remediation)}))))

(defonce ^:private scope-flights (atom {}))

(defn- interruptible-load?
  []
  (and (not *background-load?*)
       (identical? *interruptible-load-thread* (Thread/currentThread))))

(defn- await-scope-flight!
  "Wait without cancelling the job that other turns may need."
  [{:keys [result progress]} owner?]
  (let [interruptible? (interruptible-load?)
        stage (if owner? :preparing :waiting)]
    (readiness/marking stage nil
      (loop [interrupted? false]
        (when owner? (readiness/mark! (or (:stage @progress) stage) (:package @progress)))
        (let [answer (try (if (and owner? readiness/*cell*)
                            (deref result 100 ::pending)
                            @result)
                          (catch InterruptedException e
                            (if interruptible? (throw e) ::interrupted)))]
          (case answer
            ::interrupted (recur true)
            ::pending (recur interrupted?)
            (do (when interrupted? (.interrupt (Thread/currentThread)))
                answer)))))))

(defn- scope-report
  [root]
  {:loaded (count (scope-entries root))
   :failed (count (filter #(= root (:project-root %)) @failures))
   :changed? false})

(defn- publish-scope!
  [{:keys [project-root reconcile-packages? prepared-scan] :as scope}]
  (let [result (if prepared-scan
                 (load-scope! scope)
                 (scope-report project-root))
        result (assoc result :extensions (vec (sort (keep :ext-name
                                                          (vals (scope-entries project-root))))))]
    (when reconcile-packages? (swap! prepared-scopes conj project-root))
    (when-let [fingerprint (get @last-fingerprint project-root)]
      (swap! last-fingerprint assoc project-root
        (vary-meta fingerprint assoc ::scope-result (assoc result :changed? false))))
    result))

(defn- refresh-package-paths!
  []
  (when (pyext/worker-live? pyext/shared-key)
    (timed-phase :package-paths nil
                 #(pyext/exec! pyext/shared-key runtime/default-session
                              (str "import package_paths; package_paths.refresh("
                                   (python-string-literal (runtime/packages-dir))
                                   ", reload=True)")))))

(defn- scope-current?
  [root flight]
  (identical? flight (get @scope-flights root)))

(defn- run-scope-flight!
  [{:keys [project-root reconcile-packages? scan? reload-paths?] :as scope} flight predecessor earlier]
  ;; Same-scope disk writers run in request order. A superseded flight cannot
  ;; publish, even when it was already preparing when the reload arrived.
  (when (or predecessor earlier)
    (reset! (:progress flight) {:stage :waiting})
    (when predecessor (await-scope-flight! predecessor false))
    (when earlier (await-scope-flight! earlier false))
    (reset! (:progress flight) {:stage :preparing}))
  (if-not (scope-current? project-root flight)
    ::superseded
    (let [scope (if reconcile-packages?
                  (merge scope (timed-phase :packages (if (:global scope) "global" "project")
                                            #(prepare-scope-packages! scope project-root)))
                  scope)
          scan (when scan? (prepare-scope-scan! scope))]
      (try
        (reset! (:progress flight) {:stage :waiting})
        (with-phased-load-lock
          (fn []
            ;; Requests that arrive after this check wait for this publication to finish.
            (if-not (locking scope-flights (scope-current? project-root flight))
              ::superseded
              (do (when reload-paths? (refresh-package-paths!))
                  (when-let [[folder kept] (:kept-packages scope)]
                    (swap! kept-packages #(if kept (assoc % folder kept) (dissoc % folder))))
                  (let [report (publish-scope! (assoc scope :prepared-scan scan))]
                    (when reload-paths? (retire-stale-workers!))
                    report)))))
        (finally (release-scan-snapshots! (:snapshots scan) nil))))))

(defn- ready-scope
  [{:keys [project-root] :as scope} explicit?]
  (when-not (contains? @scope-flights project-root)
    (ready-scope-result scope explicit? @last-fingerprint @prepared-scopes)))

(defn- package-preparation-worker
  "Use shared packages without taking a spare meant for a session."
  [project-root]
  (let [packages (some-> (runtime/packages-dir) io/file)]
    (pyext/extension-worker-key [::package-preparation project-root]
                                (when (and packages (.isDirectory ^File packages)) packages))))

(defn- claim-scope!
  "Choose a completed scope or one owner for the next generation."
  [{:keys [project-root] :as scope} explicit? force? earlier reload-paths?]
  (let [predecessor (get @scope-flights project-root)]
    (cond
      (and predecessor (not force?)) {:flight predecessor}
      :else
      (if-let [report (when-not force? (ready-scope scope explicit?))]
        {:report report}
        (let [prepare? (and (not explicit?) (or (:global scope) (some? workspace/*workspace-root*)))
              pending? (and prepare? (not (contains? @prepared-scopes project-root)))
              reconcile-packages? (and prepare? (or force? pending?))
              scope (assoc scope
                      :reconcile-packages? reconcile-packages?
                      :sync-projects? (or (:sync-projects? scope) reconcile-packages?)
                      :force-scan? (or (:force? scope) pending?)
                      :scan? (or force? pending? (not (contains? @last-fingerprint project-root)))
                      :reload-paths? reload-paths?)
              flight {:result (promise) :progress (atom {:stage :preparing})}]
          (swap! scope-flights assoc project-root flight)
          (future
            (let [answer (binding [*interruptible-load-thread* nil
                                   readiness/*cell* nil
                                   *package-context* nil
                                   *package-worker* (when (:sync-projects? scope)
                                                      (package-preparation-worker project-root))
                                   *preparing-package* (:progress flight)]
                           (try (with-package-context
                                  #(run-scope-flight! scope flight predecessor earlier))
                                (catch Throwable t {:error t})))]
              (locking scope-flights
                (if (scope-current? project-root flight)
                  (do (swap! scope-flights dissoc project-root)
                      (deliver (:result flight) answer))
                  (deliver (:result flight) ::superseded)))))
          {:flight flight :owner? true})))))

(defn- await-scope!
  [scope explicit? {:keys [report flight owner?]}]
  (loop [report report flight flight owner? owner?]
    (or report
        (let [{:keys [error] :as answer} (await-scope-flight! flight owner?)]
          (cond error (throw error)
                (and owner? (not= ::superseded answer)) answer
                :else (let [next (locking scope-flights (claim-scope! scope explicit? false nil false))]
                        (recur (:report next) (:flight next) (:owner? next))))))))

(defn- load-scope-results!
  [opts scopes explicit? force?]
  (if force?
    ;; Claim all scopes before a turn can see any part of this reload as ready.
    (let [claims (locking scope-flights
                   (reduce (fn [claims scope]
                             (conj claims (claim-scope! scope explicit? true
                                                        (:flight (peek claims))
                                                        (and (:force? opts) (empty? claims)))))
                           [] scopes))]
      (mapv #(await-scope! %1 explicit? %2) scopes claims))
    (mapv (fn [scope]
            (await-scope! scope explicit?
                          (locking scope-flights (claim-scope! scope explicit? false nil false))))
          scopes)))

(defn- load-scopes!
  [opts force?]
  (let [explicit?
        (contains? opts :dirs)

        scopes
        (if explicit?
          [opts]
          (let [[global-dir project-dir]
                (default-extension-dirs)

                root
                (workspace/cwd-root)]

            (cond-> [{:dirs [global-dir] :global true}]
              (and (not (:global-only? opts))
                   (not= (.getCanonicalPath ^File global-dir)
                         (.getCanonicalPath ^File project-dir)))
              (conj {:dirs [project-dir] :project true :project-root root}))))

        scopes (mapv (partial merge opts) scopes)

        ready (when-not force? (locking scope-flights (mapv #(ready-scope % explicit?) scopes)))

        results (if (and ready (every? some? ready))
                  ready
                  (with-reload-phases #(load-scope-results! opts scopes explicit? force?)))]

    {:loaded (reduce + 0 (map :loaded results))
     :failed (reduce + 0 (map :failed results))
     :reloaded (reduce + 0 (keep :reloaded results))
     :changed? (boolean (some :changed? results))
     ;; Issue #348: report each catalog's directories and admitted names.
     :scopes (mapv (fn [{:keys [dirs project-root] :as scope}
                        {:keys [loaded failed reloaded extensions]}]
                     {:scope (if (or (:project scope) (some? project-root)) :project :global)
                      :dirs (mapv #(.getAbsolutePath (io/file %)) dirs)
                      :loaded loaded
                      :failed failed
                      :reloaded (or reloaded 0)
                      :extensions extensions})
                   scopes
                   results)}))

(defn load-python-extensions!
  "Load global extensions and the bound project's independent catalog. Declared
   packages and missing environments are prepared before registration. Explicit
   `:dirs` loads an unmanaged catalog; `:project-root` scopes that catalog."
  ([] (load-python-extensions! nil))
  ([opts] (doto (load-scopes! opts true) warn-unmatched-op-hooks!)))

(defn ensure-python-extensions-loaded!
  "Admit each project's configuration and extension bytes once. Session cache misses
   and recycling reuse that project's admitted catalog; only explicit reload adopts edits.
   `:global-only?` admits the global catalog alone, for a process with no project bound."
  ([] (ensure-python-extensions-loaded! nil))
  ([opts] (doto (load-scopes! opts false) warn-unmatched-op-hooks!)))

(defn prepare-project!
  "Prepare a project's declared packages, dependencies and isolated extension catalog.
   Opening a session in a project admits its configured code; reload adopts later edits."
  [root]
  (let [directory (io/file root)]
    (when-not (.isDirectory directory)
      (throw (ex-info "Project root must be an existing directory" {:root (str root)})))
    (binding [workspace/*workspace-root* (.getCanonicalPath directory)]
      (ensure-python-extensions-loaded!))))

(defn prepare-project-in-background!
  "[[prepare-project!]] for a project that no session waits for. A session load that
   waits for the load lock goes first (#407)."
  [root]
  (binding [*background-load?* true]
    (prepare-project! root)))

(defn project-ready?
  "True when the catalog of project `root` is prepared and no preparation of it runs.
   Never waits and never starts a preparation (#508)."
  [root]
  (binding [workspace/*workspace-root* (.getCanonicalPath (io/file root))]
    (let [[^File global-dir ^File project-dir] (default-extension-dirs)]
      (or (= (.getCanonicalPath global-dir) (.getCanonicalPath project-dir))
          (some? (locking scope-flights
                   (ready-scope {:dirs [project-dir] :project true :project-root (workspace/cwd-root)}
                                false)))))))

(defn reload-python-extensions!
  "Reload global extensions and the calling project, preserving other project catalogs.
   Only new, changed and failed extension files load again; `{:all? true}` loads all (#393)."
  ([] (reload-python-extensions! nil))
  ([opts] (doto (load-scopes! (assoc opts :force? true) true) warn-unmatched-op-hooks!)))

;; The loader's own host extension: `/reload` + doctor surface

(def ^:private diffed-config-keys [:network :filesystem :jail :toggles])

(defn- config-diff
  "Short, redacted summary of changed top-level config keys between the
   pre- and post-reload merged config. Each changed key reports only that it
   moved. nil when nothing changed."
  [old new]
  (let [tokens (keep (fn [k]
                       (let [o (get old k)
                             n (get new k)]

                         (when (not= o n) (name k))))
                     diffed-config-keys)]
    (when (seq tokens) (str/join ", " tokens))))

(def ^:private phase-labels
  "Reader names of the timed reload phases (#422)."
  {:configuration "configuration"
   :lock-wait "wait for another reload"
   :package-paths "package paths"
   :packages "declared packages"
   :package-lock-wait "wait for another package sync"
   :package-source "package sources"
   :package-environment "package environments"
   :plans "extension metadata"
   :fingerprint "change check"
   :snapshot "source snapshots"
   :environment "Python environments"
   :register "extension loads"
   :hooks "reload hooks"
   :guidance "skills and context files"
   :templates "prompt templates"})

(defn- phase-timing
  "One report line with the time of each reload phase, in run order. A repeated phase
   shows its count and its slowest part (#422)."
  [phases]
  (let [duration #(or (fmt/format-duration %) "0ms")]
    (when (seq phases)
      (str "- Time: "
           (str/join ", "
                     (for [phase (distinct (map :phase phases))
                           :let [rows (filterv #(= phase (:phase %)) phases)
                                 slowest (apply max-key :ms rows)]]

                       (str (get phase-labels phase (name phase))
                            " "
                            (duration (reduce + 0 (map :ms rows)))
                            (when (> (count rows) 1)
                              (str " ("
                                   (count rows)
                                   (when (:detail slowest)
                                     (str ", slowest " (:detail slowest)
                                          " " (duration (:ms slowest))))
                                   ")")))))))))

(defn- reload-report
  "Summary line and details of one `/reload` from its typed data (Vis #363).
   The line counts what changed and names failures; the body lists each part."
  [{:keys [loaded failed reloaded all? scopes configuration-changes prompt-templates failed-hooks
           context-error duration-ms phases]}]
  (let [counted
        (fn [n word]
          (str n " " word (when-not (= 1 (long n)) "s")))

        summary
        (cond-> ["Reloaded" (counted loaded "extension")]
          all?
          (conj "all loaded again")

          (and reloaded (not all?))
          (conj (str reloaded " changed"))

          (pos? (long failed))
          (conj (str failed " failed"))

          configuration-changes
          (conj (str "configuration changed: " configuration-changes))

          prompt-templates
          (conj (counted prompt-templates "prompt template"))

          (seq failed-hooks)
          (conj (str (counted (count failed-hooks) "reload hook") " failed"))

          context-error
          (conj "context files failed")

          duration-ms
          (conj (fmt/format-duration duration-ms)))

        details
        (concat (for [{:keys [scope dirs loaded failed extensions]} scopes]
                  ;; Name the scanned folders, so "0 loaded" shows WHERE Vis looked (Vis #365).
                  (str "- Extensions ("
                       (name scope)
                       "): "
                       loaded
                       " loaded"
                       (when (pos? (long failed)) (str ", " failed " failed"))
                       (when (seq extensions) (str " — " (str/join ", " extensions)))
                       (when (seq dirs)
                         (str " (scanned " (str/join ", " (map paths/abbreviate-home dirs)) ")"))))
                [(str
                   "- Configuration: "
                   (if configuration-changes (str "changed " configuration-changes) "unchanged"))]
                (when prompt-templates [(str "- Prompt templates: " prompt-templates)])
                (when (seq failed-hooks)
                  [(str "- Reload hooks failed: " (str/join ", " (map str failed-hooks)))])
                (map #(str "- " %) (kept-package-summaries))
                [(str "- Skills, agents and context files: "
                      (if context-error
                        (str "failed — " (util/redact-secret-text context-error))
                        "rescanned"))]
                (when-let [timing (phase-timing phases)]
                  [timing]))

        failures
        (when (pos? (long failed))
          (str "Vis remains available. Healthy extensions and core tools still work.\n\n"
               (str/join "\n\n" (map failure-summary (load-failures)))))]

    {:slash/title (str/join " · " summary)
     :slash/body (str/join "\n\n" (remove nil? [(str/join "\n" details) failures]))}))

(defn- reload-slash
  [{argv :command/argv}]
  (if (and (seq argv) (not= ["--all"] argv))
    {:slash/status :error :slash/title "Usage: /reload [--all]"}
    ;; One user-facing reload for EVERY hot-reloadable resource: configuration,
    ;; Python extensions, project guidance (AGENTS.md/CLAUDE.md stack), prompt
    ;; templates, and any extension-owned discovery cache registered as a
    ;; reload hook (harness skills/agents).
    (with-reload-phases
      (fn []
        (let [started
              (util/now-ms)

              all?
              (= ["--all"] argv)

              old-config
              (config/current-config)

              ;; Read `vis.yml` first: the reload compares each extension's env values with
              ;; the new configuration, so a changed `environment:` value loads it again.
              _config
              (timed-phase :configuration nil config/reload-config!)

              {:keys [loaded failed reloaded scopes]}
              (if all? (reload-python-extensions! {:all? true}) (reload-python-extensions!))

              ;; Feature toggles live in the `toggles:` slot of the merged YAML and are
              ;; otherwise hydrated ONLY at process start (gateway
              ;; `install-toggle-persistence!`, TUI `screen/run-chat!`). Without this the
              ;; in `vis.yml` (e.g. `shell: false`) had no effect until a full restart —
              ;; `/reload` said "Reloaded" while the tool stayed live. Re-hydrate
              ;; from the freshly re-read raw config so YAML is the source of truth again;
              ;; ids absent from the file keep their current in-memory value. Without a
              ;; session, the process directory is the project; its files set only the
              ;; keys that the session rules allow, and nothing is saved.
              _toggles
              (try (if-let [values (:config/toggles extension/*current-environment*)]
                     (let [env extension/*current-environment*]
                       (reset! values (scoped/values (:db-info env) (:session-id env))))
                     (when-not workspace/*workspace-root* (scoped/hydrate! true)))
                   (catch Throwable _ nil))

              cfg-changes
              (config-diff old-config (config/current-config))

              hook-results
              (timed-phase :hooks nil extension/run-reload-hooks!)

              failed-hooks
              (into []
                    (keep (fn [[id r]]
                            (when-not (:ok? r) id)))
                    hook-results)

              guidance
              (timed-phase :guidance
                           nil
                           #(try (agents/reload!) nil (catch Throwable t (ex-message t))))

              template-cnt
              (timed-phase :templates
                           nil
                           #(try (count (prompt-templates/reload!)) (catch Throwable _ nil)))

              data
              {:loaded loaded
               :failed failed
               :reloaded reloaded
               :all? all?
               :scopes (vec scopes)
               :configuration-changes cfg-changes
               :prompt-templates template-cnt
               :failed-hooks failed-hooks
               :context-error guidance
               :phases @*reload-phases*
               :duration-ms (- (long (util/now-ms)) (long started))}]

          ;; Announce after every part, so clients read the new providers and slash commands.
          (announce-reload!)
          (assoc (reload-report data)
            :slash/status (if (or (pos? (long failed)) (seq failed-hooks) guidance) :error :ok)
            :slash/data data))))))

(def ^:private http-methods
  #{"GET" "HEAD" "POST" "PUT" "PATCH" "DELETE" "OPTIONS" "TRACE" "CONNECT"})

(defn- parse-probe-target
  "Parse `/net-probe` argv `[METHOD] <url | host[:port]>` into a synthetic egress
   `ctx`. An http(s) URL → an HTTP-phase ctx (method + path visible); a bare
   host[:port] → a SOCKS-phase ctx (host + port only, like ssh/db). Returns
   `{:scheme s :ctx m}` or `{:error msg}`."
  [argv]
  (let [[a b]
        (remove str/blank? argv)

        [method target]
        (if (and a b (contains? http-methods (str/upper-case a))) [(str/upper-case a) b] ["GET" a])]

    (cond (str/blank? target) {:error "Usage: /net-probe [METHOD] <url | host[:port]>"}
          (re-find #"(?i)^https?://" target)
          (try (let [u
                     (java.net.URI. target)

                     host
                     (.getHost u)

                     scheme
                     (str/lower-case (str (.getScheme u)))

                     port
                     (let [p (.getPort u)]
                       (if (pos? p) p (if (= "https" scheme) 443 80)))

                     raw
                     (.getRawPath u)

                     query
                     (.getRawQuery u)

                     base
                     (if (str/blank? raw) "/" raw)

                     path
                     (if (str/blank? query) base (str base "?" query))]

                 (if (str/blank? host)
                   {:error (str "Can't parse a host out of " target)}
                   {:scheme scheme
                    :ctx {:phase :http :method method :host host :path path :port port}}))
               (catch Exception e {:error (str "Bad URL: " (ex-message e))}))
          :else (let [[host ports]
                      (str/split target #":" 2)

                      port
                      (some-> ports
                              str/trim
                              parse-long)]

                  (if (str/blank? host)
                    {:error (str "Can't parse a host out of " target)}
                    {:scheme "socks"
                     :ctx {:phase :socks :method nil :host host :path nil :port (or port 0)}})))))

(defn- session-network-policy
  "The live compiled egress policy for the current merged config (the same path
   the loop feeds the proxy), or nil when no network restriction is declared."
  []
  (try (some-> (security-policy/snapshot (or (config/load-config-raw) {}))
               :network
               egress/compile-policy)
       (catch Throwable _ nil)))

(defn- render-probe
  [{:keys [scheme ctx]} {:keys [tier1 filters final]}]
  (let [{:keys [host port method path]}
        ctx

        row
        (fn [{:keys [owner allow? reason error]}]
          (str "  • "
               owner
               " → "
               (if allow? "ALLOW" "DENY")
               (when (and (not allow?) reason (not error)) (str " — " reason))
               (when error
                 (str "\n      ⚠ CRASHED (fail-closed): "
                      (:message error)
                      (when (:trace error) (str "\n" (:trace error)))))))]

    (str "Target: "
         (str/upper-case (str scheme))
         " "
         (when method (str method " "))
         host
         ":"
         port
         (when path path)
         "\n\n"
         "Tier-1 (host / port / SSRF): "
         (if (:allow? tier1) "ALLOW" (str "DENY — " (:reason tier1)))
         "\n"
         "network_filters (" (count filters)
         "):\n" (if (seq filters) (str/join "\n" (map row filters)) "  (none registered)")
         "\n\nFINAL: " (if (:allow? final) "ALLOW" (str "DENY — " (:reason final))))))

(defn net-probe-report
  "Guard-only egress probe for the in-sandbox `network_probe(...)` tool. Parses
   `target` (an http(s) URL or a bare `host[:port]`), then runs the gateway's
   Tier-1 host/port/SSRF gate + EVERY registered network filter over a SYNTHETIC
   ctx via [[egress/probe]] — PURE: no socket, no egress, nothing is sent. Returns
   a JSON string `{scheme, ctx, tier1, filters}` (or `{error}`) — the strings-only
   boundary the sandbox glue `json.loads`es before merging its own local
   `network_filter`s and printing the verdict. `method` may be blank/nil.
   `headers-json` is a JSON object string of request headers (or blank) and `body`
   is the request body string (or blank); both are merged into the synthetic
   HTTP-phase ctx so `:headers`/`:body` filter rules can be simulated."
  [method target headers-json body]
  (let [parsed (parse-probe-target (remove str/blank? [method target]))]
    (if-let [e (:error parsed)]
      (json/write-json-str {"error" e})
      (let [{:keys [scheme ctx]} parsed
            hdrs (try (let [m (when-not (str/blank? headers-json)
                                (json/read-json headers-json :key-fn identity))]
                        (when (map? m) m))
                      (catch Throwable _ nil))
            ctx (cond-> ctx
                  (seq hdrs)
                  (assoc :headers hdrs)

                  (not (str/blank? body))
                  (assoc :body body))
            {:keys [tier1 filters]} (egress/probe (session-network-policy) ctx)]

        (json/write-json-str
          {"scheme" scheme
           "ctx" {"phase" (name (:phase ctx))
                  "method" (:method ctx)
                  "host" (:host ctx)
                  "path" (:path ctx)
                  "port" (:port ctx)
                  "headers" (or (:headers ctx) {})
                  "body" (:body ctx)}
           "tier1" {"allow" (boolean (:allow? tier1)) "reason" (:reason tier1)}
           "filters" (mapv (fn [{:keys [owner allow? reason error]}]
                             {"owner" (str owner)
                              "allow" (boolean allow?)
                              "reason" reason
                              "error" (when error
                                        {"message" (:message error) "trace" (:trace error)})})
                           filters)})))))

(defn- net-probe-slash
  "Dev/debug: run the host allow/deny gate + EVERY registered `network_filter`
   over a synthetic request WITHOUT touching the network, and show each verdict
   plus any Python traceback. The one loop for developing filters in-place:
   edit the extension `.py`, `/reload`, `/net-probe …`."
  [ctx]
  (let [parsed (parse-probe-target (:command/argv ctx))]
    (if-let [e (:error parsed)]
      {:slash/status :error :slash/title "Net probe" :slash/body e}
      (let [report (egress/probe (session-network-policy) (:ctx parsed))]
        {:slash/status (if (:allow? (:final report)) :ok :error)
         :slash/title (str "Net probe — " (if (:allow? (:final report)) "ALLOW" "DENY"))
         :slash/body (render-probe parsed report)
         :slash/data report}))))

(defn- editor-sdk-dirs
  "Package directories where editors read SDK types: each `site-packages` of the project
   `.venv`, then the shared Vis packages."
  [project-root]
  (concat (when project-root
            (keep (fn [^File lib]
                    (let [packages (io/file lib "site-packages")]
                      (when (.isDirectory packages) packages)))
                  (sort (.listFiles (io/file project-root ".venv" "lib")))))
          [(io/file (runtime/packages-dir))]))

(defn- sdk-version-messages
  "Doctor messages for each `vis-agent` wheel in `dirs` that is not the `bundled` SDK.
   Vis runs its bundled SDK, so only editor types differ (#375). A build without a
   published SDK (`dev` or a `+dirty` local version) gets no messages."
  [bundled dirs]
  (when (and (re-find #"^\d" (str bundled)) (not (str/includes? bundled "+")))
    (for [^File dir
          dirs

          :when (.isDirectory dir)
          ^File info
          (sort (.listFiles dir))

          :let [installed
                (second (re-matches #"vis_agent-(.+)\.dist-info" (.getName info)))]
          :when (and installed (not= installed bundled))
          :let [newer?
                (gateway-contract/newer-release? installed bundled)]]

      {:level (if newer? :warn :info)
       :check-id ::editor-sdk
       :message (str "Editor types come from vis-agent " installed
                     " in " (.getPath dir)
                     ", but Vis runs its bundled SDK " bundled
                     "." (when newer? " Editors accept SDK APIs that this Vis does not have."))
       :remediation (str
                      "Install vis-agent=="
                      bundled
                      " in that environment. In a uv project, set this version in pyproject.toml, "
                      "then run `uv lock --upgrade-package vis-agent` and `uv sync`. "
                      "See extension-api.md#editor-types.")})))

(defn- doctor-fn
  [env]
  (extension/with-context
    {:env env}
    (let [visible-failures (load-failures)]
      (vec (concat (for [failure visible-failures]
                     {:level :error
                      :check-id ::load
                      :message (failure-summary failure)
                      :remediation (util/redact-secret-text (:error failure))})
                   (for [[path {:keys [ext-name]}] (loaded-python-extensions)
                         :when (not-any? #(= path (:file %)) visible-failures)]

                     {:level :info
                      :check-id ::load
                      :message (str "Python extension '" ext-name "' loaded from " path)})
                   (unmatched-op-hook-findings)
                   (sdk-version-messages (gateway-runtime/sdk-version)
                                         (editor-sdk-dirs (workspace/cwd-root))))))))

(defonce ^:private loader-registered? (atom false))

(defonce ^:private test-slash-fn (atom nil))

(defn install-test-slash!
  "Install the `/test` slash handler. It lives in `python.test-runner`, which
   requires this namespace for its trusted-context builder, so the process
   wiring installs it."
  [f]
  (reset! test-slash-fn f)
  nil)

(defn- test-slash
  [ctx]
  (if-let [f @test-slash-fn]
    (f ctx)
    {:slash/status :error :slash/title "Python extension tests are not available in this process"}))

(defn- register-loader-extension!
  []
  (when (compare-and-set! loader-registered? false true)
    (extension/register-extension!
      {:ext/name "python-extensions"
       :ext/description
       "Loads Python extensions from ~/.vis/extensions and <project>/.vis/extensions."
       :ext/kind "host"
       :ext/source-nses ['com.blockether.vis.internal.python.extensions]
       :ext/prompt-fn (fn [_]
                        (when-let [visible (seq (concat (map #(failure-summary % false) (load-failures))
                                                        (kept-package-summaries)))]
                          (str/join "\n" visible)))
       :ext/slash-commands
       [{:slash/name "reload"
         :slash/doc
         "Reload configuration and context, and the extensions that changed; --all loads every extension again."
         :slash/usage "/reload [--all]"
         :slash/run-fn reload-slash}
        {:slash/name "test"
         :slash/doc
         "Run every Python extension test (test_*.py / *_test.py) in a trusted extension session."
         :slash/usage "/test"
         :slash/run-fn test-slash}
        {:slash/name "net-probe"
         :slash/doc
         "Debug network filters: run the host allow/deny gate + every registered network_filter over a synthetic request, showing each verdict and any Python traceback."
         :slash/usage "/net-probe [METHOD] <url | host[:port]>"
         :slash/run-fn net-probe-slash}]
       :ext/doctor-fn doctor-fn})))
