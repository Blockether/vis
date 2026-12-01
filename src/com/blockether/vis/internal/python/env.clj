(ns com.blockether.vis.internal.python.env
  "The agent's action substrate: an embedded CPython the model writes Python for.

   A SESSION here owns one worker process and one embedded interpreter. Its
   sandbox namespace and trusted extension namespaces share that interpreter,
   while another session has another process, import table and native-library
   cache. A one-shot CLI session may run in the process it already owns.

   Three rules shape everything below. **One dialect crosses the boundary:**
   JSON, in both directions — host to guest is a `json.loads` of a literal this
   namespace renders, guest to host is `python-host`'s envelope. **The guest's
   Python is a FILE**, never a string built here: the runtime ships the sandbox
   runtime, auto-imports, network probe and process redirect as modules it imports,
   and Vis' own guest code lives under `resources/vis-host-python/`. **The boundaries are
   native:** the worker's OS jail owns filesystem and egress confinement, while the
   runtime audit hook is the fail-closed file/socket backstop before policy setup.
   Python modules provide ergonomics, never security.

   Public surface used by the loop:

     create-python-context / dispose-python-context! / retire-python-context! /
     interrupt-guest! / take-partial-block-stdout! / python-worker-pids /
     set-python-binding! / bind-and-bump! / count-top-level-forms /
     run-python-block / persist-session-defs! /
     restore-session-defs! / forget-session-defs! /
     SYSTEM_VAR_NAMES / system-var-sym? / boundary-view / ctx->python-str / bind-ctx!"
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.parinferish.python :as python-repair]
            [com.blockether.vis-python-runtime :as runtime]
            [com.blockether.vis.internal.docs.corpus :as doc-corpus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.python.worker :as pyext]
            [com.blockether.vis.internal.sandbox.jail :as process-jail]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]))

(set! *warn-on-reflection* true)

(defonce
  ^:private
  ^{:doc
    "session name -> the WORKER that runs it, or absent for a session this
          process runs itself.

          A gateway session gets a worker: its own process, its own interpreter,
          and therefore its own confinement, `sys.modules` and native-library
          caches — the policy in the runtime is the PROCESS's, so one interpreter
          for every session was one policy for every session. A one-shot
          `vis-agent python` keeps the interpreter it already started: it IS the
          only session in its process, and a child would cost it a second JVM for
          nothing."}
  session-workers
  (atom {}))

(defonce ^:private partial-block-stdout (atom {}))

(defn- begin-block-stdout! [session] (swap! partial-block-stdout assoc session []))

(defn- append-block-stdout!
  [session chunk]
  (swap! partial-block-stdout update session (fnil conj []) (str chunk))
  nil)

(defn- discard-block-stdout! [session] (swap! partial-block-stdout dissoc session) nil)

(defn take-partial-block-stdout!
  "Drain what `session` printed while its current block was running.

   The runtime mirrors writes here because code parked inside C may have to be
   killed before its ordinary block outcome can return."
  [session]
  (let [chunks (get @partial-block-stdout session)]
    (discard-block-stdout! session)
    (when (seq chunks) (apply str chunks))))

(defn- worker-of [session] (get @session-workers session))

(defn python-worker-pids
  "PIDs of the live interpreter workers owned by this gateway process."
  []
  (pyext/worker-pids))

(defn python-context-pid
  "PID of the process that runs `session`: its live worker, or this process for a
   session that it runs itself. Nil when the worker is gone."
  [session]
  (if-let [k (worker-of session)]
    (pyext/worker-pid k)
    (.pid (java.lang.ProcessHandle/current))))

;; ── The interpreter this session reaches, wherever it lives ─────────────────
;; Every call a session makes goes through here, so the choice between "in this
;; process" and "in this session's worker" is made once, by name, instead of at
;; fifteen call sites.

(defn- local-driver [session f]
  (let [[context call] python-host/*driver-call*]
    (if (= session context)
      (runtime/with-call call f)
      (f))))

(defn- py-exec!
  [session code]
  (if-let [k (worker-of session)]
    (pyext/exec! k session code)
    (local-driver session #(runtime/exec! session code))))

(defn- py-run
  [session code]
  (if-let [k (worker-of session)]
    (pyext/run k session code)
    (local-driver session #(runtime/run session code))))

(declare python-context-disposed?)

(defn- py-run-block
  [session code]
  (if-let [k (worker-of session)]
    (pyext/run-block k session code)
    (do
      ;; Disposal marks the context before it removes the worker. Check after
      ;; the lookup so a late block cannot fall through to the local interpreter.
      (when (python-context-disposed? session)
        (throw (ex-info (str "python session " session " was disposed")
                        {:type :vis/session-disposed :session session})))
      (local-driver session #(runtime/run-block session code)))))

(defn- py-install-runtime!
  [session]
  (if-let [k (worker-of session)]
    (pyext/install-runtime! k session)
    (let [installed (runtime/install-runtime! session)]
      (runtime/exec! session (python-runtime/version-globals-python))
      installed)))

(defn- py-install-module!
  [session module]
  (if-let [k (worker-of session)]
    (pyext/install-module! k session module)
    (runtime/install-module! session module)))

(defn- py-install-tool!
  [session tool]
  (if-let [k (worker-of session)]
    (pyext/install-tool! k session tool)
    (runtime/install-tool! session tool)))

(defn- py-install-sync-tool!
  [session tool]
  (if-let [k (worker-of session)]
    (pyext/install-sync-tool! k session tool)
    (runtime/install-sync-tool! session tool)))

(defn- py-confine!
  [session read write refusal]
  (if-let [k (worker-of session)]
    (pyext/confine! k session read write refusal)
    (runtime/confine! read write refusal)))

(defn- py-network!
  [session enabled? refusal]
  (if-let [k (worker-of session)]
    (pyext/network! k session enabled? refusal)
    (runtime/network! enabled? refusal)))

(defn- py-stdin!
  [session text]
  (if-let [k (worker-of session)]
    (pyext/stdin! k session text)
    (runtime/stdin! text)))

(defn- py-interrupt!
  [session]
  (if-let [k (worker-of session)]
    ;; A trusted extension can be parked in a host input view while the sandbox
    ;; waits for that extension. Unwind the inner worker before releasing its caller.
    (let [extension-result (try (pyext/interrupt! (pyext/extension-worker-key k) session)
                                (catch Throwable t t))
          interrupted? (pyext/interrupt! k session)]

      (if (instance? Throwable extension-result)
        (throw extension-result)
        (or interrupted? extension-result)))
    (runtime/interrupt!)))

(defn- py-close-session!
  [session]
  (if-let [k (worker-of session)]
    ;; This worker belongs only to this session. Process death releases every
    ;; sandbox and trusted namespace without waiting behind a wedged interpreter.
    (pyext/stop-worker! k)
    (runtime/close-session! session)))

(defn boundary-violation!
  "Throw on a keyword/symbol trying to cross the Clojure->Python boundary.
   The boundary is STRINGS-ONLY: every map that crosses (tool results, ctx,
   verb payloads) is built with string keys and string enum values at the
   SOURCE — there is no silent keyword->string conversion, so a keyword here
   means a producer bug, not data. `path` is the key path down from the value
   handed to `->py`, so the offending producer field is nameable.

   The message ALWAYS says WHERE: an empty path means the offending key sits on
   the value handed to the boundary itself, and a bare `:result`/`:success?`
   there is vis' own internal envelope — the producer must hand Python the
   PAYLOAD (`:result`), never the envelope that wraps it. Without that clause a
   report reads `non-string-key :result` with no location at all."
  [kind x path]
  (throw (ex-info (str "STRINGS-ONLY boundary violation: "
                       (name kind)
                       " "
                       (pr-str x)
                       (if (seq path)
                         (str " at path " (pr-str (vec path)))
                         (when (= :non-string-key kind) " at the TOP-LEVEL map key"))
                       " cannot cross Clojure->Python. Build boundary maps with"
                       " string keys and stringify enum values at the source."
                       (when (and (= :non-string-key kind) (contains? #{:result :success?} x))
                         (str " This looks like vis' INTERNAL result envelope:"
                              " hand Python the payload under :result, never the envelope.")))
                  {:vis/boundary-violation kind :value x :path (vec path)})))

(defn normalize-dict-key
  "Model-input hygiene at the ONE inbound conversion: a dict key spelled
   `\":target\"` is still a STRING (the model drifting into colon
   spelling while reading keyword-heavy source), so strip the single leading
   colon when an identifier char follows and the call just works — no
   lecture, no failure. Data keys are untouched: line numbers start with a
   digit, paths with a letter or `/`, neither with `:`. Produces
   strings, never keywords."
  ^String [^String s]
  (if (and (> (count s) 1)
           (= \: (.charAt s 0))
           (let [c (.charAt s 1)]
             (or (Character/isLetter c) (= \_ c))))
    (subs s 1)
    s))

(defn- key->py
  "Map key -> the Python-side dict key. STRINGS-ONLY: a string key passes
   verbatim; anything else (keyword, symbol, number, ...) is a producer bug
   and throws `boundary-violation!`."
  ^String [k path]
  (if (string? k) k (boundary-violation! :non-string-key k path)))

(defn- leaf->py
  "LEAF (non-collection) conversion shared by `->py` (the real boundary) and
   `boundary-view` (the no-context test mirror) — one fn so the mirror can
   never drift from the boundary again:

   - keywords/symbols are FORBIDDEN — strings-only boundary; throw with the
     key path so the producer that leaked one is directly nameable.
   - UUIDs (workspace/session ids in ctx) and java.time instants have no
     Python analog: the bridge marshals strings, numbers, booleans and
     collections, so anything else would cross as an opaque host handle.
     Stringify so the rendered ctx and the live dict both read as plain str.
   - `java.util.Date` is what nippy hands back for every persisted `#inst`
     (session/turn created_at) and it is NOT a Temporal, so the Temporal
     branch misses it and it would reach the bridge as an unconvertible
     host object (session 9c829d10, `list_sessions()`). ISO-8601 string
     instead.
   - numbers, booleans and strings hand straight across; every other leaf
     must become one of them HERE, because the bridge refuses what it
     cannot name."
  [x path]
  (cond (keyword? x) (boundary-violation! :keyword-value x path)
        (symbol? x) (boundary-violation! :symbol-value x path)
        (instance? java.util.Date x) (str (.toInstant ^java.util.Date x))
        (or (instance? java.util.UUID x) (instance? java.time.temporal.Temporal x)) (str x)
        :else x))

(defn boundary-view
  "What a plain-data Clojure value LOOKS LIKE after the CPython round trip —
   the mechanical composition of `->py` then `->clj` without a Python context.
   STRINGS-ONLY: string map keys pass VERBATIM, sets/seqs -> vectors,
   UUID/Temporal/Date leaves -> ISO strings. A keyword/symbol anywhere (key or
   value, any depth) throws `boundary-violation!` exactly like the real
   boundary — fix the producer fixture, never catch it. Idempotent.

   Every tool result the model sees in production (serialized structurally
   by `ctx-renderer/render-form-value`) has already crossed this boundary,
   so assertions about what the model reads MUST be written against THIS
   shape. Tests feed `(boundary-view raw-result)` to pin that contract
   without booting CPython."
  ([x] (boundary-view x []))
  ([x path]
   (cond (map? x) (into {}
                        (map (fn [[k v]]
                               ;; mirror the REAL round trip: `key->py` guards the
                               ;; outbound key, `normalize-dict-key` is what `->clj`
                               ;; does to it on the way back in.
                               (let [pk (normalize-dict-key (key->py k path))]
                                 [pk (boundary-view v (conj path pk))])))
                        x)
         (or (vector? x) (seq? x) (set? x)) (mapv #(boundary-view % path) x)
         ;; Leaves convert through the SAME fn the real boundary uses — this
         ;; mirror had drifted (Dates/UUIDs/Temporals passed through raw here
         ;; while `->py` stringified them), which let a test assert a shape the
         ;; model never actually sees.
         :else (leaf->py x path))))

(def ^{:arglists '([sym]) :doc (:doc (meta #'extension/sym->py-name))} sym->py-name
  extension/sym->py-name)

(defn- python-string-literal
  ^String [x]
  (str "\""
       (-> (str x)
           (str/replace "\\" "\\\\")
           (str/replace "\"" "\\\"")
           (str/replace "\n" "\\n")
           (str/replace "\r" "\\r")
           (str/replace "\t" "\\t"))
       "\""))

(defn- python-number-literal
  ^String [x]
  (cond (and (instance? Double x) (Double/isNaN ^double x)) "nan"
        (and (instance? Double x) (Double/isInfinite ^double x)) (if (neg? ^double x) "-inf" "inf")
        (and (instance? Float x) (Float/isNaN ^float x)) "nan"
        (and (instance? Float x) (Float/isInfinite ^float x)) (if (neg? ^float x) "-inf" "inf")
        (instance? java.math.BigDecimal x) (.toPlainString ^java.math.BigDecimal x)
        (instance? clojure.lang.Ratio x) (str "(" (numerator x) " / " (denominator x) ")")
        :else (str x)))

(declare python-literal*)

(defn- python-map-literal
  ^String [m indent width path]
  (if (empty? m)
    "{}"
    (let [items
          (mapv (fn [[k v]]
                  (let [ks (key->py k path)]
                    (str (python-string-literal ks)
                         ": "
                         (python-literal* v (inc (long indent)) width (conj path ks)))))
                m)

          inline
          (str "{" (str/join ", " items) "}")]

      (if (and (not (str/includes? inline "\n")) (<= (+ (long indent) (count inline)) (long width)))
        inline
        (str "{\n"
             (str/join ",\n" (map #(str (apply str (repeat (inc (long indent)) " ")) %) items))
             "\n"
             (apply str (repeat indent " "))
             "}")))))

(defn- python-list-literal
  ^String [xs indent width path]
  (if (empty? xs)
    "[]"
    (let [items
          (mapv #(python-literal* % (inc (long indent)) width path) xs)

          inline
          (str "[" (str/join ", " items) "]")]

      (if (and (not (str/includes? inline "\n")) (<= (+ (long indent) (count inline)) (long width)))
        inline
        (str "[\n"
             (str/join ",\n" (map #(str (apply str (repeat (inc (long indent)) " ")) %) items))
             "\n"
             (apply str (repeat indent " "))
             "]")))))

(defn- python-literal*
  ^String [x indent width path]
  (cond (instance? java.util.Map x) (python-map-literal x indent width path)
        (or (vector? x) (seq? x) (set? x)) (python-list-literal x indent width path)
        :else (let [v (leaf->py x path)]
                (cond (nil? v) "None"
                      (true? v) "True"
                      (false? v) "False"
                      (string? v) (python-string-literal v)
                      (number? v) (python-number-literal v)
                      (char? v) (python-string-literal v)
                      ;; Boundary producers should emit plain data. Keep an unexpected
                      ;; host leaf deterministic and executable instead of leaking a
                      ;; process-specific <JavaObject ... at 0x...> pseudo-literal.
                      :else (python-string-literal (str v))))))

(defn ctx->python-str
  "Render plain boundary data as a deterministic, executable Python literal.

   This is deliberately a pure JVM serializer: rendering never enters CPython,
   never waits behind a session's GIL, and needs no process-global printer
   lock. It mirrors the Clojure->Python boundary (string-only map
   keys, list-like collections, ISO strings for Date/UUID/Temporal) and keeps
   insertion order plus the historical 100-column layout."
  ^String [data]
  (python-literal* data 0 100 []))

(defn ctx->python-line
  "`ctx->python-str` without layout whitespace: the same literal on one line.

   Model-facing context uses it. A provider bills each newline and indent as
   tokens, and the model reads both layouts the same way."
  ^String [data]
  (python-literal* data 0 Long/MAX_VALUE []))

;; =============================================================================
;; The wire: one JSON literal in, one JSON string out
;; =============================================================================

(defn py-json-literal
  "`data` as a Python expression that evaluates to it — `json.loads(\"…\")`.

   This is the ONLY way a host value reaches the guest. There is no `putMember`
   over a C ABI that carries text, and interpolating a repr would make every
   value a parsing question; JSON is the one dialect this boundary speaks.

   Public because two other host namespaces cross the same boundary: JSON
   escapes `/` as `\\/`, which Python keeps VERBATIM, so JSON text pasted
   straight into Python source silently corrupts every path in it."
  ^String [data]
  (str "__import__('json').loads(" (pr-str (util/json-str data)) ")"))

(defn- exec!
  "Run `code` in `session` for its side effects, answering nil.

   Best-effort by design at every call site that seeds: a hiccup in a discovery
   surface must never be the reason a block fails."
  [session ^String code]
  (try (py-exec! session code) nil (catch Throwable _ nil)))

(defn- read-json
  "Guest JSON text as Clojure data, `nil` when it is blank or unreadable."
  [^String text]
  (when-not (str/blank? text) (try (json/read-json text :key-fn keyword) (catch Throwable _ nil))))

(defn- guest-value
  "The value of guest EXPRESSION `expr` in `session`, as Clojure data.

   `runtime/run` renders it as JSON, so what comes back is what a tool result
   looks like in the other direction: strings, numbers, vectors, string-keyed
   maps."
  [session ^String expr]
  (try (read-json (py-run session expr)) (catch Throwable _ nil)))

(defn- seed-json!
  "Merge `m` into the guest dict `dict-name` with `setdefault` semantics — the
   FIRST source to claim a key keeps it, which is what makes a tool's registered
   contract win over a later, weaker one."
  [session ^String dict-name m]
  (when (seq m)
    (exec! session
           (str "for __vis_k__, __vis_v__ in "
                (py-json-literal m)
                ".items():\n"
                "    globals().setdefault('" dict-name
                "', {}).setdefault(__vis_k__, __vis_v__)\n" "del __vis_k__, __vis_v__"))))

(defn- update-json!
  "Overwrite `m`'s keys in the guest dict `dict-name` — the seeding twin for
   metadata that ARRIVES LATE and must win, like a tool's doc after its binding."
  [session ^String dict-name m]
  (when (seq m)
    (exec! session
           (str "globals().setdefault('" dict-name "', {}).update(" (py-json-literal m) ")"))))

(defn- keywordize-facts
  "The guest's JSON-keyed facts map with keyword keys, and its `:names` as strings."
  [facts]
  (let [m (into {}
                (map (fn [[k v]]
                       [(keyword (str/replace k "_" "-")) v]))
                (or facts {}))]
    (assoc m :names (mapv str (or (:names m) [])))))

(def SYSTEM_VAR_NAMES
  "Host-owned globals refreshed with the standing context and hidden from user live vars."
  '#{session project_root_path VIS_PYTHON_RUNTIME_VERSION VIS_SHA_RELEASE VIS_VERSION
     VIS_PYTHON_SDK_VERSION})

(def ^:private protected-baseline-names
  "Python globals the agent may CALL but must not rebind. Rebinding output, tool, or
   parser-helper names would shadow the persistent session substrate."
  #{"print" "println" "apropos" "doc" "defs" "gather" "__vis_count_forms__"})

(def PROCESS_SURFACE
  "THE sentences about this sandbox's process surface — written ONCE, here, and
   said verbatim by every surface that has to say them:

     - the `sandbox-shims` prompt block (`prompt/sandbox-shims-prompt-block`);
     - the POSIX refusal (`vis-python/async_runtime.py`), when `subprocess` / `os.system` /
       `os.popen` is called;
     - a live handle that cannot be driven (`__VisShell__.__vis_op__` in
       `vis-python/async_runtime.py`);
     - the corpus entry named `shell` (`shell-off-doc`), when the
       shell tools are off and `apropos(\"shell\")` / `doc(\"shell\")` would otherwise
       answer with silence.

   Every copy of one fact drifts, and the copy the model reads at the moment it
   is blocked is the one that must be right. Composed, never concatenated ad hoc:
   `ban` is the rule and is all the PROMPT says (invocation grammar belongs to the
   `shell` symbol's own docs, not to a supplemental block); `ban` + `use` is what a
   call site says, because there the model is already writing the call; `off` is
   the toggle state, and it names BOTH doors so silence is never read as
   \"`subprocess` might still work\"; `off` + `extension` is what DISCOVERY says,
   because a model that reads `off` alone concludes nothing in this product can
   start a process. The toggle closes the MODEL's door only: an installed Python
   extension's `vis.shells.start` is wired unconditionally in
   `python-extensions/build-context` and no toggle gates it.

   Reaches Python as the `__vis_process_surface__` global, bound when a context
   opens, so no `.py` file carries a copy."
  {"ban" (str "`subprocess`, `os.system` and `os.popen` cannot start a process here. "
              "Use the sandbox `shell` verb.")
   "use" "Use `result = run('npm test')` for a finished result. See `doc('shell')` for a live handle."
   "off" (str "Shell commands are off in this sandbox. `run` and `shell` are not bound, and you cannot "
              "use a live handle. `subprocess`, `os.system` and `os.popen` raise an error. "
              "Nothing here can start a process. Turn on 'Shell commands' in the settings dialog.")
   "extension" (str "This setting applies only to the model. An installed Python extension can use "
                    "`vis.shells.start(...)`. That call returns a Python Future, not a sandbox Task.")})

(def ^:private shell-off-doc
  "What `apropos(\"shell\")` and `doc(\"shell\")` say while `shell` is not bound."
  (str (get PROCESS_SURFACE "off") " " (get PROCESS_SURFACE "extension")))

(def AUTO_IMPORTED_PYTHON_NAMES
  "Python names installed into builtins for every `py3` context.
   This is the model-facing inventory; keep it synchronized with
   `auto-imports-python` and its real-context regression test."
  ["json" "shlex" "re" "hashlib" "glob" "os" "sys" "collections" "Counter" "pathlib" "Path"
   "textwrap" "base64" "math" "socket" "builtins" "time" "datetime" "dataclasses" "inspect"])

;; =============================================================================
;; Sandbox bindings
;; =============================================================================

(defn- protected-names-for-bindings
  [custom-bindings]
  (set (concat protected-baseline-names
               (map name SYSTEM_VAR_NAMES)
               (map (fn [[sym _]]
                      (first (str/split (sym->py-name sym) #"\." 2)))
                    (or custom-bindings {})))))

(defn- protected-names-python
  "Python that adds `names` to `__vis_protected_names__`. It reads `set` and `sorted`
   from `builtins`, so a block global with one of these names cannot break it."
  [names]
  (str "__vis_b__ = __import__('builtins')\n"
       "__vis_b__.globals()['__vis_protected_names__'] = __vis_b__.sorted(__vis_b__.set("
       "__vis_b__.globals().get('__vis_protected_names__') or []) | __vis_b__.set("
       (py-json-literal names)
       "))"))

(defn- install-protected-names!
  "Declare which globals the block may SHADOW but never overwrite for the
   session. The runtime reads this list when it wraps a block."
  [session custom-bindings]
  (exec! session
         (protected-names-python (vec (sort (protected-names-for-bindings custom-bindings))))))

(defn- add-protected-names!
  [session names]
  (when (seq names) (exec! session (protected-names-python (vec (sort (set (map str names))))))))

(defn- owned-names
  "The global names that `session` reserves for Vis: system variables and root names."
  [session]
  (into (set (map name SYSTEM_VAR_NAMES))
        (when session (read-json (py-run session "globals().get('__vis_path_names__', [])")))))

(defn- assert-unowned-bindings!
  [session names]
  (let [owned
        (owned-names session)

        collisions
        (sort (filter owned names))]

    (when (seq collisions)
      (throw (ex-info (str "Python name collision: " (str/join ", " collisions))
                      {:names (vec collisions)})))))

(defn unowned-bindings
  "`syms` without each symbol whose top-level name `session` reserves. A reload can
   give the name of a retired tool to a new root, and then the root owns it (#415)."
  [session syms]
  (let [owned (owned-names session)]
    (remove #(owned (first (str/split (sym->py-name %) #"\." 2))) syms)))

(defn set-python-binding!
  "Bind `sym` -> `val` in `session`'s globals.

   A FUNCTION becomes a host tool: the name is registered for this session in
   [[python-host]] and installed by the runtime as a deferred callable, so
   `await tool(...)` and `gather(tool(...), …)` work exactly like the tools the
   context was built with. A dotted name publishes one declared method through a
   capability namespace instead of exposing the extension's raw object. Anything
   else is DATA and crosses as JSON."
  [session sym val]
  (let [nm
        (sym->py-name sym)

        names
        [nm]

        protected
        (map #(first (str/split % #"\." 2)) names)]

    (assert-unowned-bindings! session protected)
    (add-protected-names! session protected)
    (if (fn? val)
      (python-host/install-tools! session
                                  (into {}
                                        (map (fn [n]
                                               [n val]))
                                        names)
                                  (partial py-install-tool!))
      (exec! session
             (str "for __vis_n__ in "
                  (py-json-literal (vec names))
                  ":\n"
                  "    globals()[__vis_n__] = " (py-json-literal val)
                  "\n" "del __vis_n__")))
    nil))

(defn- set-python-binding-meta!
  "Record one piece of model-facing metadata for `sym` in the guest table
   `dict-name`, then re-stamp the canonical callable. Signature updates invalidate
   its current inspection prototype so reload cannot retain stale parameters."
  [session sym dict-name text]
  (when (and session (string? text))
    (let [names [(sym->py-name sym)]]
      (update-json! session
                    dict-name
                    (into {}
                          (map (fn [n]
                                 [n text]))
                          names))
      (exec!
        session
        (str
          "if '__vis_stamp_tools__' in globals():\n"
          (when (= dict-name "__vis_sigs__")
            (str
              "    for __vis_n__ in "
              (py-json-literal (vec names))
              ":\n"
              "        __vis_fn__ = __vis_resolve_tool__(__vis_n__)\n"
              "        if getattr(__vis_fn__, '__vis_is_tool__', False) and hasattr(__vis_fn__, '__wrapped__'):\n"
              "            del __vis_fn__.__wrapped__\n" "    del __vis_n__, __vis_fn__\n"))
          "    __vis_stamp_tools__("
          (py-json-literal (vec names))
          ")")))))

(defn set-python-binding-doc!
  "The model-facing description of `sym`, what in-sandbox `doc(name)` prints."
  [session sym text]
  (set-python-binding-meta! session sym "__vis_docs__" text))

(defn set-python-binding-signature!
  "The declared signature text of `sym`, what `inspect.signature` and
   `typing.get_type_hints` report through the deferred wrapper's `__wrapped__`
   and `__annotations__`."
  [session sym signature]
  (set-python-binding-meta! session sym "__vis_sigs__" signature))

(defn set-python-binding-keys!
  "The options-dict vocabulary of `sym` — which keys the dict must carry and
   which it may omit — printed by `doc(name)` under the call line."
  [session sym keys-text]
  (set-python-binding-meta! session sym "__vis_keys__" keys-text))

(defn set-python-binding-result!
  "The raw-result line of `sym`, printed by `doc(name)` under the call and keys
   lines."
  [session sym result-text]
  (set-python-binding-meta! session sym "__vis_results__" result-text))

(defn set-python-binding-contracts!
  "Attach portable descriptions to installed callables in ONE guest call.
   `sym->contract` maps each bound symbol to the `symbol.json` contract that its
   `.contract` attribute holds, and a nil contract is skipped. No runtime shim or
   parallel registry: each value comes from its symbol entry. A `mutation` tag also
   names the tool in `__vis_eager__`, so the runtime runs it where the block calls it."
  [session sym->contract]
  (when-let [named (and session
                        (not-empty (into {}
                                         (keep (fn [[sym contract]]
                                                 (when contract [(sym->py-name sym) contract])))
                                         sym->contract)))]
    (exec!
      session
      (str
        "for __vis_n__, __vis_c__ in "
        (py-json-literal named)
        ".items():\n"
        "    __vis_tool__ = globals()[__vis_n__.split('.')[0]]\n"
        "    for __vis_part__ in __vis_n__.split('.')[1:]:\n"
        "        __vis_tool__ = getattr(__vis_tool__, __vis_part__)\n"
        "    __vis_tool__.contract = __vis_c__\n"
        "    globals().setdefault('__vis_eager__', {})[__vis_n__] = __vis_c__.get('tag') == 'mutation'\n"
        "del __vis_n__, __vis_c__, __vis_tool__\n"))))

(defn set-python-binding-contract!
  "Attach a portable description to one installed callable."
  [session sym contract]
  (set-python-binding-contracts! session {sym contract}))

(def ^:private command-wait-source
  (delay (slurp (io/resource "vis-host-python/command_wait.py"))))

(defn- install-command-wait! [session]
  (py-exec! session @command-wait-source)
  (add-protected-names! session ["run" "wait"]))

(defn remove-python-bindings!
  "Remove `syms` from `session` entirely in one guest call, including dotted
   namespace members and every discovery metadata table."
  [session syms]
  (let [names (vec (distinct (map sym->py-name syms)))]
    (when (seq names)
      (assert-unowned-bindings! session (map #(first (str/split % #"\." 2)) names))
      (exec!
        session
        (str
          "for __vis_n__ in " (py-json-literal names)
          ":\n" "    if '.' in __vis_n__:\n"
          "        __vis_remove_dotted_tool__(__vis_n__)\n" "    else:\n"
          "        globals().pop(__vis_n__, None)\n"
          "    for __vis_table__ in ('__vis_docs__', '__vis_sigs__', '__vis_keys__', '__vis_results__', '__vis_eager__'):\n"
          "        globals().get(__vis_table__, {}).pop(__vis_n__, None)\n"
          "del __vis_n__, __vis_table__"))
      ;; An unbound `shell` keeps its discovery page, so `apropos` does not go silent.
      (when (some #{"shell"} names)
        (install-command-wait! session)
        (update-json! session "__vis_docs__" {"shell" shell-off-doc "run" shell-off-doc})))
    nil))

(defn remove-python-binding!
  "Remove `sym` from `session` entirely, including dotted namespace members and
   every discovery metadata table."
  [session sym]
  (remove-python-bindings! session [sym]))

(defn set-python-bindings!
  "Bind many symbols with their discovery metadata in a fixed number of guest calls.
   Each entry is `{:sym :val :doc :signature :contract :keys :result}`. The result is
   the same as [[set-python-binding!]] and the metadata setters for each entry.
   One guest call per symbol and field made a sandbox build wait on hundreds of calls."
  [session entries]
  (let [entries
        (into [] (keep #(when (:sym %) (assoc % :name (sym->py-name (:sym %))))) entries)

        protected
        (distinct (map #(first (str/split (:name %) #"\." 2)) entries))

        table
        (fn [k]
          (into {}
                (keep (fn [entry]
                        (when (string? (get entry k)) [(:name entry) (get entry k)])))
                entries))

        sigs
        (table :signature)

        stamped
        (into []
              (comp (filter (fn [entry]
                              (some #(string? (get entry %)) [:doc :signature :keys :result])))
                    (map :name)
                    (distinct))
              entries)

        tools
        (into {}
              (keep (fn [{:keys [name val]}]
                      (when (fn? val) [name val])))
              entries)]

    (when (seq entries)
      (assert-unowned-bindings! session protected)
      (add-protected-names! session protected)
      (when (seq tools) (python-host/install-tools! session tools (partial py-install-tool!)))
      (python-host/mark-task-tools! session entries)
      (update-json! session "__vis_task_tools__" (into {} (map (juxt :name #(boolean (or (:task-kind %) (:task? %))))) entries))
      (doseq [{:keys [name val]}
              entries

              :when (not (fn? val))]

        (exec! session (str "globals()[" (py-json-literal name) "] = " (py-json-literal val))))
      (update-json! session "__vis_docs__" (table :doc))
      (update-json! session "__vis_sigs__" sigs)
      (update-json! session "__vis_keys__" (table :keys))
      (update-json! session "__vis_results__" (table :result))
      ;; A new signature drops the old inspection prototype, then one stamp covers every name.
      (when (seq stamped)
        (exec!
          session
          (str
            "if '__vis_stamp_tools__' in globals():\n"
            (when (seq sigs)
              (str
                "    for __vis_n__ in "
                (py-json-literal (vec (keys sigs)))
                ":\n"
                "        __vis_fn__ = __vis_resolve_tool__(__vis_n__)\n"
                "        if getattr(__vis_fn__, '__vis_is_tool__', False) and hasattr(__vis_fn__, '__wrapped__'):\n"
                "            del __vis_fn__.__wrapped__\n" "    del __vis_n__, __vis_fn__\n"))
            "    __vis_stamp_tools__("
            (py-json-literal stamped)
            ")")))
      (when (some #(= "shell" (:name %)) entries)
        (install-command-wait! session))
      (set-python-binding-contracts! session (into {} (map (juxt :sym :contract)) entries)))
    nil))

;; The environment's sandbox — built on first entry, never before

(defn retired-context-error
  "Local terminal error data for a retired environment, otherwise nil.
   This check never creates or enters an interpreter. Only a new turn, or
   [[renew-python-sandbox!]] after a timed-out block, may rebuild it."
  [environment]
  (when (some-> (:python-context-retired-atom environment)
                deref)
    {:type ::context-retired :message "Python environment is disposed or retired"}))

(defn sandbox
  "The environment's Python sandbox, BUILDING it if this is the first ask.

   `create-environment` stores the sandbox as a delay rather than a value: a
   session that never runs Python never starts an interpreter, and the wait for
   one belongs to the turn that needs it instead of to `POST /v1/sessions`. The
   delay sits in an atom so [[renew-python-sandbox!]] can replace a retired one.
   Every caller about to enter Python reads through here.

   Callers that only tear down, retire, or ASK whether Python is live must use
   [[sandbox-if-built]] instead — forcing a sandbox in order to dispose it would
   start an interpreter for the sole purpose of killing it."
  [environment]
  (when-let [slot (:python-sandbox environment)]
    (locking slot
      (when-let [error (retired-context-error environment)]
        (throw (ex-info (:message error) error)))
      @@slot)))

(defn python-context
  "The environment's Python context, building the sandbox on first ask.

   An environment may also carry a context DIRECTLY, with no sandbox delay and
   no session lifecycle around it — one interpreter someone built and handed in.
   That context is already the answer, so this never forces anything for it.
   An explicit retirement marker still refuses entry."
  [environment]
  (when-let [error (retired-context-error environment)]
    (throw (ex-info (:message error) error)))
  (or (:python-context environment) (:python-context (sandbox environment))))

(defn sandbox-ns
  "The environment's sandbox namespace, building the sandbox on first ask."
  [environment]
  (or (:sandbox-ns environment) (:sandbox-ns (sandbox environment))))

(defn sandbox-if-built
  "The environment's sandbox ONLY when it already exists, nil while it does not.

   Never builds one. A failed initializer leaves no sandbox even though its delay
   is realized. Teardown and liveness inspection must not rethrow that cached error."
  [environment]
  (when-let [slot (:python-sandbox environment)]
    (let [pending @slot]
      (when (realized? pending) (try @pending (catch Throwable _ nil))))))

(defn python-context-if-built
  "The environment's Python context ONLY when it already exists.

   A context handed in directly always exists; a sandbox delay answers only once
   something has forced it."
  [environment]
  (or (:python-context environment) (:python-context (sandbox-if-built environment))))

(defn bind-and-bump!
  "Set `sym` -> `val` in the env's sandbox."
  [env sym val]
  (set-python-binding! (python-context env) sym val))

(def ^:private context-bindings-python
  "# The defaults keep the builtins of the definition time, so a block global `set` cannot break a refresh.
def __vis_bind_ctx__(g, data, fallback, home, Path=__import__('pathlib').Path, set=set,
                     sorted=sorted, tuple=tuple,
                     builtin_names=frozenset(dir(__import__('builtins')))):
    # The host shortened these paths with its own home, which can differ from the worker HOME.
    def expand(text):
        return Path(home + text[1:]) if text == '~' or text.startswith('~/') else Path(text)
    workspace = data.get('workspace') or {}
    paths = {entry['python_name']: expand(entry['cwd'])
             for entry in (workspace.get('filesystem_roots') or [])
             if entry.get('python_name')}
    paths['project_root_path'] = expand(workspace.get('root') or fallback)
    old = set(g.get('__vis_path_names__', ['project_root_path']))
    names = set(paths)
    protected = set(g.get('__vis_protected_names__') or [])
    collisions = (names - old) & (set(g) | protected | builtin_names)
    if collisions:
        raise ValueError('Python name collision: ' + ', '.join(sorted(collisions))
                         + '; choose a different workspace.filesystem python_name')
    for name in old - names:
        g.pop(name, None)
    g.update(paths)
    # Typed like a tool result: session['env'] and session.env read the same
    # field at any depth, and a missing key names the keys this map does carry.
    g['session'] = __vis_typed_result__(data)
    g['__vis_path_names__'] = sorted(names)
    g['__vis_protected_names__'] = sorted((protected - old) | names)
    # A shim that binds names from the context keeps one hook here, under its own name.
    for hook in tuple((g.get('__vis_ctx_hooks__') or {}).values()):
        hook(g, data)
")

(defn bind-ctx!
  "Refresh `session` and prebound Paths from workspace.root and filesystem_roots.

   `project_root_path` always points at the working workspace. Without one, it uses the
   bound session workspace (`workspace/cwd`), and only then the host working directory.
   Each filesystem root's `python_name` binds its working `cwd`, sharing the prompt's
   exact entries. Removed names disappear; new names cannot overwrite tools or user
   variables.
   All are host-owned: block-local shadows cannot replace later blocks' bindings.

   A `~/…` path expands against `home`, the home that shortened it: `user.home` by default.
   The worker HOME can differ, for example under `-Duser.home`."
  ([session data] (bind-ctx! session data (System/getProperty "user.home")))
  ([session data home]
   (py-exec! session
             (str "__vis_bind_ctx__(globals(), "
                  (py-json-literal data)
                  ", "
                  (py-json-literal (str (workspace/cwd)))
                  ", "
                  (py-json-literal (str home))
                  ")"))
   nil))

(defn seed-cli-runtime!
  "Seed a standalone `vis-agent python` CLI session with script `argv` (bound to
   `sys.argv`) and, when non-empty, an `env` map merged into `os.environ`.

   This is what gives the CLI real-`python` semantics: unlike the agent sandbox,
   whose environment is scrubbed because the human never sees it, the CLI
   forwards the caller's own."
  [session {:keys [argv env]}]
  ;; The temporaries are named for THIS statement, never `__vis_os__` /
  ;; `__vis_sys__`: the runtime is exec'd into these same globals, so those two
  ;; names are ITS module aliases — and the `del` below took `__vis_os__` away
  ;; from the sandbox's own `open`, which then raised NameError for the life of
  ;; the session.
  (when (some? argv)
    (exec! session
           (str "import sys as __vis_seed_sys__\n"
                "__vis_seed_sys__.argv = list(" (py-json-literal (vec argv))
                ")\n" "del __vis_seed_sys__")))
  (when (seq env)
    (exec! session
           (str "import os as __vis_seed_os__\n"
                "__vis_seed_os__.environ.update(" (py-json-literal env)
                ")\n" "del __vis_seed_os__")))
  session)

;; =============================================================================
;; Block validation (top-level statement count + banned constructs)
;; =============================================================================

(defn count-top-level-forms
  "Number of top-level Python statements in `code`, counted by the session's own
   parser. Comment- or whitespace-only blocks answer 0.

   Source the parser REFUSES throws that SyntaxError: an empty block and an
   unparseable one are different outcomes, and swallowing the refusal here would
   answer 0 for both — reporting `nothing to execute` for a real syntax error."
  [session code]
  (long (or (read-json (py-run session (str "__vis_count_forms__(" (pr-str (str code)) ")"))) 0)))

;; =============================================================================
;; Discovery: apropos / doc
;; =============================================================================

(def ^:private unharvested-shim-page
  "What a door carries when the generated capability index never saw it — an
   extension declares its own shims, and only this repository's are harvested. It
   keeps the name searchable; `doc()` reads the live module instead of printing
   this."
  "sandbox shim capability")

(defn- sandbox-corpus
  "Merge what a SESSION can reach with the ordered document corpus. Live
   contracts win name collisions; documents retain corpus order.

   `facts` is what only the guest knows — its callable names, the registered
   `__vis_docs__`/`__vis_calls__`/`__vis_sigs__`/`__vis_kinds__`/`__vis_keys__`/`__vis_results__`
   tables and the gists of its own `def`s — gathered there and merged here, in
   ONE call. Documents are read LIVE on the call that asks, so a skill edited
   mid-session answers with what it says now."
  [{:keys [names docs calls sigs kinds keys results def-docs def-calls]}]
  (let [document-entries
        (doc-corpus/entries)

        documents
        (into {} (map (juxt :name identity)) document-entries)

        shims
        (try (extension/sandbox-shims) (catch Throwable _ nil))

        shim-names
        (into #{}
              (comp (mapcat #(concat (:shim/imports %) (:shim/globals %)))
                    (filter string?)
                    (remove str/blank?))
              shims)

        shim-pages
        (reduce (fn [m shim]
                  (let [page (str (:shim/docs shim))]
                    (if (str/blank? page)
                      m
                      (reduce #(assoc %1 %2 page)
                              m
                              (filter string?
                                      (concat (:shim/imports shim) (:shim/globals shim)))))))
                {}
                shims)

        ordered-names
        (distinct (concat names
                          (sort (map str (clojure.core/keys docs)))
                          (sort shim-names)
                          (map :name document-entries)))]

    (into
      []
      (map
        (fn [nm]
          (let [document
                (get documents nm)

                registered
                (str (get docs nm ""))

                own
                (if (seq registered) registered (str (:text document)))

                page
                (str (get shim-pages nm ""))

                whole
                (if (and (seq page) (not (str/includes? own page)))
                  (str/join "\n\n" (remove str/blank? [own page]))
                  own)

                text
                (cond (seq whole) whole
                      ;; A door the generated apropos resources never saw
                      ;; — an extension declares its own — keeps its NAME
                      ;; searchable; `doc()` reads the live module.
                      (contains? shim-names nm) unharvested-shim-page
                      :else (str (get def-docs nm "")))

                call
                (or (not-empty (str (get calls nm)))
                    (not-empty (str (:call document)))
                    (when-let [sig (get sigs nm)]
                      (str nm sig))
                    (not-empty (str (get def-calls nm))))]

            (cond-> {:name nm
                     :text text
                     :kind (or (get kinds nm)
                               (:kind document)
                               (when (contains? shim-names nm) "module")
                               (if (and (str/blank? (str (get docs nm ""))) (nil? document))
                                 "local"
                                 "tool"))}
              (seq (str call))
              (assoc :call call)

              (seq (str (get keys nm)))
              (assoc :params (str (get keys nm)))

              (seq (str (get results nm)))
              (assoc :result (str (get results nm)))))))
      ordered-names)))

(defn- apropos-visible
  "What `apropos` may answer from a corpus: the session's own `def`s — those are
   what `defs()` lists — and underscore-private names are left out."
  [es]
  (into [] (remove #(or (= "local" (str (:kind %))) (str/starts-with? (str (:name %)) "_"))) es))

(defn- apropos-rows
  "The rows `apropos(pattern)` prints: the visible corpus filtered by the pattern."
  [facts pattern]
  (mapv (fn [hit]
          {"name" (:name hit)
           "kind" (str (:kind hit "tool"))
           "body" (doc-corpus/body-text (:text hit))})
        (doc-corpus/search (apropos-visible (sandbox-corpus facts)) (str pattern))))

(defn- doc-text
  "Resolve a corpus page first. Nil `live` asks whether guest prose is needed;
   return nil only for a live fallback. An empty string completes a failed live
   lookup and yields the ordinary missing-document guidance."
  [facts target live]
  (let [es (sandbox-corpus facts)]
    (if (str/blank? (str target))
      (doc-corpus/index-text es)
      (let [wanted (doc-corpus/normalize-name target)
            listed (or (first (filter #(= (str target) (:name %)) es))
                       (first (filter #(= wanted (doc-corpus/normalize-name (:name %))) es)))
            ;; A resolver gives the page of a handle that no source lists yet, and
            ;; the body of a prompt. Only the first of the two calls asks it.
            hit (or (when (and (nil? live) (or (nil? listed) (= "prompt" (str (:kind listed)))))
                      (doc-corpus/resolve-entry (or (:name listed) target)))
                    listed)]

        (if hit
          (let [page (doc-corpus/entry-text hit
                                            (when (contains? (set (:names facts)) (str (:name hit)))
                                              "callable"))]
            (cond
              (and (= "local" (str (:kind hit))) (str/blank? (str (:text hit))))
              (str
                page
                "This session defined it and it carries no docstring, so there is "
                "nothing to print. `defs(\""
                (:name hit)
                "\")` returns its source; a "
                "docstring's first line becomes its `defs()` gist and the whole of it "
                "becomes this page. Session-local helpers are listed by `defs()`, not `apropos`.")
              (and (= "module" (str (:kind hit)))
                   (contains? #{"" unharvested-shim-page} (str (:text hit))))
              (when (some? live) (if (str/blank? (str live)) page (str live)))
              :else page))
          (when (some? live)
            (if (str/blank? (str live))
              (doc-corpus/miss-text (apropos-visible es) target)
              (str live))))))))

(def ^:private introspection-doc
  "The pages of the two discovery verbs and the three runtime verbs beside them.
   They are installed by the ENGINE rather than the extension registry, so this
   is the only place their contract can come from."
  {'apropos
   "apropos(pattern='') -> [AproposItem(type, name, body)]. REGULAR-EXPRESSION FILTER over every SYMBOL name this session can reach, and over each documentation page and skill outline: title, first paragraph, headings and the problems its `When to use` section lists. The pattern ignores case. Clojure `re-find` tests each name and outline phrase separately: `numpy\\..*` finds NumPy members, `context window` finds the page about it, and an invalid expression is an error. A callable also matches by the opening that its row shows as `body`, never by later docstring words. Name matches come first, then outline and opening matches, each in corpus order, with no cap. With no argument, it lists every public symbol. `type` is function · class · module · tool · doc · skill; `name` is exactly what `doc()` reads; `body` is the start of the symbol's own text. Printed rows are compact `type name — body`; indexing, attributes, tuple unpacking and JSON keep all three fields. Pass a row to `doc(item)` for the whole document. `defs()`, not `apropos`, lists session `def`s."
   'doc
   "doc(target) -> str. RETRIEVE one symbol whole: an `AproposItem` from a search, a function name, a Vis documentation slug or a skill name. Corpus names ignore case, surrounding whitespace and a trailing `.md`; on a name collision, the callable wins. Live Python member names stay exact and case-sensitive. Corpus pages come back without live lookup or imports. The result is the target itself: the docstring of a function, class or module, a whole documentation page or a whole `SKILL.md`. If the corpus does not have the target, or a module has no harvested documentation, `doc` reads the live object: `doc(\"pandas.read_csv\")` prints that member's signature and docstring and can import its module. If nothing has the name, the answer lists the handles whose name or outline contains it. `doc()` with no argument prints the curated index of starting verbs. A skill is one of these documents and nothing more: reading it is the whole of using it."
   'gather
   (str "gather(*awaitables, return_exceptions=False) -> list. Wait for independent awaitables. "
        "Results stay in input order. You can give one list or tuple. Keep calls with dependencies in separate steps. "
        "With `return_exceptions=True`, results and exceptions stay in their slots. "
        "The default batch reports failures by slot. "
        "If the block stops, a host Task that it did not await can still run. Check each outcome before you retry. "
        "Do not repeat a batch that can already have changed data. See `doc('python-sandbox')` for Task control.")
   'defs
   "defs(name=None, *, pattern=None, limit=20, offset=0, details=False) -> str. Find, read and refine the helpers and variables this session defined. `defs()` prints an index; match counts appear only when a pattern or a page hides rows. Helpers come first, alphabetically, with call hint and first docstring line. Their call hints have at most 120 characters, no annotations and default types (`=<str>`), never values. Variables follow, with type and size, never values. Rows mark only exceptions: `(restored)` and `not saved` with the reason. `pattern` is a case-sensitive regular expression over names, gists and variable types; `limit` is an integer from 1 to 100; `offset` is a nonnegative integer. `defs(name)` returns a helper's exact source or a variable's row, and `defs[name]` does the same lookup; a missing name gets a bounded search suggestion. `defs(name, details=True)` returns metadata only: origin, source SHA-256 and up to 20 source-derived global or captured names with type and presence. These hints are advisory: liveness unknown; dynamic lookups and default/decorator expressions are not analyzed; the digest covers source, not state. `details` needs a name and takes no listing controls. After each block, Vis saves the session's helpers, imports and variables (best effort). A saved variable is a pickle of at most 1 MiB (4 MiB in total). Open files, handles, generators and larger values are not saved; their rows say why. Redefining a name replaces its saved copy; `del name` removes it and frees its memory. After an idle timeout, settings change or gateway restart, a fresh sandbox re-creates what remains, marks restored helpers `(restored)` and prints nothing; an error for a name that did not come back gives the reason. Read a helper before you refine it under the same stable name. Delete explicitly, after you check callers: aliases and captured defaults can still hold older functions. Never clean up by age. Imported functions and engine internals are excluded; `apropos` does not show session helpers; the full docstring is the helper's `doc(name)` page. Never promote a helper to an extension automatically (`doc(\"extending\")`)."
   'fold-session
   "fold_session(key, gist=None) -> str. Collapse SETTLED steps: prior turns, and the current turn only through its last completed iteration; live/future steps cannot fold. The key is a STRING: \"t2/i5\" one step · \"t2\" a whole turn · \"t2-t5\" whole turns · \"t2/i1-i56\" a range · \"-t2/i56\" everything through it · \"t2/i5-\" everything since it. `..` works like `-` (\"t2/i1..i56\", \"..t2/i56\", \"t2/i5..\"); use one separator per key. Comma-separate several keys, disjoint ranges included (\"t1/i61-i98, t3/i111-i135, t4\" is ONE fold). A token that is not a step key, or matches no settled step, is refused by name. Folding changes rendering, not storage; there is no destructive unfold command, and you cannot re-read a folded step inline — its GIST is what survives. With introspection on, use `s = await read_session(view=\"blocks\", turn=N, iteration=K)` and read `['transcript']['turns'][...]['iterations'][...]['blocks']`. A broader newer fold supersedes fully covered breadcrumbs; equal scope keeps the newer one. Partial overlaps remain separate."})

(def ^:private introspection-signatures
  {'apropos "(pattern='')"
   'doc "(target=None)"
   'gather "(*awaitables, return_exceptions=False)"
   'defs "(name=None, *, pattern=None, limit=20, offset=0, details=False)"
   'fold-session "(key, gist=None)"})

(defn- discovery-tool
  "Wrap a discovery call; its error hook shortens regex diagnostics only."
  [sym f]
  (let [entry {:ext.symbol/symbol sym
               :ext.symbol/tag :observation
               :ext.symbol/record-activity? false
               :ext.symbol/fn (fn [& args]
                                (extension/success {:result (apply f args)}))
               :ext.symbol/on-error-fn
               (fn [err env f args]
                 (cond-> (extension/tool-failure-on-error err env f args)
                   (instance? java.util.regex.PatternSyntaxException err)
                   (assoc-in [:result :error :message]
                     (str (name sym)
                          ": invalid regex at index "
                          (.getIndex ^java.util.regex.PatternSyntaxException err)
                          ": "
                          (.getDescription ^java.util.regex.PatternSyntaxException err)
                          "."))))}]
    (fn [& args]
      (extension/invoke-symbol-wrapper {:ext/name "foundation-introspection"}
                                       entry
                                       args
                                       extension/*current-environment*))))

(defn- install-introspection!
  "Wire `apropos` and `doc` into `session` and seed the contracts of the five
   verbs the engine itself owns.

   The two verbs live on BOTH sides on purpose: the guest half gathers what only
   it knows and is the one that can read prose off a live object, the host half
   holds the corpus. They meet in one host call, because a host tool runs while
   the block waits inside it and cannot ask the interpreter anything."
  [session]
  (python-host/install-sync-tools!
    session
    {"__vis_apropos__" (discovery-tool 'apropos
                                       (fn [facts pattern]
                                         (apropos-rows (keywordize-facts facts) pattern)))
     "__vis_doc__" (discovery-tool 'doc
                                   (fn [facts target live]
                                     (doc-text (keywordize-facts facts) target live)))}
    (partial py-install-sync-tool!))
  (exec! session "import vis_introspection\nvis_introspection.install(globals())")
  (doseq [[sym text] introspection-doc]
    (set-python-binding-doc! session sym text))
  (doseq [[sym signature] introspection-signatures]
    (set-python-binding-signature! session sym signature)))

;; =============================================================================
;; Sessions
;; =============================================================================

(defonce ^:private interpreter-started (atom false))

(defonce ^:private interpreter-lock (Object.))

(defn ensure-interpreter!
  "Start the process's ONE interpreter, with Vis' own guest modules on the path.
   Idempotent. Optional `:packages` selects the startup package directory; nil
   excludes shared packages. Explicit selection cannot change in a live process.

   Public because a session is not the only thing that needs the interpreter up:
   a Python EXTENSION loads at startup, before any sandbox exists, and the first
   of the two to arrive is the one that starts it. The interpreter itself may
   not be on this machine yet — `python-runtime/ensure-library!` is what fetches
   it, and it costs nothing once it has.

   A caller that arrives second WAITS, and that is the whole point of the lock:
   a flag set before the work is done let the second caller return to a Python
   that was still inside `Py_Initialize` and confine it, and the audit hook then
   refused the interpreter's OWN startup — `getpath` raising OSError, `error
   evaluating path`, and every session after it failing in `vispython_exec`.
   Measured on a gateway building two sessions at once. The flag
   is set only after a start SUCCEEDS, so a machine that could not fetch the
   interpreter this time gets to try again rather than serving a dead one."
  ([] (ensure-interpreter! {}))
  ([options]
   (locking interpreter-lock
     (when (and @interpreter-started
                (contains? options :packages)
                (not= (:packages options) (:packages @interpreter-started)))
       (throw (ex-info "Python package environment is already selected; start a fresh process"
                       {:type ::environment-already-selected})))
     (when-not @interpreter-started
       (python-runtime/ensure-library!)
       (let [startup (runtime/initialize! (merge {:source-paths [(pyext/guest-source-dir)]}
                                                 (select-keys options [:packages])))]
         (runtime/logs! (fn [ndjson]
                          (doseq [line (str/split-lines (str ndjson))]
                            (when-not (str/blank? line)
                              (tel/log! {:level :debug :id ::python-runtime} line)))))
         (reset! interpreter-started (or startup {})))))
   nil))

(defonce ^:private session-counter (atom 0))

(defn- new-session-name
  "A fresh namespace name for one sandbox. Sessions share the interpreter, so
   the name is what keeps two sandboxes out of each other's globals."
  ^String []
  (str "vis_sandbox_" (swap! session-counter inc)))

(def ^:private process-refusal
  "What the guest reads when Python tries to start a process."
  "Refused: Python cannot start a process here. Start each process with the sandbox shell verb.")

(defonce ^:private write-grants
  ;; Session -> the write rules of its subagent file grant, for error hints.
  (atom {}))

(defn- tmp-roots
  "Canonical temporary directories that a write-limited sandbox keeps writable."
  []
  (->> [(System/getProperty "java.io.tmpdir") (System/getenv "TMPDIR") "/tmp"]
       (keep #(when-not (str/blank? %)
                (try (.getCanonicalPath (io/file %)) (catch Throwable _ nil))))
       distinct
       vec))

(defn refresh-confinement!
  "Install live read/write grants before a block. A failed policy update stops execution.
   The worker kernel remains the deny-precedence boundary; this is the audit
   backstop. A subagent
   file grant (`write-limited?`) limits writes also when the jail is off."
  [session roots-fn {:keys [jail-enabled? write-limited? write-rules]} & [policy-fn]]
  (when write-limited? (swap! write-grants assoc session (vec write-rules)))
  (cond (and jail-enabled? roots-fn)
        (let [policy
              (when policy-fn (policy-fn))

              roots
              (vec (distinct (map str (roots-fn))))

              write
              (if policy (vec (:read-write policy)) roots)

              read
              (if policy (vec (distinct (concat write (:read-only policy)))) roots)]

          (when (empty? read)
            (throw (ex-info "No readable sandbox roots; refusing an empty confinement policy."
                            {:type ::empty-confinement})))
          (when-not write-limited? (swap! write-grants dissoc session))
          (py-confine! session read write process-refusal))
        (and write-limited? policy-fn)
        (py-confine! session
                     (mapv #(.getCanonicalPath ^java.io.File %) (java.io.File/listRoots))
                     (vec (distinct (concat (:read-write (policy-fn)) (tmp-roots))))
                     process-refusal)
        :else (do (swap! write-grants dissoc session) (py-confine! session [] [] process-refusal))))

(defn- install-network!
  "Set the runtime's fail-closed socket capability. A jailed worker's kernel policy
   and gateway proxy own destinations; a one-shot interpreter gets only this binary
   on/off boundary. Proxy variables arrived in the worker's process environment."
  [session {:keys [enabled? jail-enabled?]}]
  (let [net? (or (not jail-enabled?) (boolean enabled?))]
    (try (py-network! session net? "Refused: this session was granted no network access.")
         (catch Throwable t (tel/log! {:level :warn :id ::network-capability-failed :error t})))))

(defonce ^:private extension-hooks (atom {}))

(defn install-extension-hooks!
  "Install the trusted-extension operations this namespace calls but cannot
   require, because `python.extensions` requires it: `:net-probe-report` answers
   the sandbox `network_probe` tool and `:close-session-contexts!` stops a
   session's trusted extension worker. The process wiring installs both; without
   them a sandbox has no network probe and disposal skips the extension worker."
  [hooks]
  (reset! extension-hooks (select-keys hooks [:net-probe-report :close-session-contexts!]))
  nil)

(defn- close-extension-contexts!
  [session]
  (when-let [close-extensions (:close-session-contexts! @extension-hooks)]
    (try (close-extensions session) (catch Throwable _ nil))))

(defn- install-network-probe!
  "The dev network-filter loop: `network_probe([method,] url)` and
   `network_filter(fn)` over a SYNTHETIC request — no socket, nothing sent."
  [session]
  (when-let [report-fn (:net-probe-report @extension-hooks)]
    (python-host/install-tools! session
                                {"__vis_net_probe__" (fn [method target headers body]
                                                       (report-fn method target headers body))}
                                (partial py-install-tool!))
    (try (py-install-module! session "network_probe")
         (add-protected-names! session ["network_filter" "network_probe"])
         (catch Throwable _ nil))))

(def ^:private sandbox-sdk-python
  "__import__('vis_sdk').load()")

(defn- shim-python
  "Python that executes the source of `shim` in the session globals. `vis_code`
   keeps the compiled code for the process, so a new session does not compile the
   shim again. The resource path names the shim in tracebacks."
  ^String [shim]
  (str "exec(__import__('vis_code').code("
       (python-string-literal (extension/shim-src shim))
       ", "
       (python-string-literal (or (:shim/source shim) (str "<shim " (:shim/name shim) ">")))
       "), globals())"))

(defn- install-shims!
  "Give `session` every registered sandbox shim: its host bindings first, then
   its Python.

   A shim is a DOOR — `ls` and `attach` are Vis capabilities the host performs,
   not packages anyone can pip install — so the bindings go in as SYNCHRONOUS
   host tools and the source is exec'd in the session's own globals, where each
   shim's `__vis_install_<name>__` staples its module or its global on. Its
   `:shim/globals` become protected names: a block can shadow them only for that
   block. Anything
   a wheel can serve is not a shim: the interpreter is a real CPython and
   `import numpy` fetches numpy."
  [session]
  (doseq [shim (try (extension/sandbox-shims) (catch Throwable _ nil))]
    (try (let [declared (:shim/bindings shim)
               bindings (if (map? declared) declared (when (ifn? declared) (declared)))]

           (when (seq bindings)
             (python-host/install-doors! session
                                         bindings
                                         (fn [sess nm]
                                           (if-let [k (worker-of sess)]
                                             (pyext/install-sync-tool! k sess nm)
                                             (runtime/install-sync-tool! sess nm)))))
           (exec! session (shim-python shim))
           (add-protected-names! session (:shim/globals shim)))
         (catch Throwable t
           (tel/log! {:level :warn :id ::shim-install-failed :shim (:shim/name shim) :error t})))))

(defn- guest-stdin-text
  "What the guest's `sys.stdin` reads for a context built with `stdin`.

   Descriptor 0 belongs to the WORKER process, so an agent block that reaches
   for it blocks on a stream nobody is feeding. The sandbox's stdin is EMPTY
   (`\"\"`), and a stray `input()` answers `EOFError` instead of
   hanging. `System/in` is the one caller that genuinely owns descriptor 0 —
   the human running `vis-agent python` — and keeps it (`nil`). Any other
   stream is read here and handed over as its text."
  [stdin]
  (cond (nil? stdin) ""
        (identical? stdin System/in) nil
        :else (slurp stdin)))

(defn create-python-context
  "Equip ONE session with the sandbox and answer
   `{:python-context :sandbox-ns :initial-ns-keys}`.

   `custom-bindings` is `{symbol value}` — a function becomes a host tool, any
   other value crosses as data. `roots-fn` answers the directories the guest may
   read and write; without it the interpreter keeps whatever policy the process
   already had. `network-opts` carries the egress rules. Its optional `:on-configured`
   gets the session name once a worker session has its policy. `stdin` is what the
   guest reads from `sys.stdin`, or nil for none.

   The order matters and is the same order it has always been: the runtime
   first, then the names the block may not overwrite, then the tools, then the
   contracts those tools carry, then discovery, then policy — so every `__vis_*`
   name and every seeded module is already BASELINE when the member snapshot is
   taken, and the model's live-vars view shows only what its own blocks made."
  [custom-bindings roots-fn network-opts stdin]
  (assert-unowned-bindings! nil
                            (map #(first (str/split (sym->py-name %) #"\." 2))
                                 (keys custom-bindings)))
  (let [session (new-session-name)]
    (python-host/own-tasks! session (:session-id network-opts))
    ;; A gateway session configures its process boundary BEFORE any request can
    ;; start the worker. The worker then installs the audit-hook backstop before
    ;; the first model block. A one-shot CLI already owns its process.
    (if (:worker? network-opts)
      (let [policy-fn (or (:worker-policy-fn network-opts)
                          (fn []
                            (merge {:disabled? (not (:jail-enabled? network-opts))
                                    :roots-fn roots-fn
                                    :net-enabled? (boolean (:enabled? network-opts))}
                                   (select-keys network-opts
                                                [:proxy-port :proxy-token :ca-file]))))]
        (pyext/configure! session policy-fn)
        (swap! session-workers assoc session session)
        ;; Work that needs only the session name, such as extension workers, starts here.
        (when-let [on-configured (:on-configured network-opts)]
          (on-configured session)))
      (ensure-interpreter!))
    ;; The first request of a worker session starts its process.
    (perf/timed :sandbox/confine
                (refresh-confinement! session
                                      roots-fn
                                      (select-keys network-opts
                                                   [:jail-enabled? :write-limited? :write-rules])
                                      (:filesystem-policy-fn network-opts)))
    (py-stdin! session (guest-stdin-text stdin))
    (perf/timed :sandbox/install-runtime (py-install-runtime! session))
    (py-exec! session "__vis_task_registry__ = True")
    ;; Mirror stdout across the process boundary as it is written. A cancelled
    ;; block parked inside C may be killed before its StringIO outcome returns.
    (python-host/install-sync-tools! session
                                     {"__vis_capture_stdout__" (partial append-block-stdout!
                                                                        session)}
                                     (partial py-install-sync-tool!))
    ;; `println` is the sandbox's historical second spelling of Python `print`, not a
    ;; host tool that callers must remember to inject. Seed it before protected-name
    ;; discovery so a block may shadow it locally but can never replace it for the session.
    (exec! session "globals().setdefault('println', print)")
    (perf/timed :sandbox/auto-imports
                (try (py-install-module! session "auto_imports")
                     (catch Throwable e
                       (tel/log! {:level :warn :id ::auto-imports-failed :error e}))))
    ;; SDK declarations are shared source; no extension host callbacks enter the sandbox.
    (perf/timed :sandbox/sdk (py-exec! session sandbox-sdk-python))
    (install-protected-names! session custom-bindings)
    (py-exec! session context-bindings-python)
    (bind-ctx! session {})
    ;; Tools first as ONE registration — the guest gets every name in one pass,
    ;; and the contracts below stamp the wrappers that pass leaves behind.
    (let [tools (into {}
                      (keep (fn [[sym val]]
                              (when (fn? val) [(sym->py-name sym) val])))
                      (or custom-bindings {}))]
      (when (seq tools)
        (perf/timed :sandbox/tools
                    (python-host/install-tools! session tools (partial py-install-tool!)))))
    ;; …and the DATA bindings, which cross as JSON like every other value.
    (doseq [[sym val] (or custom-bindings {})
            :when (not (fn? val))]

      (set-python-binding! session sym val))
    ;; The contracts: description, signature, options vocabulary and raw result, keyed by
    ;; the same Python names the bindings above wired.
    (try (let [by-py-name (fn [sym->text]
                            (into {}
                                  (keep (fn [[sym _]]
                                          (when-let [d (get sym->text sym)]
                                            [(sym->py-name sym) d])))
                                  (or custom-bindings {})))]
           (update-json! session "__vis_docs__" (by-py-name (extension/sandbox-symbol-docs)))
           (update-json! session "__vis_sigs__" (by-py-name (extension/sandbox-symbol-signatures)))
           (update-json! session "__vis_keys__" (by-py-name (extension/sandbox-symbol-keys)))
           (update-json! session "__vis_results__" (by-py-name (extension/sandbox-symbol-results))))
         (catch Throwable _ nil))
    ;; With the shell tools off the `shell` verb is simply not bound, and a
    ;; shell-shaped question would answer with silence — which reads as "no
    ;; process can be started in this product". It can; the toggle closes the
    ;; MODEL's door only.
    (when-not (some (fn [[sym _]]
                      (= "shell" (sym->py-name sym)))
                    (or custom-bindings {}))
      (seed-json! session "__vis_docs__" {"shell" shell-off-doc "run" shell-off-doc}))
    ;; The runtime says these sentences from a handle that outlived its tool.
    (seed-json! session "__vis_process_surface__" PROCESS_SURFACE)
    (perf/timed :sandbox/shims (install-shims! session))
    (install-command-wait! session)
    (perf/timed :sandbox/introspection (install-introspection! session))
    (perf/timed :sandbox/results
                (py-exec! session "import vis_results\nvis_results.install(globals())"))
    (exec! session "__vis_stamp_tools__()")
    (set-python-binding-contracts! session
                                   (into {}
                                         (for [ext (extension/registered-extensions)
                                               entry (extension/ext-symbols ext)
                                               :let [sym (:ext.symbol/symbol entry)]
                                               :when (fn? (get custom-bindings sym))]

                                           [sym
                                            (extension/symbol-contract entry (sym->py-name sym))])))
    (perf/timed :sandbox/network
                (install-network! session network-opts)
                (install-network-probe! session))
    {:python-context session
     :sandbox-ns :python
     :initial-ns-keys (set (map str (or (guest-value session "sorted(globals())") [])))}))

(defonce
  ^:private
  ^{:doc
    "Every Python context name this host has dropped.

     A one-shot local interpreter can recreate a closed namespace on first use,
     while a gateway can start a fresh worker for the same key. Remembering the
     name lets the loop refuse either stale environment before it enters Python."}
  disposed-sessions
  (atom #{}))

(defn python-context-disposed?
  "True when the host has dropped Python context `session`."
  [session]
  (contains? @disposed-sessions session))

(def ^:private restore-reports
  "Python context -> what its restore brought back. `:lost` maps each name the
   restart could not bring back to the reason; `:held` is every name the snapshot
   restored or lost. The NameError hint in [[map-python-error]] reads both."
  (atom {}))

(def ^:private routine-stop-causes
  "Stops that are part of normal work, such as an idle sandbox. They log as info."
  #{:idle-timeout :session-closed})

(defn sandbox-stop-level
  "The log level for a sandbox stop: info for a routine cause, warn for others."
  [cause]
  (if (contains? routine-stop-causes cause) :info :warn))

(defn log-sandbox-stop!
  "Log why the sandbox of `session-id` stops, before it stops: one entry with
   `cause` and `detail`. A restart is never silent in the gateway log."
  [session-id cause detail]
  (when session-id
    (tel/log! {:level (sandbox-stop-level cause)
               :id ::sandbox-stopped
               :data {:session-id (str session-id) :cause cause :detail detail}}
              (str "Python sandbox of session " session-id " stops (" (name cause) "): " detail))
    nil))

(defn dispose-python-context!
  "Drop `session`: its sandbox, separate trusted extension worker, host bindings
   and the right for this environment to run Python again. Gateway teardown kills
   the processes rather than entering an interpreter that may be wedged."
  [session]
  (when session
    (swap! disposed-sessions conj session)
    (task/sweep! (python-host/task-session session) :worker-death)
    (swap! restore-reports dissoc session)
    (discard-block-stdout! session)
    (python-host/forget-session! session)
    ;; Reclaim the separate trusted extension process too. The gateway registry
    ;; outlives these per-session extension realizations.
    (close-extension-contexts! session)
    (try (py-close-session! session) (catch Throwable _ nil))
    (pyext/forget-policy! session)
    (swap! session-workers dissoc session)
    (swap! write-grants dissoc session)
    nil))

(defn dispose-sandbox!
  "Close the environment's sandbox without building it. Serialize with first
   initialization and renewal so teardown cannot miss an interpreter still being
   created."
  [environment]
  (let [close! (fn []
                 (when-let [retired (:python-context-retired-atom environment)]
                   (reset! retired true))
                 (dispose-python-context! (python-context-if-built environment)))]
    (if-let [slot (:python-sandbox environment)]
      (locking slot (close!))
      (close!))))

(defn renew-python-sandbox!
  "Replace a retired sandbox with a fresh, unbuilt one and answer whether it did.

   A timed-out block parked in native code does not respond to its interrupt, so
   its worker is killed and the environment retired. The turn can still go on:
   the next block enters Python through [[sandbox]], which builds the replacement
   and restores the session's saved helpers. Nothing is run again. Only an
   environment built with a `:python-sandbox-factory` renews, and never once its
   sandbox was disposed. `publish!` may refuse the slot update if the turn was
   cancelled during cleanup."
  ([environment] (renew-python-sandbox! environment (fn [f] (f))))
  ([environment publish!]
   (let [slot
         (:python-sandbox environment)

         make
         (:python-sandbox-factory environment)

         retired
         (:python-context-retired-atom environment)]

     (boolean (when (and slot make retired)
                (locking slot
                  (let [old (python-context-if-built environment)]
                    (when (and @retired old (not (contains? @disposed-sessions old)))
                      (dispose-python-context! old)
                      (publish! (fn []
                                  (reset! slot (make))
                                  (reset! retired false)
                                  true))))))))))

(defn- current-worker-grant
  [sid owner]
  (or (process-jail/worker-grant sid owner)
      (throw (ex-info "Python environment no longer owns the session grant"
                      {:type ::context-retired}))))

(defn refresh-worker-grant!
  "Build a worker from the current grant before a block can enter Python.
   A failed build leaves the grant pending. A newer grant requires another build."
  [{:keys [session-id grant-owner python-sandbox python-sandbox-factory] :as environment}]
  (when (and grant-owner (:stale? (current-worker-grant session-id grant-owner)))
    (locking python-sandbox
      (loop []
        (when-let [error (retired-context-error environment)]
          (throw (ex-info (:message error) error)))
        (let [grant (current-worker-grant session-id grant-owner)]
          (when (:stale? grant)
            (when-let [old (python-context-if-built environment)]
              (when-not (python-context-disposed? old) (dispose-python-context! old)))
            (let [replacement (python-sandbox-factory)]
              @replacement
              (reset! python-sandbox replacement)
              (when-not (process-jail/worker-grant-current! session-id grant)
                (recur)))))))))

;; =============================================================================
;; Session lifecycle the loop drives (dispose / probe / drain / interrupt)
;; =============================================================================

(def ^:private extension-readiness-ns
  "The namespace that the readiness check enters in the trusted extension worker.
   The first check makes it, and later checks use it again. An extension namespace
   can close at any time, and a check in it would make it again."
  "__vis_readiness__")

(defn context-enterable?
  "Can the loop still run guest code in this environment?

   Called between turns. False once the session was disposed or its worker was
   retired, when the environment carries no sandbox, when its existing worker
   cannot enter Python within its readiness budget, or when the worker of its
   trusted extensions was lost (#465) or cannot enter Python (#472): every
   extension hook would fail or wait. A live process alone is not enough:
   background native Python code can hold the GIL after a block finishes.

   An environment whose sandbox is not built YET is enterable: entering is what
   builds it. A sandbox whose initialization failed is not enterable. Answering
   this question must never start an interpreter or retry failed initialization."
  [environment]
  (let [retired? (true? (some-> (:python-context-retired-atom environment)
                                deref))]
    (if-let [session (python-context-if-built environment)]
      (and (not (contains? @disposed-sessions session))
           (not retired?)
           (if-let [worker (worker-of session)]
             (let [extension-worker (pyext/extension-worker-key worker)]
               (and (not (pyext/worker-lost? extension-worker))
                    (pyext/workers-ready? (cond-> [[worker session]]
                                            (pyext/worker-live? extension-worker)
                                            (conj [extension-worker extension-readiness-ns])))))
             true))
      (boolean (and (:python-sandbox environment)
                    (not (realized? @(:python-sandbox environment)))
                    (not retired?))))))

(def ^:private guest-budget-ms
  "How long a between-turns guest call may hold the TURN thread.

   One session worker, one GIL: a call into that guest waits for whatever is
   running there. Both callers below run on the turn thread — the collect between
   turns, the defs snapshot one line before the turn's outcome is persisted — so
   a block that parks holding its GIL would hold the turn with it: no terminal
   reaches the durable row, the turn stays `:running` in every listing, and the
   next cancel is refused as `:not-running`. Neither call is worth a turn."
  5000)

(defn- within-budget
  "`thunk`'s value, or nil when it did not come back inside [[guest-budget-ms]].

   The abandoned thread finishes on its own time and its answer is dropped: a
   guest call cannot be cancelled, so the only thing to give up is the WAIT."
  [thunk]
  (let [pending
        (future (try (thunk) (catch Throwable _ nil)))

        answer
        (deref pending (long guest-budget-ms) ::over-budget)]

    (when-not (= answer ::over-budget) answer)))

(defn retire-python-context!
  "Kill `session`'s worker after its control plane stopped answering, then drop
   the host doors its sandbox and trusted extension namespaces owned. The worker
   key stays RETIRED until ordinary disposal: a late caller must not fall through
   to the parent runtime, and must not start a fresh interpreter under this key
   either — that one would carry the runtime but none of the session's tools."
  [session]
  (when-let [k (worker-of session)]
    (task/sweep! (python-host/task-session session) :worker-death)
    (pyext/retire-worker! k "its interpreter or control plane stopped answering")
    (close-extension-contexts! session))
  (try (python-host/forget-session! session) (catch Throwable _ nil))
  nil)

(defonce ^:private block-calls (atom {}))

(defn pending-guest-replies
  "Snapshot the actual guest calls that Stop must unwind, not detached work."
  [session stop-awaited?]
  (when-let [k (worker-of session)]
    (when-let [call (get @block-calls session)]
      (let [sid (python-host/task-session session)
            tasks (when stop-awaited? (into #{} (map #(vector sid %)) (task/awaited-ids sid call)))]
        (into (vec (pyext/pending-call-replies k call))
              (when (seq tasks) (pyext/pending-task-replies k tasks)))))))

(defn- with-block-call [session origin f]
  (let [call (task/call-id)
        sid (python-host/task-session session)
        ended (task/take-ended-notices! sid)]
    (swap! block-calls assoc session call)
    (try (binding [python-host/*task-origin* (assoc origin :block call)]
           (let [result (python-host/conveying* session call f)
                 detached (task/take-detach-notices! sid call)]
             (cond-> result
               (seq ended) (assoc :task-ended-notices ended)
               (seq detached) (assoc :task-detach-notices detached))))
         (finally (task/leave-block! sid call)
                   (task/take-detach-notices! sid call)
                   (swap! block-calls (fn [calls]
                                      (if (= call (get calls session))
                                        (dissoc calls session)
                                        calls)))))))

(defn interrupt-guest!
  "Ask the interpreter to raise `KeyboardInterrupt` in the thread running guest
   code, answering whether it landed.

   Bytecode-level, like CPython's own interrupt: a spinning `while True:` unwinds
   and the session survives; a thread blocked in a host call or inside C does not
   see it until it returns. A normal false means no block was running. Worker
   protocol failures throw so the loop can distinguish a dead control plane from
   that harmless race and retire only the broken process."
  ([session] (interrupt-guest! session true))
  ([session stop-awaited?]
   (boolean
     (when session
       (let [call (get @block-calls session)]
         (when (and call stop-awaited?)
           (let [sid (python-host/task-session session)]
             (doseq [id (task/awaited-ids sid call)]
               (task/cancel! sid id :turn :interrupt))))
         (if-let [k (worker-of session)]
           (when call (pyext/interrupt-call! k session call :interrupt))
           (py-interrupt! session)))))))

(def ^:private excerpt-width
  "Characters of the failing line an excerpt shows. A longer line shows only this
   many around the caret, with `…` where it was cut, so a long one-line block does
   not come back whole."
  80)

(defn- render-excerpt
  "One source line `text` after `label` and `: `, with a caret run under the
   offending span (`col`/`end-col`, 0-based offsets into the detabbed line — tabs
   collapse to one space so 1 char == 1 caret column). Only `excerpt-width`
   columns of it show around the caret."
  [label text col end-col]
  (let [txt
        (str/replace (str text) "\t" " ")

        n
        (count txt)

        c0
        (if (and col (<= 0 (long col) n)) (long col) 0)

        end
        (if (and end-col (> (long end-col) c0)) (long end-col) (inc c0))

        ;; Snap the caret start off leading whitespace: a `co_positions`
        ;; quirk reports the ENCLOSING handler's column for a
        ;; `raise … from …` inside an `except`, landing the caret start
        ;; in the indentation gutter. Advance to the first non-space
        ;; within the span so the caret always begins on real code (a
        ;; no-op when the reported column already points at a token).
        c
        (long (or (first (filter #(not= \space (nth txt %)) (range c0 (min end n)))) c0))

        ;; A long line shows `excerpt-width` columns that start half a
        ;; window before the caret.
        from
        (if (> n excerpt-width) (max 0 (min (- c (quot excerpt-width 2)) (- n excerpt-width))) 0)

        to
        (min n (+ from excerpt-width))

        pfx
        (str label ": ")]

    (str pfx
         (when (pos? from) "…")
         (subs txt from to)
         (when (< to n) "…")
         "\n"
         (apply str (repeat (+ (count pfx) (if (pos? from) 1 0) (- c from)) \space))
         (apply str (repeat (max 1 (- (min end to) c)) \^)))))

(defn- render-source-context
  "Source excerpt for an eval failure: the 1-based `line` of `code`, numbered, with
   a caret run under the offending span (see `render-excerpt`). Only that line is
   shown. Returns nil when `line` is out of range, so a positionless failure leaves
   the raw message untouched."
  [code line col end-col]
  (let [lines (vec (str/split-lines (str code)))]
    (when (and line (<= 1 (long line) (count lines)))
      (render-excerpt line (nth lines (dec (long line))) col end-col))))

(def ^:private repeat-breaker-threshold
  "Consecutive identical (code, error) failures before the loop breaker fires.
   Two retries is normal recovery; the third is a loop."
  3)

(def ^:private listed-messages "Fixes a repair note lists before it counts the rest." 5)

(defn- message-lines
  "The `:message` of each of the first `items`, one indented line each, then a
   count of the rest."
  [items]
  (let [shown
        (take listed-messages items)

        more
        (- (count items) (count shown))]

    (str (str/join (map #(str "  " (:message %) "\n") shown))
         (when (pos? more) (str "  and " more " more\n")))))

(def ^:private bracket-problems
  "Problem kinds about brackets alone. A misplaced quote moves brackets into and
   out of strings, so these usually follow from a quote problem elsewhere."
  #{:unclosed-bracket :unmatched-closer :mismatched-closer :semicolon-in-brackets
    :open-bracket-at-statement})

(defn- first-cause
  "The one problem a refusal names: the first of `problems` that is not about
   brackets alone, else the first. The rest are mostly what that one caused."
  [problems]
  (or (first (remove #(contains? bracket-problems (:kind %)) problems)) (first problems)))

;; =============================================================================
;; Running one block
;; =============================================================================

(def ^:private block-failure-memory
  "session -> [code message count]: the LAST failing block, so a model repeating
   the identical failure is told to change approach instead of looping."
  (atom {}))

(defn- note-block-failure!
  "Record this failure and answer how many times in a row it has now happened."
  [session code message]
  (let [[_ _ n] (get (swap! block-failure-memory (fn [m]
                                                   (let [[prev-code prev-msg cnt] (get m session)]
                                                     (assoc m
                                                       session (if (and (= prev-code code)
                                                                        (= prev-msg message))
                                                                 [code message
                                                                  (inc (long (or cnt 1)))]
                                                                 [code message 1])))))
                     session)]
    (long (or n 1))))

(defn- clear-block-failures!
  "A clean block ENDS the streak, so the breaker only counts CONSECUTIVE
   identical failures."
  [session]
  (swap! block-failure-memory dissoc session)
  nil)

(defn- guest-error-location
  "Where the failure happened, as `{:position [line col end-col] :helpers [...]}`.

   `:position` is in the failed block's own source, nil when no frame of that
   block failed. `:helpers` are the frames under it in helpers that earlier blocks
   defined, outermost first: `{:name :line :col :end_col :text :repeats}` maps and
   `{:omitted n}` for frames a long chain leaves out. The runtime stashes the
   raised exception for exactly this lookup — walking the traceback while the
   guest is still inside its `except` is what used to replace a model's real
   error with an internal fault."
  [session]
  (let [location (guest-value session "__vis_err_pos_now__()")]
    (when (sequential? location)
      (let [[line col end-col helpers] location]
        {:position (when line [(long line) (when col (long col)) (when end-col (long end-col))])
         :helpers (filterv map? helpers)}))))

(defn- syntax-error-position
  "`[line nil]` read out of a stringified SyntaxError, which CPython ends with
   `(<file>, line N)`.

   A source the parser refused never ran, so there is no traceback to walk and
   `__vis_err_pos_now__` has nothing to answer: the location printed in the
   message is the only position that failure has."
  [^String message]
  (when-let [[_ line] (re-find #"line (\d+)\)\s*$" message)]
    [(parse-long line) nil nil]))

(defn- parser-message
  "A SyntaxError `message` without the `(<file>, line N)` CPython ends it with,
   or with `(line N)` in its place when `keep-line?`."
  [^String message keep-line?]
  (if-let [[suffix line] (re-find #"\s*\([^()]*, line (\d+)\)\s*$" message)]
    (str (subs message 0 (- (count message) (count suffix)))
         (when keep-line? (str " (line " line ")")))
    message))

(defn- char-column
  "A guest BYTE column as a CHARACTER column into `line-text`, or nil.

   CPython reports a code object's columns as UTF-8 byte offsets; every excerpt
   and caret here counts characters, so a line with a multi-byte glyph before
   the failing token would point past that token."
  [^String line-text col]
  (when col
    (if (str/blank? (str line-text))
      (long col)
      (loop [i
             0

             seen
             0]

        (cond (>= seen (long col)) i
              (>= i (count (str line-text))) i
              :else (recur (inc i)
                           (+ seen (alength (util/utf8 (subs (str line-text) i (inc i)))))))))))

(defn- render-helper-frames
  "The helper frames under the failing line, outermost first, or nil without one.
   Each shows the helper's name, its line counted from its `def` (the way
   `defs(name)` shows the helper) and its source line, unindented, with a caret.
   A recursion shows once with its count, and `{:omitted n}` stands for the frames
   that a long chain leaves out."
  [helpers]
  (when (seq helpers)
    (->> helpers
         (map
           (fn [{:keys [line col end_col text repeats omitted] helper-name :name}]
             (if omitted
               (str "… " omitted " more helper frames …")
               (let [text
                     (str text)

                     body
                     (str/triml text)

                     shift
                     (- (count text) (count body))

                     at
                     #(when-let [c (char-column text %)] (max 0 (- (long c) shift)))

                     label
                     (str helper-name
                          ", line "
                          line
                          (when (< 1 (long (or repeats 1))) (str " (" repeats " times)")))]

                 (if (str/blank? body) label (render-excerpt label body (at col) (at end_col)))))))
         (cons "Helper frames from earlier blocks, outermost first:")
         (str/join "\n"))))

(defn map-python-error
  "Map what a block RAISED into the engine's op-error shape.

   `:phase` is `:python/syntax` for a parse failure, `:python/host` when a host
   tool is what failed, else `:python/runtime`; `:line`/`:column` come from the
   guest position when there is one. Syntax hints identify invalid non-ASCII
   characters and the unbalanced quotes or brackets the block's repair could not
   fix."
  [session ^String raised code]
  (let [base
        (-> (str raised)
            str/trim
            ;; The interpreter wraps what Python raised in its own
            ;; `vis-python: ` frame. The model is owed the RAISED
            ;; error, and the class name below is what classifies it.
            (str/replace #"^vis-python:\s+" "")
            ;; Paths in the raised text (the traversal cap, a confinement
            ;; refusal, an OSError) show home as `~`, like every other
            ;; path the model reads.
            (->> (paths/compact-path-text nil)))

        host?
        (str/starts-with? base "VisToolError")

        ;; A host tool's failure is the HOST's: the model is owed the tool's own
        ;; message, and the engine is owed the ex-info the tool threw. Read the
        ;; data BEFORE the position, which releases the stashed exception.
        tool-data
        (when host?
          (try (edn/read-string (str (guest-value session "__vis_err_host_data__()")))
               (catch Throwable _ nil)))

        tool-message
        (when host? (str/replace-first base #"^VisToolError:\s*" ""))

        ;; Only a block that RAN has user frames to walk. A SyntaxError raised
        ;; by code it ran (`eval`, `exec`, `compile`, `ast.parse`) is a runtime
        ;; failure at that call: its `(<string>, line N)` numbers another source.
        location
        (guest-error-location session)

        refused?
        (nil? location)

        syntax?
        (and refused? (str/starts-with? base "SyntaxError"))

        ;; IndentationError and TabError ARE SyntaxErrors — CPython names the
        ;; subclass, and a block that mis-indents never ran either.
        indent?
        (and refused? (boolean (re-find #"^(IndentationError|TabError)" base)))

        syntax-pos
        (when (or syntax? indent?) (syntax-error-position base))

        pos
        (or syntax-pos (:position location))

        helpers
        (:helpers location)

        non-ascii?
        (boolean (and syntax? (re-find #"invalid character" base)))

        delimiter-problems
        (when (and (or syntax? indent?) (not non-ascii?))
          (try (python-repair/diagnose (str code) {:error-line (first pos)})
               (catch Throwable _ nil)))

        problem
        (first-cause delimiter-problems)

        ;; The confinement refuses in the interpreter itself, naming the operation
        ;; and whether it wanted to WRITE — the one denial the model can act on.
        denied-write?
        (boolean (re-find #"vis sandbox: .* is outside the writable roots" base))

        denied-root?
        (boolean (re-find #"vis sandbox: .* is outside the (readable|writable) roots" base))

        ;; Record the missing name without assuming it is a variable or a tool.
        undefined-name
        (when (and (not host?) (not syntax?))
          (second (re-find #"name '([^']+)' is not defined" base)))

        ;; A name the last restart could not bring back says WHY, and a context
        ;; rebuilt from its snapshot says so for any other missing name: the
        ;; transcript still shows what the old sandbox held (Blockether/vis#305).
        ;; A name the snapshot never held is not a restart loss, so its hint says
        ;; that and does not send the reader after a lost import.
        restore-report
        (when undefined-name (get @restore-reports session))

        lost-reason
        (get-in restore-report [:lost undefined-name])

        hint
        (cond non-ascii? (str
                           "A non-ASCII character leaked into CODE position - it is only "
                           "legal inside a \"...\" string or a `#` comment. This is almost always "
                           "a smart em-dash, en-dash, curly quote, or multiplication sign that you "
                           "meant as prose. Replace it with plain ASCII, or move that whole line "
                           "into a `#` comment. Original parser error: ")
              (and denied-write? (contains? @write-grants session))
              (str (process-jail/grant-refusal (get @write-grants session)) " Runtime: ")
              denied-root? (str
                             "Sandbox policy denied " (if denied-write? "file-write" "file-read")
                             ": the resource is outside approved filesystem roots. "
                             "Read and write only inside the approved roots, "
                             "or ask the USER to add the path to workspace.filesystem in vis.yml "
                             "and run /reload. Original error: ")
              ;; A refusal names its problem instead.
              (and indent? (not problem))
              (str "Python is INDENTATION-sensitive: a block (after def / if / for / with / "
                   "a trailing `:`) must be indented consistently (4 spaces), and a top-level "
                   "statement must start at column 0. Re-indent that region. Original error: ")
              lost-reason
              (str "`"
                   undefined-name
                   "` did not come back when this sandbox restarted: "
                   lost-reason
                   ". Re-create it, and what it depends on, before you use it. Original error: ")
              (and restore-report (not (contains? (:held restore-report) undefined-name)))
              (str "`"
                   undefined-name
                   "` is not defined, and the session snapshot that rebuilt "
                   "this sandbox did not hold it either. Import or define it before you use it. "
                   "Original error: ")
              restore-report
              (str "This sandbox restarted and was rebuilt from the session snapshot. If an "
                   "earlier block created `" undefined-name
                   "`, re-create it before you use it; "
                   "`defs()` lists what this sandbox holds. Original error: ")
              :else nil)

        ;; CPython reports a code object's columns as UTF-8 BYTE offsets, while the
        ;; excerpt below counts CHARACTERS — a multi-byte glyph earlier on the line
        ;; would otherwise push the caret past the token it points at.
        line-text
        (when pos (nth (str/split-lines (str code)) (dec (long (first pos))) nil))

        ;; A parse failure names only its line, so a refusal shows the line of the
        ;; problem it names, with the caret under that problem.
        source-context
        (when (and code pos (not host?))
          (if problem
            (render-source-context code (:line problem) (dec (long (:column problem))) nil)
            (render-source-context code
                                   (first pos)
                                   (char-column line-text (second pos))
                                   (char-column line-text (nth pos 2 nil)))))

        ;; Frames under that line in helpers that earlier blocks defined: their
        ;; lines number other sources, so they show apart from the excerpt.
        helper-context
        (when-not host? (render-helper-frames helpers))

        ;; The excerpt numbers its line, so the parser's own `(<file>, line N)`
        ;; stays only when the excerpt shows another line.
        error-text
        (cond-> base
          (or syntax? indent?)
          (parser-message (or (nil? source-context)
                              (and problem (not= (first pos) (:line problem))))))

        repeats
        (note-block-failure! session code base)

        breaker
        (when (>= (long repeats) (long repeat-breaker-threshold))
          (str "This is failure "
               repeats
               " in a row with the SAME error. "
               "Stop repeating it: change the approach, use a different tool, "
               "or tell the USER what is blocking you.\n\n"))

        msg
        (if host?
          (str breaker tool-message)
          (str breaker
               hint
               error-text
               (when problem (str "\n" (:message problem)))
               (when source-context (str "\n\n" source-context))
               (when helper-context (str (if source-context "\n" "\n\n") helper-context))))]

    {:message msg
     :data (cond-> {:phase (cond host? :python/host
                                 (or syntax? indent?) :python/syntax
                                 :else :python/runtime)}
             pos
             (assoc :line
               (first pos) :column
               (if-let [c (second pos)]
                 (inc (long c))
                 1))

             non-ascii?
             (assoc :non-ascii-in-code? true)

             (seq delimiter-problems)
             (assoc :unbalanced-delimiters? true)

             denied-root?
             (assoc :sandbox-denied? true)

             undefined-name
             (assoc :name-undefined?
               true :undefined-name
               undefined-name)

             (>= (long repeats) (long repeat-breaker-threshold))
             (assoc :repeated-failures repeats)

             (map? tool-data)
             (merge tool-data))}))

(defn- parse-block
  "What the session's parser makes of `code`: `{:forms n}`, its count of
   top-level statements, or `{:refused message}`, the error it raised instead."
  [session code]
  (try {:forms (count-top-level-forms session code)}
       (catch Throwable t {:refused (str (ex-message t))})))

(defn- empty-block-error
  "Op-error when the block `parsed` to NO top-level statements — only comments
   or whitespace. A parse failure is NOT empty: it falls through so the run
   surfaces the precise syntax error instead."
  [parsed]
  (when (= 0 (:forms parsed))
    {:message (str "Empty block — nothing to execute. The code is only comments or "
                   "whitespace, so this iteration produces no evidence. Write at least "
                   "one statement, and print() what you want back.")
     :data {:phase :python/empty-block :empty-block? true}}))

(defn- repair-block
  "The repair of `code` that the session's parser accepts, as `{:code :fixes}`,
   or nil.

   Only a block Python `refused` with a syntax error is repaired, and only its
   quotes, brackets and escapes change: parinferish closes a string or bracket
   left open, drops or swaps a stray closer, splits statements glued onto one
   line, escapes quotes that end a string too early and doubles f-string braces
   or backslashes Python rejects. The repaired source must still parse to at
   least one statement."
  [session code ^String refused]
  (when (re-find #"^(?:vis-python:\s+)?(?:SyntaxError|IndentationError|TabError)\b" refused)
    (let [{:keys [text changed? clean? fixes]}
          (try (python-repair/repair (str code)
                                     {:error-line (first (syntax-error-position refused))})
               (catch Throwable _ nil))]
      (when (and changed? clean? (pos? (long (:forms (parse-block session text) 0))))
        {:code text :fixes fixes}))))

(defn- repair-note
  "What a repaired block's output opens with: the error Python refused the
   written block with and the fixes that made it run, so the model can check the
   result and write balanced code next time."
  [^String refused fixes printed?]
  (str "Vis repaired this block before running it. Python refused it with "
       (parser-message (str/replace refused #"^vis-python:\s+" "") false)
       "\n"
       (message-lines fixes)
       (when printed? "Output of the repaired block:\n")))

(defn run-python-block
  "Run one Python `code` block in `session` as ONE whole-block coroutine,
   answering the FLAT sum-typed outcome:

     {:stdout <printed>}   ; SUCCESS — what the block print()ed
     {:error  <op-error>}  ; FAILURE — the raised error IS the result

   A block that printed nothing carries NEITHER key: its own value is discarded,
   so `print()` is the only way anything comes back. Either outcome may carry
   `:attachments`, the artifacts the block produced.

   A block Python refuses for unbalanced quotes or brackets runs repaired when
   the repair parses. That outcome also carries `:auto-repaired true` and the
   `:repaired-source` that ran, and its `:stdout` opens with a note naming the
   parser error and the fixes.

   The runtime AST-wraps the block in an `async def`, auto-settles every bare
   tool-call statement at every depth and drives it as a single coroutine.

   A session this process already disposed is REFUSED: the interpreter would
   otherwise mint the namespace again, empty, and run the block without one of
   its doors."
  [session code & [opts]]
  (when (contains? @disposed-sessions session)
    (throw (ex-info (str "python session " session " was disposed")
                    {:type :vis/session-disposed :session session})))
  (begin-block-stdout! session)
  (let [parsed (parse-block session code)]
    (if-let [err (empty-block-error parsed)]
      (do (discard-block-stdout! session) {:forms [{:source code :error err}] :error err})
      (let [sink (atom [])
            repair (some->> (:refused parsed)
                            (repair-block session code))
            source (or (:code repair) code)]

        (with-bindings {#'extension/*current-form-idx* 0 #'mpl-capture/*attachment-sink* sink}
          ;; The doors run on the interpreter's own threads, so the bindings above
          ;; travel to them explicitly - see `python-host/conveying`.
          (with-block-call
            session (:origin opts)
            (fn []
             (let [outcome (or (read-json (py-run-block session source)) {})
                  _ (discard-block-stdout! session)
                  out (not-empty (str/trim-newline (str (:stdout outcome))))
                  printed? (and out (not (str/blank? out)))
                  raised (:error outcome)
                  attachments (mpl-capture/drain sink)]

              (when-not raised (clear-block-failures! session))
              (cond-> {}
                (or printed? repair)
                (assoc :stdout
                  (str (when repair (repair-note (:refused parsed) (:fixes repair) printed?))
                       (when printed? (:stdout outcome))))

                repair
                (merge {:auto-repaired true :repaired-source source})

                raised
                (assoc :error (map-python-error session raised source))

                attachments
                (assoc :attachments attachments))))))))))

(defn system-var-sym? [sym] (contains? SYSTEM_VAR_NAMES sym))

(def ^:private session-defs-max-bytes
  "Cap on ONE session's persisted snapshot: helper source plus saved variables.
   The runtime keeps saved values to 4 MiB of pickles (about 5.4 MiB as base64)
   and names what does not fit; anything past this cap is a runaway generator,
   not session state, and is neither written nor read."
  8388608)

(def ^:private last-session-defs
  "session-id -> `{:text :id}`: the snapshot text last read, so an unchanged toolbox
   re-writes nothing, and the guest's id for it, so the next snapshot can send only
   what changed."
  (atom {}))

(def ^:private spill-value-max-bytes
  "Largest text or bytes value that ONE spill file holds. The value crosses the
   guest boundary as base64 JSON when it changes, so a larger one costs a turn."
  (* 32 1024 1024))

(def ^:private spill-max-bytes "Cap on the spill files of ONE session together." (* 128 1024 1024))

(defn- spill-index
  "The `{name {\"kind\" … \"digest\" … \"size\" …}}` index of spill directory `dir`,
   `{}` when it has none."
  [dir]
  (let [f (io/file dir "index.json")]
    (or (when (.isFile f)
          (try (let [m (json/read-json (slurp f))]
                 (when (map? m) m))
               (catch Throwable _ nil)))
        {})))

(defn- apply-snapshot-delta
  "Rebuild snapshot text from `base` and delta `ops`. A `[start end]` op copies that
   part of `base`, and a string op is new text. Answers nil when an op does not fit
   or the result is not `length` long."
  [^String base ops length]
  (when
    (and base (sequential? ops) (int? length) (<= 0 (long length) (long session-defs-max-bytes)))
    (let [sb
          (StringBuilder. (int length))

          fits?
          (fn [op]
            (cond (string? op) (do (.append sb ^String op) true)
                  (and (sequential? op) (= 2 (count op)) (every? int? op))
                  (let [start
                        (long (first op))

                        end
                        (long (second op))]

                    (when (<= 0 start end (.length base))
                      (.append sb base (int start) (int end))
                      true))
                  :else false))]

      (when (and (every? fits? ops) (= (.length sb) (long length))) (.toString sb)))))

(defn- snapshot-text
  "Decode snapshot text within a bounded UTF-8 buffer. A delta rebuilds the text from
   `base`, the text that the host read last."
  [snapshot base]
  (cond (:text-zlib snapshot) (let [limit (long session-defs-max-bytes)]
                                (with-open [stream (java.util.zip.InflaterInputStream.
                                                     (java.io.ByteArrayInputStream.
                                                       (.decode (java.util.Base64/getDecoder)
                                                                ^String (:text-zlib snapshot))))]
                                  (let [raw (.readNBytes stream (int (inc limit)))]
                                    (when (<= (alength raw) limit)
                                      (String. raw java.nio.charset.StandardCharsets/UTF_8)))))
        (contains? snapshot :text-delta)
        (apply-snapshot-delta base (:text-delta snapshot) (:length snapshot))
        :else (:text snapshot)))

(defonce ^:private ^java.util.concurrent.ConcurrentHashMap defs-locks
  (java.util.concurrent.ConcurrentHashMap.))

(defn- defs-lock
  "The one lock of `session-id`'s snapshot files. Persist, checkpoint, fork and delete
   hold it, so a fork never reads a snapshot that a block writes."
  ^java.util.concurrent.locks.ReentrantLock [session-id]
  (.computeIfAbsent defs-locks
                    (str session-id)
                    (reify
                      java.util.function.Function
                        (apply [_ _] (java.util.concurrent.locks.ReentrantLock.)))))

(defmacro ^:private with-defs-lock
  "Run `body` while this process holds the [[defs-lock]] of `session-id`."
  [session-id & body]
  `(let [lock# (defs-lock ~session-id)]
     (.lock lock#)
     (try ~@body (finally (.unlock lock#)))))

(defn- snapshot-dir [sid]
  (io/file (str (paths/sandbox-defs-file (str sid)) ".snapshot")))

(defn- snapshot-catalog-file ^java.io.File [sid]
  (io/file (snapshot-dir sid) "catalog.json"))

(defmacro ^:private with-snapshot-lock
  "The OS lock pins files against collection in other gateway processes. Its file
   must survive session deletion so waiters always lock the same inode."
  [sid & body]
  `(with-defs-lock ~sid
     (let [dir# ^java.io.File (snapshot-dir ~sid)]
       (paths/create-private-dirs! dir#)
       (with-open [channel# (java.nio.channels.FileChannel/open
                              (.toPath (io/file dir# "lock"))
                              (into-array java.nio.file.OpenOption
                                          [java.nio.file.StandardOpenOption/CREATE
                                           java.nio.file.StandardOpenOption/WRITE]))
                   pin# (.lock ^java.nio.channels.FileChannel channel#)]
         ~@body))))

(defn- snapshot-fault [reason]
  (ex-info "Python snapshot is not usable" {:snapshot-error reason}))

(defn- read-catalog [sid]
  (let [f (snapshot-catalog-file sid)]
    (if (.isFile f)
      (let [body (json/read-json (slurp f :encoding "UTF-8"))]
        (if (= 1 (get body "schema")) body (throw (snapshot-fault :incompatible-catalog))))
      {"schema" 1 "epoch" 0})))

(defn- write-catalog! [sid catalog]
  (paths/spit-private! (snapshot-catalog-file sid) (util/json-str catalog)
                       :fsync? false :atomic? true))

(defn- revision-dir [sid rev]
  (when-not (and (string? rev) (re-matches #"[0-9a-f-]{36}" rev))
    (throw (snapshot-fault :invalid-revision)))
  (io/file (snapshot-dir sid) "revisions" rev))

(defn- blob-file ^java.io.File [dir digest]
  (when-not (and (string? digest) (re-matches #"[0-9a-f]{32}|[0-9a-f]{64}" digest))
    (throw (snapshot-fault :invalid-digest)))
  (io/file dir (str digest ".bin")))

(defn- digest-bytes [digest ^bytes raw]
  (if (= 32 (count digest))
    (let [hash (org.bouncycastle.crypto.digests.Blake2bDigest. 128)
          out (byte-array 16)]
      (.update hash raw (int 0) (alength raw))
      (.doFinal hash out (int 0))
      (util/bytes->hex out))
    (util/sha256-hex raw)))

(defn- read-artifact ^bytes [file size limit digest]
  (when-not (and (integer? size) (<= 0 size limit))
    (throw (snapshot-fault :artifact-size)))
  (with-open [^java.io.InputStream stream (io/input-stream file)]
    (let [raw (.readNBytes stream (int (inc (long size))))]
      (when-not (and (= size (alength raw)) (= digest (digest-bytes digest raw)))
        (throw (snapshot-fault :artifact-digest)))
      raw)))

(defn- read-manifest [sid rev]
  (let [dir (revision-dir sid rev)
        manifest (json/read-json (slurp (io/file dir "manifest.json") :encoding "UTF-8"))]
    (when-not (= ["python" "vis-python" 1 rev]
                 (mapv manifest ["runtime_id" "format_id" "format_version" "revision"]))
      (throw (snapshot-fault :incompatible-manifest)))
    manifest))

(defn- capture-snapshot [session sid]
  (let [held (get @last-session-defs sid)
        fetch (fn [base]
                (within-budget #(guest-value session
                                   (str "__import__('vis_snapshot').snapshot(globals(), "
                                        spill-value-max-bytes ", " spill-max-bytes ", "
                                        (if (string? base) (py-json-literal base) "None") ")"))))
        snap (fetch (:id held))
        src (snapshot-text snap (:text held))]
    (if (and (nil? src) (contains? snap :text-delta))
      (let [snap (fetch nil)] [snap (snapshot-text snap nil)])
      [snap src])))

(defn- split-native-source [session ^String src]
  (if (str/blank? src)
    [src {} {} {} {}]
    (let [[values lost source bindings :as result]
          (within-budget
            #(guest-value session
               (str "(lambda parts: [*parts, "
                    "[(s.lineno, s.end_lineno, type(s).__name__, "
                    "__vis_assigned_names__([s]), "
                    "isinstance(s, __vis_ast__.Assign) and not isinstance(s.value, __vis_ast__.Name)) "
                    "for s in __vis_ast__.parse(parts[2]).body]])"
                    "(__vis_split_snapshot__(" (pr-str src) "))")))]
      (when-not (and (= 4 (count result)) (map? values) (map? lost) (string? source)
                     (vector? bindings) (<= (count bindings) 10000))
        (throw (snapshot-fault :invalid-capture)))
      (let [lines (str/split source #"\n" -1)
            [lines literals inventory]
            (reduce
              (fn [[lines literals inventory] [start end kind names literal?]]
                (let [line (dec (long start))
                      kind (case kind
                             "Import" "import" "ImportFrom" "import"
                             "ClassDef" "class" "FunctionDef" "function"
                             "AsyncFunctionDef" "function" "Assign" (if literal? "variable" "alias")
                             nil)
                      form (when kind (str/join "\n" (subvec lines line end)))
                      info (cond-> {"kind" kind "line" start "end_line" end}
                             (= kind "import") (assoc "statement" form))]
                  (cond
                    literal? (let [nm (first names)]
                               [(reduce #(assoc %1 %2 "") lines (range line end))
                                (assoc literals nm {:form form :line start :end end})
                                (assoc inventory nm info)])
                    kind [lines literals (reduce #(assoc %1 %2 info) inventory names)]
                    :else [lines literals inventory])))
              [lines {} {}] bindings)]
        [(str/join "\n" lines) (update-keys values name) (update-keys lost name) literals inventory]))))

(defn- saved-inventory [inventory pickles literals spills losses]
  (let [row (fn [item codec] (assoc item "kind" "variable" "codec" codec))]
    (into (sorted-map)
          (concat inventory
                  (map (fn [[nm item]] [nm (row item "pickle")]) pickles)
                  (map (fn [[nm item]] [nm (row item "python-literal")]) literals)
                  (map (fn [[nm item]] [nm (row (dissoc item "transport_digest") (get item "kind"))]) spills)
                  (map (fn [[nm why]] [nm {"kind" "omitted" "reason" why}]) losses)))))

(defn- spill-data [session value-name]
  (when-let [data (within-budget #(guest-value session
                                    (str "__import__('vis_snapshot').spill_data(globals(), "
                                         (py-json-literal value-name) ")")))]
    (.decode (java.util.Base64/getDecoder) ^String data)))

(declare link-file! delete-tree! checkpoint-session-turn!)

(defn- stage-blob! [dir prior cap ^bytes raw]
  (when (> (alength raw) (long cap)) (throw (snapshot-fault :artifact-size)))
  (let [digest (util/sha256-hex raw)
        file (blob-file dir digest)]
    (when-not (.isFile file)
      (if-let [old (when prior (blob-file prior digest))]
        (if (.isFile old)
          (do (read-artifact old (alength raw) cap digest) (link-file! old file))
          (paths/spit-private! file raw :fsync? false))
        (paths/spit-private! file raw :fsync? false)))
    {"digest" digest "size" (alength raw)}))

(defn- stage-checkpoint! [session sid old-rev snap src]
  (let [rev (str (random-uuid))
        dir (revision-dir sid rev)
        old-dir (when old-rev (revision-dir sid old-rev))
        old (when old-rev (read-manifest sid old-rev))
        [^String source pickles omissions literals inventory] (split-native-source session src)
        raw (util/utf8 source)
        digest (util/sha256-hex raw)
        old-source (get old "source")]
    (try
      (let [pickles (into {} (map (fn [[nm b64]]
                                  [nm (stage-blob! dir old-dir (* 1024 1024)
                                                  (.decode (java.util.Base64/getDecoder) ^String b64))]))
                          pickles)
            literals (into {} (map (fn [[nm {:keys [form line end]}]]
                                      [nm (assoc (stage-blob! dir old-dir session-defs-max-bytes (util/utf8 form))
                                                 "line" line "end_line" end)])) literals)
            [spills misses _]
            (reduce
              (fn [[spills misses room] {:keys [name kind size digest]}]
                (let [previous (get-in old ["spills" name])
                      valid? (and (string? name) (contains? #{"str" "bytes"} kind)
                                  (integer? size) (<= 0 size spill-value-max-bytes room)
                                  (string? digest) (re-matches #"[0-9a-f]{32}|[0-9a-f]{64}" digest))
                      item (when valid?
                             (if (and previous (= [digest size kind] (mapv previous ["transport_digest" "size" "kind"])))
                               (let [hash (get previous "digest")]
                                 (read-artifact (blob-file old-dir hash) size spill-value-max-bytes hash)
                                 (link-file! (blob-file old-dir hash) (blob-file dir hash))
                                 previous)
                               (when-let [data (spill-data session name)]
                                 (when (and (= size (alength ^bytes data)) (= digest (digest-bytes digest data)))
                                   (assoc (stage-blob! dir old-dir spill-value-max-bytes data)
                                     "kind" kind "transport_digest" digest)))))]
                  (if item
                    [(assoc spills name item) misses (- room size)]
                    [spills (assoc misses name "spill was not captured or verified") room])))
              [{} omissions spill-max-bytes] (:spill snap))
            unresolved (apply dissoc misses (keys spills))
            manifest {"runtime_id" "python" "format_id" "vis-python" "format_version" 1
                      "revision" rev "source" {"digest" digest "size" (alength raw)
                                                  "path" "helpers.py" "encoding" "utf-8"}
                      "inventory" (saved-inventory inventory pickles literals spills unresolved)
                      "literals" literals
                      "pickles" pickles "spills" spills "omissions" unresolved}]
        (if (= (dissoc manifest "revision") (dissoc old "revision"))
          (do (delete-tree! dir) old)
          (do (if (= (get manifest "source") old-source)
                (let [old-file (io/file old-dir "helpers.py")]
                  (read-artifact old-file (alength raw) session-defs-max-bytes digest)
                  (link-file! old-file (io/file dir "helpers.py")))
                (paths/spit-private! (io/file dir "helpers.py") raw :fsync? false))
              (paths/spit-private! (io/file dir "manifest.json") (util/json-str manifest)
                                   :fsync? false)
              manifest)))
      (catch Throwable e (delete-tree! dir) (throw e)))))

(defn- collect-revisions! [sid catalog]
  (let [kept (into #{(get catalog "live")}
                   (concat (vals (get catalog "turns"))
                           (map #(get % "revision") (get catalog "receipts"))))]
    (doseq [f (.listFiles (io/file (snapshot-dir sid) "revisions"))
            :when (not (contains? kept (.getName ^java.io.File f)))]
      (delete-tree! f))))

(defonce ^:private snapshot-process-id (str (random-uuid)))

(defn- snapshot-worker-generation [session]
  (str snapshot-process-id "/" session))

(defn begin-snapshot!
  "Admit this invocation before its block runs. A later admission replaces authority,
   even in the same worker. `turn-run` is the run identity, not its stored turn ID."
  [session sid turn-run]
  (when (and session sid (not (python-context-disposed? session)))
    (try
      (with-snapshot-lock sid
        (let [catalog (read-catalog sid)
              owner {"session_id" (str sid) "turn_run" (str turn-run)
                     "invocation_id" (str (random-uuid))
                     "worker_generation" (snapshot-worker-generation session)
                     "epoch" (get catalog "epoch") "expected_revision" (get catalog "live")}]
          (when-not (get catalog "deleted")
            (write-catalog! sid (assoc catalog "owner" owner))
            owner)))
      (catch Exception _ nil))))

(defn snapshot-receipt
  "Return a retained receipt, or `:unavailable` once its query window ends."
  [sid owner]
  (try
    (with-snapshot-lock sid
      (let [catalog (read-catalog sid)]
        (or (some #(when (= (get % "invocation_id") (get owner "invocation_id")) %)
                  (get catalog "receipts"))
            {"status" "unavailable" "revision" (get catalog "live")})))
    (catch Exception _ {"status" "unavailable" "revision" nil})))

(defn persist-session-defs!
  "Save a live snapshot without a turn slot. Returns the new source file, if it changed."
  [session sid]
  (let [{:keys [status revision]} (checkpoint-session-turn! session sid nil)]
    (when (contains? #{:committed :partial} status)
      (let [file (io/file (revision-dir sid revision) "helpers.py")]
        (when (.isFile file) file)))))

(defn forget-session-defs!
  "Drop `session-id`'s entry from the in-memory dedup memo. The on-disk snapshot
   deliberately SURVIVES — it is what a later process restores from."
  [session-id]
  (when session-id (swap! last-session-defs dissoc session-id) nil))

(defn fence-session-defs!
  "Close snapshot admission for a deleted session. The tombstone survives file cleanup."
  [sid]
  (with-snapshot-lock sid
    (let [catalog (read-catalog sid)]
      (when-not (get catalog "deleted")
        (write-catalog! sid {"schema" 1 "epoch" (inc (get catalog "epoch")) "deleted" true})))))

(defn delete-session-defs!
  "Fence new publications and remove the saved bytes for a deleted session."
  [sid]
  (when sid
    (fence-session-defs! sid)
    (with-snapshot-lock sid
      (forget-session-defs! sid)
      (io/delete-file (io/file (paths/sandbox-defs-file (str sid))) true)
      (run! delete-tree! [(io/file (paths/sandbox-spill-dir (str sid)))
                          (io/file (paths/sandbox-turns-dir (str sid)))
                          (io/file (snapshot-dir sid) "revisions")]))))

(defn- link-file!
  "Make `target` the same file as `source` with an atomic replace. A hard link shares
   the data. A filesystem without hard links gets a copy, and one without atomic moves
   a plain replace, like [[paths/spit-private!]]."
  [^java.io.File source ^java.io.File target]
  (let [src
        (.toPath source)

        dst
        (.toPath target)]

    (when-not (and (.exists target) (java.nio.file.Files/isSameFile src dst))
      (paths/create-private-dirs! (.getParentFile target))
      (let [tmp
            ;; A link keeps the mtime of its source, so the name holds the age by which
            ;; housekeeping judges a leftover.
            (.resolveSibling dst
                             (str "." (.getFileName dst)
                                  ".tmp-" (System/currentTimeMillis)
                                  "-" (java.util.UUID/randomUUID)))

            ^"[Ljava.nio.file.CopyOption;" keep-mode
            (into-array java.nio.file.CopyOption [java.nio.file.StandardCopyOption/COPY_ATTRIBUTES])

            copy!
            #(java.nio.file.Files/copy src tmp keep-mode)

            move!
            (fn [^java.nio.file.CopyOption option]
              (java.nio.file.Files/move tmp dst (into-array java.nio.file.CopyOption [option])))]

        (try (try (java.nio.file.Files/createLink tmp src)
                  (catch UnsupportedOperationException _ (copy!))
                  (catch java.io.IOException _ (copy!)))
             (try (move! java.nio.file.StandardCopyOption/ATOMIC_MOVE)
                  (catch java.nio.file.AtomicMoveNotSupportedException _
                    (move! java.nio.file.StandardCopyOption/REPLACE_EXISTING)))
             (finally (java.nio.file.Files/deleteIfExists tmp)))))))

(defn- live-defs
  "The snapshot file and spill directory of `session-id`."
  [session-id]
  [(io/file (paths/sandbox-defs-file (str session-id)))
   (io/file (paths/sandbox-spill-dir (str session-id)))])

(defn- turn-file-base
  "The file name of the state of the turn `turn-id`, without its extension."
  [turn-id]
  (.replaceAll (str turn-id) "[^A-Za-z0-9_.-]" "_"))

(defn- turn-defs
  "The snapshot file and spill directory of `session-id` at the turn `turn-id`. The id
   names the state, because turn positions repeat after a fork under the same session.
   The id is reduced to a safe file name."
  [session-id turn-id]
  (let [dir
        (paths/sandbox-turns-dir (str session-id))

        base
        (turn-file-base turn-id)]

    [(io/file dir (str base ".py")) (io/file dir (str base ".spill"))]))

(defn- checkpoint-receipt [status revision turn-id first-turn? omitted owner]
  {:status status :revision revision :first-turn? first-turn?
   :omissions omitted :turn-id turn-id :invocation-id (get owner "invocation_id")})

(defn- publish-receipt! [sid catalog receipt]
  (let [wire (into {} (map (fn [[k v]] [(str/replace (name k) "-" "_")
                                        (if (keyword? v) (name v) v)])) receipt)
        catalog (update catalog "receipts" #(vec (take-last 16 (conj (vec %) wire))))]
    (write-catalog! sid (dissoc catalog "owner"))
    receipt))

(defn checkpoint-session-turn!
  "Publish the live and turn references together. A receipt reports snapshot status
   separately from block execution. `while-current!` only runs the atomic publish."
  ([session sid turn-id]
   (checkpoint-session-turn! session sid turn-id (begin-snapshot! session sid turn-id)
                             (fn [f] (f)) true))
  ([session sid turn-id owner while-current! publish?]
   (if-not owner
     {:status :unavailable :revision nil}
     (try
       (with-snapshot-lock sid
         (let [catalog (read-catalog sid)
               previous (get catalog "live")
               stale? #(or (not= owner (get catalog "owner"))
                           (not= previous (get owner "expected_revision"))
                           (not= (get catalog "epoch") (get owner "epoch"))
                           (not= (str sid) (get owner "session_id"))
                           (not= (snapshot-worker-generation session) (get owner "worker_generation"))
                           (get catalog "deleted"))
               receipt #(checkpoint-receipt % previous turn-id false {} owner)]
           (cond
             (stale?) (receipt :unavailable)
             (not publish?) (publish-receipt! sid catalog (receipt :refused))
             (python-context-disposed? session) (receipt :unavailable)
             :else
             (let [[status candidate src snap]
                   (try
                     (let [[snap src] (capture-snapshot session sid)]
                       (if (and (string? src)
                                (<= (alength (util/utf8 src)) (long session-defs-max-bytes)))
                         [:staged (stage-checkpoint! session sid previous snap src) src snap]
                         [:refused]))
                     (catch Exception _ [:failed]))]
               (if-not (= status :staged)
                 (publish-receipt! sid catalog (receipt status))
                 (let [rev (get candidate "revision")
                       omissions (get candidate "omissions")
                       turn (some-> turn-id str not-empty)
                       first-turn? (and turn (not (contains? (get catalog "turns") turn)))
                       selected (cond-> (assoc catalog "live" rev)
                                  turn (assoc-in ["turns" turn] rev))
                       status (cond (seq omissions) :partial (= rev previous) :unchanged :else :committed)
                       result (checkpoint-receipt status rev turn-id (boolean first-turn?) omissions owner)]
                   (if (while-current!
                        (fn []
                          (when-not (python-context-disposed? session)
                            (publish-receipt! sid selected result))))
                     (do (swap! last-session-defs assoc sid {:text src :id (:id snap)})
                         (try (collect-revisions! sid (read-catalog sid)) (catch Exception _ nil))
                         result)
                     (do (when (not= previous rev) (delete-tree! (revision-dir sid rev)))
                         (publish-receipt! sid catalog (receipt :refused))))))))))
       (catch Exception _ {:status :failed :revision (get owner "expected_revision")})))))

(def turn-states-kept
  "The number of turns at the end of a session that keep their own sandbox state. A
   fork at an older turn starts from the newest state before them, or empty."
  50)

(defn- delete-tree!
  "Delete `f` and everything under it."
  [^java.io.File f]
  (doseq [^java.io.File e (reverse (file-seq f))]
    (io/delete-file e true)))

(defn- legacy-turn-present? [dir base]
  (.isFile (io/file dir (str base ".py"))))

(defn prune-turn-states!
  "Drop old turn references, retaining the checkpoint carried into the kept window."
  [sid turn-ids kept]
  (when sid
    (try
      (let [ids (mapv str (turn-ids))]
        (with-snapshot-lock sid
          (let [catalog (read-catalog sid)
                refs (get catalog "turns")
              dir (io/file (paths/sandbox-turns-dir (str sid)))
              split (max 0 (- (count ids) (long kept)))
              window (subvec ids split)
              carried (when (seq window)
                        (some #(when (or (contains? refs %) (legacy-turn-present? dir (turn-file-base %))) %)
                              (rseq (subvec ids 0 split))))
              keep-ids (cond-> (set window) carried (conj carried))
              keep-files (set (map turn-file-base keep-ids))
              drop-ids (if (or (zero? kept) (empty? ids))
                             (keys refs)
                             (let [known (set ids)]
                               (filter #(and (known %) (not (keep-ids %))) (keys refs))))
              old-files (remove (fn [^java.io.File f]
                                  (let [name (.getName f)]
                                    (and (not (str/starts-with? name "."))
                                         (contains? keep-files (str/replace name #"\.(py|spill)$" "")))))
                                (.listFiles dir))
              catalog (-> catalog
                          (assoc "turns" (apply dissoc refs drop-ids))
                          (update "pruned" #(vec (sort (into (set %) (concat drop-ids
                                                                    (filter (fn [id]
                                                                              (and (not (keep-ids id))
                                                                                   (legacy-turn-present? dir (turn-file-base id))))
                                                                            ids)))))))]
          (when-not (get catalog "deleted")
            (write-catalog! sid catalog)
            (collect-revisions! sid catalog))
          (run! delete-tree! old-files)
          (when (and (.isDirectory dir) (zero? (alength (.list dir)))) (.delete dir))
            (+ (count drop-ids) (count old-files)))))
      (catch Exception _
        (tel/log! {:level :warn :id ::prune-turn-states-failed :data {:session-id (str sid)}})
        nil))))

(defn turn-state-session-ids
  "The ids of sessions with legacy or manifest turn checkpoints."
  []
  (into []
        (distinct)
        (keep (fn [^java.io.File f]
                (let [nm (.getName f)]
                  (cond
                    (and (.isDirectory f) (str/ends-with? nm ".turns"))
                    (subs nm 0 (- (count nm) 6))
                    (and (.isDirectory f) (str/ends-with? nm ".py.snapshot"))
                    (let [sid (subs nm 0 (- (count nm) 12))]
                      (try (when (seq (get (read-catalog sid) "turns")) sid)
                           (catch Exception _ nil))))))
              (.listFiles (io/file (paths/sandbox-defs-dir))))))

(defn- copy-revision! [source-id fork-id rev]
  (let [source (revision-dir source-id rev)
        target (revision-dir fork-id rev)
        manifest (read-manifest source-id rev)
        {size "size" digest "digest"} (get manifest "source")]
    (read-artifact (io/file source "helpers.py") size session-defs-max-bytes digest)
    (doseq [[items limit] [[(get manifest "pickles") (* 1024 1024)]
                           [(get manifest "spills") spill-value-max-bytes]
                           [(get manifest "literals") session-defs-max-bytes]]
            [_ {size "size" digest "digest"}] items]
      (let [file (blob-file source digest)]
        (read-artifact file size limit digest)
        (link-file! file (blob-file target digest))))
    (link-file! (io/file source "helpers.py") (io/file target "helpers.py"))
    (link-file! (io/file source "manifest.json") (io/file target "manifest.json"))
    rev))

(declare read-legacy)

(defn- import-legacy-capture! [sid {:keys [source spills]}]
  (when source
    (let [rev (str (random-uuid))
          dir (revision-dir sid rev)
          raw (util/utf8 source)
          entries (into {}
                        (map (fn [[nm {:keys [raw kind error]}]]
                               (when error (throw (snapshot-fault :legacy-value)))
                               [nm (assoc (stage-blob! dir nil spill-value-max-bytes raw) "kind" kind)]))
                        spills)]
      (paths/spit-private! (io/file dir "helpers.py") raw :fsync? false)
      (paths/spit-private! (io/file dir "manifest.json")
                           (util/json-str {"runtime_id" "python" "format_id" "vis-python" "format_version" 1
                                           "revision" rev "legacy_source" true
                                           "source" {"path" "helpers.py" "encoding" "utf-8"
                                                     "size" (alength raw) "digest" (util/sha256-hex raw)}
                                           "spills" entries "inventory" (saved-inventory {} {} {} entries {})})
                           :fsync? false)
      rev)))

(defn- import-legacy! [sid files]
  (some->> (apply read-legacy files) (import-legacy-capture! sid)))

(defn fork-session-defs!
  "Copy the retained prefix into the fork, then publish its references together.
   The two session locks pin the selected source revisions through the copy."
  [source-id fork-id turn-ids whole?]
  (let [[a b] (sort [(str source-id) (str fork-id)])]
    (when (= a b) (throw (snapshot-fault :same-session)))
    (with-snapshot-lock a
      (with-snapshot-lock b
        (let [source (read-catalog source-id)
              target (read-catalog fork-id)
              refs (get source "turns")
              pruned (set (get source "pruned"))
              prefix (vec (keep (fn [[from to]]
                                  (if-let [rev (get refs (str from))]
                                    [from to rev]
                                    (let [files (turn-defs source-id from)]
                                      (when (.isFile ^java.io.File (first files)) [from to files]))))
                                turn-ids))
              selected (first (peek prefix))
              after (if selected (next (drop-while #(not= selected (first %)) turn-ids)) turn-ids)]
          (when (or (get source "deleted") (get target "deleted"))
            (throw (snapshot-fault :deleted)))
          (when (some (comp pruned str first) after)
            (throw (snapshot-fault :checkpoint-pruned)))
          (try
            (let [copied (mapv (fn [[_ to rev]]
                                 [(str to) (if (string? rev)
                                             (copy-revision! source-id fork-id rev)
                                             (import-legacy! fork-id rev))]) prefix)
                  live (or (second (peek copied))
                           (when (and whole? (empty? refs) (empty? pruned)
                                      (not-any? #(re-matches #".*\D.*\.py" %)
                                                (.list (io/file (paths/sandbox-turns-dir (str source-id))))))
                             (if-let [rev (get source "live")]
                               (copy-revision! source-id fork-id rev)
                               (import-legacy! fork-id (live-defs source-id)))))
                  catalog (-> target (assoc "live" live "turns" (into {} copied))
                              (dissoc "owner"))]
              (write-catalog! fork-id catalog)
              (try (collect-revisions! fork-id catalog) (catch Exception _ nil))
              true)
            (catch Exception e
              (try (collect-revisions! fork-id target) (catch Exception _ nil))
              (throw e))))))))

(defn- read-values [dir items limit total]
  (first
    (reduce-kv
      (fn [[values room] nm item]
        (let [{size "size" digest "digest" kind "kind"} item]
          (try (let [raw (read-artifact (blob-file dir digest) size (min (long limit) (long room)) digest)]
                 [(assoc values nm {:raw raw :kind kind}) (- (long room) (long size))])
               (catch Exception _
                 [(assoc values nm {:error "snapshot value failed verification"}) room]))))
      [{} total] (or items {}))))

(defn- read-revision [sid revision]
  (let [dir (revision-dir sid revision)
        manifest (read-manifest sid revision)
        {size "size" digest "digest" path "path" encoding "encoding"} (get manifest "source")]
    {:legacy? (true? (get manifest "legacy_source"))
     :source (try
               (when-not (= ["helpers.py" "utf-8"] [path encoding])
                 (throw (snapshot-fault :incompatible-source)))
               (String. (read-artifact (io/file dir path) size session-defs-max-bytes digest)
                        java.nio.charset.StandardCharsets/UTF_8)
               (catch Exception e
                 (throw (ex-info "Snapshot source could not be read"
                                 (assoc (ex-data e) :lost
                                        (zipmap (keys (get manifest "inventory"))
                                                (repeat "snapshot source could not be read")))
                                 e))))
     :literals (into {} (map (fn [[nm item]]
                               [nm (merge item (select-keys (get-in manifest ["literals" nm]) ["line" "end_line"]))]))
                     (read-values dir (get manifest "literals") session-defs-max-bytes session-defs-max-bytes))
     :pickles (read-values dir (get manifest "pickles") (* 1024 1024) (* 4 1024 1024))
     :spills (read-values dir (get manifest "spills") spill-value-max-bytes spill-max-bytes)
     :omissions (get manifest "omissions")}))

(defn- read-legacy [^java.io.File source dir]
  (when (.isFile source)
    (with-open [^java.io.InputStream stream (io/input-stream source)]
      (let [raw (.readNBytes stream (int (inc (long session-defs-max-bytes))))]
        (when (> (alength raw) (long session-defs-max-bytes))
          (throw (snapshot-fault :artifact-size)))
        {:legacy? true
         :source (String. raw java.nio.charset.StandardCharsets/UTF_8)
         :spills (read-values dir (spill-index dir) spill-value-max-bytes spill-max-bytes)}))))

(defn- restore-source [{:keys [source literals pickles omissions spills legacy?]}]
  (if legacy?
    source
    (let [source (if (seq literals)
                   (str/join "\n"
                     (reduce (fn [lines {:keys [raw] start "line" end "end_line"}]
                               (if raw
                                 (let [fragment (str/split (String. ^bytes raw java.nio.charset.StandardCharsets/UTF_8) #"\n" -1)]
                                   (when-not (and (<= 1 start end (count lines))
                                                  (= (count fragment) (inc (- (long end) (long start)))))
                                     (throw (snapshot-fault :literal-range)))
                                   (reduce-kv (fn [xs i line] (assoc xs (+ (dec (long start)) (long i)) line)) lines fragment))
                                 lines))
                             (str/split source #"\n" -1) (vals literals)))
                   source)
          values (into {} (keep (fn [[nm {:keys [raw]}]]
                                  (when raw [nm (.encodeToString (java.util.Base64/getEncoder) raw)])))
                       pickles)
          lost (merge omissions (zipmap (keys spills) (repeat "spill was not restored")))]
      (str source "\n__vis_values__ = " (ctx->python-str values)
           "\n__vis_unsaved__ = " (ctx->python-str lost) "\n"))))

(defn- restore-spills! [session spills names]
  (reduce
    (fn [report nm]
      (let [{:keys [raw kind error]} (get spills nm)]
        (cond
          error (assoc-in report [:lost nm] error)
          (and raw (contains? #{"bytes" "str"} kind))
          (try
            (if (true? (guest-value session
                         (str "(globals().setdefault('__vis_boot_names__', set(globals())) is not None and "
                               (py-json-literal nm) " not in (__vis_protected_names__ or ()) and "
                              "__import__('vis_snapshot').unspill(globals(), **"
                              (py-json-literal {"name" nm "kind" kind
                                                "data" (.encodeToString (java.util.Base64/getEncoder) raw)})
                              "))")))
              (update report :restored conj nm)
              report)
            (catch Exception _ (assoc-in report [:lost nm] "snapshot value could not be restored")))
          :else report)))
    {:restored #{} :lost {}} names))

(defn- store-restore-report! [session report restored failures]
  (let [lost (merge (apply dissoc (update-keys (:lost report) name) restored) failures)]
    (swap! restore-reports assoc session
           {:lost lost
            :held (into restored (map name)
                        (concat (mapcat report [:functions :classes :variables :imports]) (keys lost)))})))

(defn restore-session-defs!
  "Restore exactly one revision. Pin its bytes before entering the guest. The old
   source and spill format remains readable until the first manifest is published."
  [session sid]
  (when (and session sid)
    (try
      (let [[epoch captured]
            (with-snapshot-lock sid
              (let [catalog (read-catalog sid)]
                [(get catalog "epoch")
                 (cond (get catalog "deleted") (throw (snapshot-fault :deleted))
                       (get catalog "live") (read-revision sid (get catalog "live"))
                       :else (apply read-legacy (live-defs sid)))]))]
        (when captured
          (let [{:keys [legacy? spills pickles literals]} captured
                early (when-not legacy? (restore-spills! session spills (keys spills)))
                n (guest-value session (str "__vis_restore_defs__(" (pr-str (restore-source captured)) ")"))
                report (guest-value session "__vis_restore_report__")
                {:keys [restored lost]} (or early (restore-spills! session spills (map name (keys (:lost report)))))
                failures (into lost (keep (fn [[nm item]] (when-let [error (:error item)] [nm error])))
                               (concat pickles literals))]
            (with-snapshot-lock sid
              (let [catalog (read-catalog sid)]
                (when-not (= epoch (get catalog "epoch"))
                  (throw (snapshot-fault :deleted)))
                ;; Import only a complete legacy read. Do not replace a save or an
                ;; invocation admitted while the old bytes were replaying.
                (when (and legacy? (number? n) (empty? failures)
                           (not (or (get catalog "owner") (get catalog "live"))))
                  (try (let [rev (import-legacy-capture! sid captured)]
                         (write-catalog! sid (assoc catalog "live" rev)))
                       (catch Exception _ nil))))
              (store-restore-report! session report restored failures)
              (when (number? n) (long n))))))
      (catch Exception e
        (let [reason (or (:snapshot-error (ex-data e)) :read-failed)]
          (swap! restore-reports assoc session {:error reason :lost (or (:lost (ex-data e)) {}) :held #{}})
          (tel/log! {:level :warn :id ::restore-session-defs-failed :data {:reason reason}})
          nil)))))
