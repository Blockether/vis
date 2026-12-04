(ns com.blockether.vis.internal.main
  "vis-agent CLI binary - :db Telemere handler, one-shot agent helper,
   built-in CLI commands, and the `-main` dispatcher entry point.

   Everything in this file is binary-only. The library surface lives in
   the `com.blockether.vis.internal.loop` namespaces: the session cache in
   `loop`, the turn engine in `loop.turn`, the iteration loop in
   `loop.iteration` and the environment lifecycle in `loop.environment`.
   This namespace wires them into the command tree the `vis-agent` wrapper
   exposes.

   Public entry point:

     (-main & args)   - invoked by the `:vis` alias / `bin/vis-agent`.
                       Configures logging, initializes built-ins, loads Python extensions
                       only for extension-dependent dispatches, redirects stderr to this
                       process's role/start-time/pid-stamped file under `~/.vis/logs/` for
                       any TTY-owning channel, then dispatches to the resolved
                       command's `:cmd/run-fn`.

   Built-in commands registered here:
     vis-agent extension list     - list registered extensions
     vis-agent channels <name>    - auto-mounted via the channel registry

   Domain namespaces own the other command groups. Each exports `command`
   and, when its children register through the registry, `subcommands`:
   `gateway.cli`, `foundation.mcp.cli`, `provider.cli`, `session.cli`,
   `workspace.cli`, `automation.cli`, `speech.cli` and `decisions.cli`.

   `vis-agent doctor` is host-owned. Extensions plug diagnostics into it
   with `:ext/doctor-fn`; extension-owned CLI commands stay under
   `vis-agent extension`."
  (:refer-clojure :exclude [agent run!])
  (:require
    [charred.api :as json]
    [clojure.java.io :as io]
    [clojure.string :as str]
    [com.blockether.skjema.core :as skjema]
    [com.blockether.svar.core :as svar]
    [com.blockether.vis.internal.commandline :as commandline]
    [com.blockether.vis.contract.config :as contract-config]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.content :as content]
    [com.blockether.vis.internal.doctor :as doctor]
    [com.blockether.vis.internal.decisions.cli :as decisions-cli]
    [com.blockether.vis.internal.gateway.wiring :as wiring]
    [com.blockether.vis.internal.speech.cli :as speech-cli]
    [com.blockether.vis.internal.automation.cli :as automation-cli]
    [com.blockether.vis.internal.foundation.mcp.cli :as mcp-cli]
    [com.blockether.vis.internal.gateway.cli :as gateway-cli]
    [com.blockether.vis.internal.provider.catalog :as catalog]
    [com.blockether.vis.internal.provider.cli :as provider-cli]
    [com.blockether.vis.internal.runtime.activation :as runtime-activation]
    [com.blockether.vis.internal.session.cli :as session-cli]
    [com.blockether.vis.internal.workspace.cli :as workspace-cli]
    [com.blockether.vis.internal.config.sources :as sources]
    [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
    [com.blockether.vis.internal.janitor :as janitor]
    [com.blockether.vis.internal.native-libs :as native-libs]
    [com.blockether.vis.internal.context.prompt :as prompt]
    [com.blockether.vis-python-runtime :as pyrt]
    [com.blockether.vis.internal.python.env :as env]
    [com.blockether.vis.internal.python.host :as python-host]
    [com.blockether.vis.internal.python.runtime :as python-runtime]
    [com.blockether.vis.internal.error :as error]
    [com.blockether.vis.internal.extension.core :as extension]
    [com.blockether.vis.internal.extension.install :as extension-install]
    [com.blockether.vis.contract.wire :as wire]
    [com.blockether.vis.internal.python.extensions :as python-extensions]
    [com.blockether.vis.internal.format :as fmt]
    [com.blockether.vis.internal.channel.form :as form]
    [com.blockether.vis.internal.loop.environment :as loop-env]
    [com.blockether.vis.internal.loop.router :as loop-router]
    [com.blockether.vis.internal.loop.turn :as turn]
    [com.blockether.vis.internal.loop.trajectory :as trajectory]
    [com.blockether.vis.internal.gateway.client :as gateway-client]
    [com.blockether.vis.internal.gateway.server :as gateway-server]
    [com.blockether.vis.internal.gateway.stdio :as gateway-stdio]
    [com.blockether.vis.internal.gateway.state :as gateway-state]
    [com.blockether.vis.internal.extension.manifest :as manifest]
    [com.blockether.vis.internal.persistance.core :as persistance]
    [com.blockether.vis.internal.paths :as paths]
    [com.blockether.vis.internal.python.project :as pyproj]
    [com.blockether.vis.internal.extension.registry :as registry]
    [com.blockether.vis.internal.system-trust :as system-trust]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.config.scoped :as scoped]
    [com.blockether.vis.internal.util :as util]
    [taoensso.telemere :as tel])
  (:import [com.blockether.skjema Uri]))

;; Extension CLI dispatcher

;;; ── Extension introspection ─────────────────────────────────────────────

(def ^:private ^String ext-ns-prefix "com.blockether.vis.internal.")

(def ^:private path-separator-pattern
  ;; `PYTHONPATH` splits on the platform separator; the matcher is built once.
  (re-pattern (java.util.regex.Pattern/quote java.io.File/pathSeparator)))

(defn- short-ext-ns
  "Render an extension namespace symbol with the `v/` prefix instead of
   the canonical `com.blockether.vis.internal.` package, so the table column
   stays narrow:

     com.blockether.vis.internal.foundation.core         -> v/foundation.core
     com.blockether.vis.internal.provider.vendor.github-copilot -> v/provider.github-copilot

   Anything that doesn't start with the canonical prefix is returned
   unchanged."
  [ns-sym]
  (let [s (str ns-sym)]
    (if (str/starts-with? s ext-ns-prefix) (str "v/" (subs s (count ext-ns-prefix))) s)))

(defn- per-kind-group
  "Per-row \"Group\" cell - a finer label *inside* `:ext/kind`. Pulled
   from the extension's contribution slot that matches its kind:

     - providers   -> joined `:provider/label`s
     - channels    -> joined `:channel/cmd`s
     - everything else (foundation, languages, uncategorized) -> blank

   Joined with `, ` so an extension contributing multiple of one
   surface (e.g. `provider-zai` exporting both Coding-Plan and
   pay-as-you-go) reads as a single comma-separated cell instead of
   a wrapped multi-line column."
  [e]
  (case (:ext/kind e)
    "providers"
    (->> (:ext/providers e)
         (keep :provider/label)
         (str/join ", "))

    "channels"
    (->> (:ext/channels e)
         (keep :channel/cmd)
         (str/join ", "))

    ""))

(defn list-extensions
  "Return all registered extensions with their metadata (table rows).

   Managed GitHub packages show their lowercase owner/repository and keep the
   technical package name in parentheses. Other namespaces use the `v/` prefix
   (see `short-ext-ns`). `:kind` groups rows; `:group` labels a contribution inside
   that kind. Managed packages derive `:owner` from the recorded GitHub source.
   Other owner, author and license values come from the extension manifest;
   bundled extensions use the distribution name (\"vis\") as their owner."
  []
  (mapv (fn [e]
          {:namespace (if-let [repository (:ext/repository e)]
                        (str repository " (" (:ext/name e) ")")
                        (short-ext-ns (:ext/name e)))
           :doc (:ext/description e)
           :kind (or (:ext/kind e) "uncategorized")
           :group (per-kind-group e)
           :author (or (:ext/author e) "-")
           :owner (or (some-> (:ext/repository e)
                              (str/split #"/")
                              first)
                      (:ext/owner e)
                      "-")
           :license (or (:ext/license e) "-")
           :version (or (:ext/version e) "-")})
        (extension/registered-extensions)))

;;; ── Arg parsing & validation ───────────────────────────────────────────

;;; ── Help rendering ─────────────────────────────────────────────────────

;;; ── Dispatch ───────────────────────────────────────────────────────────

;; Agent helper (root one-shot run)

;;; ── Agent Definition ─────────────────────────────────────────────────────

(defn agent
  "Create an agent definition (data map).

   Options:
   - :name        - Agent name (string, default \"default\")
   - :description - What the agent does
   - :constants   - Map of {symbol value} constants for the Python sandbox
   - :model       - Override default model selection

   The iteration loop runs until the model emits `:answer` or the
   user cancels.

   Example:
     (agent {:name \"code-reviewer\"
             :description \"Reviews Clojure code for quality\"
             :model \"gpt-4o\"})"
  [{:keys [name] :as opts}]
  (let [agent-name (or name "default")]
    (merge {:name agent-name :constants {}} opts)))

;;; ── Execution ────────────────────────────────────────────────────────────

(defn- split-provider-model
  "Return `[provider-id model-name]` for `provider/model`; nil for bare model names."
  [model]
  (when-let [model* (some-> model
                            str
                            str/trim
                            not-empty)]
    (when-let [idx (str/index-of model* "/")]
      (let [provider-name (subs model* 0 idx)
            model-name (subs model* (inc (long idx)))]

        (when (and (not (str/blank? provider-name)) (not (str/blank? model-name)))
          [(keyword provider-name) model-name])))))

(defn- select-model
  [provider model-name]
  (let [model-name*
        (str model-name)

        existing
        (some #(when (= (str/lower-case model-name*)
                        (some-> (config/model-name %)
                                str/lower-case))
                 %)
              (:models provider))

        selected
        (if (map? existing) (assoc existing :name model-name*) {:name model-name*})]

    (assoc provider
      :models (vec (cons selected
                         (remove #(= (str/lower-case model-name*)
                                     (some-> (config/model-name %)
                                             str/lower-case))
                           (:models provider)))))))

(defn- provider-from-template
  [provider-id]
  (when-let [template (catalog/template provider-id)]
    (select-keys template [:id :base-url :api-style :llm-headers :responses-path])))

(defn- provider-with-model
  "Return the configured provider whose catalog lists `model-name` verbatim.

   Model ids may contain a slash (`z-ai/glm-4.6v`), so a whole-name catalog hit
   wins over reading the prefix as a provider tag."
  [providers model-name]
  (let [wanted (str/lower-case (str model-name))]
    (some (fn [provider]
            (when (some #(= wanted
                            (some-> (config/model-name %)
                                    str
                                    str/lower-case))
                        (:models provider))
              provider))
          providers)))

(defn- config-with-provider-override
  "Return config with `provider-id` promoted to the active (first) position.
   Resolves from configured providers first, falling back to provider templates.
   Throws if the provider is unknown."
  [config provider-id]
  (let [providers
        (vec (:providers config))

        provider
        (or (some #(when (= provider-id (:id %)) %) providers)
            (provider-from-template provider-id))]

    (if-not provider
      (throw (ex-info (str "Unknown provider: " (name provider-id))
                      {:type :vis.cli/unknown-provider :vis/user-error true :provider provider-id}))
      (assoc config :providers (vec (cons provider (remove #(= provider-id (:id %)) providers)))))))

(defn- config-with-model-override
  "Return config with `model` selected first.

   Bare model names select that model on the active provider. Provider-qualified
   names (`provider/model`) move or synthesize that provider as the one-shot
   root provider. This does not persist to `~/.vis/config.edn`."
  [config model]
  (if-let [model* (some-> model
                          str
                          str/trim
                          not-empty)]
    (let [providers (vec (:providers config))]
      (if-let [[provider-id model-name] (if-let [owner (when (str/includes? model* "/")
                                                         (provider-with-model providers model*))]
                                          [(:id owner) model*]
                                          (split-provider-model model*))]
        (let [provider (or (some #(when (= provider-id (:id %)) %) providers)
                           (provider-from-template provider-id)
                           (throw (ex-info (str "Unknown provider in --model: " (name provider-id))
                                           {:type :vis.cli/unknown-model-provider
                                            :vis/user-error true
                                            :provider provider-id
                                            :model model*})))
              selected (select-model provider model-name)]

          (assoc config
            :providers (vec (cons selected (remove #(= provider-id (:id %)) providers)))))
        (update config
                :providers
                (fn [providers]
                  (if-let [active (first providers)]
                    (vec (cons (select-model active model*) (rest providers)))
                    providers)))))
    config))

(defn- router-for-run
  [config use-local-router?]
  (if use-local-router?
    ;; Use the same provider enrichment and network-policy boundary as the
    ;; shared router. LM Studio needs this to replace svar's conservative
    ;; context fallback with the window reported by its native model endpoint.
    (loop-router/build-router config)
    (loop-router/get-router)))

(defn- run-error-result
  [session-id e]
  (let [data
        (ex-data e)

        unsupported?
        (= :vis/unsupported-reasoning-effort (:type data))]

    (cond-> {:session-id session-id
             :error (persistance/db-error->user-message e)
             :type (str (type e))
             :exception e}
      unsupported?
      (assoc :eval
        {:valid? false
         :invalid-reasons [{:type :unsupported-reasoning-effort
                            :requested (:requested data)
                            :provider (some-> (:provider data)
                                              name)
                            :model (:model data)
                            :supported (vec (:supported data))}]
         :reasoning-effort {:requested (:requested data) :iterations []}}))))

;;; ── Structured output (`--json-schema`) ─────────────────────────────────

(def ^:private structured-output-attempts
  "Turns that one `--json-schema` run can use: the first answer, then one
   correction turn for each answer that does not validate."
  3)

(def ^:private json-schema-meta
  "The JSON Schema 2020-12 meta-schema, compiled once. Skjema bundles it, so
   checking a caller's schema needs no network."
  (delay (skjema/compile-schema {"$ref" "https://json-schema.org/draft/2020-12/schema"})))

(def ^:private skjema-lookup
  "Skjema's own reference lookup. Skjema resolves a `$ref` only when an instance
   reaches it, so an unresolvable reference would otherwise fail after the paid
   run, or never, if no answer reaches it."
  @#'skjema/lookup)

(def ^:private schema-data-keywords
  "Keywords whose values are JSON data, not subschemas. A `$ref` inside an
   `enum` value or an example is text, not a reference."
  #{"const" "default" "enum" "examples"})

(defn- read-json-document
  "Parse `text` as exactly one JSON document. Charred alone stops after the
   first value, so `{\"a\":1} trailing` used to read as `{\"a\":1}`. Throws on
   invalid JSON, on empty text and on text after the value."
  [^String text]
  (let [^java.util.function.Supplier supplier
        (json/read-json-supplier (java.io.StringReader. text) {:eof-error? false :eof-value ::eof})

        value
        (.get supplier)]

    (when (= ::eof value) (throw (ex-info "no JSON value" {:type :vis.cli/json-empty})))
    ;; After a top-level `false` or `null`, charred's supplier answers nil instead of
    ;; the end marker, so those two documents are checked by their text.
    (when-not (if (or (nil? value) (false? value))
                (contains? #{"null" "false"} (str/trim text))
                (= ::eof (.get supplier)))
      (throw (ex-info "unexpected text after the JSON value" {:type :vis.cli/json-trailing})))
    value))

(defn- schema-error-lines
  "Readable lines from a Skjema `explain` report: `/location: message`, once each."
  [report]
  (->> (:errors report)
       (map (fn [{:keys [instanceLocation error]}]
              (str (if (str/blank? instanceLocation) "/" instanceLocation) ": " error)))
       distinct
       vec))

(defn- unresolved-schema-refs
  "Every `$ref` of `schema` that the compiled schema cannot resolve. References
   resolve against the nearest `$id`, as in Skjema's own index."
  [compiled schema]
  (letfn
    [(walk [node ^String base]
       (cond (map? node)
             (let [id
                   (get node "$id")

                   base
                   (if (string? id) (Uri/stripFragment (Uri/resolveRef base ^String id)) base)

                   ref
                   (get node "$ref")

                   own
                   (when (and (string? ref)
                              (nil? (skjema-lookup compiled (Uri/resolveRef base ^String ref))))
                     [ref])]

               (into (vec own)
                     (mapcat (fn [[k v]]
                               (when-not (schema-data-keywords k) (walk v base))))
                     node))
             (sequential? node) (into [] (mapcat #(walk % base)) node)
             :else []))]
    (vec (distinct (walk schema "")))))

(defn compile-json-schema
  "Check a parsed JSON Schema and compile it. Returns `{:compiled c}`, or
   `{:errors [line ...]}` when the schema is not a valid 2020-12 schema, is
   `false`, has an invalid pattern or has a `$ref` that cannot resolve. `format`
   asserts."
  [schema]
  (if-let [report (skjema/explain @json-schema-meta schema)]
    {:errors (schema-error-lines report)}
    (if (false? schema)
      {:errors ["/: the schema false accepts no answer"]}
      (try (let [compiled (skjema/compile-schema schema {:format-assertion true})
                 missing (unresolved-schema-refs compiled schema)]

             (if (seq missing)
               {:errors (mapv #(str "cannot resolve $ref "
                                    (wire/json-str %)
                                    " (only references inside the schema resolve)")
                              missing)}
               {:compiled compiled}))
           (catch Exception e {:errors [(ex-message e)]})))))

(defn- read-json-schema-arg
  "Read the `--json-schema` value: inline JSON, or `@PATH` for a JSON file.
   Returns `{:schema s :compiled c}`, or `{:error msg :schema-errors [...]}`."
  [^String value]
  (let [file?
        (str/starts-with? value "@")

        raw-path
        (when file? (str/trim (subs value 1)))

        path
        (when raw-path
          (if (str/starts-with? raw-path "~/")
            (str (System/getProperty "user.home") (subs raw-path 1))
            raw-path))

        label
        (if file? (str "--json-schema file " raw-path) "--json-schema")

        ^java.io.File f
        (when path (io/file path))]

    (cond (and file? (str/blank? path)) {:error
                                         "--json-schema @ needs a file path, as in @schema.json"}
          (and f (not (.isFile f)))
          {:error (str label (if (.isDirectory f) " is a directory" " does not exist"))}
          (and f (not (.canRead f))) {:error (str label " is not readable")}
          :else (let [parsed (try {:schema (read-json-document (if f (slurp f) value))}
                                  (catch Exception e
                                    {:error (str label
                                                 " is not valid JSON: "
                                                 (or (not-empty (ex-message e))
                                                     "the text is not JSON"))}))]
                  (if (:error parsed)
                    parsed
                    (let [{:keys [compiled errors]} (compile-json-schema (:schema parsed))]
                      (if errors
                        {:error (str label " is not a usable JSON Schema") :schema-errors errors}
                        (assoc parsed :compiled compiled))))))))

(defn- json-candidates
  "Texts that can hold the answer's JSON document, best first: the whole answer,
   each fenced block, then the text from the first `{` or `[` to the last `}` or `]`."
  [^String text]
  (let [text
        (str/trim (str text))

        fenced
        (map second (re-seq #"(?s)```[^\n]*\n(.*?)\n?[ \t]*```" text))

        opens
        (remove nil? [(str/index-of text "{") (str/index-of text "[")])

        start
        (when (seq opens) (apply min opens))

        end
        (max (long (or (str/last-index-of text "}") -1))
             (long (or (str/last-index-of text "]") -1)))]

    (->>
      (concat [text] fenced (when (and start (< (long start) end)) [(subs text start (inc end))]))
      (map str/trim)
      (remove str/blank?)
      distinct)))

(defn structured-answer
  "Find the JSON document in an answer and validate it. Returns `{:value v}`
   for the first candidate that validates. Otherwise returns `{:errors [...]}`
   for the first candidate that parses, or that no JSON was found. A schema
   that throws during validation adds `:fatal? true`: a retry cannot fix it."
  [compiled text]
  (let [parsed (keep (fn [candidate]
                       (try [(read-json-document candidate)] (catch Exception _ nil)))
                     (json-candidates text))]
    (if (empty? parsed)
      {:errors ["the answer holds no JSON document"]}
      (try (let [checked (map (fn [[v]]
                                {:value v :report (skjema/explain compiled v)})
                              parsed)]
             (or (some #(when (nil? (:report %)) (select-keys % [:value])) checked)
                 {:errors (schema-error-lines (:report (first checked)))}))
           (catch Exception e
             {:errors [(str "the schema cannot validate the answer: " (ex-message e))]
              :fatal? true})))))

(defn- structured-instruction
  "The prompt text that asks for a schema-shaped final answer."
  [schema]
  (str
    "Required final answer format: a program reads your final answer. "
    "When the task is done, give a final answer that is exactly one JSON document and nothing else: "
    "no prose and no Markdown fence. The document must validate against this JSON Schema (draft 2020-12):\n"
    (json/write-json-str schema)))

(defn- structured-correction
  "The follow-up request after an answer that does not validate."
  [schema errors]
  (str "Your final answer does not validate against the required JSON Schema:\n- "
       (str/join "\n- " errors)
       "\nDo not repeat the task work. Give the final answer again as exactly one JSON document "
       "and nothing else. It must validate against this JSON Schema (draft 2020-12):\n"
       (json/write-json-str schema)))

(defn- add-up
  "Merge two spend values of one run: numbers add up, other values keep the latest."
  [a b]
  (cond (and (integer? a) (integer? b)) (+ (long a) (long b))
        (and (number? a) (number? b)) (+ (double a) (double b))
        (and (map? a) (map? b)) (merge-with add-up a b)
        (nil? b) a
        :else b))

(defn- merge-turn-results
  "One CLI result for the turns of one structured run. Counts, time and spend
   add up, traces join, and the latest answer and status win."
  [earlier later]
  (merge earlier
         later
         {:iteration-count (add-up (:iteration-count earlier) (:iteration-count later))
          :duration-ms (add-up (:duration-ms earlier) (:duration-ms later))
          :tokens (add-up (:tokens earlier) (:tokens later))
          :cost (add-up (:cost earlier) (:cost later))
          :trace (if (and (sequential? (:trace earlier)) (sequential? (:trace later)))
                   (into (vec (:trace earlier)) (:trace later))
                   (or (:trace later) (:trace earlier)))}))

(defn- run-structured
  "Run turns until the answer validates against `schema`, at most
   `structured-output-attempts` turns. `(submit! request messages)` runs one
   turn and returns a CLI result; `request` is nil for the first turn. A correction turn names the validation
   errors. The result gets `:structured` and `:structured-attempts`, or an
   `:error` with `:schema-errors`."
  [submit! messages schema compiled]
  (loop [attempt
         1

         request
         nil

         turn-messages
         messages

         earlier
         nil]

    (let [result
          (submit! request turn-messages)

          combined
          (if earlier (merge-turn-results earlier result) result)]

      (if (or (:error result) (contains? #{:error :cancelled :needs-input} (:status result)))
        (assoc combined :structured-attempts attempt)
        (let [{:keys [errors fatal?] :as checked}
              (structured-answer compiled (content/text-projection (:content result)))]
          (cond (contains? checked :value) (assoc combined
                                             :structured (:value checked)
                                             :structured-attempts attempt)
                (or fatal? (<= (long structured-output-attempts) attempt))
                (assoc combined
                  :status :error
                  :error (str "The answer does not match --json-schema after "
                              attempt
                              (if (= 1 attempt) " attempt." " attempts."))
                  :schema-errors errors
                  :structured-attempts attempt)
                :else (let [correction (structured-correction schema errors)]
                        (recur (inc attempt) correction [(svar/user correction)] combined))))))))

(defn run!
  "Execute a one-shot agent turn.

   Runs one turn. Default is ephemeral: in-memory SQLite only, no
   `:cli` session written to disk.

   Returns map with:
   - :session-id - Session ID (UUID string) when persisted;
                        nil for default ephemeral runs
   - :answer       - The agent's response
   - :iteration-count - Number of iterations executed
   - :duration-ms  - Total wall-clock time
   - :tokens       - {:input N :output N :reasoning N :cached N :total N}
   - :cost         - {\"input_cost\" N \"output_cost\" N \"total_cost\" N \"model\" str}
   - :trace        - Full iteration trace
   - :confidence   - :high/:medium/:low (when present)
   - :status - Only on failure (`:error` or `:cancelled`).
   - :error  - Error message (only on failure).

   Options:
   - :spec        - Output spec for structured responses
   - :provider    - Override provider (keyword or string, e.g. :openai)
   - :model       - Override model
   - :reasoning-effort - Exact provider-native effort (for example, `low`, `high` or `max`)
   - :on-chunk    - Streaming callback fn
   - :debug?      - Enable debug logging (default false)
   - :config      - Provider config override (skips ~/.vis/config.edn)
   - :db          - DB target (`:memory`, store directory, or db spec). A
                    persisted run uses a store directory and ignores `:memory`.
   - :persist?    - Write the run to the store (default ~/.vis/vis.mdb) as a
                    `:cli` session. Default false.
   - :session-id  - Continue an existing persisted session (full UUID or
                    unambiguous prefix). Implies persistent execution.
   - :tools       - Tool list (see `loop-env/tool-selection`). A new session keeps it;
                    with `:session-id` it replaces the saved list before the turn.
   - :no-persist? - Backward-compatible override; when true, forces
                    ephemeral execution even if `:persist?` is true.

   Ephemeral runs use an in-memory SQLite DB (`:db :memory`), run the
   turn, then dispose the env (which vaporizes the DB). Result has
   `:session-id nil`. Useful for CI, scripting, sensitive prompts.

   Persistent calls (`:persist? true`) create a fresh session in
   the `:cli` channel. Past runs are browsable via
   `(sessions/by-channel :cli)`."
  [agent-def prompt &
   [{:keys [spec model provider reasoning-effort on-chunk debug? config db persist? no-persist?
            session-id json-schema sources extensions tools]
     :as _opts}]]
  (let [json-compiled
        ;; The CLI checked its schema already. A direct caller gets the same
        ;; check here, before any provider spend.
        (when (some? json-schema)
          (let [{:keys [compiled errors]} (compile-json-schema json-schema)]
            (when errors
              (throw
                (ex-info
                  (str "json-schema is not a usable JSON Schema: " (str/join "; " errors))
                  {:type :vis.cli/invalid-json-schema :vis/user-error true :schema-errors errors})))
            compiled))

        prompt
        (if (and json-compiled (string? prompt))
          (str prompt "\n\n" (structured-instruction json-schema))
          prompt)

        mdl
        (or model (:model agent-def))

        cfg-base
        (config/resolve-config config)

        cfg
        (cond-> cfg-base
          provider
          (config-with-provider-override (keyword provider))

          mdl
          (config-with-model-override mdl))

        requested-provider
        (when (or provider (split-provider-model mdl)) (:id (first (:providers cfg))))

        requested-model
        (when mdl
          (or (some-> cfg
                      :providers
                      first
                      :models
                      first
                      config/model-name)
              mdl))

        local-router?
        (boolean (or config mdl provider))

        prompt-s
        (if (string? prompt) prompt (wire/json-str prompt))

        ;; Forward only chunks with an iteration position, as the progress
        ;; tracker did. Nothing here reads a timeline, so none is built: the
        ;; tracker canonicalized the whole turn again for every chunk.
        on-chunk*
        (when on-chunk
          (fn [chunk]
            (when (:iteration chunk) (on-chunk chunk))))

        q-opts
        (cond-> {}
          spec
          (assoc :spec spec)

          requested-model
          (assoc :model requested-model)

          reasoning-effort
          (assoc :reasoning-effort reasoning-effort)

          on-chunk*
          (assoc :hooks {:on-chunk on-chunk*})

          debug?
          (assoc :debug? true))

        messages
        (cond-> (if (string? prompt) [(svar/user prompt)] prompt)
          ;; The turn reads only the LAST user message as its request.
          (and json-compiled (not (string? prompt)))
          (conj (svar/user (structured-instruction json-schema))))

        persistent?
        (and (or persist? session-id) (not no-persist?))]

    (runtime-activation/activate-boot-catalog!)
    (if-not persistent?
      ;; Ephemeral path: build a fresh env on a `:memory` SQLite DB so
      ;; nothing touches `~/.vis/vis.mdb`. Disposing the env tears the
      ;; in-memory DB down with it. Bypasses `lp/create!`/`lp/send!`
      ;; (both go through the shared sessions cache + the on-disk
      ;; SQLite handle) on purpose. We use `:memory` instead of nil
      ;; because the iteration loop requires a non-nil `:db-info` (it
      ;; persists turns + iterations + expression history; nil would
      ;; reject in `prepare-turn-context`).
      ;; `:channel :cli` tags this as a NON-INTERACTIVE one-shot run (the
      ;; persistent path already creates a `:cli` session). The prompt keys
      ;; off it to drop the candidate propose-and-STOP-for-approval gate —
      ;; there is no human here to approve, so a candidate plan would stall.
      (let [env (assoc (loop-env/create-environment (router-for-run cfg local-router?)
                                                    {:db (or db :memory)
                                                     :channel :cli
                                                     :runtime-id (config/effective-runtime)
                                                     :sources (sources/normalize-config-sources sources)
                                                     :tools (loop-env/check-tool-selection! tools)})
                  :host-exchange gateway-server/one-shot-host-exchange)]
        (try (loop-env/turn-off-extensions! env (loop-env/check-extension-selection! extensions))
             (let [submit! (fn [_request turn-messages]
                             (let [result (turn/turn! env turn-messages q-opts)]
                               (cond-> {:session-id nil
                                        :content (content/answer-content (:answer result))
                                        :iteration-count (:iteration-count result)
                                        :duration-ms (:duration-ms result)
                                        :tokens (:tokens result)
                                        :cost (:cost result)
                                        :trace (:trace result)}
                                 (:status result)
                                 (assoc :status (:status result))

                                 (:confidence result)
                                 (assoc :confidence (:confidence result))

                                 (:eval result)
                                 (assoc :eval (:eval result)))))]
               (if json-compiled
                 (run-structured submit! messages json-schema json-compiled)
                 (submit! nil messages)))
             (catch Exception e (run-error-result nil e))
             (finally (try (loop-env/dispose-environment! env) (catch Exception _ nil)))))
      ;; Persistent path: route through the canonical in-process gateway so
      ;; CLI, TUI, web, and transport clients share the same session/turn
      ;; machinery.
      (let [_
            (when local-router? (loop-router/rebuild-router! cfg))

            ;; `--db PATH` names the store of a persisted run too, as it does for the
            ;; gateway commands, so the in-process gateway opens that store. The CLI
            ;; gives a resolved spec map; a library caller can give the path string.
            _
            (when-let [path (cond (map? db) (:path db)
                                  (and (string? db) (not= ":memory" db)) db)]
              (System/setProperty "vis.db.path" (str path)))

            resolve-session
            (fn [input]
              (let [s (some-> input
                              str
                              str/trim)]
                (when (seq s)
                  (or (when-let [session (gateway-state/soul s)]
                        ;; A wire soul is STRING-keyed (`wire/canonical`), so `:id`
                        ;; read nil here and even a full id fell through to the
                        ;; prefix walk below.
                        (get session "id"))
                      ;; Not the navigator list: that one leaves out the sessions
                      ;; nobody has used yet (`state/session-listed?`), and a CLI
                      ;; session is created title-less and turn-less BEFORE it runs.
                      (let [matches (->> (gateway-state/session-ids)
                                         (filter #(str/starts-with? % s))
                                         distinct
                                         vec)]
                        (when (= 1 (count matches)) (first matches)))))))

            resolved-session-id
            (when session-id
              (or (resolve-session session-id)
                  (throw (ex-info (str "Session not found: " session-id)
                                  {:type :vis.cli/session-not-found
                                   :vis/user-error true
                                   :session-id session-id}))))

            ;; `--tools` with `--session-id` replaces the saved list before the turn.
            _
            (when (and resolved-session-id (some? tools))
              (try (gateway-state/set-tools! resolved-session-id tools)
                   (catch clojure.lang.ExceptionInfo e
                     (throw (ex-info (ex-message e) (assoc (ex-data e) :vis/user-error true))))))

            created-session
            (when-not resolved-session-id
              ;; Create title-less so the async `maybe-auto-title!`
              ;; side-channel (fired during the turn, same as TUI/web)
              ;; generates a real LLM title. Passing a crude
              ;; truncated-prompt title here used to satisfy
              ;; `usable-existing-title` and SUPPRESS auto-titling,
              ;; leaving every persisted CLI session stuck on the
              ;; raw prompt text.
              (gateway-state/create-session! (cond-> {:channel :cli}
                                               (some? sources)
                                               (assoc :sources sources)

                                               (some? extensions)
                                               (assoc :extensions extensions)

                                               (some? tools)
                                               (assoc :tools tools))))

            session-id
            (or resolved-session-id (get created-session "id"))]

        (try
          (let [submit! (fn [request turn-messages]
                          (let [result (gateway-state/submit-turn-sync!
                                         session-id
                                         (cond-> {:request (or request prompt-s)
                                                  :messages turn-messages
                                                  :engine-opts q-opts}
                                           requested-provider
                                           (assoc :provider requested-provider)

                                           requested-model
                                           (assoc :model requested-model)))]
                            ;; The gateway result is canonical string-keyed; pick the
                            ;; fields into the CLI envelope explicitly.
                            (cond-> {:session-id session-id
                                     :content (vec (or (get result "content") []))
                                     :iteration-count (get result "iteration_count")
                                     :duration-ms (get result "duration_ms")
                                     :tokens (get result "tokens")
                                     :cost (get result "cost")
                                     :trace (get result "trace")}
                              (get result "status")
                              (assoc :status
                                (case (get result "status")
                                  "needs_input"
                                  :needs-input

                                  (keyword (get result "status"))))

                              (get result "confidence")
                              (assoc :confidence (get result "confidence"))

                              (get result "eval")
                              (assoc :eval (get result "eval")))))]
            (if json-compiled
              (run-structured submit! messages json-schema json-compiled)
              (submit! nil messages)))
          (catch Exception e (run-error-result session-id e)))))))

;;; ── Output Formatting ───────────────────────────────────────────────────

(defn- json-key
  "Return a stable string key for CLI JSON output. Runtime trace maps can
   contain non-JSON map keys. Charred correctly rejects those, so normalize
   keys before writing the public `vis-agent --json` envelope."
  [k]
  (cond (string? k) k
        (keyword? k) (name k)
        (symbol? k) (str k)
        :else (wire/json-str k)))

(defn- json-safe
  [x]
  (cond (map? x) (reduce-kv (fn [m k v]
                              (assoc m (json-key k) (json-safe v)))
                            {}
                            x)
        (instance? java.util.Map$Entry x) [(json-safe (.getKey ^java.util.Map$Entry x))
                                           (json-safe (.getValue ^java.util.Map$Entry x))]
        (vector? x) (mapv json-safe x)
        (set? x) (mapv json-safe x)
        (seq? x) (mapv json-safe x)
        (keyword? x) (name x)
        (symbol? x) (str x)
        (uuid? x) (str x)
        (inst? x) (str x)
        (instance? Throwable x)
        {"type" (str (type x)) "message" (ex-message x) "data" (json-safe (ex-data x))}
        ;; JSON has no NaN/Infinity: charred rejects them and the whole
        ;; `vis-agent --json` envelope would fail over one field.
        (and (float? x) (not (Double/isFinite (double x)))) nil
        :else x))

(defn result->json [result] (json/write-json-str (json-safe result)))

;; Built-in CLI commands

(def ^:private trace-max-inline-chars 4000)

(defn- trace-safe
  "Make trace frames printable/readable for CLI streaming. Runtime values can
   contain Throwables, sets, lazy seqs, map entries, or other objects that are
   awkward in EDN/JSON output; keep the useful data and avoid unserializable
   exception objects."
  [x]
  (cond (instance? Throwable x) {:type (str (type x)) :message (.getMessage ^Throwable x)}
        (map? x) (into {}
                       (map (fn [[k v]]
                              [k (trace-safe v)]))
                       x)
        (map-entry? x) [(trace-safe (.getKey ^java.util.Map$Entry x))
                        (trace-safe (.getValue ^java.util.Map$Entry x))]
        (vector? x) (mapv trace-safe x)
        (set? x) (mapv trace-safe x)
        (seq? x) (mapv trace-safe x)
        (or (nil? x) (string? x) (number? x) (keyword? x) (symbol? x) (boolean? x) (char? x)) x
        :else (str x)))

(defn- trace-value-str
  [x]
  (try (wire/json-str (trace-safe x))
       (catch Throwable t (wire/json-str {:type (.getName (class t)) :message (ex-message t)}))))

(defn- trace-json-str
  [x]
  (let [s
        (trace-value-str x)

        c
        (long (count s))]

    (if (> c (long trace-max-inline-chars))
      (str (subs s 0 trace-max-inline-chars)
           "… [truncated "
           (- c (long trace-max-inline-chars))
           " chars]")
      s)))

(defn- trace-indent
  [s]
  (->> (str/split-lines (str s))
       (map #(str "    " %))
       (str/join "\n")))

(defn- trace-error-summary
  [err]
  (cond (map? err) (str (or (:message err) (:reason err) (:type err) "error")
                        (when-let [phase (:phase err)]
                          (str " [" phase "]"))
                        (when-let [hint (:hint err)]
                          (str "\n" (trace-indent (str "hint: " hint))))
                        (when-let [trace (:trace err)]
                          (str "\n" (trace-indent trace))))
        (some? err) (trace-json-str err)
        :else nil))

(defn- print-full-trace-json-frame!
  [event payload]
  (commandline/stdout! (json/write-json-str (json-safe (trace-safe {:event event
                                                                    :payload payload})))))

(def ^:private streamed-text-key
  "The field that holds the text so far in each streamed text phase."
  {:reasoning :thinking :content :content})

(defn- compact-streamed-chunk
  "Drop the full text of a streamed text chunk when `:delta` rebuilds it.
   `last-text` is a volatile map of phase to `{:iteration n :text s}`. A chunk
   keeps its full text when the previous text of its phase and iteration plus
   `:delta` is not that text, for example after a provider retry. Consumers
   append `:delta`, or replace the text when the chunk carries it."
  [last-text chunk]
  (let [phase
        (:phase chunk)

        k
        (streamed-text-key phase)

        text
        (when k (get chunk k))]

    (if-not (string? text)
      chunk
      (let [{:keys [iteration] prev :text}
            (get @last-text phase)

            prev
            (if (= iteration (:iteration chunk)) (str prev) "")

            delta
            (:delta chunk)]

        (vswap! last-text assoc phase {:iteration (:iteration chunk) :text text})
        (if (and (string? delta)
                 (= (count text) (+ (count prev) (count delta)))
                 (str/starts-with? text prev)
                 (str/ends-with? text delta))
          (dissoc chunk k)
          chunk)))))

(defn- make-full-trace-json-printer
  "Return the chunk callback of `--full-trace-json-stream`. Each text chunk sends
   only its delta, so the trace grows with the text, not with its square."
  []
  (let [last-text (volatile! {})]
    (fn [chunk]
      (print-full-trace-json-frame! :trace-chunk (compact-streamed-chunk last-text chunk)))))

(defn- trace-terminal?
  []
  (boolean (and (System/console)
                (str/blank? (System/getenv "NO_COLOR"))
                (not= "dumb" (System/getenv "TERM")))))

(defn- ansi [code s] (if (trace-terminal?) (str "\u001b[" code "m" s "\u001b[0m") (str s)))

(defn- trace-title [icon label] (ansi "1;96" (str icon " " label)))

;; Use bright-black, not ANSI dim (2): dim is unreadable on many themes.
(defn- trace-dim [s] (ansi "90" s))

(defn- trace-ok [s] (ansi "32" s))

(defn- trace-warn [s] (ansi "33" s))

(defn- trace-bad [s] (ansi "31" s))

(defn- trace-code [s] (ansi "36" s))

(def ^:private ansi-sgr-re #"\u001B\[[0-9;]*m")

(defn- strip-ansi [s] (str/replace (str s) ansi-sgr-re ""))

(defn- codepoint-width
  ^long [^long cp]
  (let [t (Character/getType (int cp))]
    (cond (= cp 9) 4
          (or (= t Character/NON_SPACING_MARK)
              (= t Character/COMBINING_SPACING_MARK)
              (= t Character/ENCLOSING_MARK))
          0
          (or (<= 0x1100 cp 0x115F)
              (<= 0x2E80 cp 0xA4CF)
              (<= 0xAC00 cp 0xD7A3)
              (<= 0xF900 cp 0xFAFF)
              (<= 0xFE10 cp 0xFE19)
              (<= 0xFE30 cp 0xFE6F)
              (<= 0xFF00 cp 0xFF60)
              (<= 0xFFE0 cp 0xFFE6)
              (<= 0x1F300 cp 0x1FAFF))
          2
          (< cp 32) 0
          :else 1)))

(defn- expand-tabs
  [s]
  (let [^String s
        (str s)

        n
        (.length s)

        sb
        (StringBuilder.)]

    (loop [i
           0

           col
           0]

      (if (>= i n)
        (.toString sb)
        (let [cp
              (.codePointAt s i)

              step
              (Character/charCount cp)]

          (cond (= cp 9) (let [spaces (- 4 (long (mod (long col) 4)))]
                           (.append sb (apply str (repeat spaces \space)))
                           (recur (+ i step) (+ (long col) spaces)))
                (= cp 10) (do (.append sb \newline) (recur (+ i step) 0))
                (< cp 32) (do (.append sb \space) (recur (+ i step) (inc (long col))))
                :else (let [piece (String. (Character/toChars cp))]
                        (.append sb piece)
                        (recur (+ i step) (+ (long col) (codepoint-width cp))))))))))

(defn- wrap-plain-line
  [s max-cols]
  (let [^String s
        (str s)

        n
        (.length s)

        max-cols
        (max 8 (long max-cols))]

    (loop [i
           0

           col
           0

           line
           (StringBuilder.)

           acc
           []]

      (if (>= i n)
        (cond-> acc
          (pos? (.length line))
          (conj (.toString line)))
        (let [cp
              (.codePointAt s i)

              step
              (Character/charCount cp)

              piece
              (String. (Character/toChars cp))

              w
              (codepoint-width cp)]

          (if (and (pos? (.length line)) (> (+ col w) max-cols))
            (recur i 0 (StringBuilder.) (conj acc (.toString line)))
            (do (.append line piece) (recur (+ i step) (+ col w) line acc))))))))

(defn- pretty-block
  [label body]
  (when-not (str/blank? (strip-ansi body))
    (let [cols
          (max 40 (- (long (commandline/terminal-width)) 4))

          lines
          (->> (str/split-lines (expand-tabs body))
               (mapcat (fn [line]
                         (let [wrapped (wrap-plain-line line cols)]
                           (if (seq wrapped) wrapped [""])))))]

      (str "\n" (trace-dim (str "  ┌─ " label))
           "\n" (->> lines
                     (map #(str (trace-dim "  │ ") %))
                     (str/join "\n"))
           "\n" (trace-dim "  └")))))

(defn- print-pretty-trace-chunk!
  [chunk]
  (let [phase
        (:phase chunk)

        iter
        (:iteration chunk)

        head
        (str (trace-dim "\n┌─")
             " "
             (trace-title "λ" "trace")
             (when iter (str " " (trace-dim (str "iteration " iter))))
             " ")]

    (case phase
      :provider-call
      (commandline/stdout! (str head
                                (trace-title "↗" "provider call")
                                (when-let [t (:started-at-ms chunk)]
                                  (str " " (trace-dim (str "started=" t))))))

      :provider-fallback
      (commandline/stdout! (str head
                                (trace-warn "↷ provider fallback")
                                " "
                                (or (:failed-provider chunk) "?")
                                " → "
                                (or (:new-provider chunk) "?")
                                (when-let [reason (:reason chunk)]
                                  (str " " (trace-dim (str "(" reason ")"))))))

      :provider-retry-reset
      (commandline/stdout! (str head
                                (trace-warn "↻ provider stream retry")
                                (when-let [attempt (:attempt chunk)]
                                  (str " " (trace-dim (str "attempt=" attempt))))
                                (when-let [delay-ms (:delay-ms chunk)]
                                  (str " " (trace-dim (str "delay=" delay-ms "ms"))))
                                (pretty-block "error"
                                              (or (some-> chunk
                                                          :event
                                                          :error)
                                                  (trace-json-str (:error chunk))))))

      :reasoning
      ;; Discrete one-shot render: only fires once per iteration when
      ;; `:done?` is true. Append-only streaming during reasoning happens
      ;; in `make-pretty-trace-printer` via the `:delta` path. We keep
      ;; this branch tidy so callers that bypass the printer wrapper
      ;; still get the full block rendered once provider streaming
      ;; completes. Mid-stream chunks (`:done? false`) are no-ops here so the
      ;; accumulated thinking block is not re-printed on every SSE tick.
      (when (and (:done? chunk) (not (str/blank? (str (:thinking chunk)))))
        (commandline/stdout!
          (str head (trace-title "🧠" "reasoning") (pretty-block "thinking" (:thinking chunk)))))

      :response-parse
      (commandline/stdout!
        (if (= :start (:status chunk))
          (str head
               (trace-title "⌁" "response parse")
               " "
               (trace-dim "started")
               (when-let [n (:raw-length chunk)]
                 (str " " (trace-dim (str "raw=" n " chars"))))
               (when-let [n (:form-count chunk)]
                 (str " " (trace-dim (str "blocks=" n)))))
          (str head
               (trace-ok "✓ response parsed")
               (when-let [n (:forms chunk)]
                 (str " forms=" n))
               (when-let [n (:code-length chunk)]
                 (str " " (trace-dim (str "code=" n " chars"))))
               (when-let [n (:duration-ms chunk)]
                 (str " " (trace-dim (str n "ms")))))))

      :form-start
      (commandline/stdout! (str head
                                (trace-title "▶"
                                             (str "form "
                                                  (inc (long (or (:form-idx chunk) 0)))
                                                  (when-let [of (:form-of chunk)]
                                                    (str "/" of))))
                                " "
                                (trace-dim "started")
                                (pretty-block "code" (trace-code (:code chunk)))))

      :tool-start
      (commandline/stdout! (str head
                                (trace-title "⚙" "tool")
                                (pretty-block "event" (trace-json-str (:tool-event chunk)))))

      :form-result
      (commandline/stdout!
        (str head
             (if (:error chunk) (trace-bad "✗ form failed") (trace-ok "✓ form finished"))
             " #"
             (inc (long (or (:form-idx chunk) 0)))
             (when-let [of (:form-of chunk)]
               (str "/" of))
             (when-let [ms (form/envelope-duration-ms (:envelope chunk))]
               (str " " (trace-dim (str ms "ms"))))
             (when (:repaired? chunk) (str " " (trace-warn "repaired")))
             (when (:timeout? chunk) (str " " (trace-bad "timeout")))
             (if-let [err (trace-error-summary (:error chunk))]
               (pretty-block "error" (trace-bad err))
               (when-let [stdout (not-empty (:stdout chunk))]
                 (pretty-block "stdout" stdout)))))

      :iteration-final
      (commandline/stdout!
        (str head
             (if (:done? chunk) (trace-ok "✓ turn complete") (trace-title "·" "iteration complete"))
             (when-let [final (:final chunk)]
               (pretty-block "final"
                             (trace-json-str (select-keys final [:status :iteration-count]))))))

      :iteration-error
      (commandline/stdout!
        (str head
             (trace-bad "✗ iteration error")
             (pretty-block "error" (or (trace-error-summary (:error chunk)) (trace-json-str chunk)))))

      (commandline/stdout! (str head
                                (trace-title "•" (name (or phase :unknown)))
                                (pretty-block "chunk" (trace-json-str chunk)))))))

(defn- trace-final-summary-prose
  "Human prose for the pretty terminal trace footer. Keep raw maps for the
   EDN/JSON stream modes; the terminal trace should read like a tiny run
   report, not like dumped data."
  [result]
  (let [failed?
        (boolean (:error result))

        iters
        (fmt/format-iterations (:iteration-count result))

        duration
        (fmt/format-duration (:duration-ms result))

        tokens
        (fmt/format-tokens (:tokens result))

        cost
        (fmt/format-cost (:cost result))

        confidence
        (some-> (:confidence result)
                name)

        status
        (some-> (:status result)
                name)

        where
        (str/join " in " (remove str/blank? [iters duration]))

        opener
        (str (if failed? "The run stopped with an error" "The run completed successfully")
             (when-not (str/blank? where) (str " after " where))
             ".")]

    (str/join "\n"
              (remove str/blank?
                [opener (when tokens (str "It used " tokens "."))
                 (when cost (str "Estimated cost: " cost "."))
                 (when confidence (str "Confidence was " confidence "."))
                 (when status (str "Final status: " status "."))
                 (when-let [err (:error result)]
                   (str "Error: " err))]))))

;; Append-only pretty trace printer.
;;
;; Strictly append-only (no cursor-erase redraw): dedups iteration headers per
;; iteration, and streams reasoning as DELTAS (`:delta` is computed in
;; `loop.clj`'s `streaming-fn` as the new tail since the previous chunk) so
;; each reasoning character is emitted exactly once across the whole run.
;; Output is identical in a TTY, a pipe, or a pty wrapper, and non-TTY
;; consumers (CI logs, `vis-agent ... | tee`) get the full stream.

(defn- make-pretty-trace-printer
  []
  (let [;; Per-iteration display state:
        ;;   :reasoning-open? - whether the `┌─ λ trace iteration N 🧠
        ;;                      reasoning` header + `┌─ thinking` rail have
        ;;                      already been printed; subsequent deltas
        ;;                      append directly with the dim left rail.
        ;;   :pending-line    - in-flight partial line (no trailing newline)
        ;;                      so we can re-prefix correctly when more
        ;;                      delta text arrives.
        state (atom {})]
    (letfn
      [(close-reasoning! [iter]
         (let [s (get @state iter)]
           (when (:reasoning-open? s)
             (when-not (str/blank? (str (:pending-line s))) (commandline/stdout! ""))
             (commandline/stdout! (trace-dim "  └"))
             (swap! state assoc
               iter
               (assoc s
                 :reasoning-open? false
                 :pending-line nil)))))
       (emit-reasoning-delta! [iter delta]
         (when-not (get-in @state [iter :reasoning-open?])
           (commandline/stdout! (str (trace-dim "\n┌─")
                                     " "
                                     (trace-title "λ" "trace")
                                     (when iter (str " " (trace-dim (str "iteration " iter))))
                                     " "
                                     (trace-title "🧠" "reasoning")))
           (commandline/stdout! (trace-dim "  ┌─ thinking"))
           (commandline/write-stdout! (trace-dim "  │ "))
           (swap! state update iter assoc :reasoning-open? true :pending-line ""))
         ;; `parts` splits on '\n' preserving empty trailing segments.
         ;; Every segment except the LAST was followed by a newline in
         ;; the source delta; print it, end the line, and start a fresh
         ;; rail. The last segment may be a partial (no trailing \n)
         ;; that we keep buffered as `:pending-line` for the next
         ;; delta to extend.
         (let [parts (str/split (str delta) #"\n" -1)]
           (dotimes [i (dec (count parts))]
             (commandline/write-stdout! (nth parts i))
             (commandline/stdout! "") ; newline
             (commandline/write-stdout! (trace-dim "  │ "))
             (swap! state assoc-in [iter :pending-line] ""))
           (let [tail (peek parts)]
             (when (and tail (pos? (count tail))) (commandline/write-stdout! tail))
             (swap! state update-in [iter :pending-line] #(str (or % "") tail)))))]
      (fn pretty-trace-on-chunk [chunk]
        (let [phase (:phase chunk)
              iter (:iteration chunk)]

          (case phase
            :reasoning
            (let [delta (:delta chunk)
                  thinking (str (:thinking chunk))
                  done? (boolean (:done? chunk))
                  ;; Backward-compat: if `:delta` was not provided (older
                  ;; host), fall back to printing the full text only on
                  ;; `:done?` — still better than re-printing on every tick.
                  effective (cond (some? delta) delta
                                  (and done? (not (str/blank? thinking))) thinking
                                  :else "")]

              (when-not (str/blank? effective) (emit-reasoning-delta! iter effective))
              (when done? (close-reasoning! iter)))

            ;; Any non-reasoning phase implies this iteration's reasoning
            ;; stream is over: close the rail before printing the next
            ;; discrete event.
            (do (when iter (close-reasoning! iter)) (print-pretty-trace-chunk! chunk))))))))

;;; ── Root one-shot run - handler + bespoke arg parser ─────────────────────

(def ^:private run-boolean-flags
  "Root one-shot flags that take no value, mapped to their opts key."
  {"-p" :print?
   "--print" :print?
   "--json" :json?
   "--code" :code?
   "--raw" :raw?
   "--full-trace-stream" :full-trace-stream?
   "--trace" :full-trace-stream?
   "--full-trace-json-stream" :full-trace-json-stream?
   "--full-trace-json-stream-raw" :full-trace-json-stream?
   ;; `--verbose` / `-v` are read by `configure-logging!` too; they are listed
   ;; here so they are consumed rather than glued into the prompt.
   "--debug" :debug?
   "--verbose" :debug?
   "-v" :debug?
   "--persist" :persist?
   "--no-global" :no-global?
   "--no-project" :no-project?})

(def ^:private run-value-flags
  "Root one-shot flags that consume the NEXT token as their value."
  {"--toggles" :toggles
   "--provider" :provider
   "--model" :model
   "--reasoning-effort" :reasoning-effort
   "--name" :agent-name
   "--db" :db
   "--session-id" :session-id
   "--json-schema" :json-schema
   "--trajectory" :trajectory
   "--extensions" :extensions
   "--tools" :tools})

(defn- option-token?
  "True for a bare token SHAPED like a flag (`-v`, `--json`, `--full-trace-stream`).
   Prompt prose never qualifies: a quoted prompt that opens with dashes carries
   whitespace (`vis-agent \"--json output is broken\"`), and `--` ends flag parsing."
  [arg]
  (boolean (re-matches #"-{1,2}[A-Za-z][A-Za-z0-9-]*" (str arg))))

(def ^:private renderer-flags
  "Flags that each OWN the run's output. Only one can win, so naming two is a
   question Vis cannot answer: `--json --code` silently printed JSON and dropped
   the code the caller actually asked for."
  {:json? "--json"
   :code? "--code"
   :full-trace-stream? "--full-trace-stream"
   :full-trace-json-stream? "--full-trace-json-stream"})

(defn- check-run-conflicts
  "Add a `:flag-errors` entry when the parsed run opts name more than one
   output mode. Aliases (`--trace`, `--full-trace-json-stream-raw`) report
   under their canonical flag."
  [opts]
  (let [named (->> renderer-flags
                   (keep (fn [[k flag]]
                           (when (get opts k) flag)))
                   sort
                   vec)]
    (cond-> opts
      (< 1 (count named))
      (update :flag-errors
              (fnil conj [])
              (str "name one output mode, not " (str/join " and " named)))

      ;; `--code` prints code blocks, `--json-schema` prints one JSON document.
      (and (:code? opts) (:json-schema opts))
      (update :flag-errors (fnil conj []) "--json-schema does not work with --code; use --json"))))

(defn- check-db-target
  "`--db PATH` used to reach SQLite as a raw `[SQLITE_CANTOPEN] Failed to
   initialize pool` fatal that never named the path or the reason. PATH is the
   store DIRECTORY, like the default `~/.vis/vis.mdb`: the store keeps `store.db`
   inside it and creates it when it is missing. Refuse a regular file, a missing
   parent directory and an unwritable target."
  [{:keys [db] :as opts}]
  (if (or (nil? db) (= ":memory" db))
    opts
    (let [^java.io.File f
          (.getAbsoluteFile (io/file db))

          ^java.io.File parent
          (.getParentFile f)

          err
          (cond
            (.isFile f) (str "--db " db " is a file; give the store directory, such as vis.mdb")
            (and (not (.exists f)) parent (not (.isDirectory parent)))
            (str "--db " db " needs an existing directory; " (.getPath parent) " does not exist")
            (and (.exists f) (not (.canWrite f))) (str "--db " db " is not writable")
            (and (not (.exists f)) parent (not (.canWrite parent)))
            (str "--db " db " cannot be created; " (.getPath parent) " is not writable"))]

      (cond-> opts
        err
        (update :flag-errors (fnil conj []) err)))))

(defn- comma-names
  "Split a comma-separated flag value. The single name `none` gives an empty list."
  [s]
  (let [names (into [] (comp (map str/trim) (remove str/blank?)) (str/split (str s) #","))]
    (if (= ["none"] names) [] names)))

(defn- check-launch-options
  "Turn the source, extension and tool flags into `:sources`, `:extensions` and `:tools`
   name lists. Without a flag, read `VIS_SOURCES`, `VIS_EXTENSIONS` and `VIS_TOOLS` from
   `env`. A saved session keeps the sources and extensions that it started with, so only
   `--tools` works with `--session-id`: it replaces the saved tool list. `--session-id`
   ignores the variables."
  [{:keys [no-global? no-project? extensions tools session-id] :as opts} env]
  (let [env-value
        (fn [k]
          (let [v (get env k)]
            (when-not (str/blank? v) v)))

        new-session?
        (nil? session-id)

        sources
        (cond (or no-global? no-project?) (cond-> []
                                            (not no-global?)
                                            (conj "global")

                                            (not no-project?)
                                            (conj "project"))
              (and new-session? (env-value "VIS_SOURCES")) (comma-names (env-value "VIS_SOURCES")))

        extensions
        (some-> (or extensions (when new-session? (env-value "VIS_EXTENSIONS")))
                comma-names)

        tools
        (some-> (or tools (when new-session? (env-value "VIS_TOOLS")))
                comma-names)

        source-error
        (try (sources/normalize-config-sources sources)
             nil
             (catch clojure.lang.ExceptionInfo e (ex-message e)))]

    (cond-> (dissoc opts :no-global? :no-project? :extensions :tools)
      sources
      (assoc :sources sources)

      extensions
      (assoc :extensions extensions)

      tools
      (assoc :tools tools)

      (and (not new-session?) (or no-global? no-project? (:extensions opts)))
      (update :flag-errors
              (fnil conj [])
              (str "--no-global, --no-project, --vanilla and --extensions apply only to a new"
                   " session; do not use them with --session-id"))

      source-error
      (update :flag-errors (fnil conj []) source-error))))

(defn- parse-run-args
  "Parse root one-shot run arguments into {:prompt str :json? bool ...}.

   Bespoke instead of `commandline.base/parse-args` because everything
   that ISN'T a known flag is glued together as the prompt body. A token
   shaped like a flag but unknown, or a value flag left without a value,
   lands in `:flag-errors` instead of the prompt: `vis-agent --modle x
   \"task\"` used to run silently with the DEFAULT model and a prompt
   polluted with the typo. `--` ends flag parsing, so a prompt can still
   start with dashes."
  [args]
  (loop [args
         (seq args)

         opts
         {}

         prompt-parts
         []]

    (if-not args
      (assoc opts :prompt (str/join " " prompt-parts))
      (let [arg
            (first args)

            more
            (next args)]

        (cond (= "--" arg) (assoc opts :prompt (str/join " " (into prompt-parts more)))
              (contains? #{"--help" "-h"} arg) (assoc opts
                                                 :help? true
                                                 :prompt "")
              ;; `--vanilla` is `--no-global` and `--no-project` together.
              (= "--vanilla" arg) (recur more
                                         (assoc opts
                                           :no-global? true
                                           :no-project? true)
                                         prompt-parts)
              (contains? run-boolean-flags arg)
              (recur more (assoc opts (run-boolean-flags arg) true) prompt-parts)
              (contains? run-value-flags arg)
              ;; A value flag with no usable value used to vanish: `--model ""`
              ;; ran the DEFAULT model, and `--model --json "task"` ran a model
              ;; literally named "--json". Blank, `--`, and flag-shaped tokens
              ;; are all "you forgot the value". `--extensions -spel` and
              ;; `--tools -py.lint_code` are exclusion lists, so one leading dash is a value there.
              (let [v (first more)]
                (if (or (str/blank? v)
                        (= "--" v)
                        (and (option-token? v)
                             (not (and (#{"--extensions" "--tools"} arg)
                                       (not (str/starts-with? v "--"))))))
                  (recur more
                         (update
                           opts
                           :flag-errors
                           (fnil conj [])
                           (str arg " needs a value" (when (option-token? v) (str " (got " v ")"))))
                         prompt-parts)
                  (recur (next more)
                         (cond-> (assoc opts (run-value-flags arg) v)
                           (= "--session-id" arg)
                           (assoc :persist? true))
                         prompt-parts)))
              (option-token? arg)
              (recur more
                     (update opts :flag-errors (fnil conj []) (str "unknown flag " arg))
                     prompt-parts)
              :else (recur more opts (conj prompt-parts arg)))))))

(defn- print-run-usage!
  []
  (commandline/stdout! "Usage: vis-agent -p [FLAGS] \"prompt\"")
  (commandline/stdout! "")
  (commandline/stdout! "Flags:")
  (commandline/stdout! "  --runtime ID      Select an installed runtime for a new session.")
  (commandline/stdout! "  -p, --print       Run one-shot agent work. Required for a prompt.")
  (commandline/stdout! "  --json            Print result as a single JSON envelope.")
  (commandline/stdout! "  --code            Print only [:code] block contents from the")
  (commandline/stdout! "                    parsed Markdown. Concatenated in source order;")
  (commandline/stdout! "                    no fences, no language tags. Pipes cleanly")
  (commandline/stdout! "                    into editors / interpreters. Errors when")
  (commandline/stdout! "                    the answer contains no [:code] blocks.")
  (commandline/stdout! "  --json-schema JSON|@FILE")
  (commandline/stdout! "                    Make the final answer one JSON document that")
  (commandline/stdout! "                    validates against this JSON Schema (2020-12).")
  (commandline/stdout! "                    Give the schema inline or as @path/to/file.json.")
  (commandline/stdout! "                    Vis checks the schema before the run, then asks")
  (commandline/stdout! "                    the model again for an invalid answer (3 tries).")
  (commandline/stdout! "                    Stdout gets only the JSON; with --json, the")
  (commandline/stdout! "                    envelope's structured field holds it. Exit 2:")
  (commandline/stdout! "                    unusable schema. Exit 1: no valid answer.")
  (commandline/stdout! "  --raw             Render the answer as raw text (no markdown")
  (commandline/stdout! "                    bold/italics/heading bars). This is also the")
  (commandline/stdout! "                    auto-default when stdout is not a TTY (piped")
  (commandline/stdout! "                    or redirected), so `vis-agent ... > out.txt`")
  (commandline/stdout! "                    produces clean text without ANSI noise.")
  (commandline/stdout! "  --toggles LIST    Comma-separated NAME=VALUE pairs setting any")
  (commandline/stdout!
    "                    registered snake_case toggle id for this run only, e.g.")
  (commandline/stdout! "                    --toggles reasoning_level=deep")
  (commandline/stdout! "                    A VALUE cannot contain a comma.")
  (commandline/stdout! "  --full-trace-stream")
  (commandline/stdout! "                    Stream a pretty terminal trace while the run is")
  (commandline/stdout! "                    happening, then print the answer.")
  (commandline/stdout! "  --full-trace-json-stream")
  (commandline/stdout! "                    Stream raw JSON trace frames, one object per line.")
  (commandline/stdout! "                    Append the delta of each text frame. A text frame")
  (commandline/stdout! "                    with its full text replaces the text so far.")
  (commandline/stdout! "  --trajectory PATH Write the run to PATH as an ATIF trajectory (JSON).")
  (commandline/stdout! "                    Known credentials become [REDACTED]. Only you can")
  (commandline/stdout! "                    read the file.")
  (commandline/stdout! "  --debug           Enable verbose debug logging.")
  (commandline/stdout! "  --provider PROVIDER  Use this provider (e.g. openai, anthropic).")
  (commandline/stdout! "  --model MODEL        Override the configured model. Also accepts")
  (commandline/stdout! "                       provider/name (e.g. openai/gpt-4o).")
  (commandline/stdout!
    "  --reasoning-effort E  Exact provider-native effort that the model offers (e.g. low or xhigh).")
  (commandline/stdout! "  --name NAME          Set the agent name (default: cli).")
  (commandline/stdout! "  --db PATH|:memory    Override the SQLite store directory (or :memory).")
  (commandline/stdout! "  --session-id ID      Continue an existing persisted session.")
  (commandline/stdout! "  --persist            Write this run to the --db store (default")
  (commandline/stdout! "                       ~/.vis/vis.mdb) as a resumable :cli session.")
  (commandline/stdout! "                       Without it a run is ephemeral: no resume.")
  (commandline/stdout!
    "  --no-global          Skip ~/.vis config, extensions, AGENTS.md and skills.")
  (commandline/stdout!
    "  --no-project         Skip the project config, extensions, AGENTS.md and skills.")
  (commandline/stdout! "  --vanilla            Both --no-global and --no-project. Providers stay.")
  (commandline/stdout! "  --extensions LIST    Use only these extensions (gh,clj), all but these")
  (commandline/stdout! "                       (-spel,-uplink) or none. Env: VIS_EXTENSIONS,")
  (commandline/stdout! "                       VIS_SOURCES=global|project|none.")
  (commandline/stdout! "  --tools LIST         Keep only these tools of their extensions")
  (commandline/stdout! "                       (py.lint_code,py.repl_*) or turn these off")
  (commandline/stdout! "                       (-py.repl_stop). Env: VIS_TOOLS. With --session-id,")
  (commandline/stdout! "                       replace the saved list of that session.")
  (commandline/stdout! "  --                   End flag parsing: every later word is prompt")
  (commandline/stdout! "                       text, dashes and all.")
  (commandline/stdout! "")
  (commandline/stdout! "Examples:")
  (commandline/stdout!
    "  vis-agent -p --provider zai-coding-plan --model glm-5.3 --reasoning-effort high --json \"Task\"")
  (commandline/stdout! "  vis-agent -p \"Throwaway one-shot probe\"")
  (commandline/stdout! "  vis-agent -p --json --model gpt-4o \"Explain auth flow\"")
  (commandline/stdout! "  vis-agent -p --json-schema @city.json \"Name the capital of Poland\"")
  (commandline/stdout!
    "  vis-agent -p --toggles reasoning_level=deep \"Run the test suite and fix failures\"")
  (commandline/stdout! "  vis-agent -p --toggles reasoning_level=balanced \"Refactor carefully\"")
  (commandline/stdout!
    "  vis-agent -p --persist --provider anthropic --model claude-sonnet-4-20250514 \"Keep this\"")
  (commandline/stdout!
    "  vis-agent -p --vanilla --json-schema @city.json \"Name the capital of Poland\""))

(defn- cli-string-toggle
  "One line of text for the string toggle `k`. A secret is refused: other processes can
   read a command line."
  [k id spec v]
  (when (:secret? spec)
    (throw (ex-info (str "Secret setting " k " cannot be set on the command line. Use Settings.")
                    {:type :vis.cli/invalid-toggle :vis/user-error true :id id})))
  (or (:value (toggles/wire-value id v))
      (throw (ex-info (str "Invalid value for " k)
                      {:type :vis.cli/invalid-toggle :vis/user-error true :id id}))))

(defn- parse-toggle-overrides
  "Parse a `--toggles` value like
   \"reasoning_level=deep\" into a map of {toggle-id value}. NAME must be the
   exact registered snake_case string id (e.g. `reasoning_level`,
   `openai_codex_verbosity`). VALUE is validated against the registered `:type`:
   booleans accept true/false (plus on/off, yes/no, 1/0), enums must name one of
   the registered `:choices`, and strings take one line of text. A comma separates pairs,
   so a VALUE cannot contain one. Throws `:vis/user-error` ex-info on any bad pair so
   the CLI error path renders it as a user mistake, not a crash."
  [s]
  (reduce (fn [acc pair]
            (let [[k v]
                  (str/split pair #"=" 2)

                  id
                  (or k "")

                  spec
                  (toggles/toggle-spec id)]

              (when-not spec
                (throw (ex-info (str "Unknown toggle: " k)
                                {:type :vis.cli/unknown-toggle
                                 :vis/user-error true
                                 :id id
                                 :known (mapv :id (toggles/registered-toggles))})))
              (when (or (nil? v) (str/blank? v))
                (throw (ex-info (str "Toggle needs NAME=VALUE, got: " pair)
                                {:type :vis.cli/invalid-toggle :vis/user-error true :pair pair})))
              (assoc acc
                id (case (:type spec)
                     :enum
                     (let [value (str/replace v #"^:" "")]
                       (when-not (contains? (set (:choices spec)) value)
                         (throw (ex-info (str "Invalid value for " k ": " v)
                                         {:type :vis.cli/invalid-toggle
                                          :vis/user-error true
                                          :id id
                                          :value value
                                          :choices (:choices spec)})))
                       value)

                     :string
                     (cli-string-toggle k id spec v)

                     (case (str/lower-case v)
                       ("true" "on" "yes" "1")
                       true

                       ("false" "off" "no" "0")
                       false

                       (throw (ex-info (str "Boolean toggle " k " needs true/false, got: " v)
                                       {:type :vis.cli/invalid-toggle
                                        :vis/user-error true
                                        :id id
                                        :value v})))))))
          {}
          (remove str/blank? (str/split (or s "") #","))))

(defn- call-with-toggle-overrides
  "Run `f` with each toggle in `overrides` ({id value}) applied, restoring
   every prior effective value afterward. Sessions started meanwhile keep these
   values over project configuration. Process-local and never persists
   a config change."
  [overrides f]
  (if (empty? overrides)
    (f)
    (let [previous (into {}
                         (map (fn [[id _]]
                                [id (toggles/value-of id)]))
                         overrides)]
      (try (doseq [[id v] overrides]
             (toggles/set-value! id v))
           (binding [toggles/*invocation-overrides* (merge toggles/*invocation-overrides*
                                                           overrides)]
             (f))
           (finally (doseq [[id v] previous]
                      (toggles/set-value! id v)))))))

(defn- exit-process!
  "End the process with `code`. Tests redefine this var to observe the exit."
  [code]
  (System/exit (int code)))

(defn- result-content
  "Return one CLI result's canonical typed content blocks."
  [result]
  (vec (or (:content result) [])))

(defn- cli-result-exit-code
  [result]
  (let [invalid-reasons
        (get-in result [:eval :invalid-reasons])

        unsupported?
        (some #(= :unsupported-reasoning-effort (:type %)) invalid-reasons)]

    (cond unsupported? 2
          (or (:error result) (contains? #{:error :cancelled} (:status result))) 1
          ;; A provider failure ends the turn with an error block and no run error.
          (some #(= "error" (get % "type")) (result-content result)) 1
          (false? (get-in result [:eval :valid?])) 2
          :else 0)))

(defn- print-json-schema-error!
  "Report an unusable `--json-schema` value. With `--json`, the report is the
   envelope on stdout; otherwise it goes to stderr, so stdout stays empty."
  [json? {:keys [error schema-errors]}]
  (if json?
    (commandline/stdout! (result->json (cond-> {:status :error :error error}
                                         schema-errors
                                         (assoc :schema-errors schema-errors))))
    (do (commandline/stderr! (str "vis-agent: " error))
        (doseq [line schema-errors]
          (commandline/stderr! (str "  " line))))))

(defn- structured-failure-lines
  "The reason that a `--json-schema` run has no structured answer: the run
   error, else the messages of its error blocks, else its answer text."
  [result]
  (let [error-messages
        (->> (result-content result)
             (keep #(when (= "error" (get % "type")) (get % "message")))
             (remove str/blank?))

        text
        (content/text-projection (result-content result))]

    (cond (:error result) [(error/format-error (:error result))]
          (seq error-messages) (mapv error/format-error error-messages)
          (not (str/blank? text)) [text]
          :else [(str "ERROR: the run ended with status "
                      (name (or (:status result) :unknown))
                      " and no answer for --json-schema.")])))

(defn- print-structured-result!
  "Print a `--json-schema` run without `--json`: stdout gets only the validated
   JSON document. Errors and validation details go to stderr."
  [result]
  (if (and (contains? result :structured) (not (:error result)))
    (commandline/stdout! (json/write-json-str (:structured result)))
    (do (doseq [line (structured-failure-lines result)]
          (commandline/stderr! line))
        (doseq [line (:schema-errors result)]
          (commandline/stderr! (str "  " line))))))

(defn- run-profile
  "The run options that shape the agent, for the `--trajectory` file."
  [{:keys [agent-name toggles provider model reasoning-effort extensions tools db persist?]}]
  (cond-> {:name (or agent-name "cli")}
    toggles
    (assoc :toggles (parse-toggle-overrides toggles))

    provider
    (assoc :provider provider)

    model
    (assoc :model model)

    reasoning-effort
    (assoc :reasoning-effort reasoning-effort)

    (some? extensions)
    (assoc :extensions extensions)

    (some? tools)
    (assoc :tools tools)

    db
    (assoc :db (if (= db ":memory") "memory" "file"))

    persist?
    (assoc :is-persist true)))

(defn- council-subagents
  "The Council children of the persisted session `sid`, for the `--trajectory`
   file: each agent row with its `turns`, and each turn with its persisted
   iterations in `trace`. A failed read gives a warning and nil, so the file
   still has the run."
  [sid]
  (when sid
    (try (not-empty
           (into []
                 (keep (fn [agent]
                         (let [row
                               (wire/canonical agent)

                               child
                               (some-> (get row "session_id")
                                       str)]

                           (when (and child (not= child (str sid)))
                             (assoc row
                               "turns" (mapv (fn [turn]
                                               (assoc turn
                                                 "trace" (gateway-state/turn-trace
                                                           child
                                                           (or (get turn "turn_id")
                                                               (get turn "id")))))
                                             (gateway-state/list-turns child)))))))
                 (gateway-state/agent-rows sid)))
         (catch Exception e
           (commandline/stderr! (str "vis-agent: the trajectory has no Council children: "
                                     (ex-message e)))
           nil))))

(defn- persisted-turn
  "The iterations and the position of the last turn of the persisted session
   `sid`, for the `--trajectory` file. A persisted run returns no trace. A failed
   read gives a warning and nil, so the file still has the run."
  [sid]
  (when sid
    (try
      (when-let [turn (last (gateway-state/list-turns (str sid)))]
        {:iterations (gateway-state/turn-trace (str sid) (or (get turn "turn_id") (get turn "id")))
         :turn-position (get turn "position")})
      (catch Exception e
        (commandline/stderr! (str "vis-agent: the trajectory has no iterations: " (ex-message e)))
        nil))))

(defn- persisted-session
  "The usage rollup and the saved goal of the persisted session `sid`, for the
   `--trajectory` file. A failed read gives a warning and nil, so the file still
   has the run."
  [sid]
  (when sid
    (try {:session-usage (gateway-state/session-usage-info (str sid))
          :goal (get (gateway-state/soul (str sid)) "goal")}
         (catch Exception e
           (commandline/stderr! (str "vis-agent: the trajectory has no session usage: "
                                     (ex-message e)))
           nil))))

(defn- run-one-shot!
  "Run the root one-shot command. `_parsed` is unused - we re-parse the residual
   ourselves so anything that isn't a flag falls into the prompt."
  [_parsed residual]
  (config/init-cli!)
  ;; Dispatch has registered extension toggles. Hydrate settings with the session
  ;; scope rules before constructing the one-shot environment; explicit --toggles
  ;; still wins below.
  (scoped/hydrate! true)
  (let [{:keys [prompt json? code? raw? full-trace-stream? full-trace-json-stream? help? agent-name
                db toggles json-schema trajectory]
         :as opts}
        (-> residual
            parse-run-args
            check-run-conflicts
            check-db-target
            (check-launch-options (System/getenv)))]
    ;; A flag typo used to be smuggled into the prompt: `vis-agent --modle x "task"`
    ;; ran with the DEFAULT model and never said so. Refuse instead, and name the
    ;; escape hatch for prompts that really do start with dashes.
    (when-let [errors (seq (:flag-errors opts))]
      (doseq [e errors]
        (commandline/stderr! (str "vis-agent: " e)))
      (commandline/stderr! "  See the flag list:            vis-agent --help")
      (when (some #(str/starts-with? % "unknown flag") errors)
        (commandline/stderr! "  Or make it the prompt text:   vis-agent -p -- <text>"))
      (exit-process! 2))
    (when (or help? (str/blank? prompt)) (print-run-usage!) (exit-process! 0))
    ;; Check the extension and tool lists before any provider spend: a typo is a usage error.
    ;; A saved session checks its tools against its own project when it applies them.
    (try (when (some? (:extensions opts)) (loop-env/check-extension-selection! (:extensions opts)))
         (when (and (some? (:tools opts)) (not (:session-id opts)))
           (loop-env/check-tool-selection! (:tools opts)))
         (catch clojure.lang.ExceptionInfo e
           (commandline/stderr! (str "vis-agent: " (ex-message e)))
           (exit-process! 2)))
    ;; Auto-promote to raw when stdout is NOT a TTY (piped/redirected).
    ;; Otherwise `vis-agent ... > out.txt` leaves bold/italic ANSI markers in
    ;; the file. Structured output flags (--json/--edn/--code) win, and an
    ;; explicit --raw stays raw. The trace-stream flags own their own
    ;; output path and are unaffected.
    (let [;; Check the schema before any provider spend: a broken schema is a usage error.
          schema-arg (when json-schema (read-json-schema-arg json-schema))
          _ (when (:error schema-arg) (print-json-schema-error! json? schema-arg) (exit-process! 2))
          structured-output? (or json? code? full-trace-stream? full-trace-json-stream?)
          effective-raw? (or raw? (and (not structured-output?) (not (trace-terminal?))))
          agent-def (agent {:name (or agent-name "cli")})
          trace-on-chunk (cond full-trace-json-stream? (make-full-trace-json-printer)
                               full-trace-stream? (make-pretty-trace-printer))
          run-opts (cond-> (dissoc opts
                             :prompt
                             :json?
                             :code?
                             :raw?
                             :full-trace-stream?
                             :full-trace-json-stream?
                             :compact?
                             :agent-name
                             :db
                             :toggles
                             :trajectory)
                     trace-on-chunk
                     (assoc :on-chunk trace-on-chunk)

                     schema-arg
                     (assoc :json-schema (:schema schema-arg))

                     db
                     (assoc :db
                       (config/resolve-db-spec
                         (if (= db ":memory") :memory {:backend :sqlite :path db}))))
          started-at-ms (util/now-ms)
          result (call-with-toggle-overrides (parse-toggle-overrides toggles)
                                             #(run! agent-def prompt run-opts))
          trajectory-error
          (when trajectory
            (try
              (trajectory/export!
                trajectory
                result
                (merge {:prompt prompt
                        :started-at-ms started-at-ms
                        :profile (run-profile opts)
                        :subagents (when (:persist? opts) (council-subagents (:session-id result)))}
                       (when (and (:persist? opts) (empty? (:trace result)))
                         (persisted-turn (:session-id result)))
                       (when (:persist? opts) (persisted-session (:session-id result)))))
              nil
              (catch Exception e (str "vis-agent: cannot write the trajectory: " (ex-message e)))))
          _ (some-> trajectory-error
                    commandline/stderr!)
          exit-code (cond-> (cli-result-exit-code result)
                      ;; A `--json-schema` run without a structured answer failed.
                      (and json-schema (not (contains? result :structured)))
                      (max 1)

                      trajectory-error
                      (max 1))
          trace-result (select-keys result
                                    [:session-id :content :trace :iteration-count :duration-ms
                                     :tokens :cost :confidence :status :error :type :eval
                                     :structured :schema-errors :structured-attempts])]

      (cond full-trace-json-stream? (print-full-trace-json-frame! :result trace-result)
            full-trace-stream?
            (do (tel/log! {:level :info :id ::cli-trace :data trace-result} "CLI trace result")
                (commandline/stdout!
                  (str "\n"
                       (trace-dim "└────────────────────────────────────────────────────────")))
                (commandline/stdout! (str "\n"
                                          (trace-title "◆" "final result")
                                          (pretty-block "summary"
                                                        (trace-final-summary-prose result))))
                (commandline/stdout! (str "\n" (trace-title "◆" "answer") "\n"))
                (commandline/stdout! (content/text-projection (result-content result)))
                (when (:error result)
                  (when-let [ex (:exception result)]
                    (commandline/stdout! "\nStack trace:")
                    (.printStackTrace ^Throwable ex ^java.io.PrintStream config/original-stdout))))
            json? (commandline/stdout! (result->json result))
            code?
            (let [blocks (->> (result-content result)
                              (keep #(when (= "code" (get % "type")) (get % "text")))
                              vec)]
              (cond (:error result) (commandline/stderr! (error/format-error (:error result)))
                    (empty? blocks)
                    (do (commandline/stderr!
                          "Error: --code expects at least one code content block; got prose only.")
                        (shutdown-agents)
                        (exit-process! 1))
                    :else (commandline/stdout! (str/join "\n\n" blocks))))
            json-schema (print-structured-result! result)
            (:error result) (commandline/stdout! (error/format-error (:error result)))
            :else (do (commandline/stdout! (content/text-projection (result-content result)))
                      (when (and (:duration-ms result) (not effective-raw?))
                        (commandline/stdout! (str "\n[" (fmt/format-meta-line result) "]")))))
      (shutdown-agents)
      (when (pos? (long exit-code)) (exit-process! exit-code)))))

(defn- cli-run!
  "Root one-shot run handler. Bind the configuration tiers that the flags choose
   before Vis reads any configuration."
  [parsed residual]
  (binding [sources/*config-sources*
            (try (sources/normalize-config-sources
                   (:sources (check-launch-options (parse-run-args residual) (System/getenv))))
                 ;; `run-one-shot!` reports the bad value.
                 (catch clojure.lang.ExceptionInfo _ nil))]
    (run-one-shot! parsed residual)))

;;; ── `vis-agent doctor` ────────────────────────────────────────────────────────

(defn- housekeeping-line
  [{:keys [kind label root age-days bytes is-purged]}]
  (str "  "
       (case kind
         :journal
         "journal "

         :sandbox
         "sandbox "

         :sandbox-temp
         "temp    "

         "?       ")
       (format "%-28s" (str (or label "?")))
       (format "%9s" (fmt/format-bytes (or bytes 0) " "))
       (when age-days (str "  " age-days "d"))
       (when (false? is-purged) "  (kept)")
       "\n      "
       root))

(defn- cli-doctor!
  "`vis-agent doctor` — cross-extension diagnostics, plus the housekeeping valve.

   Without flags it only REPORTS. `--purge` is the only thing that deletes,
   `--dry-run` turns it back into a listing, and `--days N` moves the staleness
   cutoff for both."
  [parsed _residual]
  (config/init-cli!)
  (let [db-spec
        (config/resolve-db-spec)

        ;; Housekeeping reads session rows. A bare spec has no connection, so
        ;; every row read answered nil, and live sandbox snapshots looked like
        ;; orphans.
        db-info
        (try (persistance/db-shared-connection! db-spec) (catch Throwable _ nil))

        days
        (get parsed "days")

        is-purge
        (boolean (get parsed "purge"))

        is-dry-run
        (boolean (get parsed "dry-run"))]

    (cond (not is-purge) (let [msgs (doctor/run-checks (cond-> {:db-info (or db-info db-spec)}
                                                         days
                                                         (assoc :housekeeping-days days)))]
                           (commandline/stdout! (doctor/format-output msgs))
                           (System/exit (int (doctor/exit-code msgs))))
          ;; Without rows every snapshot would look orphaned.
          (nil? db-info) (do (commandline/stderr! (str "vis-agent: cannot open the database "
                                                       (wire/json-str (:path db-spec))
                                                       "; nothing was purged."))
                             (System/exit 1))
          :else (let [{:keys [purged count bytes reclaimed-bytes] :as report}
                      (housekeeping/purge! {:db-info db-info :days days :is-dry-run is-dry-run})]
                  (commandline/stdout!
                    (if (zero? (long (or count 0)))
                      (str "Nothing untouched for over "
                           (:days report)
                           " days — session journals and sandbox snapshots are already tidy.")
                      (str (if is-dry-run "Would reclaim " "Reclaimed ")
                           count
                           (if (= 1 (long count)) " item, " " items, ")
                           (fmt/format-bytes (or (if is-dry-run bytes reclaimed-bytes) 0) " ")
                           " (untouched for over "
                           (:days report)
                           " days):\n"
                           (str/join "\n" (map housekeeping-line purged))
                           (when is-dry-run "\n\nRe-run without --dry-run to reclaim."))))
                  (System/exit 0)))))

;;; ── `vis-agent extension` ───────────────────────────────────────────────────────────

(defn- package-runtime!
  []
  (runtime-activation/activate-boot-catalog!)
  (let [id (config/effective-runtime)]
    (extension-install/check-runtime! id)
    id))

(defn- cli-extensions!
  [_parsed _residual]
  (let [runtime (package-runtime!)
        rows (into []
                   (mapcat (fn [{:keys [scope directory]}]
                             (map #(assoc % "scope" scope)
                                  (extension-install/installed runtime (io/file directory)))))
                   (config/extension-package-scopes))]
    (if (seq rows)
      (doseq [row rows]
        (commandline/stdout! (str (get row "scope") "  " (get row "name") "  " (get row "version"))))
      (commandline/stdout! (str "No packages installed for " runtime ".")))
    rows))

;;; ── `vis-agent python` — standalone CPython interpreter ────────────────────────
;;
;; Expose JUST the embedded CPython -- the packages `pip` put in
;; `~/.vis/python/packages` or the project's environment -- with NO agent tool
;; bindings. Programs run as `__main__` with CPython's streams, tracebacks and
;; exit codes, so scripts that call `python -c ...` can call `vis-agent python`.
;; Behaves identically under the JVM and the native image: both drive the same
;; `env/*` machinery.

(defn- python-cli-project-environment
  "Select a project before interpreter startup; shared tools opt out explicitly."
  [cwd environment shared?]
  (when-not shared?
    (let [configured
          (not-empty (get environment "UV_PROJECT_ENVIRONMENT"))

          path
          (io/file (or configured ".venv"))

          venv
          (if (.isAbsolute path) path (io/file cwd path))]

      (when (or configured (.exists venv) (.isFile (io/file cwd "pyproject.toml")))
        (.getCanonicalPath venv)))))

(def ^:private python-cli-install-scheme-src
  "Guest function `__vis_install_scheme__(name, paths)`: make `paths` the place where the pip
   of the interpreter installs. pip takes its install paths from the interpreter. Without a
   scheme they name the site-packages of the runtime itself: a runtime update replaces that
   directory, and the install is in no environment. A custom prefix, such as `pip --prefix`
   or the build environment of pip, keeps the layout of CPython."
  (str
    "def __vis_install_scheme__(name, paths):\n" "    import sysconfig\n"
    "    own = sysconfig.__dict__.setdefault('_vis_install_scheme', {\n"
    "        'preferred': sysconfig.get_preferred_scheme, 'paths': sysconfig.get_paths})\n"
    "    preferred, get_paths = own['preferred'], own['paths']\n"
    "    scheme = dict(sysconfig._INSTALL_SCHEMES[sysconfig.get_default_scheme()])\n"
    "    scheme.update(paths)\n" "    sysconfig._INSTALL_SCHEMES[name] = scheme\n"
    "    def paths_of(scheme=None, vars=None, expand=True):\n" "        if scheme is None:\n"
    "            scheme = sysconfig.get_default_scheme()\n"
    "        if scheme == name and vars and 'base' in vars:\n"
    "            scheme = preferred('prefix')\n" "        return get_paths(scheme, vars, expand)\n"
    "    sysconfig.get_preferred_scheme = lambda key: name if key == 'prefix' else preferred(key)\n"
    "    sysconfig.get_paths = paths_of\n"))

(defn- activate-python-cli-environment!
  "Load an existing uv environment after confinement, without syncing or granting paths.
   Resolve UV_PROJECT_ENVIRONMENT relative to cwd; otherwise use cwd/.venv. pip installs into
   that environment, and `sys.executable` is its interpreter, so a child process imports the
   same packages."
  [ctx cwd environment]
  (pyrt/exec!
    ctx
    (str
      python-cli-install-scheme-src
      "def __vis_activate_cli_environment__(cwd, configured):\n"
      "    import os, sys, sysconfig\n"
      "    from pathlib import Path\n"
      "    import package_paths\n"
      "    venv = Path(configured or '.venv')\n"
      "    if not venv.is_absolute():\n"
      "        venv = Path(cwd) / venv\n"
      "    base = dict.fromkeys(\n"
      "        ('base', 'platbase', 'installed_base', 'installed_platbase'), str(venv))\n"
      "    paths = {name: sysconfig.get_path(name, vars=base) for name in (\n"
      "        'purelib', 'platlib', 'scripts', 'data', 'include', 'platinclude')}\n"
      "    sites = list(dict.fromkeys((paths['purelib'], paths['platlib'])))\n"
      "    if not any(Path(path).is_dir() for path in sites):\n"
      "        raise RuntimeError(\n"
      "            f'Project environment {venv} has no site-packages for embedded Python '\n"
      "            f'{sys.version_info.major}.{sys.version_info.minor}. '\n"
      "            'Run vis-agent python uv sync --python with a compatible interpreter, or use '\n"
      "            'vis-agent python uv run --no-sync python to run its own interpreter.')\n"
      "    before = list(sys.path)\n"
      "    for path in sites:\n"
      "        if Path(path).is_dir():\n"
      "            package_paths.refresh(path)\n"
      "    added = [path for path in sys.path if path not in before]\n"
      "    sys.path[:] = added + before\n"
      "    __vis_install_scheme__('vis_project', paths)\n"
      "    python = os.path.join(paths['scripts'], 'python')\n"
      "    if os.access(python, os.X_OK):\n"
      "        sys.executable = python\n"
      "try:\n"
      "    __vis_activate_cli_environment__("
      (env/py-json-literal cwd)
      ", "
      (env/py-json-literal (get environment "UV_PROJECT_ENVIRONMENT"))
      ")\n"
      "finally:\n"
      "    del __vis_activate_cli_environment__, __vis_install_scheme__\n")))

(def ^:private python-cli-shared-scheme-src
  "Guest function `__vis_share_installs__(packages)`: make shared `packages` the place where
   pip installs. The paths are those of `uv pip install --target`."
  (str python-cli-install-scheme-src
       "def __vis_share_installs__(packages):\n"
       "    import os\n" "    __vis_install_scheme__('vis_shared', dict(\n"
       "        purelib=packages, platlib=packages, data=packages,\n"
       "        scripts=os.path.join(packages, 'bin'),\n"
       "        include=os.path.join(packages, 'include'),\n"
       "        platinclude=os.path.join(packages, 'include')))\n"))

(defn- share-python-cli-installs!
  "Make shared `packages` the place where this interpreter and its child processes install
   and import packages. `sys.executable` of the runtime starts a CPython that knows only the
   runtime. This makes `packages` an environment: `pyvenv.cfg`, a link to that CPython in
   `.python`, and a site module that adds `packages` and the install paths at each start.
   `sys.executable` becomes that link. CPython reads the `pyvenv.cfg` of the directory above
   its link, so its prefix is `packages` and its pip replaces and removes the packages there:
   pip changes no package outside its prefix. The link is not in `bin`, where the console
   scripts are: that directory can be on PATH. When `packages` is read-only and has no such
   environment, `sys.executable` stays as it is."
  [ctx packages]
  (pyrt/exec!
    ctx
    (str
      python-cli-shared-scheme-src
      "def __vis_share_python__(packages, module):\n"
      "    import os, sys, sysconfig\n"
      "    site = sysconfig.get_path('purelib', vars={'base': packages, 'platbase': packages})\n"
      "    python = os.path.join(packages, '.python', 'python3')\n"
      "    def current(path, link):\n"
      "        try:\n"
      "            if link:\n"
      "                return os.readlink(path)\n"
      "            with open(path, encoding='utf-8') as file:\n"
      "                return file.read()\n"
      "        except OSError:\n"
      "            return None\n"
      "    def put(path, value, link=False):\n"
      "        if current(path, link) == value:\n"
      "            return\n"
      "        os.makedirs(os.path.dirname(path), exist_ok=True)\n"
      "        scratch = f'{path}.{os.getpid()}.new'\n"
      "        if os.path.lexists(scratch):\n"
      "            os.unlink(scratch)\n"
      "        if link:\n"
      "            os.symlink(value, scratch)\n"
      "        else:\n"
      "            with open(scratch, 'w', encoding='utf-8') as file:\n"
      "                file.write(value)\n"
      "        os.replace(scratch, path)\n"
      "    try:\n"
      "        put(os.path.join(packages, 'pyvenv.cfg'),\n"
      "            f'home = {os.path.dirname(sys._base_executable)}\\n'\n"
      "            'include-system-site-packages = true\\n')\n"
      "        put(os.path.join(site, '_vis_shared_packages.py'), module)\n"
      "        put(os.path.join(site, '_vis_shared_packages.pth'), 'import _vis_shared_packages\\n')\n"
      "        put(python, sys._base_executable, link=True)\n"
      "    except OSError:\n"
      "        return\n"
      "    sys.executable = python\n"
      "try:\n"
      "    __vis_share_installs__("
      (env/py-json-literal packages)
      ")\n"
      "    __vis_share_python__("
      (env/py-json-literal packages)
      ", "
      (env/py-json-literal (str python-cli-shared-scheme-src
                                "import site\n"
                                "site.addsitedir("
                                (env/py-json-literal packages)
                                ")\n"
                                "__vis_share_installs__("
                                (env/py-json-literal packages)
                                ")\n"))
      ")\n"
      "finally:\n"
      "    del __vis_share_installs__, __vis_share_python__, __vis_install_scheme__\n")))

(defn- python-cli-context
  "Build a fresh standalone Python sandbox for `vis-agent python`: the same
   interpreter the agent runs, filesystem rooted at the current working
   directory, network enabled unless `network?` is false. No tool bindings --
   just the interpreter and its host-call doors.

   Unlike the agent sandbox this is a HUMAN-run interpreter, so it gets
   real-`python` niceties: `argv` is bound to `sys.argv`; `env` is merged
   into `os.environ`; and `sys.path` starts with the invocation directory
   (except for FILE, whose directory the runner inserts), followed by
   `PYTHONPATH`, configured `python.source_paths`, and any `src`-layout roots
   declared by the project's packaging metadata. An existing cwd/.venv (or
   UV_PROJECT_ENVIRONMENT) supplies installed packages and editable hooks, without
   shared packages. A pyproject.toml without an environment reports a sync error.
   Without a project environment the interpreter imports shared packages. pip installs into
   the environment in use, and `sys.executable` starts a CPython that imports the same
   packages. `shared?` skips project activation and inferred/configured source roots. The
   process stdin is wired to guest `sys.stdin`, so it works alongside `-c`/FILE.
   Merged `python.tls_strict` applies as in workers and sets `VIS_PYTHON_TLS_STRICT`."
  [{:keys [network? argv env shared? mode]}]
  (let [cwd
        (.getCanonicalPath (io/file (System/getProperty "user.dir")))

        ;; #383: this interpreter runs in the CLI process, so it gets the policy after startup.
        tls-strict?
        (python-runtime/tls-strict?)

        project-environment
        (python-cli-project-environment cwd env shared?)

        _
        (env/ensure-interpreter! {:packages (when-not project-environment (pyrt/packages-dir))})

        {:keys [python-context]}
        (env/create-python-context {}
                                   (fn []
                                     [cwd])
                                   {:enabled? (boolean network?)}
                                   System/in)]

    ;; The CLI owns a real terminal: prompts must reach it before input() blocks.
    ;; Agent contexts keep the default captured-output callback.
    (python-host/install-sync-tools! python-context
                                     {"__vis_capture_stdout__" commandline/write-stdout!})
    ;; Bind an empty standing `ctx` dict so the async runtime has it available.
    (env/bind-ctx! python-context {})
    ;; Forward script argv + (by default) the caller's env — real-python CLI
    ;; semantics, distinct from the scrubbed agent sandbox.
    (env/seed-cli-runtime! python-context
                           {:argv argv :env (assoc env "VIS_PYTHON_TLS_STRICT" (str tls-strict?))})
    ;; The source launcher changes OS cwd to resolve deps, preserving the caller
    ;; in user.dir. Python and relative script reads must use that caller too.
    ;; #110: guest stderr stays the terminal's descriptor 2, not the block output.
    (try (pyrt/exec! python-context
                     (str "import os\nos.chdir(" (env/py-json-literal cwd)
                          ")\n" "__vis_keep_stderr__ = True\n"))
         (pyrt/exec!
           python-context
           (str "import tls_policy\ntls_policy.configure(" (if tls-strict? "True" "False") ")\n"))
         (if project-environment
           (activate-python-cli-environment! python-context
                                             cwd
                                             {"UV_PROJECT_ENVIRONMENT" project-environment})
           (share-python-cli-installs! python-context (pyrt/packages-dir)))
         (catch Throwable t (env/dispose-python-context! python-context) (throw t)))
    ;; The interpreter receives the environment after startup, so PYTHONPATH
    ;; needs the same explicit sys.path setup a process launch would perform.
    ;; -m/-c start with cwd, while FILE starts with its own directory in runpy;
    ;; explicit entries follow, then configured and inferred project roots.
    (let [explicit
          (remove str/blank? (str/split (or (get env "PYTHONPATH") "") path-separator-pattern))

          roots
          (distinct (concat (when-not (= :file mode) [cwd])
                            explicit
                            (when-not shared? (pyproj/import-roots python-context cwd))))]

      (when (seq roots)
        (pyrt/exec! python-context
                    (str "import sys\n" "sys.path[:0] = " (env/py-json-literal (vec roots)) "\n"))))
    python-context))

(defn- run-python-source!
  "Evaluate one Python source block in `ctx`, streaming printed output as it is
   written. Returns the process exit code (0 ok, 1 on a raised error). A bare
   trailing expression is never echoed."
  [ctx code]
  (let [{:keys [error]} (env/run-python-block ctx code)]
    (if error (do (commandline/stdout! (or (:message error) (wire/json-str error))) 1) 0)))

(defn- python-repl!
  "Minimal interactive REPL over one persistent standalone sandbox `ctx`.
   Reads a whole block (terminated by a blank line, so multi-line defs work),
   evaluates it, and prints captured stdout. Ctrl-D / EOF quits."
  [ctx]
  (commandline/stdout! (str
                         "vis-agent python -- embedded Python sandbox (no tools). "
                         "Blank line runs the block; use print(...) to see output; Ctrl-D quits."))
  (let [reader (java.io.BufferedReader. (java.io.InputStreamReader. System/in))]
    (loop []

      (commandline/write-stdout! ">>> ")
      (let [buf (StringBuilder.)
            eof? (loop []

                   (let [line (.readLine reader)]
                     (cond (nil? line) true
                           (str/blank? line) false
                           :else (do (.append buf line)
                                     (.append buf "\n")
                                     (commandline/write-stdout! "... ")
                                     (recur)))))
            code (str/trim (.toString buf))]

        (when (seq code) (run-python-source! ctx code))
        (if eof? (commandline/stdout! "") (recur))))))

(defn- python-cli-env-overrides->map
  "Turn `--env` values (`\"K=V\"`, or a bare `\"K\"`) into a `{key value}` map.
   A bare key with no `=` maps to an empty string."
  [overrides]
  (reduce (fn [m kv]
            (if-let [i (str/index-of kv "=")]
              (assoc m (subs kv 0 i) (subs kv (inc (long i))))
              (assoc m kv "")))
          {}
          overrides))

(defn- python-program-plan
  "Given the args from the program selector onward, return the run plan:
   `-c CODE …` → `{:mode :code :code CODE :argv [\"-c\" …trailing]}`,
   `-m MOD …`  → `{:mode :module :module MOD :argv [MOD …trailing]}`,
   `- …`       → `{:mode :stdin :argv [\"-\" …trailing]}`,
   `FILE …`    → `{:mode :file :file FILE :argv [FILE …trailing]}`.
   Trailing tokens ride into `argv` verbatim (CPython semantics; for `-m` the
   module name takes the `argv[0]` slot, as CPython puts the module there).
   With `uv?`, a first token `uv` selects bundled uv: `{:mode :uv :argv […trailing]}`."
  [prog uv?]
  (cond (= "-c" (first prog)) {:mode :code :code (second prog) :argv (into ["-c"] (drop 2 prog))}
        (= "-m" (first prog))
        {:mode :module :module (second prog) :argv (into [(or (second prog) "-m")] (drop 2 prog))}
        (and uv? (= "uv" (first prog))) {:mode :uv :argv (vec (rest prog))}
        (= "-" (first prog)) {:mode :stdin :argv (vec prog)}
        :else {:mode :file :file (first prog) :argv (vec prog)}))

(defn- parse-python-cli-args
  "Parse `vis-agent python` residual args into a runtime plan. Leading options
   (`--shared`, `--no-network`, `--no-env`, `--env K=V`, and an explicit `--`) are
   consumed until the program selector (`-c`, `-m`, `-`, or a FILE); everything
   from the selector on is the program plus its verbatim script `argv`
   (mirrors CPython: trailing args land in `sys.argv`, flags included).
   `-V`/`--version` before the selector reports the version, as in CPython.
   After an explicit `--`, a FILE with the name `uv` is that file and not bundled uv.
   With no selector the mode is `:interactive` (REPL on a TTY, else stdin)."
  [residual]
  (loop [network?
         true

         inherit-env?
         true

         env-overrides
         []

         shared?
         false

         args
         (vec residual)]

    (let [a
          (first args)

          base
          {:network? network?
           :inherit-env? inherit-env?
           :env-overrides env-overrides
           :shared? shared?}]

      (cond (nil? a) (assoc base
                       :mode :interactive
                       :argv [])
            (contains? #{"-V" "--version"} a) (assoc base
                                                :mode :version
                                                :argv [])
            (= a "--shared") (recur network? inherit-env? env-overrides true (subvec args 1))
            (= a "--no-network") (recur false inherit-env? env-overrides shared? (subvec args 1))
            (= a "--no-env") (recur network? false env-overrides shared? (subvec args 1))
            (= a "--env") (recur network?
                                 inherit-env?
                                 (cond-> env-overrides
                                   (some? (second args))
                                   (conj (second args)))
                                 shared?
                                 (subvec args (min (count args) 2)))
            (str/starts-with? a "--env=")
            (recur network? inherit-env? (conj env-overrides (subs a 6)) shared? (subvec args 1))
            :else (let [prog (if (= a "--") (subvec args 1) args)]
                    (merge base
                           (if (empty? prog)
                             {:mode :interactive :argv []}
                             (python-program-plan prog (not= a "--")))))))))

(def ^:private python-cli-runner-src
  "Guest runner for `vis-agent python` programs. `-c`, stdin, FILE and `-m` run
   as `__main__` with CPython's streams, tracebacks and exit status, which the
   runner records for the host."
  (slurp (io/resource "vis-python/module_runner.py")))

(defn- python-cli-exit-code
  "The exit code the guest runner recorded, or 0 when it recorded none.

   A block answers with what it PRINTED and nothing else, so the code the
   process owes is left in the session and read back here."
  [ctx]
  (try (let [v (json/read-json (pyrt/run ctx "globals().get('__vis_cli_exit__')") :key-fn identity)]
         (if (integer? v) (int v) 0))
       (catch Throwable _ 0)))

(defn- run-python-program!
  "Call guest `runner` with `args` to run a program as `__main__`, streaming its
   output to the terminal, and return the exit code the program set."
  [ctx runner & args]
  (let [code
        (str python-cli-runner-src
             "\n"
             runner
             "("
             (str/join ", " (map env/py-json-literal args))
             ")\n")

        ;; Programs own their event loop; do not wrap runpy in the tool coroutine.
        {:keys [error]}
        (json/read-json (pyrt/run ctx
                                  (str "__import__('vis_runtime').run_sync_block("
                                       (env/py-json-literal code)
                                       ", globals())"))
                        :key-fn
                        keyword)]

    (if error (do (commandline/stderr! error) 1) (python-cli-exit-code ctx))))

(defn- finish-python-cli!
  "Finish Python as CPython does at process exit: wait for non-daemon threads, then
   run `atexit` handlers. The interpreter then refuses new thread-pool work, so only
   a process about to exit calls this."
  [ctx]
  (try (pyrt/exec! ctx (str python-cli-runner-src "\n__vis_shutdown__()\n"))
       (catch Throwable t (commandline/stderr! (or (.getMessage t) (str t))))))

(def ^:private pip-flag
  "The general options of pip that take no value. pip also takes other options, shortened
   options and hidden names, so each other option can take the next argument as its value."
  #"-[hvVq]+|--(help|debug|isolated|require-virtualenv|verbose|version|quiet|no-input|no-proxy-env|no-cache-dir|disable-pip-version-check|no-color)")

(defn- pip-command-candidates
  "Each argument list in the `args` of pip that can start with the command of pip. The
   argument after an option that can take a value is that value or the command, so both
   readings count."
  [args]
  (loop [args
         (seq args)

         option
         nil

         found
         []]

    (let [arg (first args)]
      (cond (nil? arg) found
            (str/starts-with? arg "-") (recur (next args) arg found)
            (or (nil? option) (str/includes? option "=") (re-matches pip-flag option)) (conj found
                                                                                             args)
            :else (recur (next args) nil (conj found args))))))

(defn- pip-changes-itself?
  "True when `argv` of `-m pip` installs or uninstalls pip by its name or from a pip archive.
   The Python runtime of Vis owns its pip, and the sandbox installs packages with it. pip in
   this interpreter would delete that copy and install the new one in another directory.
   A requirements file or a source directory that names pip is not seen."
  [argv]
  (boolean
    (and (= "pip" (first argv))
         (some
           (fn [[command & targets]]
             (and
               (contains? #{"install" "uninstall"} command)
               (some
                 #(re-matches
                    #"(?i)pip(\[.*\])?\s*([<>=!~@;].*)?|(.*[/\\])?pip-\d[^/\\]*\.(whl|tar\.gz|zip)"
                    %)
                 targets)))
           (pip-command-candidates (rest argv))))))

(defn- run-python-module!
  "Run MODULE as `__main__` in `ctx`, returning its exit code."
  [ctx module]
  (if (str/blank? module)
    (do (commandline/stderr! "vis-agent python -m requires a MODULE argument.") 2)
    (run-python-program! ctx "__vis_run_module__" module)))

(defn- run-python-file!
  "Run FILE as `__main__` in `ctx`, returning its exit code."
  [ctx file]
  (run-python-program! ctx "__vis_run_file__" file))

(defn- run-python-cli!
  "`vis-agent python` -- run the embedded CPython without tool bindings. Modes:
   `-c CODE` (run a string), `-m MODULE`, `FILE.py`, `-` or piped stdin, an
   interactive REPL on a bare TTY, and `-V`/`--version`. Programs run as
   `__main__` with CPython's streams, tracebacks and exit codes; trailing args
   after the program selector become `sys.argv`. `--no-network` disables sandbox
   network; the caller's environment is inherited into `os.environ` by default
   (`--no-env` scrubs it, `--env K=V` sets/overrides one var). `--shared` selects
   Vis's shared packages instead of the current project's environment.
   Return the exit code of the plan from `parse-python-cli-args`."
  [{:keys [network? inherit-env? env-overrides shared? mode code file module argv]}]
  (let [env
        (merge (if inherit-env? (into {} (System/getenv)) {})
               (python-cli-env-overrides->map env-overrides))

        ctx
        (when-not (= :uv mode)
          ;; The version belongs to the interpreter; skip project activation for it.
          (python-cli-context {:network? network?
                               :argv argv
                               :env env
                               :shared? (or shared? (= :version mode))
                               :mode mode}))

        exit
        (case mode
          :uv
          (try (when (or (not network?) (not inherit-env?) (seq env-overrides))
                 (throw (ex-info
                          "Python sandbox options do not apply to uv; put uv directly after python"
                          {})))
               ;; A shared `uv run` runs its command here, in the embedded Python.
               (python-runtime/uv-command! argv
                                           {:shared? shared?
                                            :python! #(run-python-cli! (parse-python-cli-args
                                                                         (into ["--shared"] %)))})
               (catch Throwable t (commandline/stderr! (.getMessage t)) 1))

          :code
          (if code
            (run-python-program! ctx "__vis_run_code__" code "<string>" true)
            (do (commandline/stderr! "vis-agent python -c requires a CODE argument.") 2))

          :stdin
          (run-python-program! ctx "__vis_run_code__" (slurp System/in) "<stdin>")

          :file
          (let [f (io/file file)]
            (if (.isFile f)
              (run-python-file! ctx file)
              (do (commandline/stderr! (if (str/starts-with? file "-")
                                         (str "vis-agent python does not take the Python option "
                                              file
                                              ". It takes -c CODE, -m MODULE, FILE, - and -V.")
                                         (str "vis-agent python: no such file: " file)))
                  2)))

          :module
          (if (pip-changes-itself? argv)
            (do (commandline/stderr! (str "pip is part of the Python runtime of Vis. "
                                          "A Vis update replaces it; vis-agent python does not."))
                1)
            (run-python-module! ctx module))

          :interactive
          (if (some? (System/console))
            (do (python-repl! ctx) 0)
            (run-python-program! ctx "__vis_run_code__" (slurp System/in) "<stdin>"))

          :version
          (do (commandline/stdout!
                (str "Python "
                     (json/read-json (pyrt/run ctx "__import__('platform').python_version()"))))
              0))]

    (when ctx (finish-python-cli! ctx))
    exit))

(defn- cli-python!
  "Run `vis-agent python` with its `residual` arguments, then exit the process."
  [_parsed residual]
  (config/init-cli!)
  (let [exit (run-python-cli! (parse-python-cli-args residual))]
    (shutdown-agents)
    (System/exit exit)))

;;; ── Top-level binary built-ins (registry/register-cmd! direct) ─────────
;;
;; These are the binary's own parent commands. They live at the top of the command
;; tree and bypass extension-contributed CLI registration.

(doseq
  [spec
   [{:cmd/name "set"
     :cmd/doc "Read or change Vis settings."
     :cmd/subcommands #(registry/registered-under ["set"])}
    {:cmd/name "runtime"
     :cmd/parent ["set"]
     :cmd/doc "Read or change the runtime for new sessions."
     :cmd/usage "vis-agent set runtime [ID]"
     :cmd/args [{:name "id" :kind :positional :type :string :doc "An installed runtime ID."}]
     :cmd/run-fn (fn [{:strs [id]} _]
                   (if id
                     (do (contract-config/assert-runtime-id! id)
                         (config/update-machine-config! #(assoc % "runtime" id) :cli)
                         (commandline/stdout! id))
                     (let [{:keys [id source]} (config/runtime-setting)]
                       (commandline/stdout! (str id " (" (name source) ")")))))}
    {:cmd/name "stdio"
     :cmd/doc "Serve a Python SDK-owned local engine over stdin/stdout without HTTP."
     :cmd/usage "vis-agent stdio"
     :cmd/extra-sections
     [{:title "USE FROM PYTHON"
       :body (str/join
               "\n"
               ["  Agent() and Client.stdio() start this command for you, select a private"
                "  session database, and stop the process when their context closes." ""
                "  from blockether.vis import Agent" "  with Agent(project=\".\") as agent:"
                "      print(agent.run(\"Summarize this project\")[\"status\"])" ""
                "  Install the Python SDK and a compatible Vis executable separately."
                "  A task can incur provider charges and access project files." ""])}
      {:title "DIRECT USE"
       :body (str/join
               "\n"
               ["  Set VIS_DB_PATH to an isolated, writable SQLite file path first."
                "  This command reads NDJSON requests from stdin and writes a protocol"
                "  handshake and NDJSON replies to stdout. Keep stdout free of other output."
                "  It exits on stdin EOF and neither starts nor stops an HTTP gateway."
                "  It is not an interactive shell or an MCP stdio server." ""])}
      {:title "DOCUMENTATION"
       :body "  https://vis.blockether.com/python-sdk.html#let-your-program-own-a-private-agent"}]
     :cmd/run-fn
     (fn [_ _]
       (config/init-cli!)
       (when (str/blank? (System/getenv "VIS_DB_PATH"))
         (throw
           (ex-info
             "stdio requires VIS_DB_PATH; use Agent() or Client.stdio() from the Python SDK"
             {:vis/user-error true})))
       (try (gateway-stdio/serve!
              (java.io.BufferedReader.
                (java.io.InputStreamReader. System/in java.nio.charset.StandardCharsets/UTF_8))
              (java.io.OutputStreamWriter. config/original-stdout
                                           java.nio.charset.StandardCharsets/UTF_8)
              (gateway-server/local-handler))
            (finally (doseq [sid (gateway-state/session-ids)]
                       (gateway-state/release-session! sid))
                     (shutdown-agents))))} provider-cli/command session-cli/command
    workspace-cli/command automation-cli/command
    {:cmd/name "doctor"
     :cmd/doc "Run cross-extension diagnostics, and reclaim stale session journals."
     :cmd/usage "vis-agent doctor [--purge] [--dry-run] [--days N]"
     :cmd/args [{:name "purge"
                 :kind :flag
                 :type :boolean
                 :doc "Delete the stale session journals and sandbox snapshots the report lists."}
                {:name "dry-run"
                 :kind :flag
                 :type :boolean
                 :doc "With --purge, list exactly what would be deleted and delete nothing."}
                {:name "days" :kind :flag :type :int :doc "Staleness cutoff in days (default 14)."}]
     :cmd/examples ["vis-agent doctor" "vis-agent doctor --purge --dry-run"
                    "vis-agent doctor --purge --days 30"]
     :cmd/run-fn cli-doctor!} speech-cli/command decisions-cli/command
    {:cmd/name "extension"
     :cmd/doc "Inspect or run an extension-contributed CLI command."
     :cmd/usage "vis-agent extension <list|install|sync|versions|update|rollback|...> [args...]"
     :cmd/subcommands #(registry/registered-under ["extension"])} gateway-cli/command
    gateway-cli/web-command mcp-cli/command
    {:cmd/name "python"
     :cmd/doc
     "Run embedded Python, or pass commands unchanged to bundled uv: vis-agent python uv [ARGS...]"
     :cmd/usage "vis-agent python [OPTS] [-V | -c CODE | -m MODULE | FILE.py | -] [ARG...]"
     :cmd/examples
     ["vis-agent python --shared -c \"import requests; print(requests.__version__)\""
      "vis-agent python --shared -m pip install requests   # shared sandbox packages"
      "vis-agent python --shared uv sync --all-groups --all-extras   # shared project dependencies"
      "vis-agent python --shared uv add requests   # add to the project, install in shared packages"
      "vis-agent python --shared uv run pytest tests/ -q   # run in embedded Python, shared packages"
      "vis-agent python uv sync --project ./einmal --locked   # prepare extension dependencies"
      "vis-agent python -m pytest tests/ -q   # module run as __main__"
      "vis-agent python -m pytest tests/   # src layout inferred from project metadata"
      "PYTHONPATH=extra vis-agent python -m pytest tests/   # merged with inferred roots"
      "vis-agent python script.py --flag foo   # ARGs land in sys.argv"
      "vis-agent python -c \"import os; print(os.environ['HOME'])\"   # env inherited"
      "vis-agent python --no-env -c \"import os; print(dict(os.environ))\"   # scrubbed"
      "vis-agent python --env FOO=bar -c \"import os; print(os.environ['FOO'])\""
      "vis-agent python -c \"import sys; sys.exit(3)\"   # exit status 3, as with python"
      "vis-agent python --version" "echo 'print(1 + 1)' | vis-agent python"
      "vis-agent python   # interactive REPL"]
     :cmd/owns-tty? true
     :cmd/raw-args? true
     :cmd/run-fn cli-python!}]]
  (registry/register-cmd! spec))

;;; ── Domain-owned subcommands ──────────────────────────────────────────────────

(doseq [spec (concat automation-cli/subcommands
                     gateway-cli/subcommands
                     mcp-cli/subcommands
                     provider-cli/subcommands
                     session-cli/subcommands
                     workspace-cli/subcommands)]
  (registry/register-cmd! spec))

;;; ── `vis-agent extension` subcommand (host-owned canonical) ─────────────────────────

(defn- package-directory [project?]
  (extension-install/directory (if project? :project :global)))



(defn- print-package-result
  [action result]
  (commandline/stdout! (str action
                            " " (or (get result "repository") (get result "name"))
                            "@" (get result "version")
                            " (" (get result "mode")
                            "). " (get result "next")))
  result)

(registry/register-cmd! {:cmd/name "list"
                         :cmd/parent ["extension"]
                         :cmd/internal? true
                         :cmd/doc "List packages installed for the selected runtime."
                         :cmd/usage "vis-agent extension list"
                         :cmd/run-fn cli-extensions!})

(registry/register-cmd!
  {:cmd/name "install"
   :cmd/parent ["extension"]
   :cmd/internal? true
   :cmd/doc "Install an approved release, a reviewed commit or a local extension for the selected runtime."
   :cmd/usage
   "vis-agent extension install SOURCE --trust [--save] [--subdirectory PATH] [--version VERSION | --revision SHA] [--project | --global]"
   :cmd/args
   [{:name "source"
     :kind :positional
     :type :string
     :required true
     :doc "Catalog identifier owner/repository[/folder], HTTPS URL, vis-extension.json or directory. Start a local relative path with ./"}
    {:name "trust"
     :kind :flag
     :type :boolean
     :doc "Allow this package and its build backend to run with your permissions."}
    {:name "subdirectory"
     :kind :flag
     :type :string
     :doc "Project folder when the source names the repository only; defaults to its root."}
    {:name "revision"
     :kind :flag
     :type :string
     :doc "Reviewed full Git commit SHA for a GitHub install."}
    {:name "version"
     :kind :flag
     :type :string
     :doc "Approved release version; defaults to the latest approved stable release."}
    {:name "project" :kind :flag :type :boolean :doc "Install for this project only."}
    {:name "global" :kind :flag :type :boolean :doc "Install for all projects (the default)."}
    {:name "save"
     :kind :flag
     :type :boolean
     :doc "Save the installed package in configuration for extension sync."}]
   :cmd/run-fn (fn [{:strs [source trust subdirectory revision version project global save]} _]
                 (when (and project global)
                   (throw (ex-info "Choose --project or --global, not both"
                                   {:vis/user-error true})))
                 (print-package-result "Installed"
                                       (extension-install/install!
                                         {:source source :scope (if project :project :global)
                                          :runtime (package-runtime!) :trust trust
                                          :subdirectory subdirectory :revision revision :version version
                                          :save (boolean save)})))})

(registry/register-cmd!
  {:cmd/name "remove"
   :cmd/parent ["extension"]
   :cmd/internal? true
   :cmd/doc "Remove the active package link for the selected runtime. Keep its source and declaration."
   :cmd/usage "vis-agent extension remove NAME [--project | --global]"
   :cmd/args [{:name "name" :kind :positional :type :string :required true
               :doc "Installed extension name."}
              {:name "project" :kind :flag :type :boolean :doc "Remove only the project installation."}
              {:name "global" :kind :flag :type :boolean :doc "Remove only the global installation (default)."}]
   :cmd/run-fn (fn [{:strs [name project global]} _]
                 (when (and project global)
                   (throw (ex-info "Choose --project or --global, not both" {:vis/user-error true})))
                 (let [id (package-runtime!)
                       directory (package-directory project)]
                   (print-package-result "Removed"
                                         (if (extension-install/legacy-runtime? id)
                                           (python-extensions/remove-package! name {:directory directory})
                                           (extension-install/remove! id name directory)))))})

(registry/register-cmd!
  {:cmd/name "sync"
   :cmd/parent ["extension"]
   :cmd/internal? true
   :cmd/doc
   "Reconcile global and project YAML packages; reuse pinned sources and ready environments."
   :cmd/usage
   "vis-agent extension sync --trust [--project | --global] [--refresh] [--prune] [--dry-run]"
   :cmd/args
   [{:name "trust"
     :kind :flag
     :type :boolean
     :doc "Allow reviewed packages and their build backends to run."}
    {:name "project" :kind :flag :type :boolean :doc "Sync only this project's declarations."}
    {:name "global" :kind :flag :type :boolean :doc "Sync only global declarations."}
    {:name "refresh"
     :kind :flag
     :type :boolean
     :doc "Recheck approved releases for unpinned declarations."}
    {:name "prune"
     :kind :flag
     :type :boolean
     :doc
     "Unlink packages that sync owns when they are not in configuration. Keep the local source."}
    {:name "dry-run"
     :kind :flag
     :type :boolean
     :doc "Show source actions without network, writes or dependency preparation."}]
   :cmd/run-fn
   (fn [{:strs [trust project global refresh prune dry-run]} _]
     (let [started
           (System/nanoTime)

           id (package-runtime!)
           opts {:trust trust :project project :global global :refresh refresh :prune prune :dry-run dry-run}
           results (if (extension-install/legacy-runtime? id)
                     (python-extensions/sync-packages! opts)
                     (extension-install/sync! id opts))

           failed
           (count (filter #(= "failed" (get % "status")) results))]

       (doseq [result results]
         (commandline/stdout! (str (get result "scope")
                                   "  "
                                   (get result "name")
                                   "  "
                                   (get result "status")
                                   (when-let [version (get result "version")]
                                     (str "  " version))
                                   (when-let [error (get result "error")]
                                     (str " — " error)))))
       (commandline/stdout!
         (str "Synced " (count (remove #(contains? #{"pruned" "would-prune"} (get % "status"))
                                 results))
              " package(s) in " (quot (- (System/nanoTime) started) 1000000)
              " ms; " failed
              " failed." (when-not dry-run
                           " Run /reload to use prepared extensions in existing sessions.")))
       (when (pos? failed)
         (throw (ex-info "Extension sync did not complete for every package"
                         {:vis/user-error true :failed failed})))
       results))})

(registry/register-cmd!
  {:cmd/name "versions"
   :cmd/parent ["extension"]
   :cmd/internal? true
   :cmd/doc "List approved versions and check whether an installed extension has an update."
   :cmd/usage "vis-agent extension versions SOURCE [--subdirectory PATH] [--project]"
   :cmd/args [{:name "source"
               :kind :positional
               :type :string
               :required true
               :doc "Catalog identifier owner/repository[/folder] or HTTPS repository URL."}
              {:name "subdirectory"
               :kind :flag
               :type :string
               :doc "Project folder; omitted uses the sole installed project or repository root."}
              {:name "project" :kind :flag :type :boolean :doc "Check the project installation."}]
   :cmd/run-fn
   (fn [{:strs [source subdirectory project]} _]
     (let [id (package-runtime!)
           directory (package-directory project)
           opts {:subdirectory subdirectory}
           result (if (extension-install/legacy-runtime? id)
                    (python-extensions/package-versions source (assoc opts :directory (str directory)))
                    (extension-install/versions id source (assoc opts :directory directory)))]
       (when-let [installed (get result "installed")]
         (commandline/stdout! (str "Installed: " installed
                                   ". " (if (get result "update_available")
                                          "Update available."
                                          "No newer stable release."))))
       (commandline/stdout! (str "Latest approved stable: " (or (get result "latest") "none")))
       (doseq [release (get result "releases")]
         (commandline/stdout! (str (get release "version")
                                   "  "
                                   (get release "revision")
                                   (when (get release "prerelease") "  prerelease"))))
       result))})

(doseq [[command action operation] [["update" "Selected" #'python-extensions/update-package!]
                                    ["rollback" "Restored" #'python-extensions/rollback-package!]]]
  (registry/register-cmd!
    {:cmd/name command
     :cmd/parent ["extension"]
     :cmd/internal? true
     :cmd/doc (if (= command "update")
                "Explicitly select a newer approved extension release. Never updates automatically."
                "Select an older approved release. The legacy store can restore its previous release without --version.")
     :cmd/usage (str "vis-agent extension "
                     command
                     " SOURCE --trust [--subdirectory PATH] [--version VERSION] [--project]")
     :cmd/args
     [{:name "source"
       :kind :positional
       :type :string
       :required true
       :doc "Catalog identifier owner/repository[/folder] or HTTPS URL of an installation."}
      {:name "subdirectory"
       :kind :flag
       :type :string
       :doc "Project folder; required when several extensions from this repository are installed."}
      {:name "trust"
       :kind :flag
       :type :boolean
       :doc "Allow the reviewed source and build backend to run with your permissions."}
      {:name "version" :kind :flag :type :string :doc "Select an approved release explicitly."}
      {:name "project" :kind :flag :type :boolean :doc "Change the project installation only."}]
     :cmd/run-fn (fn [{:strs [source trust subdirectory version project]} _]
                   (let [runtime (package-runtime!)
                         directory (package-directory project)
                         opts {:trust trust :subdirectory subdirectory :version version}]
                     (print-package-result action
                                           (if (extension-install/legacy-runtime? runtime)
                                             (operation source (assoc opts :directory (str directory) :no-pin-write true))
                                             (extension-install/change! runtime (keyword command) source
                                                                        (assoc opts :directory directory
                                                                               :scope (if project :project :global)))))))}))

;; Dispatcher entry point (-main)

;; Logging routing
;;
;; Telemere ships with a `:default/console` handler that prints EVERY
;; signal to stdout. That fills the terminal with registration noise
;; before the user ever sees the help text -- painful UX for a CLI.
;;
 ;; Default behavior:
 ;;   - stdout stays clean
 ;;   - every signal is appended to the process role's timestamped log file
 ;;     (`tui-…`, `gateway-…`, or `vis-…` for short-lived CLI work)
 ;;
;; Pass `--debug` / `--verbose` / `-v` (or set `VIS_DEBUG=1`) to KEEP
;; the console handler, on stderr, in addition to the file handler.

(def ^:private debug-flags #{"--debug" "--verbose" "-v"})

(defn- split-debug-flags
  "Split the debug flags of Vis out of `args`. Return `{:debug? bool :args [...]}`.
   `python` gives each later word to Python or uv, and a word after a bare `--` is prompt
   text or the argv of a child program, so a `-v` there asks Vis for nothing."
  [args]
  (let [[lead more]
        (split-with debug-flags args)

        [own tail]
        (if (= "python" (first more)) [nil more] (split-with #(not= "--" %) more))]

    {:debug? (boolean (or (seq lead) (some debug-flags own)))
     :args (into (vec (remove debug-flags own)) tail)}))

(defn- debug-mode?
  "True when the flags of Vis or VIS_DEBUG ask for console logs."
  [args]
  (or (:debug? (split-debug-flags args)) (= "1" (System/getenv "VIS_DEBUG"))))

(defn- log-file-path [] (config/log-path))

(defn- log-role-for-args
  "Classify the one long-lived process surface. Embedded Python executes
   inside gateway; every short-lived command keeps the neutral `vis` role."
  [args]
  (if (= ["gateway" "start"] (vec (take 2 args))) "gateway" "vis"))

(defn- configure-logging!
  "Route Telemere signals: the file handler is always on, and the
   `:default/console` handler is OFF by default - it was removed by
   `internal.extension.registry` at namespace load so boot-time registration
   logs never spray to stdout. We re-add it here only when `--debug`
   / `--verbose` / `-v` / `VIS_DEBUG=1` is set. Idempotent."
  [args]
  (let [debug?
        (debug-mode? args)

        path
        (log-file-path)]

    (config/route-svar-logs!)
    (tel/set-min-level! (if debug? :debug :info))
    ;; Jetty logs each connection step at DEBUG. That is 93% of a debug-mode gateway log.
    (tel/set-min-level! :slf4j "org.eclipse.jetty.*" :info)
    ;; File handler ALWAYS on, so post-mortem reads always have data.
    (try (tel/add-handler! :file (config/diagnostic-file-handler {:path path}) {:min-level :debug})
         (catch Throwable e
           (tel/log!
             {:level :warn :id ::file-log-handler-failed :data {:path (str path)} :error e})))
    ;; Console handler: re-add only when the user asked for verbosity.
    ;; Boot-time noise is already gone (registry.clj removed it during
    ;; namespace load). It writes to stderr: stdout carries a one-shot answer,
    ;; `--json-schema` output or the `--full-trace-json-stream` events.
    (when (and debug? (not= "stdio" (first args)))
      (try (tel/add-handler! :default/console (tel/handler:console {:stream *err*}))
           (catch Throwable e
             (tel/log! {:level :warn :id ::console-log-handler-failed :error e}))))))

(defn- initialize-clojure-extensions! [] (manifest/initialize!) nil)

(defn initialize-all!
  "Initialize the closed Clojure manifest, then project-local Python extensions."
  []
  (initialize-clojure-extensions!)
  (python-extensions/load-python-extensions!)
  nil)

(defn- deferred-python-dispatch?
  "Keep host-only commands independent of Python extension catalogs. Execution
   backends admit extensions on demand; package management reconciles environments
   without importing configured entrypoints."
  [args]
  (let [[command subcommand] args]
    (or (contains? #{"set" "stdio" "python" "web" "gateway" "sessions" "projects" "speech" "decisions"
                     "automations"}
                   command)
        (and (= "extension" command)
             (contains? #{"install" "list" "remove" "sync" "versions" "update" "rollback"} subcommand)))))

(defn- built-in-provider-dispatch?
  "True for `providers status|limits <id>` when the closed manifest registers `<id>`.
   The gateway answers that state from its own full registry, so this process needs no
   Python catalog (#395). Without an id or for another id, Python providers can answer.
   Auth and logout run the local provider's own functions, so they load the catalog."
  [args]
  (let [[command subcommand & more]
        args

        provider-name
        (first (remove #(str/starts-with? % "-") more))]

    (boolean (and (= "providers" command)
                  (contains? #{"status" "limits"} subcommand)
                  provider-name
                  (registry/provider-by-id (keyword provider-name))))))

;; Root command
;;
;; The dispatcher's root has NO hard-coded subcommands. Every entry
;; comes from the global commandline registry. Built-ins (providers,
;; sessions, doctor, ...) are registered by vis-runtime; the `vis-agent channel` and
;; `vis-agent extension` parents are registered by the channel and extension
;; facades. Add a third-party jar with its own `register-cmd!`
;; calls and its commands appear here without any code change.

(def ^:private HELP_COL
  "Column - relative to the two-space body indent - where every description in
   the root doc starts. ONE gutter for USAGE, ONE-SHOT FLAGS, RUNTIME and
   CONFIGURATION: per-section columns made the help screen look ragged."
  31)

(defn- help-row
  "`TOKEN<pad>Description` on the shared `HELP_COL` gutter. A token wider than
   the gutter still keeps one space, so nothing collides."
  [token doc]
  (let [pad (max 1 (- (long HELP_COL) (long (count token))))]
    (str token (str/join (repeat pad \space)) doc)))

(def ^:private DEFAULT_DOC
  "Root help body. Section headings sit at column 0 and rows at column 2 -
   `commandline/render-tree` renders this doc with the same geometry as the
   COMMANDS block it appends, so write rows WITHOUT a leading indent."
  (str/join
    "\n"
    ["Vis - a coding agent that edits, runs and verifies code in your repo, with a persistent sandboxed Python REPL."
     "" "USAGE" (help-row "vis-agent -p [FLAGS] \"prompt\"" "Run one-shot agent work.")
     (help-row "vis-agent <command> [args...]" "Run a command.")
     (help-row "vis-agent <command> --help" "Show command help.")
     (help-row "vis-agent [--help|--version]" "Show this help, or the version.") "" "ONE-SHOT FLAGS"
     (help-row "-p, --print" "Run one-shot agent work; required for a prompt.")
     (help-row "--json" "Print result as JSON.")
     (help-row "--code" "Print only final answer code blocks.")
     (help-row "--json-schema JSON|@FILE" "Return answer JSON that matches a schema.")
     (help-row "--raw" "Print plain text, no markdown styling.")
     (help-row "--toggles NAME=VAL[,..]" "Set registered toggles for this run only.")
     (help-row "--full-trace-stream" "Stream pretty human trace.")
     (help-row "--full-trace-json-stream" "Stream raw JSON trace frames.")
     (help-row "--trajectory PATH" "Write an ATIF trajectory file.")
     (help-row "--provider PROVIDER" "Override provider.")
     (help-row "--model MODEL" "Override model, or use provider/model.")
     (help-row "--reasoning-effort E" "Exact provider-native effort that the model offers.")
     (help-row "--name NAME" "Agent name for this run.")
     (help-row "--db PATH|:memory" "SQLite store directory or in-memory DB.")
     (help-row "--session-id ID" "Continue an existing persisted session.")
     (help-row "--persist" "Persist as a :cli session.")
     (help-row "--no-global" "Skip ~/.vis config, extensions, AGENTS.md and skills.")
     (help-row "--no-project" "Skip project config, extensions, AGENTS.md and skills.")
     (help-row "--vanilla" "Both --no-global and --no-project. Providers stay.")
     (help-row "--extensions LIST" "Only these (gh,clj), all but these (-spel) or none.")
     (help-row "--tools LIST" "Only these tools (py.lint_code) or all but these (-py.repl_stop).")
     (help-row "--debug, --verbose, -v" "Enable verbose debug logging.")
     (help-row "--" "End flags: every later word is prompt text.")
     (help-row "--help, -h" "Show help.") "" "RUNTIME"
     (help-row "--runtime ID" "Select the runtime for new sessions in this start.")
     (help-row "--jvm" "Run on the JVM once, without changing the installed track.") ""
     "GATEWAY (WHICH DAEMON RUNS THE WORK)"
     (help-row "--gateway HOST[:PORT]|URL" "Drive another machine's gateway (VIS_GATEWAY_URL).")
     (help-row "--gateway-token TOKEN" "Bearer token that gateway requires (VIS_GATEWAY_TOKEN).") ""
     "WEB APP"
     (help-row "vis-agent web" "Open the web app, starting the local gateway when needed.")
     (help-row "vis-agent web --port PORT"
               "Use the gateway on PORT, or start it there (also --host).") "" "DESKTOP APP"
     (help-row "vis-agent desktop"
               "Open the selected track, starting the local gateway when needed.")
     (help-row "vis-agent desktop --no-gateway"
               "Open the app without the local gateway (also --gateway).")
     (help-row "vis-agent desktop --update"
               "Check release updates, or rebuild the current dev source.")
     (help-row "vis-agent desktop --track dev"
               "Build from source once; leave the engine track unchanged.") "" "UPDATES"
     (help-row "vis-agent update" "Install the newest build of the recorded track (release).")
     (help-row "--track release|beta|dev" "Release, green-CI native beta, or main on JVM.")
     (help-row "vis-agent switch list" "Show the installed build and every version you can select.")
     (help-row "vis-agent switch <identifier>"
               "Install and run that release, beta or dev build from now on.")
     (help-row "vis-agent uninstall"
               "Remove Vis, its data and the desktop app (--keep-data keeps data).") ""
     "CONFIGURATION" (help-row "~/.vis/config.yml" "Global settings: providers, models, tools.")
     (help-row "<project>/vis.yml" "Project settings; .vis/config.yml overrides it.")
     (help-row "vis-agent providers status" "Show provider auth and model catalogs.")
     (help-row "vis-agent doctor" "Diagnose config, extensions, stale state.") "" "EXAMPLES"
     "vis-agent -p \"fix failing tests\"" "vis-agent -p --json \"summarize this repo\""
     "vis-agent -p --provider zai-coding-plan --model glm-5.3 --reasoning-effort high --json \"task\""
     "vis-agent -p --toggles reasoning_level=deep \"refactor carefully\""
     "vis-agent -p --full-trace-json-stream --db :memory \"debug startup\""
     "vis-agent sessions search sqlite"
     "vis-agent --gateway 10.0.0.5 --gateway-token TOKEN sessions list"]))

(defn root-command
  "Build the root `vis-agent` command tree. Subcommands are pulled fresh on
   every call so newly registered extensions show up immediately."
  []
  (registry/command
    {:cmd/name "vis-agent" :cmd/doc DEFAULT_DOC :cmd/subcommands #(registry/registered-under [])}))

;; Pre-redirect stderr for TTY-owning channels
;;
;; Some leaves (TUI, ncurses) take over the controlling terminal and
;; need stderr re-routed to a log file BEFORE any further class loading
;; triggers JVM warnings. The check is data-driven via
;; `:cmd/owns-tty?`. Channels mark themselves through the channel
;; bridge; nothing here is channel-aware.

(defn- pre-redirect-stderr!
  [args]
  (when-let [{:keys [command]} (commandline/find-leaf (root-command) (cons "vis-agent" args))]
    (when (:cmd/owns-tty? command)
      ;; This process's own log file — see `internal.paths/log-file`.
      (let [log-path (paths/log-file)]
        (System/setErr (java.io.PrintStream. (java.io.FileOutputStream. ^String log-path true)
                                             true))))))

;; Main

(defn- root-help-request?
  "True when args ask only for the root help screen. This path can skip
   distribution initialization because the root tree lists built-in parent commands
   only; extension-owned commands are mounted below `ext` after initialization."
  [args]
  (or (empty? args) (contains? #{["help"] ["--help"] ["-h"]} (vec args))))

(defn- version-request?
  "True when args ask only for the version. Like help, this short-circuits
   BEFORE distribution initialization / agent boot — `vis-agent --version` must be instant
   and must NOT create the Python sandbox or contact a provider."
  [args]
  (contains? #{["--version"] ["-V"] ["version"]} (vec args)))

(defn- vis-version
  "Vis version string: the `vis/VERSION` resource written at build time from the
   repo-root VIS_VERSION, verbatim (`0.1.28`), else \"dev\"."
  []
  (or (some-> (io/resource "vis/VERSION")
              slurp
              str/trim
              not-empty)
      "dev"))

(defn- help-request?
  "True when args request help at any command depth. We can usually render
   help without initializing runtime resources; if a command is not registered
   yet, the caller falls back to full distribution initialization."
  [args]
  (boolean (or (root-help-request? args) (some #{"--help" "-h"} args))))

(defn- channel-help-request?
  "True for `vis-agent channels <channel> --help`. Rendering a concrete channel
   requires the closed distribution to register its descriptor first."
  [args]
  (let [[parent channel & more] (vec args)]
    (and (= "channels" parent) (some? channel) (boolean (some #{"--help" "-h"} more)))))

(defn- channel-parent-help-request?
  "True for `vis-agent channels --help`. Rendering the parent has to load
   channel-providing extensions first; otherwise the dynamic `channels`
   subtree is empty and help cannot list the available channels."
  [args]
  (let [[parent & more]
        (vec args)

        help?
        (boolean (some #{"--help" "-h"} more))

        before-help
        (take-while #(not (#{"--help" "-h"} %)) more)]

    (and (= "channels" parent) help? (empty? before-help))))

(defn- ext-help-request?
  "True for any `vis-agent extension ...` help invocation. The subtree is
   populated by manifest initializers before command rendering."
  [args]
  (contains? #{"ext" "extension"} (first (vec args))))

(defn- initialize-fast-help-deps!
  [args]
  (when (or (channel-help-request? args)
            (channel-parent-help-request? args)
            (ext-help-request? args))
    (if (deferred-python-dispatch? args) (initialize-clojure-extensions!) (initialize-all!))))

(defn- fast-help-dispatched?
  [_measure? args]
  (when (help-request? args)
    (initialize-fast-help-deps! args)
    (let [root
          (root-command)

          full-args
          (cons "vis-agent" args)

          {:keys [residual]}
          (commandline/find-leaf root full-args)

          unresolved
          (take-while #(not (#{"--help" "-h"} %)) residual)]

      (when-not (seq unresolved)
        (let [{:keys [status]} (commandline/dispatch! root full-args)]
          (= :help status))))))

(defn- shared-uv-run?
  "True for `vis-agent python --shared uv run …`. Its command runs in the embedded Python,
   so it needs the initialized process and not the early exit of the other uv commands."
  [args]
  (= ["python" "--shared" "uv" "run"] (vec (take 4 args))))

(defn- unknown-command?
  "True when the user typed something the tree doesn't recognize.
   Detected by walking the tree: if `find-leaf` resolves only to the
   ROOT (path length 1) AND there's residual input, the user gave us
   an unknown command. Pure root help is handled before this check."
  [root args]
  (when (seq args)
    (let [{:keys [path residual]} (commandline/find-leaf root (cons (:cmd/name root) args))]
      (and (= 1 (count path)) (seq residual)))))

(def ^:private wrapper-owned-commands
  "Words the `vis-agent` launcher implements ITSELF and never forwards. The
   engine advertises them in its own help (`vis-agent update`, `switch`, …) but
   owns none of them, so one reaching this binary means the caller ran the
   engine directly, or a launcher too old to know the word. This set names the
   launcher as the fix instead of the generic unknown-command error."
  #{"update" "upgrade" "switch" "desktop" "runtime" "uninstall"})

(defn- wrapper-owned-invocation?
  "True for EXACTLY one bare wrapper word. Longer argument lists are not
   launcher invocations: `vis-agent update the readme` is an unknown command."
  [args]
  (and (= 1 (count args)) (contains? wrapper-owned-commands (first args))))

(defn- root-run-shortcut?
  "True when `vis-agent -p ...` should run the one-shot CLI agent. Like
   `claude -p`, a prompt needs `-p`/`--print` before `--`: a typo such as
   `vis-agent sesions` is an unknown command, never a paid model turn."
  [root args]
  (boolean (and (unknown-command? root args)
                (some #{"-p" "--print"} (take-while #(not= "--" %) args)))))

(defn- exit-with-user-error!
  [^Throwable t]
  ;; Some user errors ship a pre-rendered SCREEN (`:vis/panel`) — a boxed panel
  ;; naming what is wrong and the exact fix (e.g. a gateway/client version
  ;; mismatch). Print that instead of flattening it into one line.
  (if-let [panel (seq (:vis/panel (ex-data t)))]
    (doseq [line panel]
      (commandline/stderr! (str line)))
    (commandline/stderr! (str "vis-agent: " (or (ex-message t) "error"))))
  (shutdown-agents)
  (exit-process! 2))

(defn- root-cause
  ^Throwable [^Throwable t]
  (loop [c t]
    (if-let [n (.getCause c)]
      (recur n)
      c)))

(defn- user-error-ex
  "First throwable in the cause chain that is a caller-facing error.
   Wrapping (futures, class init, `Compiler$CompilerException`) must not
   demote a user error — e.g. an invalid `config.yml` — into a stack trace."
  ^Throwable [^Throwable t]
  (loop [c t]
    (cond (nil? c) nil
          (:vis/user-error (ex-data c)) c
          :else (recur (.getCause c)))))

(defn- exit-with-fatal-error!
  [^Throwable t]
  (let [rc
        (root-cause t)

        message
        (or (not-empty (ex-message t))
            (not-empty (ex-message rc))
            "the command stopped unexpectedly")

        cause
        (not-empty (ex-message rc))

        debug?
        (some-> (System/getenv "VIS_DEBUG")
                (.equalsIgnoreCase "1"))]

    ;; The log keeps the throwable with its classes and frames. The terminal gets
    ;; only sentences: a Java class name tells the person nothing they can act on.
    (tel/log! {:level :error :id ::fatal-error :error t} "Command failed")
    (commandline/stderr! (str "vis-agent: fatal error - " message))
    ;; ExceptionInInitializerError etc. carry no message; surface the root cause
    ;; so failures (incl. native-image runtime class-init) are diagnosable.
    (when (and cause (not= cause message)) (commandline/stderr! (str "  caused by: " cause)))
    ;; full trace when VIS_DEBUG is set — invaluable for native-image triage
    (when debug? (.printStackTrace t))
    (commandline/stderr! (str "See " (config/log-path) " for details.")))
  (shutdown-agents)
  (exit-process! 1))

(defn- exit-no-provider!
  "Calm, guided message when no AI provider is configured — never a stacktrace.
   Points at the interactive welcome (the curated, zero-friction path)."
  []
  (commandline/stderr! "")
  (commandline/stderr! "  vis-agent needs an AI provider to get started.")
  (commandline/stderr! "")
  (commandline/stderr! "  ▸ Run  vis-agent  with no arguments to open the welcome screen and")
  (commandline/stderr! "    connect one (Sign in with GitHub / OpenAI / Anthropic, paste an")
  (commandline/stderr! "    API key, or run a local model).")
  (commandline/stderr! "  ▸ Or hand-write ~/.vis/config.yml.")
  (commandline/stderr! "")
  (shutdown-agents)
  (exit-process! 2))

(defn- truthy-value? [v] (contains? #{"1" "true" "yes" "on"} (str/lower-case (str v))))

(defn- measure-arg? [arg] (= "--measure" arg))

(def ^:private launcher-owned-args
  ;; `bin/vis-agent` normally consumes these before invoking Clojure, but keep
  ;; the JVM entry point tolerant too (e.g. `clojure -M:vis-agent channels --jfr --help`).
  ;; These flags select the engine, not the session runtime.
  #{"--jfr" "--stream-trace"})

(defn- global-arg? [arg] (or (measure-arg? arg) (contains? launcher-owned-args arg)))

(defn- strip-global-args [args] (vec (remove global-arg? args)))

(def ^:private root-value-flags
  ;; These options apply to the entire invocation, not to one command.
  {"--gateway" :url "--gateway-token" :token "--runtime" :runtime})

(defn- split-root-value-flags
  "Split `--gateway`, `--gateway-token` and `--runtime` (space- or `=`-joined) out of
   `args`. Return `{:options {...} :args [...]}`. Stop at `--` so prompt text stays intact."
  [args]
  (loop [remaining
         (seq args)

         kept
         (transient [])

         options
         nil]

    (let [arg (first remaining)]
      (cond (nil? remaining) {:options options :args (persistent! kept)}
            (= "--" arg) {:options options :args (into (persistent! kept) remaining)}
            :else (let [[flag inline] (str/split (str arg) #"=" 2)
                        k (get root-value-flags flag)]

                    (cond (nil? k) (recur (next remaining) (conj! kept arg) options)
                          inline (recur (next remaining) kept (assoc options k inline))
                          :else
                          (recur (nnext remaining) kept (assoc options k (fnext remaining)))))))))

(defn- python-program-split
  "Split the raw `args` of a `python` invocation at the first token that Vis does not own.
   Vis owns its global flags and the leading options of `python`. The next token selects the
   Python program (`-c`, `-m`, FILE, `-`, `uv`) or asks for help or the version. It and each
   later token belong to that program: a `--help`, `--measure` or `--gateway` there is not for
   Vis. Return `{:own [...] :program [...]}`, or nil for another command. A leading option
   that this function does not know starts the program, where `parse-python-cli-args` reads it."
  [args]
  (loop [index
         0

         python?
         false]

    (let [arg
          (nth args index nil)

          [flag inline]
          (some-> arg
                  (str/split #"=" 2))

          width
          (cond (nil? arg) nil
                (global-arg? arg) 1
                (contains? root-value-flags flag) (if inline 1 2)
                (not python?) (when (= "python" arg) 1)
                (= "--env" flag) (if inline 1 2)
                (contains? #{"--shared" "--no-network" "--no-env"} arg) 1)

          index
          (min (long index) (count args))]

      (cond width (recur (+ index (long width)) (or python? (= "python" arg)))
            python? {:own (subvec args 0 index) :program (subvec args index)}))))

(defn- connect-gateway!
  "Point every gateway call of this invocation at the `--gateway` target. A missing
   address is a user error rather than a silent fall back to the local daemon —
   falling back would run the work on the wrong machine."
  [{:keys [url token]}]
  (when (str/blank? (str url))
    (throw (ex-info (str "--gateway needs a gateway address: HOST, HOST:PORT or "
                         "http(s)://HOST[:PORT] (or set VIS_GATEWAY_URL).")
                    {:vis/user-error true})))
  (gateway-client/connect-remote! {:url url :token token}))

(defn- rewrite-ext-alias
  "Back-compat: rewrite a leading `ext` into the canonical `extension`
   command so existing `vis-agent ext ...` invocations keep working."
  [args]
  (if (= "ext" (first args)) (into ["extension"] (rest args)) (vec args)))

(defn- startup-measure?
  [args]
  (or (some measure-arg? args)
      (truthy-value? (System/getenv "VIS_MEASURE"))
      (truthy-value? (System/getProperty "vis.measure"))))

(defn- elapsed-ms [^long started-ns] (/ (double (- (System/nanoTime) started-ns)) 1000000.0))

(defn- format-ms [^double ms] (String/format java.util.Locale/ROOT "%.1f ms" (object-array [ms])))

(defn- startup-measure-line!
  [label & kvs]
  (binding [*out* *err*]
    (println (str "[vis-agent measure] jvm:"
                  label
                  (when (seq kvs) (str " " (str/join " " (map str kvs))))))))

(defn- timed-startup!
  [measure? label f]
  (if measure?
    (let [started (System/nanoTime)]
      (try (f) (finally (startup-measure-line! label (format-ms (elapsed-ms started))))))
    (f)))

(defn- initialize-for-dispatch!
  "Initialize the closed manifest before dispatch. Host-only commands and built-in
   provider state checks skip Python extension catalogs; commands that use registered
   extension surfaces load them eagerly. Execution backends admit extensions at their
   on-demand boundary."
  [measure? args]
  (timed-startup! measure? "initialize-manifest" #(initialize-clojure-extensions!))
  (when-not (or (deferred-python-dispatch? args) (built-in-provider-dispatch? args))
    (timed-startup! measure? "load-python-extensions" #(python-extensions/load-python-extensions!)))
  nil)

(defn- summarize-startup-registries!
  []
  (let [extensions
        (extension/registered-extensions)

        channels
        (registry/registered-channels)

        providers
        (registry/registered-providers)

        commands
        (registry/registered-commands)]

    (startup-measure-line! "registry totals"
                           (str "extensions=" (count extensions))
                           (str "channels=" (count channels))
                           (str "providers=" (count providers))
                           (str "commands=" (count commands)))
    (doseq [ext extensions]
      (startup-measure-line!
        "extension"
        (str "ns=" (:ext/name ext))
        (str "kind=" (or (:ext/kind ext) "uncategorized"))
        (str "channels=" (str/join "," (map :channel/cmd (:ext/channels ext))))
        (str "providers=" (str/join "," (map (comp name :provider/id) (:ext/providers ext))))))
    (doseq [channel channels]
      (startup-measure-line! "channel"
                             (str "id=" (:channel/id channel))
                             (str "cmd=" (:channel/cmd channel))
                             (str "owns-tty=" (boolean (:channel/owns-tty? channel)))))
    (doseq [provider providers]
      (startup-measure-line! "provider"
                             (str "id=" (:provider/id provider))
                             (str "label=" (wire/json-str (:provider/label provider)))))))

(defn -main
  "Initialize the closed distribution, walk the command tree, dispatch.

   Behavior:
     - No args                  -> top-level help
     - `help` / `--help` / `-h` -> help for the resolved command
     - Recognized command       -> invoke its `:cmd/run-fn`
     - `-p`/`--print` + prompt  -> one-shot CLI agent
     - Other unknown words      -> unknown-command error, exit 2
     - Unknown command + help   -> honest unknown-command error

   Root prompt shortcut lives here, not in `commandline/dispatch!`, so
   the generic dispatcher stays a pure command tree while the binary owns
   CLI ergonomics (`vis-agent -p fix this`, `vis-agent -p --json summarize`)."
  [& raw-args]
  ;; #423: temporary files follow VIS_RUNTIME_DIR, so this runs before anything makes one.
  ;; A refused setting stops Vis: it never falls back to the system temporary directory.
  (try (paths/install-temp-dir!)
       (catch clojure.lang.ExceptionInfo e
         (when-not (= :vis/runtime-dir (:type (ex-data e))) (throw e))
         (commandline/stderr! (str (ex-message e)
                                   " Vis does not start until it names a private directory."))
         (System/exit 1)))
  ;; uv owns every following token, including help, version and child-program flags.
  (when (= ["python" "uv"] (take 2 raw-args))
    (System/exit (python-runtime/uv-command! (drop 2 raw-args))))
  (when (and (= ["python" "--shared" "uv"] (take 3 raw-args)) (not (shared-uv-run? raw-args)))
    (System/exit (try (python-runtime/uv-command! (drop 3 raw-args) {:shared? true})
                      (catch Throwable t (commandline/stderr! (.getMessage t)) 1))))
  (system-trust/install!)
  (wiring/install!)
  (let [main-started
        (System/nanoTime)

        ;; A Python program owns its selector and each later word: a `--help`, `--measure` or
        ;; `--gateway` there is for the program, not for Vis.
        {:keys [own program]}
        (python-program-split (vec raw-args))

        measure?
        (startup-measure? (or own raw-args))

        {{:keys [runtime] :as root-flags} :options stripped :args}
        (split-root-value-flags (strip-global-args (or own raw-args)))

        ;; `configure-logging!` owns the debug flags, so the command tree never reads them in
        ;; `args`. The one-shot agent parses them from `run-args` itself.
        run-args
        (into (rewrite-ext-alias stripped) program)

        args
        (:args (split-debug-flags run-args))]

    (paths/set-log-role! (log-role-for-args args))
    (when measure? (System/setProperty "vis.measure" "1"))
    ;; Opt-in JFR profiling (VIS_JFR set by `bin/vis-agent --jfr`). Role-tagged so a
    ;; spawned gateway daemon (`vis-agent gateway start`) records to its OWN file,
    ;; separate from this client's — see internal.jfr.
    (try ((requiring-resolve 'com.blockether.vis.internal.jfr/maybe-start!)
           (if (= "gateway" (first args)) "gateway" "client"))
         (catch Throwable _ nil))
    (try
      ;; `--gateway` decides WHICH daemon this invocation drives, so it is applied
      ;; before anything can reach for one.
      (when (contains? root-flags :runtime)
        (System/setProperty "vis.runtime" (contract-config/assert-runtime-id! runtime)))
      (when-let [gateway (not-empty (dissoc root-flags :runtime))]
        (connect-gateway! gateway))
      ;; Quiet stdout BEFORE any extension load triggers Telemere registration
      ;; spam - the user only sees logs when they pass --debug / --verbose / -v
      ;; (or set VIS_DEBUG=1).
      (timed-startup! measure? "configure-logging" #(configure-logging! run-args))
      ;; Stale-state sweeps: `~/.vis/logs` gains a file per nrepl/JFR start and a
      ;; directory per `bash` command, and the display caches a file per rendered
      ;; picture. Each store has its own sweep and its own interval — see
      ;; `housekeeping/tasks`. The janitor runs them one after another, off this
      ;; thread, and the first one only after the start is over.
      (try (doseq [task (housekeeping/tasks)]
             (janitor/submit! task))
           (catch Throwable t (tel/log! {:level :warn :id ::housekeeping-not-queued :error t})))
      ;; A fresh temp copy of a bundled dylib costs about 1 s at its first dlopen on macOS.
      (timed-startup! measure? "stage-native-libs" native-libs/stage-resolver-libs!)
      ;; The first token count of a turn otherwise waits for the tokenizer ranks.
      (prompt/warm-token-encoding!)
      (cond (and (seq program) (not (contains? #{"--help" "-h"} (first program))))
            (do (initialize-for-dispatch! measure? args)
                (when measure? (summarize-startup-registries!))
                (timed-startup! measure? "pre-redirect-stderr" #(pre-redirect-stderr! args))
                (cli-python! {} (rest args)))
            (version-request? args) (println (str "vis-agent " (vis-version)))
            (root-help-request? args) (println (commandline/render-tree (root-command)))
            (fast-help-dispatched? measure? args) nil
            :else (do (initialize-for-dispatch! measure? args)
                      (when measure? (summarize-startup-registries!))
                      (timed-startup! measure? "pre-redirect-stderr" #(pre-redirect-stderr! args))
                      (let [root
                            (root-command)

                            full-args
                            (cons "vis-agent" args)

                            unknown-root?
                            (unknown-command? root args)]

                        (cond (wrapper-owned-invocation? args)
                              (do (println (str "vis-agent: `" (first args)
                                                "` is handled by the vis-agent command itself, "
                                                "not by the engine."))
                                  (println (str "Run it through the launcher on your PATH: "
                                                "vis-agent "
                                                (first args)))
                                  (System/exit 2))
                              (and unknown-root? (root-run-shortcut? root args))
                              (timed-startup! measure? "run-shortcut" #(cli-run! {} run-args))
                              unknown-root? (do (println (commandline/render-tree root))
                                                (println)
                                                (println (str "Unknown command: "
                                                              (str/join " " args)))
                                                (println "To run a prompt: vis-agent -p \"prompt\"")
                                                ;; A usage error, like an unknown subcommand.
                                                (System/exit 2))
                              :else
                              ;; `dispatch!` returns `{:status :ok|:help|:error|:no-match ...}`.
                              ;; `:error` covers spec-validation failures (missing required
                              ;; args, unknown flags). Without an explicit `System/exit 1` here
                              ;; the process exited 0 even though the user-visible output was
                              ;; an error message + help text -- so any shell pipeline like
                              ;; `vis-agent foo --bogus && echo ok` printed `ok`. Map `:error` to
                              ;; exit code 2 (POSIX convention for usage errors); `:no-match`
                              ;; can't actually fire here because `unknown-command?` above
                              ;; already short-circuited that case.
                              (let [{:keys [status]} (timed-startup!
                                                       measure?
                                                       "dispatch"
                                                       #(commandline/dispatch! root full-args))]
                                (case status
                                  :error
                                  (System/exit 2)

                                  ;; Success path: force a deterministic process exit.
                                  ;; Python extension loading can spin up CPython and extension
                                  ;; executors, some of which leave NON-daemon threads alive; a
                                  ;; bare `nil` return let `-main` finish while those threads
                                  ;; kept the JVM (and the native isolate) running, so a
                                  ;; one-shot command like `vis-agent sessions export` printed its
                                  ;; output and then HUNG the terminal forever. Draining agents
                                  ;; and calling `System/exit 0` guarantees termination.
                                  (do (shutdown-agents) (System/exit 0))))))))
      (catch Throwable t
        (cond (config/no-provider-ex t) (exit-no-provider!)
              (user-error-ex t) (exit-with-user-error! (user-error-ex t))
              :else (exit-with-fatal-error! t)))
      (finally (when measure?
                 (startup-measure-line! "main total" (format-ms (elapsed-ms main-started))))))))
