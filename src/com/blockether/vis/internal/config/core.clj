(ns com.blockether.vis.internal.config.core
  "Configuration: paths, JVM lifecycle, provider presets, svar-native
   coercion, config file I/O, and the active-provider state every
   channel reads through.

   Two halves:

     - On-disk config under `~/.vis/`: `state.yml` (machine-written), `vis.mdb/`, and
       this process's role/start-time/pid-stamped file under `logs/` (`log-path`).
       `init!` / `init-cli!` / `shutdown!` redirect stdout/stderr into
       that log file and bring up Telemere's file handler.
     - Live process state: the `active-config` atom holds the
       currently-selected provider config; `current-config`,
       `active-provider`, `active-model`, `provider-ids`,
       `has-provider?` are the read API. `reload-config!` re-reads
       from disk.

   The `->svar-provider` helper resolves `:api-key` lazily by calling
   the registered provider's `:provider/get-token-fn`, so the
   token-refresh policy stays inside each provider implementation
   instead of leaking up here."
  (:require [clojure+.error]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.config :as contract-config]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.legacy :as legacy]
            [com.blockether.vis.internal.config.mcp-json :as mcp-json]
            [com.blockether.vis.internal.config.validation :as config-validation]
            [com.blockether.vis.internal.provider.catalog :as catalog]
            [com.blockether.vis.internal.provider.credential-command :as cred]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]
            [taoensso.trove :as trove]
            [taoensso.trove.telemere :as trove-telemere]
            [yamlstar.composer :as yaml-composer]
            [yamlstar.core :as yamlstar]
            [yamlstar.parser :as yaml-parser]
            ;; YAMLStar 0.1.21 loads plugins lazily; link/register the default in native images.
            [yamlstar.plugin.parser.reference])
  (:import (java.io ByteArrayOutputStream FileInputStream FileOutputStream OutputStream)
           (java.nio.channels FileChannel FileLock)
           (java.nio.file CopyOption Files OpenOption Path StandardCopyOption StandardOpenOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(defn config-dir
  "Vis' state directory: [[paths/vis-home]], `~/.vis` by default.

   A FUNCTION, never a top-level `def`: `native-image` initializes this namespace
   at BUILD time, so a `def` reading `user.home` would fold the BUILDING machine's
   home into the binary and every installed copy would read and write that path.
   Everything below that touches the environment follows the same rule."
  ^String []
  (paths/vis-home))

(defn state-path
  "Machine-owned RMW config store `~/.vis/state.yml` (YAML). Vis read-modify-writes
   this exact file — OAuth tokens, TUI-added providers, extension env overrides — so
   it is kept SEPARATE from the hand-written `~/.vis/config.yml` tier: the RMW cycle
   must never fold (and thus clobber) a user's hand-written YAML."
  ^String []
  (str (config-dir) "/state.yml"))

(defn db-path ^String [] (str (config-dir) "/vis.mdb"))

(defn global-extensions-dir
  "The global extension directory: JVM property `vis.extensions.dir`, then
   `VIS_EXTENSIONS_DIR`, then `~/.vis/extensions`. A benchmark harness points it at an
   empty directory, so the user's own extensions stay out of its measurements."
  ^java.io.File []
  (io/file (or (not-empty (System/getProperty "vis.extensions.dir"))
               (not-empty (System/getenv "VIS_EXTENSIONS_DIR"))
               (str (config-dir) "/extensions"))))

(defn default-db-spec [] {:backend :sqlite :path (db-path)})

(defn log-path
  "This process's diagnostic log. Per-process by design — see
   `internal.paths/log-file` for why a shared path corrupts rotation."
  ^String []
  (paths/log-file))

(def diagnostic-log-options
  "Shared rolling policy for the boot and steady-state Telemere handlers. The
   active file stays plain; every rotated part is explicitly gzip-compressed.
   Daily intervals keep 14 days, the same fortnight as the housekeeping sweep.
   Eight parts of 8 MB bound one day of one process."
  {:interval :daily
   :max-file-size 8000000
   :max-num-parts 8
   :max-num-intervals 14
   :gzip-archives? true})

(def ^:private format-diagnostic-signal (tel/format-signal-fn))

(defn diagnostic-log-line
  "Text line for a diagnostic log signal: Telemere's format without the host name,
   and without the kind of a plain `log!` signal. Each process writes its own file
   on one host, so these values repeat in each line."
  [signal]
  ;; `assoc` nil keeps the Signal record: its `dissoc` copies every field into a new map.
  (format-diagnostic-signal (cond-> (assoc signal :host nil)
                              (= :log (:kind signal))
                              (assoc :kind nil))))

(defn diagnostic-file-handler
  "Telemere file handler over `diagnostic-log-options` and `opts` that writes
   `diagnostic-log-line` text. It creates the file at the first signal, so a
   process that logs nothing leaves no empty file."
  [opts]
  (let [handler (delay (tel/handler:file
                         (merge diagnostic-log-options {:output-fn diagnostic-log-line} opts)))]
    (fn ([] (when (realized? handler) (@handler))) ([signal] (@handler signal)))))

(def tty-in (delay (FileInputStream. "/dev/tty")))

(def ^:private ^"[B" sync-update-begin
  ;; DEC private mode 2026 "synchronized update" — the terminal HOLDS
  ;; rendering from `h` to `l`, so everything between paints as ONE frame.
  ;; Terminals without 2026 support ignore both marks (unknown private
  ;; modes are no-ops), so emitting them unconditionally is safe.
  (util/utf8 "\u001b[?2026h"))

(def ^:private ^"[B" sync-update-end (util/utf8 "\u001b[?2026l"))

(defn- cursor-report-query?
  "Is this chunk Lanterna's CSI 6n cursor-position query? `reportPosition`
   writes it as ONE 4-byte chunk and then BLOCKS (up to 5s) for the
   terminal's reply WITHOUT flushing — the raw unbuffered FileOutputStream
   used to smuggle it out immediately. The frame buffer must flush it
   through on sight or every resize/size-probe stalls to the 5s timeout."
  [^bytes b]
  (and (= 4 (alength b))
       (= (aget b 0) (byte 0x1b))
       (= (aget b 1) (byte 0x5b)) ;; [
       (= (aget b 2) (byte 0x36)) ;; 6
       (= (aget b 3) (byte 0x6e)))) ;; n

(defn frame-buffered-tty-out
  "Wrap the raw tty stream so a whole repaint reaches the terminal as ONE
   atomic write instead of one write(2) syscall PER CELL.

   Lanterna's `refreshByDelta` calls `putString`/`setCursorPosition` per
   changed cell and only `flush`es once at the end of `refresh`. On a raw
   `FileOutputStream` every one of those calls is its own syscall straight
   to the tty, so the terminal renders PARTIAL frames mid-repaint: a fold
   toggle that shifts the transcript reads as a whole-screen flicker and a
   transient content jump. Buffering until `flush` collapses the frame to
   one write, and the DEC 2026 bracket makes the terminal hold rendering
   until the frame is complete even when the kernel chunks the write.

   Everything vis writes to the tty outside Lanterna (SGR-mouse /
   bracketed-paste toggles, OSC 11 background, the `:bell` fx, the panic
   PrintStream) already flushes explicitly, so nothing can sit in the
   buffer across frames."
  ^OutputStream [^OutputStream raw]
  (let [initial-capacity
        (* 64 1024)

        ;; `ByteArrayOutputStream/reset` keeps the grown backing array forever,
        ;; so one outsized frame (full repaint on a huge terminal) would pin
        ;; megabytes. Over the retention cap the buffer is REPLACED after the
        ;; flush instead of reset. Mutable holder because the swap needs a new
        ;; instance; all access goes through `lock`.
        retain-capacity
        (* 512 1024)

        lock
        (Object.)

        buf-holder
        (java.util.concurrent.atomic.AtomicReference. (ByteArrayOutputStream. initial-capacity))]

    (proxy [OutputStream] []
      (write
        ([b]
         (if (bytes? b)
           (do (locking lock
                 (.write ^ByteArrayOutputStream (.get buf-holder) ^bytes b 0 (alength ^bytes b)))
               (when (cursor-report-query? b) (.flush ^OutputStream this)))
           (locking lock (.write ^ByteArrayOutputStream (.get buf-holder) (int b)))))
        ([b off len]
         (locking lock
           (.write ^ByteArrayOutputStream (.get buf-holder) ^bytes b (int off) (int len)))))
      (flush []
        (locking lock
          (let [^ByteArrayOutputStream buf
                (.get buf-holder)

                n
                (.size buf)]

            (when (pos? n)
              (.write raw sync-update-begin)
              (.writeTo buf raw)
              (.write raw sync-update-end)
              (if (> n retain-capacity)
                (.set buf-holder (ByteArrayOutputStream. initial-capacity))
                (.reset buf)))
            (.flush raw))))
      (close [] (.flush ^OutputStream this) (.close raw)))))

(def tty-out (delay ^OutputStream (frame-buffered-tty-out (FileOutputStream. "/dev/tty"))))

(def ^java.io.PrintStream original-stdout System/out)

(def ^java.io.PrintStream original-stderr
  "The process's REAL stderr, captured at load — before `init!` / `init-cli!` point
   `System/err` at the log file. Standalone runtime commands use this stream to
   send diagnostics to the terminal instead of vis.log."
  System/err)

(defn route-svar-logs!
  "Point svar's Trove facade at Telemere so library logs reach `vis.log`
   and the `:db` handler like every vis signal.

   Trove's DEFAULT backend is `taoensso.trove.console`, which writes to
   `*out*`. `init!` / `init-cli!` rebind `*out*` to a BUFFERED
   `io/writer` over the log file, so a console-backed signal sits in
   that buffer and is never flushed - svar logged nothing at all,
   including its SSE stream trace (`-Dsvar.stream.trace=true`, the one
   instrument that says whether a `thinking_delta` reached
   `reasoning-acc`). Idempotent; call before anything talks to a
   provider."
  []
  (trove/set-log-fn! (trove-telemere/get-log-fn)))

(def ^:private problem-levels
  "Signal levels that the problem log keeps: the ones a person reads to find a failure."
  #{:warn :error :fatal})

(def ^:private problem-string-chars
  "Cap for one string value in a problem log line, so a large payload stays readable."
  2000)

(def ^:private problem-collection-items
  "Cap for the items of one collection in a problem log line."
  50)

(def ^:private problem-data-keys
  "Data keys that a problem log line promotes to top-level correlation fields."
  [:iteration :query-id :request-id :status :category :provider :provider-id :model :error])

(defn- problem-value
  "Redact credentials and bound the size of one value for the problem log."
  [value]
  (cond (map? value) (into {}
                           (comp (take problem-collection-items)
                                 (map (fn [[k v]]
                                        [k
                                         (if (and (util/secret-key? k)
                                                  (not (or (nil? v) (number? v) (boolean? v))))
                                           "[REDACTED]"
                                           (problem-value v))])))
                           value)
        (or (sequential? value) (set? value))
        (into [] (comp (take problem-collection-items) (map problem-value)) value)
        (string? value) (util/redact-secret-text (util/truncate value problem-string-chars))
        (or (nil? value) (number? value) (boolean? value) (keyword? value) (uuid? value)) value
        :else (util/redact-secret-text (util/truncate (str value) problem-string-chars))))

(defn- signal-id-text [id] (when (some? id) (if (keyword? id) (subs (str id) 1) (str id))))

(defn problem-log-line
  "One JSON line for a warning or error signal, or nil for a lower level (issue #403).

   The line carries the correlation ids that find the failure again: `session_id`,
   `turn_id`, `turn`, `iteration_id`, `iteration`, `query_id` and `request_id`, plus
   `status`, `category`, `provider` and `error`. Credentials are redacted and large
   values are bounded. Never throws."
  [signal]
  (when (contains? problem-levels (:level signal))
    (try
      (let [ctx
            (or (:ctx signal) {})

            data
            (:data signal)

            data-map
            (when (map? data) data)

            error
            (:error signal)

            row
            (cond-> {:ts (some-> (:inst signal)
                                 str)
                     :level (name (:level signal))
                     :id (signal-id-text (:id signal))
                     :ns (some-> (:ns signal)
                                 str)
                     :msg (some-> (:msg_ signal)
                                  force
                                  str
                                  not-empty)
                     :session-id (:session-soul-id ctx)
                     :turn-id (:session-turn-id ctx)
                     :turn (:turn ctx)
                     :iteration-id (:iteration-id ctx)}
              data-map
              (merge (select-keys data-map problem-data-keys))

              (some? error)
              (assoc :error {:class (.getName (class error)) :message (ex-message error)})

              (and (some? data)
                   (or (nil? data-map) (seq (apply dissoc data-map problem-data-keys))))
              (assoc :data (if data-map (apply dissoc data-map problem-data-keys) data)))]

        (str (wire/json-str (problem-value (into {} (remove (comp nil? val)) row))) "\n"))
      (catch Throwable _ nil))))

(defn problem-log-path
  "This process's problem log: the process log path with `.problems.jsonl` in place of
   `.log`, so it shares the log directory, its date and its retention sweep."
  ^String []
  (str/replace (log-path) #"\.log$" ".problems.jsonl"))

(defn problem-log-handler
  "Telemere file handler that appends `problem-log-line` rows to `path`. It creates
   the file at the first warning or error."
  [path]
  (diagnostic-file-handler {:path path :output-fn problem-log-line}))

(defn install-problem-log!
  "Install the `:file/problems` handler for warnings and errors. Idempotent: the same
   handler id replaces the previous registration."
  []
  (try (tel/add-handler! :file/problems (problem-log-handler (problem-log-path)) {:min-level :warn})
       (catch Throwable _ nil)))

(def ^:private ^:const log-output-flush-bytes
  "Buffered bytes at which `log-path-output-stream` writes without an explicit flush."
  65536)

(defn log-path-output-stream
  "Output stream that appends each flushed chunk to the file at `path`.

   It opens the path again for each write to the file. A log rotation renames the
   file, and the next chunk then goes to the new file at `path`. A stream that keeps
   one open file writes to the renamed part, which the rotation then compresses
   and deletes. A failed write drops its chunk, so a print never throws."
  ^OutputStream [^String path]
  (let [buffer
        (ByteArrayOutputStream.)

        target
        (.toPath (io/file path))

        options
        (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/APPEND])

        drain!
        (fn []
          (when (pos? (.size buffer))
            (try (Files/write ^Path target
                              (.toByteArray buffer)
                              ^"[Ljava.nio.file.OpenOption;" options)
                 (catch java.io.IOException _ nil))
            (.reset buffer)))]

    (proxy [OutputStream] []
      (write
        ([b]
         (locking buffer
           (if (bytes? b)
             (let [^bytes data b]
               (.write buffer data 0 (alength data)))
             (.write buffer (int b)))
           (when (> (.size buffer) (long log-output-flush-bytes)) (drain!))))
        ([b off len]
         (locking buffer
           (.write buffer ^bytes b (int off) (int len))
           (when (> (.size buffer) (long log-output-flush-bytes)) (drain!)))))
      (flush [] (locking buffer (drain!)))
      (close [] (locking buffer (drain!))))))

(defn- redirect-output-to-log!
  "Send System/out, System/err, `*out*` and `*err*` to this process's log file
   through one `log-path-output-stream`, so that they follow its rotation."
  []
  (let [stream
        (log-path-output-stream (log-path))

        print-stream
        (java.io.PrintStream. ^OutputStream stream true "UTF-8")]

    (System/setOut print-stream)
    (System/setErr print-stream)
    (alter-var-root #'*out* (constantly (io/writer stream)))
    (alter-var-root #'*err* (constantly (io/writer stream)))))

(defn init!
  "Redirect System/out and System/err to the log file. Lanterna uses
   tty-in / tty-out for terminal I/O. Call from the TUI entry point."
  []
  (clojure+.error/install!)
  ;; Process-wide print caps via the ROOT binding (not `set!`): under the
  ;; gen-class `-main` / native-image there is no `clojure.main` thread
  ;; binding for these vars, so `set!` throws "Can't change/establish root
  ;; binding". alter-var-root matches the intent (process-wide) and the
  ;; adjacent `*out*`/`*err*` root rebinds.
  (alter-var-root #'*print-level* (constantly 10))
  (alter-var-root #'*print-length* (constantly 100))
  (.mkdirs (io/file (config-dir) "logs"))
  (redirect-output-to-log!)
  ;; svar logs through Trove; its console default would write into the
  ;; buffered `*out*` above and never be flushed. See `route-svar-logs!`.
  (route-svar-logs!)
  (tel/remove-handler! :default/console)
  ;; `main/configure-logging!` may have already installed a `:file`
  ;; handler that points at this process's log path. Without this removal both
  ;; handlers stay live and every signal is appended twice. We own `:file/vis`
  ;; here (rolling, sized, retention-aware); drop the boot handler so only one
  ;; writer remains.
  (tel/remove-handler! :file)
  (tel/add-handler! :file/vis (diagnostic-file-handler {:path (log-path)}) {:min-level :debug})
  (install-problem-log!)
  (tel/call-on-shutdown! (fn []
                           (tel/stop-handlers!))))

(defn init-cli!
  "Logging init for non-TUI processes. Same redirects as init! but
   without the shutdown hook (CLI commands run to completion and exit)."
  []
  (clojure+.error/install!)
  ;; Process-wide print caps via the ROOT binding (not `set!`): under the
  ;; gen-class `-main` / native-image there is no `clojure.main` thread
  ;; binding for these vars, so `set!` throws "Can't change/establish root
  ;; binding". alter-var-root matches the intent (process-wide) and the
  ;; adjacent `*out*`/`*err*` root rebinds.
  (alter-var-root #'*print-level* (constantly 10))
  (alter-var-root #'*print-length* (constantly 100))
  (.mkdirs (io/file (config-dir) "logs"))
  (redirect-output-to-log!)
  ;; Mirror `init!`: svar's Trove logs must reach Telemere, not the
  ;; buffered console writer. See `route-svar-logs!`.
  (route-svar-logs!)
  (tel/remove-handler! :default/console)
  ;; Mirror `init!`: `main/configure-logging!` already installed a
  ;; `:file` handler pointing at the same path. Leaving it alive
  ;; doubles every signal. Drop it before our `:file/vis` handler
  ;; takes over as the single writer.
  (tel/remove-handler! :file)
  (tel/add-handler! :file/vis (diagnostic-file-handler {:path (log-path)}) {:min-level :debug})
  (install-problem-log!))

(defn shutdown!
  "Flush and stop all telemere handlers. Call after the TUI screen
   stops."
  []
  (tel/stop-handlers!))

;;; ── Provider presets ──────────────────────────────────────────────────────

(defn display-label
  "Human-readable label for a provider id. Never persisted.

   A REGISTERED provider extension owns its own branding (`Anthropic (API Key)`,
   `LM Studio`, `OpenAI`) and wins. For every other id — anything a caller wrote
   as `providers: - id: …` in `vis.yml` — that id IS the author's chosen
   spelling, so it is echoed VERBATIM.

   Provider ids are authored display values. Return them verbatim when no registered
   metadata supplies a label."
  [pid]
  (or (catalog/label pid)
      (some-> pid
              name
              not-empty)
      "Provider"))

(defn- trim-trailing-slashes [s] (str/replace (or s "") #"/+$" ""))

(defn- catalog-base-url?
  "True when `url` is just Vis/svar catalog metadata for `provider-id`,
   not a caller-owned custom endpoint. OAuth providers may receive a
   fresher LLM endpoint from token exchange (for Copilot, the proxy host),
   and catalog defaults must not pin traffic to the stale bootstrap host."
  [provider-id url]
  (= (some-> url
             trim-trailing-slashes)
     (some-> (catalog/base-url provider-id)
             trim-trailing-slashes)))

(defn- provider-token-base-url
  [provider-id explicit-url api-url]
  (cond (and api-url (or (nil? explicit-url) (catalog-base-url? provider-id explicit-url))) api-url
        explicit-url explicit-url
        :else api-url))

(defn compatibility-api-style
  "`:api-style` implied by a provider's `compatibility` value, resolved through
   the ONE dialect vocabulary (`config-validation/api-style-aliases`). nil when absent
   or unnameable - config validation rejects an unknown value long before this."
  [compatibility]
  (config-validation/normalize-api-style compatibility))

(defn provider-api-style
  "Effective `:api-style` for a provider map: explicit `api_style` first, then the
   `compatibility` alias, then catalog/preset metadata. Both user-facing keys are
   NORMALIZED here (`openai` -> `:openai-compatible-chat`, `openai_responses` ->
   `:openai-compatible-responses`) because svar `case`s the api-style and any
   value it does not know silently means `/chat/completions`."
  ([provider] (provider-api-style provider (catalog/template (:id provider))))
  ([provider template]
   (or (config-validation/normalize-api-style (:api-style provider))
       (compatibility-api-style (:compatibility provider))
       (:api-style template))))

(defn effective-api-style
  "The wire dialect a provider actually speaks, in precedence order: what the
   user DECLARED (`api_style` / `compatibility`), then what the provider's own
   extension answered when it issued the credential (`get-token-fn`'s
   `api_style`), then the catalog/preset template.

   When nobody names one and the provider carries a `responses_path`, that path
   IS the declaration: only the Responses wire ever posts to it. Reading it as
   chat completions is the silent misroute of issue #152 - a Responses-minted
   tool-call id replayed onto `/chat/completions` and rejected upstream."
  [{:keys [declared runtime template responses-path]}]
  (or declared
      (config-validation/normalize-api-style runtime)
      template
      (when-not (str/blank? responses-path) :openai-compatible-responses)))

(defn provider-base-url
  "Resolve base-url for a provider: explicit field on the provider
   map first (so user-supplied URLs win), then the merged catalog."
  [provider]
  (or (:base-url provider) (catalog/base-url (:id provider))))

;;; ── Svar-native data helpers ────────────────────────────────────────────

(defn model-name
  "Extract the model name string from a model (string or `{:name str}`)."
  [model]
  (cond (string? model) model
        (map? model) (:name model)
        :else nil))

(defn ->svar-model
  "Coerce a model representation to svar-native `{:name str}`."
  ([model] (->svar-model nil model))
  ([_provider-id model]
   (when-let [n (some-> (model-name model)
                        str
                        str/trim
                        not-empty)]
     (let [m (when (map? model) model)]
       (cond-> {:name n}
         ;; Carry through model metadata svar honors but vis historically
         ;; dropped. `:context` is the override knob for providers whose API
         ;; can't report a window (LM Studio's OpenAI-compatible /v1/models);
         ;; it's persisted into config from `svar/models!`'s native-endpoint
         ;; detection so the router uses the real window instead of svar's
         ;; conservative DEFAULT_CONTEXT_LIMIT. No value → svar falls back.
         (:context m)
         (assoc :context (:context m))

         (:input-limit m)
         (assoc :input-limit (:input-limit m))

         (:tokenizer m)
         (assoc :tokenizer (:tokenizer m))

         (:output-limit m)
         (assoc :output-limit (:output-limit m))

         (some? (:tool-call? m))
         (assoc :tool-call? (:tool-call? m))

         (some? (:vision? m))
         (assoc :vision? (:vision? m))

         ;; `is_vision_supported` on a model says whether it takes images. It beats
         ;; the catalog, so a local or private model can declare image input itself.
         (some? (:image-input? m))
         (assoc :vision? (boolean (:image-input? m)))

         (some? (:reasoning? m))
         (assoc :reasoning? (:reasoning? m))

         (some? (:parallel-tool-calls? m))
         (assoc :parallel-tool-calls? (:parallel-tool-calls? m))

         ;; Per-model `:api-style` override, normalized through the same dialect
         ;; vocabulary as the provider key: svar reads `(or (:api-style
         ;; model-map) (:api-style provider))` at request build, so a single
         ;; provider can serve models on DIFFERENT wires (e.g. one endpoint that
         ;; routes some models to /chat/completions and others to /messages).
         ;; Without this carry-through the override is silently dropped; without
         ;; the normalization a near-miss spelling silently means chat.
         (some? (:api-style m))
         (assoc :api-style
           (or (config-validation/normalize-api-style (:api-style m)) (:api-style m))))))))

(def ^:private boot-token-timeout-ms
  "Upper bound on a synchronous boot-time token fetch (OAuth `get-token-fn`).
   `->svar-provider` resolves a token per keyless provider WHILE the router
   builds, and the router builds on the startup path — so a hung/slow token
   endpoint would stall the first frame indefinitely. Bounding it lets the
   provider be skipped (→ onboarding) instead of blocking startup."
  15000)

(defn- with-boot-token-timeout
  "Run token-resolving `thunk` on a worker bounded by `boot-token-timeout-ms`.
   On timeout, cancel and throw so the router build skips this provider (a
   timeout is transport-shaped, never auth-shaped, so it never triggers the
   refresh-before-drop path) rather than hanging first paint."
  [pid thunk]
  (let [fut
        (future (thunk))

        v
        (deref fut boot-token-timeout-ms ::timeout)]

    (if (= v ::timeout)
      (do (future-cancel fut)
          (throw (ex-info (str "Provider "
                               (some-> pid
                                       name)
                               " token fetch timed out after "
                               boot-token-timeout-ms
                               "ms")
                          {:type :vis/token-timeout :provider pid})))
      v)))

(defonce
  ^{:doc
    "Access token last baked into a built router, keyed by provider id.
  `->svar-provider` records the token it resolved via `:provider/get-token-fn`
  here at router-build time. On a 401 the runtime reads it back as the REJECTED
  token — the exact token the failing request sent — so single-flight refresh
  reuse won't hand that same dead token straight back (see loop.clj OAuth 401
  recovery). Correct across multi-tab/multi-process rotation, where the current
  ON-FILE token may already be a peer's fresh one."}
  router-baked-tokens
  (atom {}))

(defn baked-token
  "The access token `->svar-provider` last baked into a router for provider `pid`
   (nil if none). This is the token the live router's requests actually send, so
   it's the correct REJECTED token on a 401 — unlike the current on-file token,
   which a peer tab/process may already have rotated to something fresh."
  [pid]
  (get @router-baked-tokens pid))

(defonce
  ^{:doc
    "Argv of the `api_key_command` a built router last resolved for a provider,
  keyed by provider id. `->svar-provider` records it (and drops it again when the
  provider stops being command-backed) so the RUNTIME can re-run the same helper
  on a 401: the durable provider map is not in hand at the request boundary, and
  the token itself lives only in the credential cache."}
  router-credential-argv
  (atom {}))

(defn command-backed?
  "True when provider `pid`'s live router credential came from an
   `api_key_command`. This is what makes an auth rejection RECOVERABLE for such a
   provider: a short-lived SSO token that expired mid-session can be re-minted by
   asking the helper again, with no OAuth hook involved."
  [pid]
  (contains? @router-credential-argv pid))

(defn command-token
  "Provider `pid`'s CURRENT command-backed token, served from the credential
   cache — the helper re-runs only after `invalidate-credential-command!` or a
   TTL lapse, so this is cheap at request frequency.

   nil when `pid` is not command-backed or its helper is currently failing, so a
   caller keeps whatever credential it already holds and normal error handling
   stays authoritative."
  [pid]
  (when-let [argv (get @router-credential-argv pid)]
    (:token (cred/resolve! pid argv))))

(defn- forget-credential-argv!
  "Stop treating `pid` as command-backed: it now resolves its credential some
   other way (a literal key, an OAuth hook, or not at all). Without this a
   removed `api_key_command` would keep overriding the new credential."
  [pid]
  (swap! router-credential-argv dissoc pid)
  nil)

(defn provider-credential-message
  "The message shown when a provider's `api_key_command` cannot produce a token.

   Mirrors `provider-env-message`'s shape — `can't use <provider>: <reason>` — so
   every channel renders both credential gaps identically. `reason` is the
   executor's own non-secret verdict (missing program, exit code, timeout, blank
   output); the helper's STDOUT is the credential and never reaches here."
  [provider-id reason]
  (str "can't use " (if (keyword? provider-id) (name provider-id) (str provider-id)) ": " reason))

(defn apply-model-metadata
  "Merge learned budgets only into the matching account/endpoint. Explicit model
   settings win. Learned data remains separate in config so a refresh can update it."
  [provider metadata]
  (if (= (:identity metadata) (svar/model-catalog-identity provider))
    (let [by-name (into {} (map (juxt :name identity)) (:models metadata))]
      (-> provider
          (assoc ::configured-models (:models provider)
                 ::model-catalog-identity (:identity metadata))
          (update :models
                  #(mapv (fn [model]
                           (merge (by-name (:name model)) model))
                         %))))
    provider))

(defn ->svar-provider
  "Coerce a provider map to svar-native shape (`:id`, `:api-key`,
   `:base-url`, `:api-style`, `:models`, optional `:responses-path`,
   optional `:llm-headers`, and Vis-owned `:network` request defaults).

   Resolve `:base-url` from configuration or the provider template
   (registered preset, then svar's catalog). A credential callback's
   `:api-url` replaces that URL only when no endpoint is configured or it
   matches the preset/catalog default; a custom configured endpoint wins.
   Forward the resolved URL because svar cannot recover extension-only presets.

   When `:api-key` is nil, look the provider up in the global
   provider registry (registry.clj) and call its
   `:provider/get-token-fn` to resolve a usable token. Each provider
   implementation handles its own auth lifecycle (OAuth refresh,
   env-var fallback, provider-specific headers, ...) so this fn stays
   provider-agnostic and never references a concrete provider ns by
   name."
  [provider]
  (let [pid
        (:id provider)

        template
        (catalog/template pid)

        ;; A literal `:api-key` always wins. Otherwise a configured
        ;; `:api-key-command` is exec'd (single-flight, cached, no shell) and its
        ;; trimmed stdout becomes the token — the short-lived-SSO credential path.
        ;; It is baked into the router like any other token but NEVER travels back
        ;; onto the provider map, so no write path can persist it.
        api-key
        (if-let [literal (:api-key provider)]
          (do (forget-credential-argv! pid) literal)
          (if-let [argv (:api-key-command provider)]
            (let [{:keys [token error]} (cred/resolve! pid argv)]
              (when error
                (throw (ex-info (provider-credential-message pid error)
                                {:type :vis/credential-command-failed :provider pid})))
              ;; Remember the ARGV (never the token): a mid-turn 401 must be able to
              ;; ask THIS helper again at the next request boundary, exactly as an
              ;; OAuth provider force-refreshes its token.
              (swap! router-credential-argv assoc pid argv)
              (swap! router-baked-tokens assoc pid token)
              token)
            (forget-credential-argv! pid)))

        ;; Local no-auth presets (ollama, lmstudio) ship a dummy api-key in
        ;; svar's catalog; svar's `models!` sends it as an HTTP header, and a
        ;; nil value throws (null HTTP header value) — the reason local model
        ;; catalogs come back empty. Forward the catalog key when the caller
        ;; configured none. Cloud presets have no catalog key, so unaffected.
        catalog-api-key
        (catalog/placeholder-api-key pid)

        models
        (->> (:models provider)
             (keep #(->svar-model pid %))
             vec)

        static-url
        (or (:base-url provider) (:base-url template))

        ;; What the CONFIG declares, kept apart from the template so a dialect the
        ;; provider's own extension answers at runtime can sit between them.
        declared-api-style
        (or (config-validation/normalize-api-style (:api-style provider))
            (compatibility-api-style (:compatibility provider)))

        explicit-headers
        (:llm-headers provider)

        static-headers
        (or explicit-headers (:llm-headers template))

        explicit-responses
        (:responses-path provider)

        static-responses
        (or explicit-responses (:responses-path template))

        static-api-style
        (effective-api-style {:declared declared-api-style
                              :template (:api-style template)
                              :responses-path static-responses})

        ;; `is_stateless: true` — this endpoint cannot resolve item ids minted by
        ;; another backend (LiteLLM/Azure multi-resource), so svar must not replay
        ;; server-minted Responses item ids to it.
        explicit-stateless
        (:stateless-items? provider)

        ;; `is_vision_supported: false` — this endpoint refuses image content parts
        ;; outright (a gateway answering `unknown variant image_url, expected text`
        ;; with HTTP 400), whatever image input the catalog claims for its models.
        explicit-image-input
        (:image-input? provider)

        ;; Provider-default request-body params (e.g. LM Studio sampler
        ;; defaults from the preset). svar merges these as the lowest
        ;; precedence layer, so an explicit per-provider config override
        ;; and any per-turn :extra-body still win. Presets spell members as
        ;; JSON names, like vis.yml, so a configured member replaces the
        ;; preset's; svar converts the keys when it reads the layer.
        merged-extra-body
        (not-empty (merge (:extra-body template) (:extra-body provider)))

        ;; Kept on the pre-normalized provider so Vis can reattach it after svar
        ;; normalizes the router. Explicit provider config wins over its preset.
        merged-network
        (not-empty (merge (:network template) (:network provider)))

        get-token-fn
        (when (nil? api-key)
          (some-> (registry/provider-by-id pid)
                  :provider/get-token-fn))]

    (apply-model-metadata
      (if get-token-fn
        (let [{:keys [token api-url llm-headers responses-path api-style cache-account]}
              (with-boot-token-timeout pid get-token-fn)

              url
              (provider-token-base-url pid static-url api-url)

              merged-headers
              (or explicit-headers llm-headers (:llm-headers template))

              merged-response
              (or explicit-responses responses-path (:responses-path template))

              resolved-api-style
              (effective-api-style {:declared declared-api-style
                                    :runtime api-style
                                    :template (:api-style template)
                                    :responses-path merged-response})]

          ;; Remember the token this router bakes in, so a later 401 can hand the
          ;; single-flight refresh the EXACT token that failed as `rejected`.
          (swap! router-baked-tokens assoc pid token)
          (cond-> {:id pid :models models :api-key token}
            url
            (assoc :base-url url)

            cache-account
            (assoc :cache-account cache-account)

            resolved-api-style
            (assoc :api-style resolved-api-style)

            merged-response
            (assoc :responses-path merged-response)

            (some? explicit-stateless)
            (assoc :stateless-items? (boolean explicit-stateless))

            (some? explicit-image-input)
            (assoc :image-input? (boolean explicit-image-input))

            merged-headers
            (assoc :llm-headers merged-headers)

            merged-extra-body
            (assoc :extra-body merged-extra-body)

            merged-network
            (assoc :network merged-network)))
        (cond-> {:id pid :models models}
          (or api-key catalog-api-key)
          (assoc :api-key (or api-key catalog-api-key))

          static-url
          (assoc :base-url static-url)

          static-api-style
          (assoc :api-style static-api-style)

          static-responses
          (assoc :responses-path static-responses)

          (some? explicit-stateless)
          (assoc :stateless-items? (boolean explicit-stateless))

          (some? explicit-image-input)
          (assoc :image-input? (boolean explicit-image-input))

          static-headers
          (assoc :llm-headers static-headers)

          merged-extra-body
          (assoc :extra-body merged-extra-body)

          merged-network
          (assoc :network merged-network)))
      (:model-metadata provider))))

;;; ── Config I/O ──────────────────────────────────────────────────────────

(def ^:private verbatim-key-subtrees
  "String-keyed subtrees owned by users, wire protocols or the machine's own learned
   facts. Their keys stay exact — a provider id or a model name is data, never a
   contract key to be adapted."
  #{"environment" "env" "headers" "llm_headers" "extra_body" "toggles" "pricing" "context_limits"
    "vision_memory" "extensions" "runtime_settings"})

(def ^:private keyword-valued-keys
  "Known scalar fields whose internal runtime representation is a keyword."
  #{"id" "backend" "api_style" "compatibility"})

(def svar-wire->runtime
  "svar owns these ?-suffixed keyword contracts (`:tool-call?`, `:check-context?`,
   `:respect-retry-after?`, `:fallback-provider?`); every wire surface that feeds
   svar — vis.yml and a `vis.Provider(...)` extension alike — spells them `is_*`,
   because a wire key carries no `?`. They are the ONE place the mechanical
   `wire/engine-key` mirror does not apply, so they map through this table
   EXPLICITLY, at whatever seam decodes them. A foreign contract earns a named
   table; it never earns a convention that rewrites every other key with it."
  {"is_tool_calls_supported" :tool-call?
   "is_check_context" :check-context?
   "is_respect_retry_after" :respect-retry-after?
   "is_fallback_provider" :fallback-provider?
   "is_stateless" :stateless-items?
   "is_vision_supported" :image-input?
   "is_reasoning" :reasoning?
   "is_parallel_tool_calls" :parallel-tool-calls?})

(def wire-key-aliases
  "Old spellings of `svar-wire->runtime` keys. Vis still reads them, so existing
   configuration and extensions keep working. The new key wins when both are set."
  {"is_tool_call" "is_tool_calls_supported" "is_image_input" "is_vision_supported"})

(defn canonical-wire-keys
  "`m` with each old key of `wire-key-aliases` renamed to its new key. `key-fn`
   turns a wire key into the key spelling that `m` uses."
  ([m] (canonical-wire-keys m identity))
  ([m key-fn]
   (reduce-kv (fn [m old new]
                (let [old-key
                      (key-fn old)

                      new-key
                      (key-fn new)]

                  (if (contains? m old-key)
                    (cond-> (dissoc m old-key)
                      (not (contains? m new-key))
                      (assoc new-key (get m old-key)))
                    m)))
              m
              wire-key-aliases)))

(def ^:private runtime->svar-yaml
  "Write-path inverse of `svar-wire->runtime`."
  {:tool-call? "is_tool_calls_supported"
   :check-context? "is_check_context"
   :respect-retry-after? "is_respect_retry_after"
   :fallback-provider? "is_fallback_provider"
   :stateless-items? "is_stateless"
   :image-input? "is_vision_supported"
   :reasoning? "is_reasoning"
   :parallel-tool-calls? "is_parallel_tool_calls"})

(def ^:private runtime-keywords
  "Finite YAML key vocabulary used by internal keyword-keyed domain maps.
   Unknown/user-owned keys remain strings; no YAML key is passed to `keyword`."
  (merge (into {}
               (map (juxt (comp #(str/replace % "-" "_") name) identity))
               #{:providers :default-provider :default-model :fallback-provider :fallback-model
                 :router :system-prompt :workspace :enabled :filesystem :jail :network :environment
                 :db-spec :grep :toggles :tui-settings :mcp :name :context :input-limit
                 :output-limit :tokenizer :model-metadata :identity :id :api-key :api-key-command
                 :models :base-url :api-style :compatibility :responses-path :llm-headers
                 :extra-body :rate-limit :budget :tokens :same-provider-delays-ms :fallback-after-ms
                 :timeout-ms :ttft-timeout-ms :first-byte-timeout-ms :idle-timeout-ms
                 :semantic-timeout-ms :max-retries :initial-delay-ms :multiplier :max-tokens
                 :max-cost :pricing :context-limits :output-reserve :failure-threshold :recovery-ms
                 :transient-status-codes :window-ms :cooldown-ms :max-wait-ms :allow-read-write
                 :allow-read :deny-read :deny-write :path :access :description :inbound-ports
                 :deny-exec :allowed-domains :denied-domains :exclude-domains :allow-private :rules
                 :host :methods :allow :method :text :is-replace :include-gitignored-paths
                 :always-exclude :backend :theme-name :contributors-disabled :servers :transport
                 :command :args :cwd :env :url :headers :runtime-settings
                 :titling :mode :provider :gateway :advertise :reasoning-level :reasoning-effort
                 :runtime})
         svar-wire->runtime))

(defn runtime-config
  "Adapt an already-validated string-keyed YAML map to Vis' internal domain maps.
   Only the finite keys in `runtime-keywords` become keywords. User-defined map keys
   remain strings, and parsing/validation never uses this adapter."
  [v]
  (cond (map? v) (into {}
                       (map (fn [[k val]]
                              (let [runtime-key (get runtime-keywords k k)]
                                [runtime-key
                                 (cond (contains? verbatim-key-subtrees k) val
                                       (and (string? val) (contains? keyword-valued-keys k))
                                       (keyword val)
                                       :else (runtime-config val))])))
                       (canonical-wire-keys v))
        (sequential? v) (mapv runtime-config v)
        :else v))

;; `${NAME}` environment interpolation
;;
;; A config file must never have to CARRY a secret. `api_key: ${OPENAI_API_KEY}`
;; resolves from the process environment when config is read, in every tier
;; (`vis.yml`, `.vis/config.yml`, `~/.vis/config.yml`, `~/.vis/state.yml`).
;;
;; An UNSET var is deliberately NOT a load failure. Vis is a long-lived gateway
;; whose config is re-read live and on `/reload`, so aborting the load would let
;; ONE unused provider's missing var kill a session running happily on a healthy
;; provider — the same class of collateral damage `read-yaml-config-map-lenient`
;; exists to prevent. The reference is left VERBATIM instead, which makes the
;; result self-describing: after interpolation, anything still matching
;; `env-ref-pattern` IS, by construction, an unresolved reference. That is what
;; `unresolved-env-refs` reads back for the provider verdict
;; (`providers/provider-status`), for `vis-agent doctor`, and for the hard error raised
;; the moment a user EXPLICITLY selects such a provider
;; (`providers/save-default-selection!`). Fail at the point of intent, never
;; globally.

(def ^:private env-ref-pattern
  "`${NAME}` — the ONE supported spelling. Bare `$NAME` is deliberately NOT
   recognised: it cannot be told apart from a value that legitimately starts
   with `$`, and two spellings for one feature is exactly the ambiguity the
   snake_case-only key contract exists to rule out."
  #"\$\{([A-Za-z_][A-Za-z0-9_]*)\}")

(defn env-refs
  "Distinct env var names referenced as `${NAME}` inside string `s`, in order.
   nil for a non-string."
  [s]
  (when (string? s) (into [] (comp (map second) (distinct)) (re-seq env-ref-pattern s))))

(defonce ^:private env-ref-values
  ;; resolved-value -> the `${NAME}` spelling that produced it, recorded ONLY for
  ;; WHOLE-value references (`api_key: ${K}`, never `url: https://${H}/v1`) —
  ;; the only shape a write can unambiguously map back. Read by
  ;; `restore-env-refs`; see its docstring for why the inverse must exist.
  (atom {}))

(defn- interpolate-env-string
  [^String s]
  (if-let [whole (re-matches env-ref-pattern s)]
    (if-let [v (System/getenv (second whole))]
      (do (swap! env-ref-values assoc v s) v)
      s)
    (str/replace s
                 env-ref-pattern
                 (fn [[all var-name]]
                   (or (System/getenv var-name) all)))))

(defn- map-config-strings
  [f v]
  (letfn [(walk [owner x]
            (cond
              (string? x) (f x)
              (map? x) (into (empty x)
                             (map (fn [[k val]]
                                    [k (if (and (= k "runtime_settings")
                                                (#{[] ["workspace" "filesystem" :entry]} owner))
                                         val
                                         (walk (conj owner k) val))]))
                             x)
              (sequential? x) (mapv #(walk (conj owner :entry) %) x)
              :else x))]
    (walk [] v)))

(defn interpolate-env
  "Replace `${NAME}` in config values except in runtime-owned settings.
   Map keys and references to unset variables stay unchanged."
  [v]
  (map-config-strings interpolate-env-string v))

(defn restore-env-refs
  "Inverse of `interpolate-env`, applied on the WRITE path: any string equal to a
   value this process resolved from a WHOLE-value `${NAME}` reference is written
   back as `${NAME}`.

   Without this the feature would silently DE-reference itself. Every
   read-modify-write into `~/.vis/state.yml` — a theme flip, a toggle listener, a
   provider edit — re-serializes maps that may have travelled through
   `load-config`, and would bake the PLAINTEXT secret onto disk. The entire point
   of `${NAME}` is that the secret never lands in a file, so the guard belongs at
   the single write boundary (`save-config!`) rather than in every caller."
  [v]
  (let [by-value @env-ref-values]
    (if (empty? by-value)
      v
      (map-config-strings #(get by-value % %) v))))

(defn unresolved-env-refs
  "Env var names still spelled `${NAME}` anywhere in `v` AFTER interpolation —
   i.e. exactly the referenced vars this process has no value for. Sorted and
   distinct. Walks strings, map VALUES, and sequences."
  [v]
  (letfn [(walk [acc x]
            (cond (string? x) (into acc (env-refs x))
                  (map? x) (reduce walk acc (vals x))
                  (sequential? x) (reduce walk acc x)
                  :else acc))]
    (vec (sort (walk #{} v)))))

(defn provider-env-gap
  "Sorted vec of env vars ONE provider map still references but that are unset,
   or nil when the provider resolved completely."
  [provider]
  (not-empty (unresolved-env-refs provider)))

(defn provider-env-message
  "The message shown when an env-gapped provider is reached for. Names the
   provider and every unset var and NOTHING else — it carries no config value, so
   a half-resolved secret can never leak through it into a log or a dialog."
  [provider-id env-vars]
  (str "can't use "
       (if (keyword? provider-id) (name provider-id) (str provider-id))
       ": "
       (str/join ", " env-vars)
       (if (next env-vars) " are not set" " is not set")))

(defn provider-credential-gap
  "The ONE non-secret reason `provider` cannot currently produce a credential,
   or nil when it can.

   Two sources, checked in that order:

     - an unresolved `${NAME}` anywhere in the entry (`provider-env-gap`);
     - an `api_key_command` that cannot currently produce a token — missing
       executable, non-zero exit, timeout, or blank stdout.

   Returns `{:reason <human string> :env-vars [...]|nil}`. `:reason` is safe to
   log, render and put in an error: it names the provider, the unset vars or the
   PROGRAM, and never the command's stdout.

   This is the single seam every availability decision reads — provider status,
   `vis-agent doctor`, router-build exclusion and the hard error raised when a
   user explicitly selects the provider — so a command-backed credential behaves
   exactly like an unset `${NAME}` everywhere, by construction."
  [provider]
  (if-let [env-vars (provider-env-gap provider)]
    {:reason (provider-env-message (:id provider) env-vars) :env-vars env-vars}
    (when-let [error (:error (cred/resolve! (:id provider) (:api-key-command provider)))]
      {:reason (provider-credential-message (:id provider) error) :env-vars nil})))

(defn provider-credential-gap-cached
  "`provider-credential-gap` restricted to what is ALREADY known: the env check is
   pure, and a credential command is only consulted through its cache.

   Paint paths (`providers/initial-provider-status`) must never fork a subprocess
   to draw a frame, so an unprobed helper yields nil here and the card renders as
   loading until the real background probe answers."
  [provider]
  (if-let [env-vars (provider-env-gap provider)]
    {:reason (provider-env-message (:id provider) env-vars) :env-vars env-vars}
    (when-let [error (:error (cred/peek-token (:id provider) (:api-key-command provider)))]
      {:reason (provider-credential-message (:id provider) error) :env-vars nil})))

(defn provider-credential-error
  "`provider-credential-gap`'s message, or nil. Convenience for call sites that
   only render the reason."
  [provider]
  (:reason (provider-credential-gap provider)))

(defn invalidate-credential-command!
  "Forget the memoized `api_key_command` token for provider `pid`, so the next
   router build re-execs the helper.

   The 401 recovery path lives in `loop.clj` and must not reach past this ns into
   the credential executor, so the one-line hook belongs here beside the rest of
   the credential seam."
  [pid]
  (cred/invalidate! pid))

(defn provider-env-gaps
  "`provider-id -> reason` for every provider in `config` that cannot currently
   authenticate; an empty map when the whole fleet resolved. Covers unset
   `${NAME}` references AND failing `api_key_command` helpers."
  [config]
  (into (sorted-map)
        (keep (fn [p]
                (when-let [{:keys [reason env-vars]} (provider-credential-gap p)]
                  [(:id p) (or env-vars [reason])])))
        (:providers config)))

(defonce ^:private warned-env-gaps
  ;; Sets of missing vars already warned about. `load-config` runs on the live
  ;; per-turn path, so an unconditional log would repeat the same line every turn.
  (atom #{}))

(defn- warn-unresolved-env-refs!
  [missing]
  (when-let [env-vars (not-empty (vec (sort missing)))]
    (when-not (contains? @warned-env-gaps env-vars)
      (swap! warned-env-gaps conj env-vars)
      (tel/log! {:level :warn
                 :id ::config-env-unresolved
                 :data {:env-vars env-vars}
                 :msg (str "config references unset environment variables: "
                           (str/join ", " env-vars)
                           " — left verbatim; providers that need them stay unusable")}))))

(defn- resolve-env-config
  "Interpolate a merged raw config and warn ONCE per missing-var set."
  [raw]
  (let [missing (volatile! #{})
        resolved (map-config-strings (fn [s]
                                       (let [value (interpolate-env-string s)]
                                         (when-let [refs (seq (env-refs value))]
                                           (vswap! missing into refs))
                                         value))
                                     raw)]
    (warn-unresolved-env-refs! @missing)
    resolved))

(defn- yaml-file-stamp
  "Path, nanosecond mtime, size and file key; absent files retain their path in the stamp.
   The file key names the file that a link resolves to, so a moved link reads again."
  [path]
  (let [f (io/file path)]
    (if (.isFile f)
      (if-let [^java.nio.file.attribute.BasicFileAttributes attrs
               (try (Files/readAttributes (.toPath f)
                                          java.nio.file.attribute.BasicFileAttributes
                                          ^"[Ljava.nio.file.LinkOption;"
                                          (make-array java.nio.file.LinkOption 0))
                    (catch java.io.IOException _ nil))]
        [path (.to (.lastModifiedTime attrs) java.util.concurrent.TimeUnit/NANOSECONDS)
         (.size attrs) (.fileKey attrs)]
        [path (.lastModified f) (.length f)])
      [path nil nil])))

(def ^:private yaml-config-cache-limit 256)

(def ^:private empty-yaml-config-cache {:entries {} :order clojure.lang.PersistentQueue/EMPTY})

(defonce ^:private yaml-config-cache
  ;; One delayed parse per path/stamp. FIFO bounds retained workspaces and secrets;
  ;; sharing the delay coalesces concurrent misses without a global parsing lock.
  (atom empty-yaml-config-cache))

(defn- cache-yaml-entry
  [cache path entry]
  (if (= (:stamp entry) (get-in cache [:entries path :stamp]))
    cache
    (let [present?
          (contains? (:entries cache) path)

          cache
          (if (and (not present?) (>= (count (:entries cache)) (long yaml-config-cache-limit)))
            (-> cache
                (update :entries dissoc (peek (:order cache)))
                (update :order pop))
            cache)]

      (cond-> (assoc-in cache [:entries path] entry)
        (not present?)
        (update :order conj path)))))

(defn- parse-yaml-config-map
  "Parse one YAML file to its string-keyed representation WITHOUT spec
   validation. nil when absent / malformed / not a map. Shared by the strict
   `read-yaml-config-map` and the lenient machine-store fallback. Reuses raw
   parses by absolute path, nanosecond mtime, size and file key, including nil results;
   validation and environment interpolation remain outside the cache.

   No configuration keys are changed during parsing: `jail:` is the ONE confinement block, so
   a top-level `sandbox:` or `filesystem:` is not silently folded into it — the
   closed schema refuses the key by name instead of an operator believing a word
   Vis stopped reading."
  [path]
  (let [;; The stamp, not a resolved path, tells a changed file apart. Resolving the
        ;; path cost most of each read, and every turn reads these files many times.
        path
        (.getAbsolutePath (io/file path))

        stamp
        (yaml-file-stamp path)

        cached
        (get-in @yaml-config-cache [:entries path])]

    (if (= stamp (:stamp cached))
      @(:value cached)
      (let [entry
            {:stamp stamp
             :value (delay (when (second stamp)
                             (let [raw (try (yamlstar/load (slurp path)) (catch Exception _ nil))]
                               (when (map? raw) raw))))}

            cache
            (swap! yaml-config-cache cache-yaml-entry path entry)]

        @(get-in cache [:entries path :value])))))

(def ^:private distribution
  (delay (-> (io/resource "META-INF/vis/distribution.json")
             (slurp :encoding "UTF-8")
             wire/parse-json)))

(defn distribution-config "Return the defaults and options for this distribution." [] @distribution)

(defn- migrate-stored-config
  [config]
  (legacy/migrate config (get (distribution-config) "legacy_runtime_settings")))

(defn- read-yaml-config-map
  "Parse one YAML file and validate its original string-keyed JSON shape.
   Absent, malformed, and non-map documents return nil; invalid maps throw.
   Migrate stored settings at this boundary. `prepare` may also remove retired keys
   from machine-owned files."
  ([path] (read-yaml-config-map path identity))
  ([path prepare]
   (when-let [normalized (some-> (parse-yaml-config-map path)
                                 migrate-stored-config
                                 prepare)]
     (config-validation/assert-config! normalized path))))

(defn- read-yaml-config-map-lenient
  "Like `read-yaml-config-map` but never lets an invalid config FILE crash the
   live per-turn load path. On a `:vis/invalid-config` violation it logs one
   warning and returns the leniently parsed (unvalidated) map instead of
   throwing, so a transient/out-of-sync `vis.yml`, overlay, or machine store
   never kills a running session mid-turn — the next `save!`/`/reload`
   re-validates. Strict validation still guards the WRITE path (`save-config!`)."
  ([path] (read-yaml-config-map-lenient path identity))
  ([path prepare]
   (try (read-yaml-config-map path prepare)
        (catch clojure.lang.ExceptionInfo e
          (if (= :vis/invalid-config (:type (ex-data e)))
            (do (tel/log!
                  {:level :warn
                   :id ::config-file-invalid
                   :data {:source path :problems (:problems (ex-data e))}
                   :msg
                   "config file failed the contract; loading leniently so the session survives"})
                (some-> (parse-yaml-config-map path)
                        migrate-stored-config
                        prepare))
            (throw e))))))

(defn- project-config-yaml-paths
  "YAML candidates for the hidden `.vis/` project overlay tier."
  []
  [(str (workspace/cwd) "/.vis/config.yml") (str (workspace/cwd) "/.vis/config.yaml")])

(defn- project-root-yaml-paths
  "YAML candidates for the visible project-root tier: `vis.yml` / `vis.yaml`."
  []
  [(str (workspace/cwd) "/vis.yml") (str (workspace/cwd) "/vis.yaml")])

(defn- global-config-yaml-paths
  "YAML candidates for the hand-written global tier under `~/.vis`:
   `config.yml` / `config.yaml` plus `vis.yml` / `vis.yaml` for symmetry with the
   project-root spelling. First existing file wins."
  []
  (mapv (fn [n]
          (str (config-dir) "/" n))
        ["config.yml" "config.yaml" "vis.yml" "vis.yaml"]))

(defn deep-merge-config
  "Merge configuration tiers recursively; extension definitions remain atomic per name."
  [& maps]
  (letfn [(merge* [a b]
            (cond (nil? a) b
                  (nil? b) a
                  (and (map? a) (map? b)) (merge-with merge* a b)
                  :else b))]
    (let [merged (reduce merge* nil maps)]
      (if (some #(contains? % "extensions") maps)
        (assoc merged "extensions" (apply merge (map #(get % "extensions") maps)))
        merged))))

(def always-loaded-config-keys
  "Global keys that every session loads and saves, also without the global tier:
   providers with their sign-in data, the person's model choice and machine-derived
   provider memory."
  (into #{"providers" "default_provider" "default_model" "fallback_provider" "fallback_model"}
        config-validation/derived-machine-keys))

(defn- global-tier-view
  "`raw` as the current session sees it: complete, or only `always-loaded-config-keys`
   when the session does not read the global tier."
  [raw]
  (if (sources/source-enabled? "global")
    raw
    (not-empty (select-keys raw always-loaded-config-keys))))

(defn assert-source-enabled!
  "Throw a 409 error when the current session does not read tier `source`, so a
   write never lands in a file that the session ignores. `what` names the change."
  [source what]
  (when-not (sources/source-enabled? source)
    (throw (ex-info (str "This session does not use "
                         source
                         " configuration (--no-"
                         source
                         "), so it cannot change "
                         what
                         ". Start a session without --no-"
                         source
                         " or --vanilla to change it.")
                    {:status 409 :type :config/source-disabled :source source}))))

(defn- assert-machine-change-allowed!
  "Refuse a machine-store change outside `always-loaded-config-keys` when the
   session does not read the global tier."
  [before after]
  (when-not (sources/source-enabled? "global")
    (when-let [changed (not-empty (sort (remove always-loaded-config-keys
                                          (filter #(not= (get before %) (get after %))
                                                  (distinct (concat (keys before)
                                                                    (keys after)))))))]
      (assert-source-enabled! "global" (str (str/join ", " changed) " in ~/.vis/state.yml")))))

(def ^:private machine-store-cache
  ;; `{:stamp … :value …}` memo for `read-machine-store`: every settings read (toggles,
  ;; definitions, layer merges, MCP server lists) used to slurp and schema-check the
  ;; whole state.yml. One mtime+size stamp of that file replaces the parse, and every
  ;; writer goes through `invalidate-config-cache!`.
  (atom nil))

(defn- read-machine-store*
  "Read `~/.vis/state.yml` completely: the parsed store without caching. Invalid
   derived blocks and retired keys are dropped so that a stored value cannot refuse
   the person's next write."
  []
  (let [raw
        (read-yaml-config-map-lenient (state-path) config-validation/without-retired-keys)

        [config dropped]
        (config-validation/without-invalid-derived raw)]

    (when (seq dropped)
      (tel/log! {:level :warn
                 :id ::derived-store-block-dropped
                 :data {:keys (vec (sort dropped)) :path (state-path)}}
                "Ignoring a machine-written memory block the config contract rejects"))
    (dissoc config "environment")))

(defn- read-machine-store
  "Read `~/.vis/state.yml` completely, for writers and for `load-global-config-raw`,
   reusing the parsed store while the file stamp is unchanged."
  []
  (let [stamp
        (yaml-file-stamp (state-path))

        cached
        @machine-store-cache]

    (if (and cached (= (:stamp cached) stamp))
      (:value cached)
      (let [value (read-machine-store*)]
        (reset! machine-store-cache {:stamp stamp :value value})
        value))))

(defn load-global-config-raw
  "Load the machine-written global store as a config map (or nil): `~/.vis/state.yml`.
   Explicit global workspace and jail settings belong here; project environment
   variables do not. Hand-written YAML stays outside the read-modify-write store.

   A session without the global tier sees only `always-loaded-config-keys`. All
   authored configuration is validated before writing."
  []
  (global-tier-view (read-machine-store)))

(defn load-global-yaml-config-raw
  "Load only the hand-written global YAML tier: the first existing of
   `~/.vis/config.yml` / `config.yaml` / `vis.yml` / `vis.yaml`, or nil. This
   hand-written base is deep-merged UNDER the machine-written `~/.vis/state.yml`
   store (`state.yml` wins per key), keeping user-authored config separate from
   the RMW machine file. A session without the global tier sees only
   `always-loaded-config-keys`."
  []
  (some-> (some read-yaml-config-map-lenient (global-config-yaml-paths))
          global-tier-view))

(defn extension-artifact-limits
  "Return the host limits for one prepared extension artifact."
  []
  (let [merged
        (binding [sources/*config-sources* nil]
          (deep-merge-config (load-global-yaml-config-raw) (load-global-config-raw)))

        policy
        (get merged "extension_artifact_limits" {})

        properties
        (get-in (document/schema-document "config")
                ["$defs" "extensionArtifactLimits" "properties"])]

    (when-not (document/valid? "config" "extensionArtifactLimits" policy)
      (throw (ex-info "Set valid extension artifact limits in the global configuration."
                      {:vis/user-error true})))
    (merge (into {}
                 (map (fn [[key schema]]
                        [key (get schema "default")]))
                 properties)
           policy)))

(defn load-project-config-raw
  "Load the hidden project overlay tier: the first existing of
   `<workspace>/.vis/config.yml` / `.vis/config.yaml`, or nil. Skipped when
   the overlay dir resolves to the global `~/.vis` store, so running Vis from
   $HOME never aliases a global file as a project overlay, and when the session
   does not read the project tier."
  []
  (let [overlay-dir (io/file (workspace/cwd) ".vis")]
    (when (and (sources/source-enabled? "project")
               (not= (.getCanonicalPath overlay-dir) (.getCanonicalPath (io/file (config-dir)))))
      (some read-yaml-config-map-lenient (project-config-yaml-paths)))))

(def user-only-config-keys
  "The four keys the VISIBLE, committed project file may not decide: the router's
   default pair and its fallback pair. Which provider a developer is entitled to
   (account, quota, corporate entitlement) and which model they pay for is a
   PERSON's decision, never a property of the repository — and the project-root
   tier merges LAST over `~/.vis`, so a committed one silently replaced every
   teammate's own selection on the first clone. They stay legal in every file a
   person owns: `~/.vis/config.yml`, the machine-written `~/.vis/state.yml`, and
   the gitignored `<cwd>/.vis/config.yml` overlay."
  #{"default_provider" "default_model" "fallback_provider" "fallback_model"})

(defonce ^:private warned-project-root-routing
  ;; `{[path keys] …}` already warned about. `load-config-raw` re-reads on every
  ;; source edit and every `/reload`, so an unconditional log would repeat the
  ;; same line all session.
  (atom #{}))

(defn- without-user-only-keys!
  "Strip `user-only-config-keys` from the committed project-root map, warning
   ONCE per file and key set. Never throws: the rest of the file is legitimate
   project config and the session must keep loading."
  [^String path raw]
  (when-let [dropped (not-empty (vec (sort (filter #(contains? raw %) user-only-config-keys))))]
    (let [seen [path dropped]]
      (when-not (contains? @warned-project-root-routing seen)
        (swap! warned-project-root-routing conj seen)
        (tel/log! {:level :warn
                   :id ::project-root-routing-keys-ignored
                   :data {:source path :keys dropped}
                   :msg (str path
                             " sets "
                             (str/join ", " dropped)
                             " — ignored, because provider and model selection is per user,"
                             " not per repository. Set it in ~/.vis/config.yml, or in this"
                             " project's gitignored .vis/config.yml overlay")}))))
  (reduce dissoc raw user-only-config-keys))

(defn load-project-root-config-raw
  "Load the visible project-root tier: the first existing of
   `<workspace>/vis.yml` / `vis.yaml`, or nil. Nil also when the session does not
   read the project tier. This file is COMMITTED, so `user-only-config-keys` are
   dropped from it with one warning — see that Var. The MCP servers of the shared
   Claude Code file `.mcp.json` join this tier; a `vis.yml` server of the same
   name replaces the `.mcp.json` server."
  []
  (when (sources/source-enabled? "project")
    (let [root
          (some (fn [path]
                  (when-let [raw (read-yaml-config-map-lenient path)]
                    (without-user-only-keys! path raw)))
                (project-root-yaml-paths))

          shared
          (mcp-json/servers)]

      (if (seq shared) (update-in (or root {}) ["mcp" "servers"] #(merge shared %)) root))))

(defn load-project-tiers-raw
  "Merge the workspace's project tiers, the hidden overlay over the committed root file:
   the part of `load-config-raw` that outranks the machine store."
  []
  (deep-merge-config (load-project-root-config-raw) (load-project-config-raw)))

(defn extension-glob-source?
  "True when a declared extension `source` is a local glob pattern. A glob names
   extension entries that load in place; it never names a package to install."
  [source]
  (boolean (and (string? source) (not (str/includes? source "://")) (re-find #"[*?\[]" source))))

(defn extension-package-scopes
  "Read validated declarations without installing. Relative local sources belong to
   the declaring YAML directory. Global/state and project/overlay merge by package
   name, replacing complete declarations; they install into separate scopes. A tier
   that the session does not read gives no scope.

   A glob `source` (#399) is not a package: it goes to the scope's `:entries` as
   `{:name :source}`, sorted by name, and the loader expands it at each load. A glob
   entry with other keys gets an `:error`. With `tier`, read only that scope."
  ([] (extension-package-scopes nil))
  ([tier]
   (letfn
     [(read-tier [paths]
        (some (fn [path]
                (when-let [raw (read-yaml-config-map path)]
                  (into {}
                        (map (fn [[name spec]]
                               (let [source (get spec "source")
                                     file (io/file source)]

                                 [name
                                  (if (or (str/includes? source "://")
                                          (str/starts-with? source "~")
                                          (.isAbsolute file))
                                    spec
                                    (assoc spec
                                      "source" (.getCanonicalPath (io/file (.getParentFile (io/file
                                                                                             path))
                                                                           source))))])))
                        (get raw "extensions"))))
              paths))
      (split [declared]
        (let [glob? #(extension-glob-source? (get (val %) "source"))]
          {:packages (into {} (remove glob?) declared)
           :entries (into []
                          (comp (filter glob?)
                                (map (fn [[name spec]]
                                       (cond-> {:name name :source (get spec "source")}
                                         (not= #{"source"} (set (keys spec)))
                                         (assoc :error
                                           (str
                                             "Extension entry `"
                                             name
                                             "` has a glob source, so it takes no other keys"))))))
                          (sort-by key declared))}))]
     (let [same?
           (= (.getCanonicalPath (io/file (workspace/cwd) ".vis"))
              (.getCanonicalPath (io/file (config-dir))))

           global?
           (and (not= tier "project") (sources/source-enabled? "global"))

           project?
           (and (not= tier "global") (not same?) (sources/source-enabled? "project"))

           project
           (when (or project? (and global? same?))
             (merge (read-tier (project-root-yaml-paths))
                    (when-not same? (read-tier (project-config-yaml-paths)))))]

       (cond-> []
         global?
         (conj (merge {:scope "global" :directory (str (global-extensions-dir))}
                      (split (merge (read-tier (global-config-yaml-paths))
                                    (read-tier [(state-path)])
                                    (when same? project)))))

         project?
         (conj (merge {:scope "project"
                       :directory (str (io/file (workspace/cwd) ".vis" "extensions"))}
                      (split project))))))))

(defn- config-source-paths
  "Every YAML path that can contribute to `load-config-raw`, existing or not."
  []
  (-> []
      (into (global-config-yaml-paths))
      (conj (state-path))
      (into (project-root-yaml-paths))
      (conj (mcp-json/path))
      (into (project-config-yaml-paths))))

(def ^:private config-raw-cache
  "`{:stamp … :value …}` memo for `load-config-raw`. Parsing the four YAML tiers
   costs ~60ms; `search-overlay` (and friends) call it on EVERY grep/tool call,
   so it dominated warm search latency. Keyed by an mtime+size stamp of every
   candidate file, so an EDIT to any tier — or `/reload` — is still picked up
   live: 9 `stat`s (~50µs) replace 9 YAML parses."
  (atom nil))

(def ^:private loaded-config-cache
  "`{inputs [key value]}` memo for `load-config`, read through [[util/cached]]. Interpolation and provider
   metadata cost ~0.4 ms, and one context render loads the config several times.
   An entry is reused only while every key part is IDENTICAL: the cached raw map,
   the workspace bindings, the provider registries and the functions that read them."
  (atom {}))

(defn invalidate-config-cache!
  "Drop parsed-file and merged-config caches. Called on config writes and reloads,
   because same-size writes with a preserved mtime otherwise stamp identically."
  []
  (reset! yaml-config-cache empty-yaml-config-cache)
  (reset! config-raw-cache nil)
  (reset! loaded-config-cache {})
  (reset! machine-store-cache nil))

(defn- config-source-stamp
  "mtime+size fingerprint of every config source. Uses NIO's NANOSECOND mtime
   (not `File.lastModified`'s millisecond truncation) so two writes inside one
   millisecond still invalidate; `invalidate-config-cache!` covers our own
   writes regardless. The session's configuration tiers are part of the stamp."
  []
  (conj (mapv yaml-file-stamp (config-source-paths)) sources/*config-sources*))

(declare ^:private migrate-machine-config-file!)

(def ^:dynamic *read-only-config*
  "When true, read migrated values without changing the machine store."
  false)

(defn- read-config-tiers
  []
  (deep-merge-config (load-global-yaml-config-raw)
                     (load-global-config-raw)
                     (load-project-root-config-raw)
                     (load-project-config-raw)))

(defn load-config-raw
  "Load raw config as the deep-merge of four YAML sources — later sources win,
   nested maps merge, scalar/vector values replace:

   1. `~/.vis/config.yml` (or `.yaml` / `vis.yml` / `vis.yaml`) — hand-written
      global base
   2. `~/.vis/state.yml` — machine-written global store (OAuth tokens, TUI-added
      providers); wins over the hand-written base
   3. `<workspace>/vis.yml` (or `vis.yaml`) — visible project root, the committed
      team config
   4. `<workspace>/.vis/config.yml` (or `.yaml`) — hidden project overlay; the
      nested overlay wins over the root file (personal beats committed)

   Project tiers follow `workspace/cwd`, bound to the session's workspace, not
   the gateway launch directory. Unbound CLI/bootstrap callers use invocation cwd.
   Memoized against source paths and their mtime+size (see `config-raw-cache`).
   Vis rewrites the machine store after migration. User files are normalized on
   read and keep their original text until explicitly changed."
  []
  (if *read-only-config*
    (read-config-tiers)
    (let [stamp (config-source-stamp)
          cached @config-raw-cache]
      (if (and cached (= (:stamp cached) stamp))
        (:value cached)
        (let [migrated? (migrate-machine-config-file!)
              value (read-config-tiers)]
          (reset! config-raw-cache {:stamp (if migrated? (config-source-stamp) stamp) :value value})
          value)))))

(defn runtime-setting
  "Return the runtime selected for new sessions and its source."
  []
  (if-let [id (or (System/getProperty "vis.runtime") (System/getenv "VIS_RUNTIME"))]
    {:id (contract-config/assert-runtime-id! id) :source :flag}
    (let [raw (load-config-raw)]
      (if (contains? raw "runtime")
        {:id (contract-config/assert-runtime-id! (get raw "runtime")) :source :config}
        {:id (contract-config/assert-runtime-id! (get (distribution-config) "runtime"))
         :source :default}))))

(defn effective-runtime
  "Return the runtime ID for new work: --runtime, then merged config, then the default."
  []
  (:id (runtime-setting)))

(defn- valid-agent-name
  "`value` trimmed when it is an agent name, else nil."
  [value]
  (when (and (util/non-blank-string? value)
             (<= (count value) 80)
             (not (re-find #"[\x00-\x1f\x7f-\x9f]" value)))
    (str/trim value)))

(defn- configured-agent-name [raw] (or (valid-agent-name (get raw "agent_name")) "Vis"))

(defn- agent-name-lock-of
  "The lock that the machine tiers `yaml` and `store` give. See `agent-name-lock`."
  [yaml store]
  (if-let [env (valid-agent-name (util/env-val "VIS_AGENT_NAME"))]
    {:by :environment
     :name env
     :reason
     "The environment variable VIS_AGENT_NAME sets the agent name. You cannot change it here."}
    (let [machine (merge yaml store)]
      (when (true? (get machine "agent_name_locked"))
        {:by :config
         :name (configured-agent-name machine)
         :reason
         "The operator of this gateway locked the agent name. You cannot change it here."}))))

(defn agent-name-lock
  "The lock on the agent name, or nil while a client can rename the agent. `:by`
   is `:environment` when the environment variable VIS_AGENT_NAME sets the name,
   or `:config` when `agent_name_locked` is true in the machine configuration:
   state.yml, then the hand-written global YAML. `:name` is the one name of the
   agent, which no project changes. `:reason` tells a person why the name cannot
   change. An invalid value of the variable counts as not set."
  []
  (agent-name-lock-of (load-global-yaml-config-raw) (load-global-config-raw)))

(defn agent-name
  "Coding-agent identity, defaulting to Vis. A locked name is the only name (see
   `agent-name-lock`). Without a lock, the gateway setting in state.yml overrides
   every project; otherwise merged YAML supplies the default. With a workspace
   root, read that project rather than the gateway process cwd. Invalid values
   from lenient loading fall back to Vis."
  ([]
   (let [store (load-global-config-raw)]
     (or (:name (agent-name-lock-of (load-global-yaml-config-raw) store))
         (configured-agent-name (merge (load-config-raw) store)))))
  ([workspace-root]
   (let [yaml
         (load-global-yaml-config-raw)

         store
         (load-global-config-raw)

         project
         (when workspace-root
           (some read-yaml-config-map-lenient
                 (map #(str (io/file workspace-root %)) ["vis.yml" "vis.yaml"])))

         overlay
         (when (and workspace-root
                    (not= (.getCanonicalPath (io/file workspace-root ".vis"))
                          (.getCanonicalPath (io/file (config-dir)))))
           (some read-yaml-config-map-lenient
                 (map #(str (io/file workspace-root ".vis" %)) ["config.yml" "config.yaml"])))]

     (or (:name (agent-name-lock-of yaml store))
         (configured-agent-name (merge yaml project overlay store))))))

(defn- machine-name-env
  "Value of the environment variable VIS_MACHINE_NAME, trimmed, or nil."
  []
  (util/env-val "VIS_MACHINE_NAME"))

(defn- valid-machine-name
  "`value` trimmed when the contract accepts it as a machine name, else nil."
  [value]
  (when (and (string? value) (config-validation/machine-name? value)) (str/trim value)))

(defn machine-name-state
  "The machine name and where it comes from. `:name` is the effective name or nil.
   `:source` is `:environment` (VIS_MACHINE_NAME), `:config` (`machine_name` of
   the machine configuration) or nil. `:saved` is the configured name, also while
   the environment overrides it. Only the machine tier counts: state.yml, then the
   hand-written global YAML. A blank or invalid value counts as not set."
  []
  (let [saved
        (valid-machine-name (get (merge (load-global-yaml-config-raw) (load-global-config-raw))
                                 "machine_name"))

        env
        (valid-machine-name (machine-name-env))]

    {:name (or env saved)
     :source (cond env :environment
                   saved :config)
     :saved saved}))

(defn machine-name
  "Name of this machine that the gateway reports to its clients, or nil. The
   environment variable VIS_MACHINE_NAME wins over `machine_name` of the machine
   configuration."
  []
  (:name (machine-name-state)))

(defn config-problems
  "Model-readable, per-top-level-key reasons the currently merged live config
   fails the contract (`config-validation/explain-problems` over `load-config-raw`),
   or [] when it is valid. Loads leniently so this never throws even while the
   config on disk is broken — it is the diagnostic surfaced as `config_error`."
  []
  (config-validation/explain-problems (load-config-raw)))

(def default-search-always-exclude
  "Default `:grep :always-exclude` patterns (`.gitignore` syntax) guarding
   the subtrees an `:include-gitignored-paths` overlay re-includes:
   build, dependency and tool directories inside a re-included
   repo. Setting `:always-exclude` in config REPLACES this list (vectors
   replace on merge, like everywhere else in config)."
  [".git/" "node_modules/" "target/" "build/" "dist/" "__pycache__/" ".venv/" ".gradle/" "vendor/"
   ".next/" "out/" ".m2/" ".shadow-cljs/" "cljs-runtime/" ".cpcache/" ".clj-kondo/" ".calva/"
   ".lsp/"])

(defn search-overlay
  "Return the grep overlay as an internal keyword-keyed map, or nil when unset.
   The source configuration remains string-keyed and spec-validated."
  []
  (let [grep
        (get (load-config-raw) "grep")

        include-gitignored-paths
        (get grep "include_gitignored_paths")

        always-exclude
        (get grep "always_exclude")]

    (when (or (seq include-gitignored-paths) (seq always-exclude))
      {:include-gitignored-paths (mapv str include-gitignored-paths)
       :always-exclude
       (mapv str (if (some? always-exclude) always-exclude default-search-always-exclude))})))

(defn- apply-provider-metadata
  "Attach catalog metadata and the provider's complete preset model catalog in
   svar's canonical model order (`svar/sort-models`), so the first model, pickers and
   fallbacks agree. Persisted model maps win by name so custom metadata survives.
   Managed providers keep only models declared by their extension's preset."
  [provider]
  (let [template
        (catalog/template (:id provider))

        allowlist
        (catalog/model-allowlist (:id provider))

        models
        (->> (concat (:models provider) (:default-models template))
             (reduce (fn [{:keys [seen models] :as acc} model]
                       (if-let [model-name (some-> (model-name model)
                                                   str
                                                   str/trim
                                                   not-empty)]
                         (if (or (contains? seen model-name)
                                 (and (some? allowlist) (not (contains? allowlist model-name))))
                           acc
                           {:seen (conj seen model-name)
                            :models (conj models
                                          (if (map? model)
                                            (assoc model :name model-name)
                                            {:name model-name}))})
                         acc))
                     {:seen #{} :models []})
             :models
             (svar/sort-models (:id provider)))]

    (cond-> provider
      (and (nil? (:base-url provider)) (:base-url template))
      (assoc :base-url (:base-url template))

      (and (nil? (:api-style provider)) (provider-api-style provider template))
      (assoc :api-style (provider-api-style provider template))

      (or (seq models) (some? allowlist))
      (assoc :models models))))

(defn- apply-config-metadata [config] (update config :providers #(mapv apply-provider-metadata %)))

(defn load-config
  "Load the validated YAML config and adapt its finite schema keys to internal
   keyword-keyed domain maps. `load-config-raw` retains the original string keys.

   This is also the `${NAME}` interpolation boundary. It is done HERE and not in
   `load-config-raw` on purpose: the raw loaders are the read half of every
   read-modify-write into `~/.vis/state.yml`, so resolving there would write the
   plaintext secret straight back to disk. `save-config!` runs
   `restore-env-refs` as the matching guard for values that still reach a write
   through this keywordized view. Pass false for `require-providers?` when the
   caller resolves runtime-only providers separately; preserve its settings even
   without a persisted provider fleet."
  ([] (load-config true))
  ([require-providers?]
   (let [raw
         (load-config-raw)

         inputs
         [require-providers? workspace/*workspace-root* (System/getProperty "user.dir")
          registry/*provider-root*]

         key
         (into [raw catalog/template catalog/model-allowlist registry/provider-by-id]
               (registry/catalog-state))]

     (util/cached loaded-config-cache
                  64
                  inputs
                  key
                  #(some-> raw
                           ((fn [raw]
                              (when (or (not require-providers?) (seq (get raw "providers"))) raw)))
                           resolve-env-config
                           runtime-config
                           apply-config-metadata)))))

(defn- active-provider-entry
  "The provider entry the string-keyed YAML `config` selects: its `default_provider`,
   else its first entry."
  [config]
  (let [provider-entries
        (get config "providers")

        default-id
        (get config "default_provider")

        id-str
        (fn [value]
          (cond (keyword? value) (name value)
                (some? value) (str value)))]

    (or (when default-id
          (some #(when (= (id-str default-id) (id-str (get % "id"))) %) provider-entries))
        (first provider-entries))))

(defn- provider-selection-changed?
  [previous-provider selected-provider]
  (and selected-provider (not= (:id previous-provider) (:id selected-provider))))

(defn- emit-provider-selected!
  [{:keys [previous-provider provider config source]}]
  (when-let [hook (some-> (:id provider)
                          registry/provider-by-id
                          :provider/on-selected-fn)]
    (try (hook
           {:previous-provider previous-provider :provider provider :config config :source source})
         (catch Throwable t
           (tel/log! {:level :warn
                      :id ::provider-on-selected-failed
                      :data {:provider (:id provider)
                             :source source
                             :error (ex-message t)
                             :ex-class (.getName (class t))}
                      :msg (str "Provider on-selected hook for "
                                (:id provider)
                                " threw; selection continues")})))))

(defn- ensure-private-dir!
  "Create `dir` (and parents) if absent, then tighten it to owner-only (700)
   so files written inside — provider API keys in `state.yml` — are not
   readable by other local users on a shared host."
  [^String dir]
  (let [^Path p (paths/create-private-dirs! dir)]
    (try (Files/setPosixFilePermissions p (PosixFilePermissions/fromString "rwx------"))
         (catch Throwable _ nil))))

(defn- ->yaml-safe
  "Convert an internal domain map to the string-keyed YAML contract.
   Existing string keys remain exact; keyword keys/values become plain strings."
  [v]
  (cond (map? v) (into {}
                       (map (fn [[k val]]
                              [(cond (and (keyword? k) (contains? runtime->svar-yaml k))
                                     (runtime->svar-yaml k)
                                     (keyword? k) (str/replace (name k) "-" "_")
                                     :else (str k)) (->yaml-safe val)]))
                       v)
        (sequential? v) (mapv ->yaml-safe v)
        (keyword? v) (name v)
        :else v))

(defn- write-machine-config!
  [config source]
  ;; Restore references before validation so resolved secrets are never baked in.
  (let [wire-config
        (restore-env-refs (->yaml-safe config))

        wire-config
        (if (map? wire-config) (dissoc wire-config "environment") wire-config)]

    (config-validation/assert-config! wire-config (state-path))
    (let [previous-provider
          (some-> (active-provider-entry (load-global-config-raw))
                  runtime-config)

          selected-provider
          (some-> (active-provider-entry wire-config)
                  runtime-config)

          runtime-config
          (runtime-config wire-config)]

      (ensure-private-dir! (config-dir))
      (paths/spit-private! (state-path) (yamlstar/dump wire-config))
      (invalidate-config-cache!)
      (when (provider-selection-changed? previous-provider selected-provider)
        (emit-provider-selected! {:previous-provider previous-provider
                                  :provider selected-provider
                                  :config runtime-config
                                  :source source})))))

(def ^:private ^:dynamic *machine-access-overrides*
  ;; Bound only around the locked writer, never while invoking its update function.
  ;; An empty map deliberately removes every explicit global access override.
  nil)

(defn save-config!
  "Replace machine configuration while preserving explicit global access settings.
   Callers may supply keyword-keyed domain maps or merged project configuration;
   workspace, jail and environment from that input never become machine grants.

   Partial writes, including explicit global access changes, must instead use
   `update-machine-config!` so the read and write share one critical section."
  ([config] (save-config! config nil))
  ([config source]
   (let [wire-config
         (first (config-validation/without-project-scoped (->yaml-safe config)))

         store
         (or (read-machine-store) {})

         ;; Without the global tier, the caller saw only the always-loaded keys.
         ;; Keep every other stored key as it is.
         wire-config
         (if (and (map? wire-config) (not (sources/source-enabled? "global")))
           (merge (apply dissoc store always-loaded-config-keys)
                  (select-keys wire-config always-loaded-config-keys))
           wire-config)]

     (write-machine-config! (if (map? wire-config)
                              (merge wire-config
                                     (or *machine-access-overrides*
                                         (select-keys store ["workspace" "jail"])))
                              wire-config)
                            source))))

(defonce ^:private machine-store-monitor
  ;; A FileLock belongs to the JVM, not to the thread: two threads of THIS
  ;; process locking the same file collide with OverlappingFileLockException
  ;; instead of queueing. The monitor serializes them, the file lock serializes
  ;; this process against other Vis processes.
  (Object.))

(defn- with-machine-store-lock
  [f]
  (locking machine-store-monitor
    (ensure-private-dir! (config-dir))
    (let [^Path lock-path (.toPath (io/file (str (state-path) ".lock")))
          lock (try
                 (let [channel (FileChannel/open lock-path
                                                  (into-array OpenOption
                                                              [StandardOpenOption/CREATE
                                                               StandardOpenOption/WRITE]))]
                   (try [channel (.lock channel)]
                        (catch Throwable t (.close channel) (throw t))))
                 (catch Throwable t
                   (tel/log! {:level :debug
                              :id ::machine-store-lock-unavailable
                              :data {:path (str lock-path) :error (ex-message t)}}
                             "Writing the machine store without a file lock")
                   nil))]
      (if-let [[^FileChannel channel ^FileLock held] lock]
        (with-open [_channel channel _held held] (f))
        (f)))))

(defn- pending-config-migration
  [path]
  (when-let [before (parse-yaml-config-map path)]
    (let [after (migrate-stored-config before)]
      (when (not= before after) after))))

(defn- migrate-machine-config-file!
  []
  (when (and (sources/source-enabled? "global") (pending-config-migration (state-path)))
    (try
      (with-machine-store-lock
        (fn []
          (when-let [after (pending-config-migration (state-path))]
            (when (config-validation/valid? (config-validation/without-retired-keys after))
              (paths/spit-private! (state-path) (yamlstar/dump after))
              (invalidate-config-cache!)
              true))))
      (catch java.io.IOException e
        (tel/log! {:level :warn :id ::config-migration-write-failed :error e}
                  "Cannot write migrated configuration")))))

(defn update-machine-config!
  "Read-modify-write the machine store `~/.vis/state.yml` under a lock: apply `f`
   to the raw string-keyed map (an absent store arrives as `{}`) and persist the
   result through the validated, secret-preserving machine write boundary.
   Unlike `save-config!`, this explicit update may change global workspace and
   jail settings: `f` receives only the machine store, never merged project data.

   THE write pattern for everything Vis persists about itself. Every writer here
   rewrites the WHOLE map, so the read and the write have to be ONE critical
   section: a provider added while a toggle flipped used to write back the toggle
   block the other writer had just replaced. The file was never corrupt — the
   update was simply lost, silently, and the loser only found out much later.

   The lock lives in a sibling `state.yml.lock` because the store itself is
   REPLACED by an atomic move, and a lock taken on a replaced inode guards
   nothing.

   Returns the written map, or nil when `f` answered nil or changed nothing (no
   write, no provider-selected event). A lock the filesystem refuses (a network
   mount) degrades to the plain read-modify-write rather than to no write at all."
  ([f] (update-machine-config! f nil))
  ([f source]
   (with-machine-store-lock
     (fn []
       (let [raw (or (read-machine-store) {})
             raw* (f raw)]
         (when raw* (assert-machine-change-allowed! raw raw*))
         ;; Compare the stored form: a writer may answer keyword-keyed entries
         ;; that dump to the same YAML, and a write then rebuilt every reader.
         (when (and raw* (or (not= (->yaml-safe raw) (->yaml-safe raw*))
                             (pending-config-migration (state-path))))
           (binding [*machine-access-overrides* (select-keys (->yaml-safe raw*)
                                                             ["workspace" "jail"])]
             (save-config! raw* source))
           raw*))))))

(defn- save-file-text
  [path]
  (let [file (io/file path)]
    (when (java.nio.file.Files/isSymbolicLink (.toPath file))
      (throw (ex-info "Refusing to save extensions through a symbolic link" {:path path})))
    (when (.exists file)
      (when-not (.isFile file)
        (throw (ex-info "Extension configuration is not a regular file" {:path path})))
      (slurp file))))

(defn- extension-save-document
  [text path]
  (let [nodes
        (yaml-composer/compose-all (yaml-parser/parse (or text "")))

        documents
        (vec (yamlstar/load-all (or text "")))

        raw
        (if (empty? documents) {} (first documents))]

    (when (or (> (count documents) 1) (not (map? raw)))
      (throw (ex-info "Saving extensions requires one YAML mapping document" {:path path})))
    (doseq [node
            (tree-seq #(contains? #{:mapping :sequence} (:kind %))
                      #(if (= :mapping (:kind %)) (mapcat identity (:value %)) (:value %))
                      (first nodes))

            :when (= :mapping (:kind node))]

      (let [keys (map (comp :value first) (:value node))]
        (when-not (= (count keys) (count (distinct keys)))
          (throw (ex-info "Duplicate YAML keys prevent saving extensions" {:path path})))))
    (config-validation/assert-config! (migrate-stored-config raw) path)
    {:raw raw :node (first nodes)}))

(defn prepare-extension-save
  "Validate and snapshot the selected configuration before package admission.
   Project saves target vis.yml (or an existing vis.yaml); global saves target
   the machine-owned state.yml, never the hand-written global configuration.
   Project saves support block mappings and an empty extensions: {} field;
   unsupported layouts are refused rather than reformatted."
  [{:keys [project]}]
  (let [candidates
        (if project (project-root-yaml-paths) [(state-path)])

        path
        (or (some #(when (.exists (io/file %)) %) candidates) (first candidates))

        overlays
        (when (and project
                   (not= (.getCanonicalPath (io/file (workspace/cwd) ".vis"))
                         (.getCanonicalPath (io/file (config-dir)))))
          (project-config-yaml-paths))

        snapshots
        (into {}
              (map (fn [p]
                     [p (save-file-text p)]))
              (concat candidates overlays))

        {:keys [raw node]}
        (extension-save-document (get snapshots path) path)

        extension-node
        (some (fn [[key value]]
                (when (= "extensions" (:value key)) value))
              (:value node))]

    (doseq [p
            overlays

            :when (get snapshots p)]

      (extension-save-document (get snapshots p) p))
    (when (and project
               (or (:flow node)
                   (and (:flow extension-node) (seq (:value extension-node)))
                   (and (contains? raw "extensions")
                        (not
                          (re-find
                            #"(?m)^(?:extensions|'extensions'|\"extensions\"):[^\r\n]*(?:\r?\n|$)"
                            (get snapshots path))))))
      (throw
        (ex-info
          "Use block-style project YAML before --save; edit the declaration and run sync for other layouts"
          {:path path})))
    {:path path
     :scope (if project "project" "global")
     :raw raw
     :snapshots snapshots
     :overlays (vec overlays)}))

(defn- extension-save-source
  [path declaration relative?]
  (let [source
        (get declaration "source")

        directory
        (.getParentFile (io/file path))]

    (if (str/includes? source "://")
      declaration
      (let [source
            (if (str/starts-with? source "~/")
              (io/file (System/getProperty "user.home") (subs source 2))
              (io/file source))

            source
            (if (.isAbsolute source) source (io/file directory (str source)))

            absolute
            (.getCanonicalFile source)]

        (assoc declaration
          "source" (if relative?
                     (let [relative (str (.relativize (.toPath (.getCanonicalFile directory))
                                                      (.toPath absolute)))]
                       (if (str/starts-with? relative "..") relative (str "./" relative)))
                     (str absolute)))))))

(defn- project-extension-text
  [text raw name declaration]
  (let [text
        (or text "")

        newline
        (if (str/includes? text "\r\n") "\r\n" "\n")

        line-end
        (fn [s]
          (if (or (empty? s) (str/ends-with? s "\n")) s (str s newline)))

        dump
        (str/replace (yamlstar/dump {name declaration}) "\n" newline)

        field
        #"(?m)^(?:extensions|'extensions'|\"extensions\"):[^\r\n]*(?:\r?\n|$)"

        matcher
        (re-matcher field text)]

    (if (contains? raw "extensions")
      (do
        (when-not (.find matcher)
          (throw (ex-info "Use a block-style extensions field before saving" {})))
        (let [start
              (.start matcher)

              end
              (.end matcher)

              header
              (.group matcher)

              _
              (when (.find matcher)
                (throw (ex-info "Duplicate extensions fields prevent saving" {})))

              suffix
              (subs text end)

              inline?
              (boolean (re-find #":\s*\{\}" header))

              _
              (when (and (not inline?) (not (re-find #":\s*(?:#.*)?(?:\r?\n)?$" header)))
                (throw (ex-info "Use a block-style extensions field before saving" {})))

              indent
              (or (when-not inline? (second (re-find #"(?m)^([ ]+)[^ #\r\n]" suffix))) "  ")

              entry
              (str/replace dump #"(?m)^" indent)

              header
              (if inline? (str/replace-first header #"\{\}" "") header)]

          (str (subs text 0 start) (line-end header) entry suffix)))
      (let [end-marker
            (re-matcher #"(?m)^\.\.\.(?:[ ]*#.*)?[ ]*(?:\r?\n|$)" text)

            position
            (if (.find end-marker) (.start end-marker) (count text))

            block
            (str/replace (yamlstar/dump {"extensions" {name declaration}}) "\n" newline)]

        (str (line-end (subs text 0 position)) block (subs text position))))))

(defn- assert-extension-save-snapshot!
  [{:keys [snapshots]}]
  (doseq [[path before] snapshots]
    (when-not (= before (save-file-text path))
      (throw (ex-info "Configuration changed during installation; retry --save" {:path path})))))

(defn- with-project-extension-save-lock
  "Reuse the machine-store lock so project saves leave no lock file in the project."
  [f]
  (ensure-private-dir! (config-dir))
  (let [lock-file (io/file (str (state-path) ".lock"))]
    (when (Files/isSymbolicLink (.toPath lock-file))
      (throw (ex-info "Refusing a symbolic extension-save lock" {:path (str lock-file)})))
    (with-open [^FileChannel channel (FileChannel/open (.toPath lock-file)
                                                       (into-array OpenOption
                                                                   [StandardOpenOption/CREATE
                                                                    StandardOpenOption/WRITE]))]
      (let [^FileLock lock (.lock channel)]
        (try (f) (finally (.release lock)))))))

(defn update-project-config!
  "Atomically edit the workspace's local .vis/config.yml overlay, never vis.yml.
   The caller binds the canonical project root. Preserve unrelated keys and refuse
   an overlay that aliases the global store. All project writers share the lock.
   Refuse the edit when the session does not read the project tier."
  [f]
  (assert-source-enabled! "project" "the project settings in .vis/config.yml")
  (locking machine-store-monitor
    (with-project-extension-save-lock
      (fn []
        (let [dir
              (io/file (workspace/cwd) ".vis")

              path
              (or (some #(when (.exists (io/file %)) %) (project-config-yaml-paths))
                  (first (project-config-yaml-paths)))]

          (when (= (.getCanonicalPath dir) (.getCanonicalPath (io/file (config-dir))))
            (throw (ex-info "Project settings cannot alias the global configuration"
                            {:status 400})))
          (let [before
                (or (read-yaml-config-map path config-validation/without-retired-keys) {})

                ;; An empty toggles map means nothing; an empty overlay leaves no file.
                after
                (let [edited (f before)]
                  (cond-> edited
                    (= {} (get edited "toggles"))
                    (dissoc "toggles")))]

            (config-validation/assert-config! after path)
            (when (or (not= before after) (pending-config-migration path))
              (if (empty? after)
                (io/delete-file path true)
                (do (ensure-private-dir! (str dir))
                    (paths/spit-private! path (yamlstar/dump after))))
              (invalidate-config-cache!))
            after))))))

(defn save-extension-declaration!
  "Save one admitted declaration using a prepared snapshot; return its YAML path.
   Preserve project comments and other fields, reject conflicting declarations or
   concurrent edits, and keep local project sources relative to their YAML file."
  [{:keys [path scope raw snapshots overlays] :as plan} name declaration]
  (assert-source-enabled! scope (str "the extension declarations in " path))
  (config-validation/assert-config! {"extensions" {name declaration}} path)
  (let [declaration
        (extension-save-source path declaration (= scope "project"))

        canonical
        (extension-save-source path declaration false)

        existing
        (get-in raw ["extensions" name])]

    (when (and existing (not= canonical (extension-save-source path existing false)))
      (throw
        (ex-info
          "An extension declaration already exists with different settings; edit it and run extension sync"
          {:path path :name name})))
    (doseq [overlay
            overlays

            :when (get snapshots overlay)]

      (let [overrides (get-in (:raw (extension-save-document (get snapshots overlay) overlay))
                              ["extensions" name])]
        (when (and overrides (not= canonical (extension-save-source overlay overrides false)))
          (throw (ex-info "A project overlay overrides this extension declaration"
                          {:path overlay :name name})))))
    (let [write!
          (fn []
            (assert-extension-save-snapshot! plan)
            (when-not existing
              (if (= scope "global")
                (update-machine-config! (fn [current]
                                          (assert-extension-save-snapshot! plan)
                                          (assoc-in current ["extensions" name] declaration)))
                (let [content (project-extension-text (get snapshots path) raw name declaration)
                      expected (assoc-in raw ["extensions" name] declaration)
                      actual (:raw (extension-save-document content path))
                      target (.toPath (io/file path))]

                  (when-not (= expected actual)
                    (throw (ex-info "Cannot preserve this YAML layout while saving the extension"
                                    {:path path})))
                  (let [temporary (Files/createTempFile (.getParent target)
                                                        ".vis-save-"
                                                        ".yml"
                                                        (make-array FileAttribute 0))]
                    (try (when (.exists (io/file path))
                           (Files/copy target
                                       temporary
                                       ^"[Ljava.nio.file.CopyOption;"
                                       (into-array CopyOption
                                                   [StandardCopyOption/REPLACE_EXISTING
                                                    StandardCopyOption/COPY_ATTRIBUTES])))
                         (Files/write temporary
                                      (util/utf8 content)
                                      ^"[Ljava.nio.file.OpenOption;" (make-array OpenOption 0))
                         (assert-extension-save-snapshot! plan)
                         (Files/move temporary
                                     target
                                     (into-array CopyOption
                                                 [StandardCopyOption/ATOMIC_MOVE
                                                  StandardCopyOption/REPLACE_EXISTING]))
                         (finally (Files/deleteIfExists temporary)))))))
            (invalidate-config-cache!))]
      (locking machine-store-monitor
        (if (= scope "global") (write!) (with-project-extension-save-lock write!))))
    path))

(defn set-agent-name!
  "Persist the gateway-wide coding-agent name in state.yml, preserving other keys.
   Reject invalid input before writing; return the normalized name. `locked?` true
   also locks the name and false removes the lock; nil keeps the lock as it is.
   Refuse a change of a locked name that gives no `locked?`, and each change while
   the environment variable VIS_AGENT_NAME sets the name."
  ([value] (set-agent-name! value nil))
  ([value locked?]
   (when-not (config-validation/valid? {"agent_name" value})
     (throw (ex-info "Agent name must be 1–80 characters, with no control characters."
                     {:type :config/invalid-agent-name})))
   (let [value
         (str/trim value)

         refused
         (volatile! nil)]

     ;; The store lock makes the lock check and the write one step.
     (update-machine-config! (fn [store]
                               (let [{:keys [by] :as lock}
                                     (agent-name-lock-of (load-global-yaml-config-raw) store)]
                                 (if (and lock (or (= :environment by) (nil? locked?)))
                                   (do (vreset! refused lock) nil)
                                   (cond-> (assoc store "agent_name" value)
                                     (some? locked?)
                                     (assoc "agent_name_locked" locked?))))))
     (when-let [{:keys [reason]} @refused]
       (throw (ex-info reason {:type :config/agent-name-locked})))
     value)))

(defn set-machine-name!
  "Persist the machine name in state.yml, preserving other keys. nil or a blank
   value removes the saved name. Reject invalid input before writing; return the
   saved name or nil. The environment variable VIS_MACHINE_NAME still wins."
  [value]
  (if (or (nil? value) (and (string? value) (str/blank? value)))
    (do (update-machine-config! #(dissoc % "machine_name")) nil)
    (let [name (valid-machine-name value)]
      (when-not name
        (throw (ex-info (str "Machine name must be 1–"
                             config-validation/machine-name-max-length
                             " characters, with no control characters.")
                        {:type :config/invalid-machine-name})))
      (update-machine-config! #(assoc % "machine_name" name))
      name)))

(defn save-toggles!
  "Persist a `{id value}` feature-toggle snapshot into the MACHINE store, folding
   NOTHING else in.

   Every flip used to hand `save-config!` the MERGED config (`load-config-raw`),
   which copied the hand-written `~/.vis/config.yml` tier and the project's
   committed `vis.yml` — filesystem grants included — into `state.yml`, where the
   machine tier then WON over the very files they came from: a project's grants
   became global for every other repository, and a later edit of the hand-written
   file silently stopped taking effect. Read the machine tier, replace one key,
   write it back. No-op (and false) when the block is already identical."
  [snapshot]
  (boolean (update-machine-config! (fn [raw]
                                     (when (not= (get raw "toggles") snapshot)
                                       (assoc raw "toggles" snapshot)))
                                   :toggles)))

(def ^:private removed-providers-key
  "Machine-config key holding provider ids the operator deleted."
  "removed_providers")

(defn deleted-provider-ids
  "Provider ids the operator has DELETED, as a set of keywords.

   Distinct from the provider catalog's `removed-provider-ids`, a fixed set
   of presets WITHDRAWN FROM VIS. This one is the operator's own decision and
   lives in their machine store.

   A provider does not have to live in config to be in the fleet: one can be
   synthesized on every read from an environment variable or a stored
   credential (`status.source` of `env-var` / `auth-file`). Deleting those by
   editing config is impossible — there is no entry to edit — so the deletion is
   recorded here instead, and the fleet honours it. Without this, removing such
   a provider was a no-op the UI could only report as a failure."
  []
  (into #{}
        (keep #(some-> %
                       str
                       str/trim
                       not-empty
                       keyword))
        (get (read-yaml-config-map-lenient (state-path)) removed-providers-key)))

(defn suppress-provider!
  "Record `provider-id` as deleted, so the fleet stops offering it."
  ([provider-id] (suppress-provider! provider-id nil))
  ([provider-id source]
   (let [id (name (keyword provider-id))]
     (update-machine-config!
       (fn [raw]
         (let [current (vec (keep #(some-> %
                                           str
                                           not-empty)
                                  (get raw removed-providers-key)))]
           (if (some #(= id %) current) raw (assoc raw removed-providers-key (conj current id)))))
       source))))

(defn unsuppress-provider!
  "Forget that `provider-id` was deleted — adding it back must bring it back."
  ([provider-id] (unsuppress-provider! provider-id nil))
  ([provider-id source]
   (let [id (name (keyword provider-id))]
     (update-machine-config! (fn [raw]
                               (let [current (vec (keep #(some-> %
                                                                 str
                                                                 not-empty)
                                                        (get raw removed-providers-key)))
                                     kept (vec (remove #(= id %) current))]

                                 (cond (= kept current) raw
                                       (seq kept) (assoc raw removed-providers-key kept)
                                       :else (dissoc raw removed-providers-key))))
                             source))))

(defn remove-config-provider!
  "Remove every persisted provider entry for `provider-id` from the string-keyed
   machine config, preserving unrelated keys.

   A FALLBACK tag naming that provider goes with it. Unlike `default_provider`,
   which degrades to the fleet's first provider, the fallback root is never
   implicit: a tag left behind names nobody, is invisible to every UI, and
   silently resurrects the moment that provider is authenticated again."
  ([provider-id] (remove-config-provider! provider-id nil))
  ([provider-id source]
   (when
     (update-machine-config!
       (fn [raw]
         (let [providers
               (vec (get raw "providers"))

               provider-id'
               (if (keyword? provider-id) (name provider-id) (str provider-id))

               providers*
               (vec (remove #(= provider-id' (get % "id")) providers))

               ;; `fallback_model` may carry the qualified `provider/model` form, which
               ;; WINS over `fallback_provider` on the read path, so both spellings have
               ;; to be consulted before deciding whose tag this is.
               fallback-model
               (some-> (get raw "fallback_model")
                       str
                       str/trim
                       not-empty)

               provider-ids
               (into #{}
                     (keep #(some-> (get % "id")
                                    str
                                    str/trim
                                    not-empty))
                     providers)

               ;; A slash INSIDE a model id (`z-ai/glm-4.6v`) is not a provider tag: the
               ;; prefix only tags a provider when the config actually has that provider.
               tagged-provider
               (or (when-let [prefix (when (str/includes? (str fallback-model) "/")
                                       (not-empty (str/trim (first
                                                              (str/split fallback-model #"/" 2)))))]
                     (when (contains? provider-ids prefix) prefix))
                   (some-> (get raw "fallback_provider")
                           str
                           str/trim
                           not-empty))

               raw*
               (cond-> raw
                 (seq providers*)
                 (assoc "providers" providers*)

                 (empty? providers*)
                 (dissoc "providers")

                 (= provider-id' tagged-provider)
                 (dissoc "fallback_provider" "fallback_model"))]

           (when (not= raw raw*) raw*)))
       source)
     true)))

(def no-provider-error-type
  "Wire `error.type` the gateway answers when a request failed because no AI
   provider is usable. A string because it crosses HTTP, and it lives next to the
   marker `resolve-config` throws so producer and readers share ONE spelling."
  "no-provider")

(defn no-provider-ex
  "First throwable in `t`'s cause chain that means \"no AI provider is usable\",
   or nil. Three shapes say exactly that, and all three must reach the provider
   manager instead of a stack trace:

     - `:type :vis/no-provider`   — nothing is configured (`resolve-config`).
     - `:type :svar/no-providers` — a config exists, but nothing resolved at
       router-build time (rotated credentials, unset `${NAME}`).
     - ex-data `{\"error\" {\"type\" \"no-provider\"}}` — the same verdict after a
       round trip through the gateway, whose payload has string keys and no
       `:type` (`gateway.client/send-json-with-entry!` rethrows it verbatim).

   Walks the whole chain because callers wrap: the gateway wraps while creating
   a session, the CLI wraps in futures and class initializers."
  ^Throwable [^Throwable t]
  (loop [^Throwable c t]
    (when c
      (let [d (ex-data c)]
        (if (or (contains? #{:vis/no-provider :svar/no-providers} (:type d))
                (= no-provider-error-type (get-in d ["error" "type"])))
          c
          (recur (.getCause c)))))))

(defn resolve-config
  "Resolve provider config: explicit -> merged YAML config.
   Throws when nothing is available."
  ([] (resolve-config nil))
  ([explicit-config]
   (or explicit-config
       (load-config)
       (throw (ex-info "No AI provider is configured yet." {:type :vis/no-provider})))))

(defn provider-configured?
  "True when at least one provider is configured (global or project config).
   The single predicate entry points use to branch onboarding vs normal start —
   never trips the `resolve-config` throw."
  []
  (boolean (some-> (load-config)
                   :providers
                   seq)))

(defn first-run?
  "True on a genuine FIRST run: no provider configured AND no global machine store
   (`~/.vis/state.yml`) has ever been written. Distinguishes the full welcome
   (brand-new user) from a returning user who merely has no provider right now
   (e.g. removed their only one)."
  []
  (and (not (provider-configured?)) (not (.exists (io/file (state-path))))))

(def ^:private router-opts-keys
  "Keys forwarded from Vis config `:router` block into `svar/make-router`'s
   opts map. Anything else is silently dropped so unknown keys can't crash
   the router build."
  #{:rate-limit :network :budget :tokens :failure-threshold :recovery-ms :transient-status-codes
    :window-ms :cooldown-ms :max-wait-ms})

(defn router-opts
  "Extracts `svar/make-router` opts from a Vis config map.

   Reads the `:router` block from the merged YAML config:

   ```clojure
   {:router
    {:rate-limit {:same-provider-delays-ms [2000 3000 6000]
                  :fallback-after-ms 30000
                  :respect-retry-after? true
                  :fallback-provider? true}
     :network    {:timeout-ms 300000 :idle-timeout-ms 45000}
     :budget     {:max-tokens 1000000 :max-cost 5.0}}}
   ```

   Returns `{}` when no `:router` block is present so svar's built-in
   defaults win. Unknown keys are dropped — only the keys svar's
   `make-router` knows about flow through.

   See `com.blockether.svar.core/make-router` for the
   authoritative key reference."
  [config]
  (let [block (:router config)]
    (if (map? block) (select-keys block router-opts-keys) {})))

(def ^:dynamic *extension-dotenv-path*
  "Project `.env` consulted for extension-declared variables after the process environment.
   It takes precedence over `.env.local`. `:cwd` (the default) resolves to
   `<session workspace>/.env` when the lookup RUNS — resolving it in this
   `def` would bake the native-image build directory into the binary. Bind a string
   to point elsewhere, or nil to consult no file."
  :cwd)

(def ^:dynamic *extension-dotenv-local-path*
  "Project `.env.local` consulted after `.env` and before an unset result.
   Same `:cwd` / string / nil contract as [[*extension-dotenv-path*]]."
  :cwd)

(defn- dotenv-path
  "Resolve `:cwd` against the session workspace at lookup time; explicit paths pass through."
  [v ^String suffix]
  (if (= :cwd v) (str (workspace/cwd) suffix) v))

(def ^:dynamic *extension-getenv*
  "Function used to read process environment variables. Bind in tests."
  System/getenv)

(defn- dotenv-value-text
  [value]
  (let [value (str/trim value)]
    (if (#{(char 39) (char 34)} (first value))
      (let [quote (first value)
            closing-index (.indexOf ^String value (str quote) 1)]

        (if (neg? closing-index) value (subs value 1 closing-index)))
      (some-> (first (str/split value #"\s+#" 2))
              str/trim))))

(defn- parse-dotenv-file
  "Every assignment in dotenv file `path` as `{\"NAME\" \"value\"}`, or nil when the
   file is absent or unreadable. A later assignment wins, following shell
   semantics, and an explicitly blank value is PRESERVED so it can mask the same
   name in a lower-precedence file."
  [path]
  (when path
    (try (with-open [reader (io/reader path)]
           (reduce (fn [acc line]
                     (let [line (-> line
                                    (str/replace-first #"^\uFEFF" "")
                                    str/trim
                                    (str/replace-first #"^export\s+" ""))]
                       (if-let [[_ key value] (re-matches #"([A-Za-z_][A-Za-z0-9_]*)\s*=\s*(.*)"
                                                          line)]
                         (assoc acc key (str (dotenv-value-text value)))
                         acc)))
                   {}
                   (line-seq reader)))
         (catch java.io.FileNotFoundException _ nil)
         (catch java.io.IOException _ nil))))

(defonce ^:private dotenv-cache
  ;; path -> {:stamp [lastModified length] :map parsed-or-nil}
  (atom {}))

(defn- dotenv-file-map
  "[[parse-dotenv-file]], re-parsed only when the file's mtime or length moved.
   Every variable lookup walks BOTH dotenv files, and a workspace with neither is
   the common case: a JFR profile of a live gateway caught it opening the two
   absent files over and over, each attempt a `FileNotFoundException` with a full
   stack trace, to learn again that nothing is there. Two stats now answer an
   unchanged file; an absent one is cached as nil until it appears."
  [path]
  (when path
    (let [f
          (io/file (str path))

          stamp
          [(.lastModified f) (.length f)]

          hit
          (get @dotenv-cache (str path))]

      (if (and hit (= stamp (:stamp hit)))
        (:map hit)
        (let [m (parse-dotenv-file path)]
          (swap! dotenv-cache assoc (str path) {:stamp stamp :map m})
          m)))))

(defn- dotenv-maps
  "The workspace's `.env` then `.env.local`, in precedence order."
  []
  [(dotenv-file-map (dotenv-path *extension-dotenv-path* "/.env"))
   (dotenv-file-map (dotenv-path *extension-dotenv-local-path* "/.env.local"))])

(defn- dotenv-value
  [name]
  ;; `.env` deliberately takes precedence over `.env.local`; an explicit blank
  ;; assignment in `.env` masks a value from `.env.local`.
  (not-empty (or (some (fn [m]
                         (when (contains? m name) (get m name)))
                       (dotenv-maps))
                 "")))

(defn workspace-environment-values
  "`{\"NAME\" \"value\"}` for the WORKSPACE's own `.env` / `.env.local`, loaded
   without anything being declared — the project file is part of the project, so
   Vis reads it the way every other tool does.

   `.env` beats `.env.local`, a later assignment beats an earlier one, and a
   blank value is no value: it masks a lower-precedence file and leaves the name
   absent rather than empty.

   These values are OVERLAID on the environment a child process inherits and are
   BELOW an `environment:` declaration for the same name. Never throws: it runs
   on the spawn path.

   The jail does not change this: a confined child can read `.env` out of the
   workspace it was given, so withholding the values would confine nothing. What
   the jail drops is the OPERATOR's ambient environment, which is not in the
   workspace."
  []
  (try (let [[env local] (dotenv-maps)]
         (into {}
               (remove (fn [[_ v]]
                         (str/blank? v)))
               (merge local env)))
       (catch Throwable _ {})))

(defn resolve-db-spec
  "Resolve DB spec: explicit -> JVM property -> environment -> validated YAML -> default."
  ([] (resolve-db-spec nil))
  ([explicit-db-spec]
   (or explicit-db-spec
       (when-let [prop-path (System/getProperty "vis.db.path")]
         {:backend :sqlite :path prop-path})
       (when-let [env-path (System/getenv "VIS_DB_PATH")]
         {:backend :sqlite :path env-path})
       (some-> (get (load-config-raw) "db_spec")
               runtime-config)
       (default-db-spec))))

;; Active provider state
;;
;; The active provider config is mirrored from disk into the
;; `active-config` atom for fast reads. Every mutation goes through
;; the iteration loop's `set-provider!` (which writes to disk AND
;; rebuilds the global router AND reseats it on every cached
;; session env so long-lived envs stop talking to the previous
;; model). The router-rebuild and cached-env reseat are owned by
;; the runtime; this namespace owns the on-disk + atom state.

(defonce active-config
  ;; Public atom (no #'private guard) so the iteration loop's
  ;; `set-provider!` can update it directly without going through a
  ;; setter; everyone else reads through `current-config`.
  (atom nil))

(defn current-config
  "Return config for the bound workspace, or the active frontend config outside a session."
  []
  (if workspace/*workspace-root*
    (load-config false)
    (or @active-config
        (let [cfg (load-config)]
          (reset! active-config cfg)
          cfg))))

;; Environment resolution: the workspace's `.env`, then `environment:`
;;
;; TWO sources, in one order, for every child of Vis and every surface that
;; reads a variable:
;;
;;   1. the WORKSPACE's `.env` / `.env.local`, loaded whole and by default
;;      ([[workspace-environment-values]]) — no declaration, because the project
;;      file is part of the project;
;;   2. an `environment:` DECLARATION, which wins over both the dotenv files and
;;      the ambient process environment, and says WHERE its value comes from:
;;      another process variable (`env:`), a dotenv name (`dotenv:`, for a
;;      RENAME), the OS keychain, a helper command — or, for a value that is not a
;;      secret at all, the value itself under `literal:`.
;;
;; `literal:` carries non-secret scalar values explicitly; the contract schema refuses
;; credential-looking names and source declarations with more than one source.
;;
;; `extension-env-status` is the ONE funnel — the extension host, the TUI's
;; env-var settings row and every builtin that reads a key go through it, so a
;; variable resolves the same way in each extension and in the dialog that
;; reports it. `child-environment-values` is that funnel applied to everything at
;; once: it is what every CHILD process of Vis is handed, so there is no second
;; list to keep in sync (`jail.env` used to be one, and could only ever re-admit
;; an ambient variable — never a `dotenv:`/`keychain:`/`command:` value).

(def ^:private env-var-name-pattern #"[A-Za-z_][A-Za-z0-9_]*")

(defn- declared-environment
  "The `environment:` block of the active config, or nil. Never throws: env
   resolution runs on paint and boot paths that must survive an unreadable
   config file rather than take the process down with it."
  []
  (try (let [block (:environment (current-config))]
         (when (map? block) block))
       (catch Throwable _ nil)))

(defn declared-environment-names
  "Every variable name declared under `environment:`, validated and distinct.

   These are the USER's own declarations in the user's own config, so they are
   offered to extensions and to child processes alike. An extension still cannot
   reach a host variable nobody declared."
  []
  (into []
        (comp (map str) (filter #(re-matches env-var-name-pattern %)) (distinct))
        (keys (declared-environment))))

(defn- keychain-argv
  "Argv that prints ONE stored secret on stdout, using the platform's own
   credential store: macOS `security`, otherwise the freedesktop secret service.
   A vector, never a shell string — `credential-command` execs it verbatim, so a
   service name with spaces or quotes cannot become command injection."
  [service account]
  (if (= "macos" (config-validation/host-os))
    (into ["security" "find-generic-password" "-w" "-s" service] (when account ["-a" account]))
    (into ["secret-tool" "lookup" "service" service] (when account ["account" account]))))

(defn- declared-fetcher
  "`[source argv]` for a map declaration, or nil when it configures no fetcher."
  [entry]
  (let [account
        (get entry "account")

        keychain
        (get entry "keychain")]

    (cond (string? keychain) [:keychain (keychain-argv keychain account)]
          (some? (get entry "command")) (when-let [av (cred/argv (get entry "command"))]
                                          [:command av])
          :else nil)))

(defn- declared-env-status
  "Resolve ONE `environment:` declaration for `name`. The declaration NAMES its
   source, so there is no fallback: a source that produces nothing leaves the
   variable UNSET rather than quietly trying another one — writing the source
   down is the entire point of the block."
  [name entry]
  (let [entry
        (when (map? entry) entry)

        source-name
        (fn [k]
          (let [v (get entry k)]
            (when (string? v) (not-empty (str/trim v)))))

        env-name
        (source-name "env")

        dotenv-name
        (source-name "dotenv")

        literal
        (let [v (get entry "literal")]
          (when (or (string? v) (number? v) (boolean? v)) (str v)))

        [fetcher argv]
        (when (and entry (not env-name) (not dotenv-name) (not literal)) (declared-fetcher entry))

        [source value]
        (cond env-name [:env (*extension-getenv* env-name)]
              dotenv-name [:dotenv (dotenv-value dotenv-name)]
              ;; The one source that IS the value — an explicit non-secret marker,
              ;; never a bare scalar and never a credential-looking name.
              literal [:literal literal]
              ;; Cached, single-flight and bounded by `credential-command`, so a keychain
              ;; prompt or a vault helper cannot be forked once per extension per turn.
              fetcher [fetcher (:token (cred/resolve! [::environment name] argv))]
              :else nil)]

    (if-let [value (not-empty (str/trim (str value)))]
      {:name name :source source :value value}
      {:name name :source :unset :value nil})))

(defn extension-env-status
  "Source and value metadata for variable `name`. Extensions and the TUI settings
   row use the same result.

   Order: an `environment:` declaration DECIDES — a declared name resolves from
   the source its own declaration names and from nowhere else. Otherwise the
   workspace's `.env`/`.env.local` answer, and only then the process environment.
   A blank value is no value, whatever produced it — an operator's explicit
   `FOO=` means \"not this one\".

   `:source` is `:env`, `:dotenv`, `:keychain`, `:command`, `:literal` or
   `:unset`; `:value` is nil unless that source produced a non-blank string."
  [name]
  (let [name' (str name)]
    (if-let [entry (get (declared-environment) name')]
      (declared-env-status name' entry)
      (if-let [value (dotenv-value name')]
        {:name name' :source :dotenv :value value}
        (if-let [value (not-empty (str/trim (str (*extension-getenv* name'))))]
          {:name name' :source :env :value value}
          {:name name' :source :unset :value nil})))))

(defn extension-env-value
  "Resolved value for `name`, or nil when no source produced a non-blank one."
  [name]
  (:value (extension-env-status name)))

(defn inline-environment-value
  "Resolved value for ONE INLINE declaration — the same
   `{env|dotenv|keychain|command|literal}` map `environment:` takes, for a name
   declared in the config at all. This is how a per-CALL `env` delta names a
   SOURCE instead of carrying a literal: the caller writes down where the value
   comes from, this block's own funnel produces it, and the value itself never
   enters the record of the call. nil when the named source produced nothing."
  [name entry]
  (:value (declared-env-status (str name) entry)))

(defn declared-environment-values
  "`{\"NAME\" \"value\"}` for every `environment:` declaration that resolves, the
   value coming from the source that declaration NAMES. A name that resolves to
   nothing is simply absent — an unset variable, never an empty one.

   Never throws: it runs on the spawn path, where an unreadable config must not
   take a child process down with it."
  []
  (try (into {}
             (keep (fn [name]
                     (when-let [value (extension-env-value name)]
                       [name value])))
             (declared-environment-names))
       (catch Throwable _ {})))

(defn child-environment-values
  "`{\"NAME\" \"value\"}` handed to EVERY child process of Vis: the workspace's
   `.env`/`.env.local` with the `environment:` declarations overlaid on top.

   Shell subprocesses, managed language processes and extensions all read this
   map, so a project variable, a keychain
   item or a helper command reaches a tool the agent runs without the operator
   having exported anything into the shell that launched Vis.

   With the jail OFF this is merged ONTO the inherited host environment; with the
   jail ON it is merged onto the non-secret basics allowlist instead, and the
   operator's ambient environment is dropped (`process-jail/jailed-child-env`)."
  []
  (merge (workspace-environment-values) (declared-environment-values)))

(defn active-provider
  "Return the first (primary) provider from config, or nil."
  []
  (first (:providers (current-config))))

(defn active-model
  "Return the primary model name string, or nil."
  []
  (some-> (active-provider)
          :models
          first
          model-name))

(defn provider-ids
  "Set of configured provider `:id` keywords."
  []
  (into #{} (map :id) (:providers (or (current-config) {:providers []}))))

(defn has-provider? [provider-id] (contains? (provider-ids) provider-id))

(defn reload-config! [] (invalidate-config-cache!) (reset! active-config (load-config)))
