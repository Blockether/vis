(ns com.blockether.vis.internal.config.toggles
  "Process-wide feature-toggle registry.

   Replaces the two parallel toggle plumbings we had drifting apart:
     - hard-coded TUI booleans (`:show-thinking`, `:show-iterations`,
       `:show-silent`) wired into `state/default-settings`,
     - per-render `if (some-flag …) … else …` checks scattered through
       `internal/render.clj` and channel-tui's render layer.

   A toggle has stable metadata (`id`, label, description, default,
   owner) and a current ON/OFF value. Anyone — internal modules,
   extensions, channels — registers their toggles into the same
   registry; any caller flips a toggle through the same `set!`. The
   TUI settings dialog walks the registry to render the list, so
   adding a new toggle from an extension shows up in the user's UI
   without any TUI patch.

   Persistence is opt-in: `register-toggle!` accepts `:persist? true`
   and on `set!` the wrapper writes `{:toggles {id value}}` into the
   machine store `~/.vis/state.yml` via `vis.config/save-config!`.
   Hand-authored `vis.yml` / `config.yml` may ALSO declare a `toggles:`
   block. Ids are plain snake_case strings there (`reasoning_level: deep`),
   identical to the registered id. `coerce-config-value` maps YAML strings
   onto each toggle's type, so a config-declared toggle behaves exactly like
   a UI flip. Hydration happens at process start (call
   `hydrate-from-config!` once after `config/load-config-raw`) and again on
   `/reload`, so editing the YAML applies without a restart.

   Contract:
     - Toggle ids are non-blank snake_case strings (`reasoning_level`,
       `bash`, ...) — no keywords, namespaces, slashes, or kebab-case.
       YAML config uses the same string verbatim (`reasoning_level: deep`).
     - A `:description` is ONE line within the portable bound owned by
       `com.blockether.vis.contract.toggle` — the settings row is a label
       plus a single sentence of help in every channel; longer rationale
       lives in the owning namespace's docstring.
     - `enabled?` is cheap (single atom deref + string lookup), called
       per-paint per-row by the render layer; do not turn it into a
       function-call indirection.
     - Defaults are immutable once registered. Re-registering the
       same id is allowed (idempotent boot path) and merges over
       prior metadata; the live VALUE in `state` is left alone so a
       user override survives a reload."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.toggle :as toggle-contract]
            [com.blockether.vis.internal.sounds :as sounds]))

;; Registries

(defonce
  ^:private
  ^{:doc
    "id -> normalized spec map. Keyed by `:id` so re-register
          (defonce reload, channel-restart, ext reload) is idempotent."}
  registry
  (atom {}))

(defonce
  ^:private
  ^{:doc
    "id -> current value (boolean, choice or text). When an id is ABSENT from
          this map the resolver falls back to the registered default.
          That distinction matters for the `reset-to-default!` op:
          dissoc'ing here is NOT the same as `(set! id false)`."}
  state
  (atom {}))

(defonce
  ^:private
  ^{:doc
    "Vec of listener fns `(fn [{:id :old :new}])`. Each `set!`
          / `reset-to-default!` fans out so the TUI render thread,
          channels, and any background consumer can react. Listeners
          run on the calling thread; they MUST be cheap."}
  listeners
  (atom []))

;; Registry ops

(defn- ->str-choice
  "Canonicalise one enum choice / default to a plain lower-case string:
   a keyword sheds its colon (:deep becomes the string deep), a string
   passes through. Enum toggle VALUES are strings end-to-end, the same rule
   as toggle ids, so nothing keyword-shaped reaches the wire, YAML, or a row."
  [v]
  (cond (keyword? v) (name v)
        (nil? v) v
        :else (str v)))

(defn- normalize-spec
  "Coerce a caller spec into the canonical registry shape. Drops
   unknown keys so a future field added here doesn't bleed into
   listeners; missing optional fields get sane defaults.

   Three kinds of toggles share the same registry:
     `:boolean` (default) -- simple ON/OFF.
     `:enum`              -- a closed set of named values
                             (e.g. `reasoning_level` cycles
                             `:quick -> :balanced -> :deep`).
     `:string`            -- one line of text. `:secret? true` makes it
                             write-only in every settings UI.
     `:object`            -- a structured value (a map or a vector). `:editor`
                             names the settings editor, `:editor-options` gives
                             it static data, `:validate-fn` returns nil for a
                             valid value or a message, the optional
                             `:check-fn` also checks a value that a person
                             writes (it may read the machine), and the optional
                             `:preview-fn` previews one slot value.
   `:type` and `:choices` ride on the normalized spec so the dialog
   row can pick its rendering strategy (toggle, cycle or text) without
   re-deriving anything."
  [{:keys [id label default description owner since persist? group parent type choices visible-fn
           on-change-fn read-fn write-fn channels settings? experimental? scopes inheritance secret?
           editor editor-options validate-fn check-fn preview-fn]}]
  (let [t (or type :boolean)]
    (cond-> {:id id
             :label (str label)
             :type t
             :default (case t
                        :boolean
                        (boolean default)

                        :enum
                        (->str-choice default)

                        :string
                        (str (or default ""))

                        :object
                        default)
             :owner (or owner :vis)
             :persist? (boolean persist?)
             :scopes (vec (or scopes toggle-contract/default-scopes))
             :inheritance (or inheritance "override")
             :experimental? (boolean experimental?)
             ;; `:settings? false` keeps a toggle registered/persisted but OUT
             ;; of every channel's Settings dialog (it has its own control,
             ;; e.g. reasoning-effort on Ctrl+R). Default true = shown.
             :settings? (not (false? settings?))}
      description
      (assoc :description description)

      since
      (assoc :since since)

      group
      (assoc :group group)

      ;; `:parent` names the setting that this row belongs under in every
      ;; settings UI. Rows can nest at any depth.
      parent
      (assoc :parent (name parent))

      visible-fn
      (assoc :visible-fn visible-fn)

      ;; `:on-change-fn` receives {:id :old :new :scope} once after a scoped write
      ;; changes the effective value where it was made.
      on-change-fn
      (assoc :on-change-fn on-change-fn)

      ;; `:read-fn` and `:write-fn` bind the project value to storage that the owner
      ;; keeps: `(read-fn root)` gives the saved value or nil, `(write-fn root value)`
      ;; saves it, and a nil value removes the saved choice.
      read-fn
      (assoc :read-fn read-fn)

      write-fn
      (assoc :write-fn write-fn)

      ;; `:channels` (set of channel keywords) scopes a toggle to specific
      ;; channels' settings UIs. Absent = channel-neutral (shown everywhere).
      (seq channels)
      (assoc :channels (set channels))

      secret?
      (assoc :secret? true)

      (= :object t)
      (assoc :editor
        (str editor) :validate-fn
        validate-fn)

      editor-options
      (assoc :editor-options editor-options)

      check-fn
      (assoc :check-fn check-fn)

      preview-fn
      (assoc :preview-fn preview-fn)

      (= :enum t)
      (assoc :choices (mapv ->str-choice choices)))))

(defn- validated-spec
  "Normalize one contribution after checking the contract-owned shape."
  [contribution]
  (when-not (toggle-contract/contribution-valid? contribution)
    (throw (ex-info (toggle-contract/contribution-message "Invalid toggle contribution"
                                                          contribution)
                    {:type :vis.toggles/invalid-contribution
                     :contribution contribution
                     :explain (toggle-contract/explain-contribution contribution)})))
  (normalize-spec contribution))

(defn register-toggle!
  "Register one toggle that satisfies the contract-owned contribution shape.

   Re-registering the same `:id` is idempotent: metadata MERGES, the
   live VALUE in `state` is preserved (user overrides survive reload).
   Returns the normalized contribution."
  [contribution]
  (let [normalized
        (validated-spec contribution)

        id
        (:id normalized)]

    (swap! registry assoc id normalized)
    normalized))

(defn register-toggles!
  "Convenience: register a sequence of specs in order, returns the
   vec of canonical specs."
  [specs]
  (mapv register-toggle! specs))

(defn unregister-owner!
  "Remove declarations owned by an unloaded extension; durable overrides stay stored."
  [owner]
  (swap! registry (fn [entries]
                    (into {} (remove #(= owner (:owner (val %)))) entries)))
  nil)

(defn unregister-toggle!
  "Remove one declaration whose source no longer exists; durable overrides stay stored."
  [id]
  (swap! registry dissoc id)
  nil)

(defn registered-toggles
  "Vec of every registered toggle's normalized spec, in registration
   insertion order. Stable for the TUI settings dialog."
  []
  (vec (vals @registry)))

(defn toggle-visible?
  "True when a toggle should appear in a settings UI: no `:visible-fn`
   means always visible; a throwing predicate fails OPEN (shown) so a
   broken predicate can never hide a control the user needs."
  [spec]
  (if-let [f (:visible-fn spec)]
    (try (boolean (f)) (catch Throwable _ true))
    true))

(defn visible-toggles
  "`registered-toggles` filtered to what settings UIs should SHOW —
   provider-specific knobs declare a `:visible-fn` so a knob only appears when
   the provider that owns it is actually configured, and `:settings? false`
   toggles (e.g. reasoning-effort and verbosity, which have their own Ctrl+R /
   Ctrl+X controls) stay out of the Settings dialog entirely.
   State ops always work on the FULL registry; visibility is a presentation
   concern only."
  []
  (filterv #(and (not (false? (:settings? %))) (toggle-visible? %)) (registered-toggles)))

(defn toggle-for-channel?
  "True when a toggle should appear in `channel`'s settings UI. A toggle
   with no `:channels` set is channel-neutral (shown everywhere); one with
   a `:channels` set shows only in the listed channels. Keeps a channel's
   Settings free of OTHER channels' controls (e.g. the web has no use for
   the TUI's mouse-selection-copy or transcript-display toggles)."
  [channel spec]
  (let [chans (:channels spec)]
    (or (nil? chans) (contains? chans channel))))

(defn toggles-for-channel
  "`visible-toggles` further scoped to `channel` via `toggle-for-channel?`.
   Channels render THIS instead of `visible-toggles` so each Settings UI
   only shows controls it actually honours."
  [channel]
  (filterv #(toggle-for-channel? channel %) (visible-toggles)))

(defonce ^:private project-registry
  ;; Canonical project root -> {:owners extension names, :specs their settings in order}.
  (atom {}))

(defn set-project-toggles!
  "Publish the settings a project's own extensions declare, replacing earlier ones.
   `owners` names those extensions: where `root` runs they replace the same-named global
   extensions and their settings. Nothing enters the process registry."
  [root owners contributions]
  (let [specs (mapv validated-spec contributions)]
    (swap! project-registry assoc root {:owners (set owners) :specs specs})
    specs))

(defonce ^:private babashka-toggles (atom {}))

(defn project-scopes
  "A project extension cannot declare settings wider than its project."
  [scopes]
  (vec (distinct (map #(if (= "global" %) "project" %)
                      (or (seq scopes) toggle-contract/default-scopes)))))

(defn set-babashka-toggles!
  "Replace the settings of one installed Babashka package scope."
  [root extensions]
  (let [specs (into {}
                    (comp (mapcat :ext/toggles)
                          (remove #(and root (:secret? %)))
                          (map #(validated-spec (cond-> % root (update :scopes project-scopes))))
                          (map (juxt :id identity)))
                    extensions)]
    (swap! babashka-toggles assoc root {:owners (into #{} (map :ext/name) extensions)
                                       :specs specs})))

(defn- machine-specs
  []
  (merge (get-in @babashka-toggles [nil :specs]) @registry))

(defn toggle-spec
  "Lookup the registered machine spec for `id`, or nil."
  [id]
  (or (get @registry id) (get-in @babashka-toggles [nil :specs id])))

(defn- replaced?
  "True when a project extension in `owners` replaces the declaration `spec`. The
   Auto/On/Off setting of an extension is never replaced: its id comes from the
   extension name, so the project copy has the same setting."
  [owners spec]
  (and (contains? owners (:owner spec)) (not= :engines (:group spec))))

(defn target-toggles
  "List the settings of a project, or of the machine when `root` is nil. A local
   extension replaces the settings of a global extension with the same name."
  [root]
  (let [{:keys [owners specs]}
        (get @project-registry root)

        local
        (when (and root (workspace/source-enabled? "project")) (get @babashka-toggles root))

        owners
        (into (set owners) (:owners local))

        registered
        (into (filterv #(not (replaced? owners %)) (registered-toggles)) specs)

        claimed
        (into #{} (map :id) registered)

        global
        (when (workspace/source-enabled? "global") (get-in @babashka-toggles [nil :specs]))]

    (into registered
          (remove #(claimed (:id %)))
          (vals (merge (into {} (remove (fn [[_ spec]] (replaced? owners spec))) global)
                       (:specs local))))))

(defn target-toggle-spec
  "Lookup `id` where `root` runs. The project's settings replace the global ones."
  [root id]
  (let [{:keys [owners specs]}
        (get @project-registry root)

        local
        (when (and root (workspace/source-enabled? "project")) (get @babashka-toggles root))

        owners
        (into (set owners) (:owners local))

        visible
        #(when-not (replaced? owners %) %)]

    (or (some #(when (= id (:id %)) %) specs)
        (visible (get @registry id))
        (get-in local [:specs id])
        (when (workspace/source-enabled? "global")
          (visible (get-in @babashka-toggles [nil :specs id]))))))

;; State ops

(defn- notify!
  [event]
  (doseq [f @listeners]
    (try (f event) (catch Throwable _ nil))))

(def ^:dynamic *persist-writes*
  "False while a writer has already persisted an exact sparse update."
  true)

(def ^:dynamic *overrides*
  "Admitted session configuration, bound by the extension callback context."
  nil)

(def ^:dynamic *invocation-overrides*
  "Values an explicit invocation (`vis run --toggles`) fixes for every session it
   starts. They outrank configuration, project files included."
  nil)

(defn value-of
  "Resolve the live value for `id`. Lookup order:
     1. the bound session snapshot in `*overrides*`,
     2. live override in `state`,
     3. registered default,
     4. `nil` if the toggle isn't registered.

   Returns the raw value (boolean for `:boolean` toggles, any value
   from `:choices` for `:enum` toggles, text for `:string` toggles). `enabled?` is the
   boolean-cast convenience for the common boolean path.

   With `root`, `id` is the setting where `root` runs ([[target-toggle-spec]]). A project
   extension's own setting is not in `state`, so its declared default comes third."
  ([id]
   (let [s @state]
     (cond (contains? *overrides* id) (get *overrides* id)
           (contains? s id) (get s id)
           :else (:default (toggle-spec id)))))
  ([root id]
   (let [spec (target-toggle-spec root id)]
     (cond (contains? *overrides* id) (get *overrides* id)
           (identical? spec (toggle-spec id)) (value-of id)
           :else (:default spec)))))

(defn enabled?
  "Boolean cast of `(value-of id)`. Fail-closed: returns `false` when `id` is not
   registered. Hot-path — one atom deref."
  [id]
  (boolean (value-of id)))

(defn choices-of
  "Vec of legal choices for an `:enum` toggle. Empty when `id` is
   unregistered or registered as `:boolean`."
  [id]
  (or (:choices (toggle-spec id)) []))

(defn type-of "`:boolean` / `:enum` / `:string` / nil for unknown." [id] (:type (toggle-spec id)))

(defn secret-values
  "Non-empty current values of the secret string toggles, for redaction."
  []
  (let [s @state]
    (into []
          (keep (fn [[id spec]]
                  (when (:secret? spec)
                    (let [v (if (contains? s id) (get s id) (:default spec))]
                      (when (and (string? v) (seq v)) v)))))
          @registry)))

(defn secret-setting?
  "True when the registered or project setting `id` holds a secret."
  [id]
  (boolean (or (:secret? (toggle-spec id))
               (some (fn [{:keys [specs]}]
                       (some #(and (= id (:id %)) (:secret? %)) specs))
                     (vals @project-registry)))))

(defn object-problem
  "Nil when `value` is a valid value of the `:object` toggle `spec`, else a message
   for the person. The value must be a map or a vector, and the owner's
   `:validate-fn` must accept it. A validator that throws refuses the value."
  [spec value]
  (cond (not (or (map? value) (sequential? value))) "The value must be an object or a list."
        :else (try ((:validate-fn spec) value)
                   (catch Exception e (or (ex-message e) "The value is not valid.")))))

(defn write-problem
  "Nil when a person may write `value` to the `:object` toggle `spec`, else a
   message. It adds the owner's optional `:check-fn`, which can read the machine,
   to [[object-problem]]. Reading saved settings never calls it."
  [spec value]
  (or (object-problem spec value)
      (when-let [check (:check-fn spec)]
        (try (check value) (catch Exception e (or (ex-message e) "The value is not valid."))))))

(defn set-value!
  "Set `id` to `value` and notify listeners. Returns the new value.
   Validation matches the registered `:type`:
     `:boolean` — must already BE a boolean; anything else throws, so a
                  truthy string can never mean its own opposite. `set-enabled!`
                  casts, `coerce-config-value` and `wire-value` parse.
     `:enum`    — must be one of `:choices`; otherwise throws
                   `:vis.toggles/invalid-value` so the bug surfaces
                   at the call site instead of later in render.
     `:string`  — must be one line within the contract bound. The error
                  never carries the value, because it can be a secret."
  [id value]
  (let [spec
        (toggle-spec id)

        v
        (case (or (:type spec) :boolean)
          :boolean
          (if (boolean? value)
            value
            (throw (ex-info "Toggle value is not a boolean"
                            {:type :vis.toggles/invalid-value :id id :value value})))

          :enum
          (let [allowed (set (:choices spec))]
            (when-not (contains? allowed value)
              (throw
                (ex-info
                  "Toggle value is not one of the registered :choices"
                  {:type :vis.toggles/invalid-value :id id :value value :choices (:choices spec)})))
            value)

          :string
          (if (toggle-contract/string-value? value)
            value
            (throw (ex-info "Toggle value is not one line of text within the bound"
                            {:type :vis.toggles/invalid-value :id id})))

          :object
          (if-let [problem (object-problem spec value)]
            (throw (ex-info problem {:type :vis.toggles/invalid-value :id id}))
            value))

        old
        (value-of id)]

    (swap! state assoc id v)
    (when (not= old v) (notify! {:id id :old old :new v :persist? *persist-writes*}))
    v))

(defn cycle-value!
  "Advance an `:enum` toggle one step through its registered
   `:choices`. Wraps at the end. Throws on boolean toggles."
  [id]
  (let [spec
        (toggle-spec id)

        choices
        (vec (:choices spec))]

    (when-not (and spec (= :enum (:type spec)))
      (throw (ex-info "cycle-value! requires an :enum toggle"
                      {:type :vis.toggles/wrong-kind :id id :got-type (:type spec)})))
    (when-not (seq choices)
      (throw (ex-info "Enum toggle has no choices"
                      {:type :vis.toggles/invalid-contribution :id id})))
    (let [current
          (value-of id)

          idx
          (.indexOf ^java.util.List choices current)

          next-v
          (let [idx
                (long idx)

                n
                (long (count choices))]

            (nth choices (mod (inc (if (neg? idx) -1 idx)) n)))]

      (set-value! id next-v))))

(defn set-enabled!
  "Boolean alias of `set-value!` for the TUI dialog — keeps the
   common toggle-flip call sites readable. Refuses `:enum` toggles
   so an accidental boolean-flip on a multi-value toggle surfaces
   loudly; use `cycle-value!` / `set-value!` for those."
  [id value]
  (let [spec (toggle-spec id)]
    (when (and spec (= :enum (:type spec)))
      (throw (ex-info "set-enabled! is boolean-only; use cycle-value! / set-value! for enum toggles"
                      {:type :vis.toggles/wrong-kind :id id :got-type (:type spec)}))))
  (set-value! id (boolean value)))

(defn reset-to-default!
  "Drop the user override for `id` so resolution falls back to the
   registered default. Notifies listeners when the effective value
   changes."
  [id]
  (let [old (value-of id)]
    (swap! state dissoc id)
    (let [new (value-of id)]
      (when (not= old new) (notify! {:id id :old old :new new}))
      new)))

(defn snapshot
  "Return a map `{id value}` of EVERY persistable toggle's effective
   value, intended for serialisation. Skips toggles whose
   `:persist?` is false. Boolean toggles are coerced to boolean;
   enum toggles surface their raw choice value. Orphans from a
   previously-installed extension are dropped. Keys are SORTED so the
   serialised block is stable and diff-friendly, never a hash jumble."
  []
  (let [reg
        (machine-specs)

        s
        @state]

    (reduce-kv (fn [acc id spec]
                 (if (:persist? spec)
                   (let [v
                         (if (contains? s id) (get s id) (:default spec))

                         v
                         (case (:type spec)
                           :boolean
                           (boolean v)

                           :enum
                           v

                           :string
                           v

                           :object
                           v

                           (boolean v))]

                     (assoc acc id v))
                   acc))
               (sorted-map)
               reg)))

(defn has-orphan-keys?
  "True when a persisted, string-keyed `toggles` map carries ids that are no
   longer registered — the signature of stale cruft from an earlier build
   (e.g. the keyword-id era, when `:shell/enabled` serialised to the bare
   `enabled`). Callers rewrite a fresh `snapshot` to converge state.yml."
  [persisted]
  (and (map? persisted)
       (let [reg (machine-specs)]
         (boolean (some (fn [[id _]]
                          (not (contains? reg id)))
                        persisted)))))

(defn coerce-legacy-value
  "Read old speed booleans as Normal or Fast where the enum offers both choices."
  [{:keys [type choices]} value]
  (if (and (= :enum type) (boolean? value)
           (some #{"normal"} choices) (some #{"fast"} choices))
    (if value "fast" "normal")
    value))

(defn coerce-config-value
  "Coerce a raw config value (from hand-written `vis.yml`, where YAML has no
   keyword literal, or from the machine `state.yml` round-trip) onto the
   REGISTERED toggle's type so a config-declared toggle behaves like a UI flip:
     `:boolean` — real booleans pass through; strings map by truthy token
                  (`true`/`1`/`yes`/`on` → true, anything else → false).
     `:enum`    — a string matches the choice whose `name` equals it,
                  case-insensitively (`reasoning_level: deep` → `:deep`); an
                  already-legal value passes through unchanged.
     `:string`  — text is trimmed; a YAML number or boolean becomes its text.
   Unregistered / untyped ids return the value unchanged (hydrate then drops
   the orphan)."
  [id v]
  (let [spec (toggle-spec id)
        v (coerce-legacy-value spec v)]
    (case (:type spec)
      :boolean
      (cond (boolean? v) v
            (string? v) (contains? toggle-contract/boolean-true-tokens
                                   (str/lower-case (str/trim v)))
            :else (boolean v))

      :enum
      (let [target (some-> (cond (keyword? v) (name v)
                                 (string? v) v
                                 :else nil)
                           str/trim
                           str/lower-case)]
        (or (some (fn [c]
                    (when (and target (= target (str/lower-case c))) c))
                  (:choices spec))
            v))

      :string
      (cond (string? v) (str/trim v)
            (keyword? v) (name v)
            (or (number? v) (boolean? v)) (str v)
            :else v)

      v)))

(defn spec-value
  "Coerce ONE wire value onto the type of `spec`, as [[wire-value]] does for the spec
   of an id. Use it when the caller already holds the spec."
  [{spec-type :type choices :choices :as spec} v]
  (case spec-type
    :boolean
    (cond (boolean? v) {:value v}
          (string? v) (let [token (str/lower-case (str/trim v))]
                        (cond (contains? toggle-contract/boolean-true-tokens token) {:value true}
                              (contains? toggle-contract/boolean-false-tokens token) {:value
                                                                                      false})))

    :enum
    (let [v (coerce-legacy-value spec v)
          target (some-> (cond (keyword? v) (name v)
                               (string? v) v)
                         str/trim
                         str/lower-case)]
      (some (fn [c]
              (when (and target (= target (str/lower-case (name c)))) {:value c}))
            choices))

    :string
    (let [text (cond (string? v) (str/trim v)
                     (number? v) (str v))]
      (when (toggle-contract/string-value? text) {:value text}))

    :object
    (when-not (object-problem spec v) {:value v})

    nil))

(defn wire-value
  "Coerce ONE value that arrived over the wire (`POST /v1/settings`) onto the
   REGISTERED type of `id`, using the vocabulary the CLI's `--toggles` already
   accepts: `true`/`on`/`yes`/`1` and `false`/`off`/`no`/`0` for a `:boolean`, the
   name of a registered choice (case-insensitive) for an `:enum`, and one trimmed line
   of text within the contract bound for a `:string`. With `root`, `id`
   may also name a setting that project's own extensions declare.

   Answers `{:value v}` — a one-entry map, because the legal value `false` is
   itself falsey — or nil when the wire named nothing legal. Deliberately
   STRICTER than [[coerce-config-value]]: a hand-written YAML line may degrade to
   `false`, but a client asking for `\"maybe\"` deserves a refusal, not a
   coin-flip stored as its choice."
  ([id v] (wire-value nil id v))
  ([root id v] (spec-value (target-toggle-spec root id) v)))

(def ^:private renamed-ids
  "Old toggle ids that a saved config can still hold, as `{old new}`. The sandbox
   `shell` tool is now `bash`."
  {"shell" "bash"})

(defn with-current-ids
  "`values`, a YAML `toggles` map, with each old id renamed. When a map holds both ids,
   the new id wins."
  [values]
  (if (map? values)
    (reduce-kv (fn [m old new]
                 (if (contains? m old)
                   (cond-> (dissoc m old) (not (contains? m new)) (assoc new (get m old)))
                   m))
               values
               renamed-ids)
    values))

(defn hydrate-from-config!
  "Bulk-apply values from the string-keyed YAML `toggles` map."
  [config-map]
  (let [persisted (get config-map "toggles")]
    (when (map? persisted)
      (let [reg (machine-specs)]
        (doseq [[id v] (with-current-ids persisted)
                :when (and (string? id) (contains? reg id))]

          (try (set-value! id (coerce-config-value id v))
               (catch clojure.lang.ExceptionInfo _ nil)))))))

;; Listener ops

(defn add-listener!
  "Register a no-arg-or-event listener fn. Returns a `dispose!` thunk
   the caller invokes when their consumer goes away (channel close,
   extension reload, ...)."
  [f]
  (when (fn? f)
    (let [key
          (Object.)

          entry
          (with-meta f {::key key})]

      (swap! listeners conj entry)
      (fn dispose! []
        (swap! listeners (fn [xs]
                           (vec (remove #(identical? key
                                                     (-> %
                                                         meta
                                                         ::key))
                                  xs))))))))

;; Reset (dev / test helper)

(defn clear-state!
  "Wipe live overrides so every id resolves to its registered default.
   Registry AND listeners are untouched: a registry listener is process
   infrastructure (the engine refreshes every cached session's tool
   bindings from one), so a test helper that dropped them silently
   disabled that fan-out for the rest of the JVM. A caller that adds a
   listener detaches it with the `dispose!` thunk `add-listener!`
   returns. Used by tests; production callers should prefer
   `reset-to-default!`."
  []
  (reset! state {})
  nil)

;; Host-owned canonical toggles
;;
;; Internal toggles ship registered at load time so the TUI settings
;; dialog never paints "the host has nothing to flip" before an
;; extension lands its own toggles. `defonce` keeps re-loads (clj-reload
;; / `:reload`) idempotent: the live registry stays intact and any
;; user override in `state` survives.

(defn- models-value-problem
  "Nil when `value` is the value of a `models` editor: a list of different providers and
   models, or an empty list for no model. Else a message for the person."
  [value]
  (when-let [explanation (document/explain "gateway" "models_value" value)]
    (or (document/explain-text explanation value)
        "The value must list different models, each with a provider and a model.")))

(defonce
  ^{:doc
    "Sentinel that records whether the canonical internal toggles
          have been installed (idempotent)."
    :clj-kondo/ignore [:clojure-lsp/unused-public-var :unused-private-var]}
  host-toggles-installed?
  (do
    (register-toggle! {:id "reasoning_level"
                       :label "Reasoning effort"
                       :description "Reasoning budget hint passed to reasoning-capable models."
                       :type :enum
                       :choices ["quick" "balanced" "deep"]
                       ;; Lives on its OWN control (the reasoning picker: TUI Ctrl+X r and
                       ;; footer chip, Companion composer), not the Settings dialog —
                       ;; `:settings? false` keeps it registered + persisted but out
                       ;; of every channel's Settings list. The picker changes only the
                       ;; session; the provider entry's `reasoning_level` is the default.
                       :settings? false
                       :default "balanced"
                       :scopes ["session"]
                       :owner :vis
                       :group :provider
                       :persist? true})
    ;; ON keeps the three abstract levels above, and clients cycle them. OFF lets the
    ;; reasoning picker offer the exact rungs that svar stamps on the session's model
    ;; (`:reasoning-effort-options`), and each turn aims at `reasoning_effort`.
    ;; Clients show it with their view settings, so it stays out of the machine settings
    ;; list. It is a preference of the whole gateway: groups, projects and sessions
    ;; cannot set it, and resolution ignores an old value saved there.
    (register-toggle!
      {:id "simplified_thinking_modes"
       :label "Simplified thinking modes"
       :description "Offer quick, balanced and deep. Off offers every thinking level of the model."
       :type :boolean
       :default true
       :settings? false
       :scopes ["global"]
       :owner :vis
       :group :provider
       :persist? true})
    ;; One rung for every model: a turn sends the nearest rung that the attempted
    ;; model offers, so a model switch never makes the saved choice invalid.
    (register-toggle! {:id "reasoning_effort"
                       :label "Thinking level"
                       :description
                       "Provider thinking level to aim for when simplified thinking modes are off."
                       :type :enum
                       :choices svar/REASONING_EFFORTS
                       ;; Own control (the reasoning picker), like reasoning_level, with
                       ;; the provider entry's `reasoning_effort` as the default.
                       :settings? false
                       :default "medium"
                       :scopes ["session"]
                       :owner :vis
                       :group :provider
                       :persist? true})
    ;; Verbosity is a WIRE knob (`text.verbosity` on the OpenAI Responses
    ;; endpoint), not a vendor's: OpenAI Codex and GitHub Copilot's GPT tier
    ;; both accept it, so it is registered once HERE rather than by one
    ;; provider extension. Channels offer it only when svar stamped
    ;; `:verbosity-style` on the model the session routes to
    ;; (`loop/verbosity-configurable?`) — never when a provider id matches.
    (register-toggle! {:id "verbosity"
                       :label "Verbosity"
                       :description "Answer-length hint passed to models whose wire accepts one."
                       :type :enum
                       :choices ["low" "medium" "high"]
                       ;; Own control (TUI Ctrl+X l, footer), like reasoning_level.
                       :settings? false
                       :default "low"
                       :scopes toggle-contract/scopes
                       :owner :vis
                       :group :provider
                       :persist? true})
    ;; Claude adaptive thinking either streams a readable summary of the thinking
    ;; or omits it. Omitted thinking keeps its signature, so replay still works,
    ;; and the answer can start sooner. Channels offer the switch only when svar
    ;; stamped `:thinking-display-style` on the model the session routes to
    ;; (`loop/thinking-display-configurable?`). Z.ai GLM has no such field.
    (register-toggle! {:id "thinking_summary"
                       :label "Thinking summary"
                       :description
                       "Stream a summary of the model's thinking where the model supports it."
                       :type :boolean
                       ;; Own controls (TUI palette and footer, Companion composer), like verbosity.
                       :settings? false
                       :default true
                       :scopes toggle-contract/scopes
                       :owner :vis
                       :group :provider
                       :persist? true})
    ;; A session routes to ONE model, and a coding plan's model often has no
    ;; vision. Rather than dropping the pixels and telling the agent to open a
    ;; screenshot with PIL (which yields size and mode, never meaning), one cheap
    ;; side-channel ask! on the cheapest sighted model in the SAME fleet turns each
    ;; image into text. Off means today's behaviour; there is nothing to pay when
    ;; the fleet has no vision model at all, so this defaults ON.
    (register-toggle!
      {:id "vision_fallback_describe"
       :label "Describe images for blind models"
       :description "Describe attached images with a vision model when the active model cannot see."
       :type :boolean
       :default true
       :scopes toggle-contract/scopes
       :owner :vis
       :group :provider
       :persist? true})
    ;; No provider wire carries audio, so a voice memo is stored, played for the
    ;; human and merely NAMED to the model. The speech engine this build already
    ;; carries turns it into its own words locally - no quota, no bytes on anybody
    ;; else's wire - and the transcript rides the manifest where the recording
    ;; cannot. Off means today's behaviour; a build with no engine pays nothing
    ;; either way, so this defaults ON.
    (register-toggle! {:id "audio_transcribe_attachments"
                       :label "Transcribe attached recordings"
                       :description
                       "Transcribe attached voice recordings locally and give the model the words."
                       :type :boolean
                       :default true
                       :scopes toggle-contract/scopes
                       :owner :vis
                       :group :voice
                       :persist? true})
    ;; The transcription model is ~640 MB of weights, and the first recording of
    ;; the day used to pay the whole read while a human watched "transcribing"
    ;; (#275). ON loads it once in the background after the gateway serves, so
    ;; the first dictation is as quick as the second. It defaults OFF: a loaded
    ;; model held 1.65 GB of an idle gateway's RSS, also for people who never
    ;; record (user decision 2026-10-31). OFF loads it at the first recording.
    (register-toggle!
      {:id "speech_preload_model"
       :label "Preload the voice model"
       :description
       "Load the installed transcription model at startup so the first recording is fast."
       :type :boolean
       :default false
       :owner :vis
       :group :voice
       :persist? true})
    ;; Loaded voice models stayed in the gateway until it stopped, so a podcast
    ;; render held Parakeet and VibeVoice ASR long after it ended (#448). The
    ;; residency registry releases the least recently used model over this limit.
    ;; 4 GB holds Parakeet and VibeVoice ASR together. The size is the size of the
    ;; model files, not the process memory.
    (register-toggle!
      {:id "speech_model_memory"
       :label "Voice model memory limit"
       :description
       "Unload the least recently used voice model when the loaded voice models are larger than this."
       :type :enum
       :choices ["2 GB" "4 GB" "8 GB" "16 GB" "no limit"]
       :default "4 GB"
       :owner :vis
       :group :voice
       :persist? true})
    (register-toggle!
      {:id "speech_model_idle_unload"
       :label "Unload idle voice models"
       :description
       "Unload a voice model that nothing used for this time. The next use loads it again."
       :type :enum
       :choices ["1 minute" "5 minutes" "15 minutes" "never"]
       :default "5 minutes"
       :owner :vis
       :group :voice
       :persist? true})
    ;; Automatic fallback is a COST decision the human owns: a rescue on another
    ;; provider answers in a model they did not pick and starts that provider's
    ;; prompt cache from cold (~4x input spend for the rest of the session,
    ;; issue #154). ON keeps today's rescue; OFF makes the pick a contract and
    ;; surfaces the provider's own failure instead of quietly re-routing.
    (register-toggle!
      {:id "provider_fallback"
       :label "Automatic provider fallback"
       :description
       "Rescue a failed turn on another provider or model. Off keeps the session on the picked one."
       :type :boolean
       :default true
       :scopes toggle-contract/scopes
       :owner :vis
       :group :provider
       :persist? true})
    ;; A refusal is the safety classifier of a model that declines THIS request with
    ;; HTTP 200. The credential, the provider and the wire are healthy, and the same
    ;; request on the same model gets the same refusal. ON asks the provider to serve the
    ;; request on its default fallback model, in the same call. That is a different
    ;; decision from a peer credential, so it is a different switch.
    (register-toggle! {:id "refusal_fallback"
                       :label "Automatic refusal fallback"
                       :description
                       "Let the provider answer a declined request with its fallback model."
                       :type :boolean
                       :default true
                       :scopes toggle-contract/scopes
                       :owner :vis
                       :group :provider
                       :persist? true})
    ;; Subagents run on Council messages, so the row stands under Council. With Council off,
    ;; `agents/enabled?` is false whatever this value says.
    (register-toggle! {:id "subagents"
                       :label "Subagents"
                       :description "Let an agent start helper agents. Off stops all of them."
                       :default true
                       :scopes toggle-contract/scopes
                       :owner :vis
                       :group :council
                       :parent "council"
                       :persist? true})
    ;; A new subagent runs on the model of its task, else on the first `subagent_models`
    ;; entry, else on the model of its parent (`gateway.state/agent-spawn`). A list that is
    ;; not empty is also the allowlist, and its next model is the first fallback of the child
    ;; (`agents/restrict-router`). A subagent keeps its route until it ends.
    (register-toggle!
      {:id "subagent_models"
       :label "Subagent models"
       :description
       "The models that subagents can use. The first is the default. The next ones take over when a model fails. Empty uses the model of the agent."
       :type :object
       :editor "models"
       :validate-fn models-value-problem
       :default []
       :scopes ["global" "project"]
       :owner :vis
       :group :council
       :parent "subagents"
       :persist? true})
    ;; Live apps declare where they show; these two turn a surface off for every app.
    ;; Each app with a key adds its own settings under them (`view.app-surfaces`).
    (register-toggle! {:id "apps_inline"
                       :label "Apps in the chat"
                       :description "Show an app in the chat turn that opened it."
                       :default true
                       :scopes ["global"]
                       :owner :vis
                       :group :apps
                       :persist? true})
    (register-toggle! {:id "apps_session"
                       :label "Session apps"
                       :description "List the apps of a session under the session apps button."
                       :default true
                       :scopes ["global"]
                       :owner :vis
                       :group :apps
                       :persist? true})
    (register-toggle! {:id "apps_global"
                       :label "Global apps"
                       :description "List the apps of SDK programs that belong to no session."
                       :default true
                       :scopes ["global"]
                       :owner :vis
                       :group :apps
                       :persist? true})
    ;; A snapshot is read into memory whole, and a Java byte array holds less than 2 GiB.
    (register-toggle! {:id "session_snapshot_limit"
                       :label "Session snapshot limit"
                       :description
                       "Largest session snapshot that this machine exports or restores."
                       :type :enum
                       :choices ["256_mib" "512_mib" "1_gib"]
                       :default "1_gib"
                       :scopes ["global"]
                       :owner :vis
                       :group :session
                       :persist? true})
    ;; A host that replaces its gateway on a schedule drains it each time, and a
    ;; count of three resumes ended a long turn after about 40 minutes there. The
    ;; age of the turn is the limit instead.
    (register-toggle!
      {:id "turn_resume_limit"
       :label "Turn resume limit"
       :description
       "Continue a turn in a new gateway until the turn is older than this. An older turn ends as interrupted."
       :type :enum
       :choices ["1 hour" "4 hours" "8 hours" "24 hours" "no limit"]
       :default "8 hours"
       :scopes ["global"]
       :owner :vis
       :group :session
       :persist? true})
    ;; The gateway plays the sounds on its own machine (`gateway.sounds`), so these are
    ;; machine settings. An empty file row plays the bundled sound of that cue.
    (register-toggle!
      {:id "sounds"
       :label "Sounds"
       :description
       "Play a sound on the gateway machine when a turn ends or Vis waits for you. Subagents are silent."
       :type :boolean
       :default false
       :scopes ["global"]
       :owner :vis
       :group :sounds
       :persist? true})
    (register-toggle!
      {:id "sound_presets"
       :label "Sound preset"
       :description
       "The preset that plays. Add your own preset to mix built-in sounds and your own files."
       :type :object
       :editor "presets"
       :editor-options sounds/editor-options
       :validate-fn sounds/problem
       :check-fn sounds/file-problem
       :preview-fn sounds/preview!
       :default sounds/default-value
       :parent "sounds"
       :scopes ["global"]
       :owner :vis
       :group :sounds
       :persist? true})
    true))
