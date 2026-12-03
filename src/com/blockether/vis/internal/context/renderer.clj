(ns com.blockether.vis.internal.context.renderer
  "Pure renderer for the standing agent-facing `session` snapshot.

   `render-ctx-static` projects the session view and serializes it as a Python
   literal with pure JVM code. The live sandbox `session` dict is built from the
   same boundary projection, and `render-ctx-delta` emits executable updates."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.context.engine :as eng]
            [com.blockether.vis.internal.python.env :as env]))

;; Knobs

;; Context rendering is intentionally narrow: stable session identity,
;; workspace/env/access/routing/symbols, and utilization. Tool outputs return to
;; the model as provider tool results, which the loop renders, not here.

;; The single value printer
;;
;; `env/ctx->python-str` is a pure JVM serializer for the bounded data boundary:
;; deterministic Python literals, insertion order, and no Python session/GIL.
;; `env/bind-ctx!` converts the SAME projected map into the live session dict, so
;; rendering cannot stall an eval and never allocates a process-global printer.

;; Top-level

(def ^:private workspace-drop-keys
  "Internal ids the model never uses — dropped from the model-facing `workspace`
   block (the real linkage lives on the session objects, not in ctx). The ctx is
   STRING-KEYED end to end; producers own the naming, this is only a defensive
   drop of internal id fields."
  #{"id" "workspace_id" "state_id" "session_state_id" "session_id"})

(defn- normalize-workspace
  "Model-facing `workspace` map: drop internal UUID ids. Producers build the
   map STRING-KEYED (`\"root\"`, `\"vcs_kind\"`, ...) — no key
   rewriting happens here anymore. Source iteration order is preserved
   (array-map) so the ctx-delta stays stable."
  [ws]
  (if (map? ws)
    (reduce-kv (fn [m k v]
                 (if (contains? workspace-drop-keys k) m (assoc m k v)))
               (array-map)
               ws)
    (or ws {})))

(def ^:private reserved-context-keys
  "Core fields cannot be replaced by custom extension keys."
  #{"id" "turn" "scope" "workspace" "access" "env" "routing" "symbols" "council" "agent"
    "goal_status" "goal_objective" "apps" "utilization"})

(defn- extension-context
  [view]
  (apply dissoc (get view "session_extension_context") reserved-context-keys))

(defn project-ctx
  "THE canonical projection of a `session-view` into the agent-facing ordered
   string-keyed map used by both rendered context and the live Python dict."
  ([view] (project-ctx view nil))
  ([view _opts]
   (cond-> (into (array-map "id" (get view "session_id")
                            "turn" (get view "session_turn")
                            "scope" (get view "session_scope"))
                 (extension-context view))
     (get view "session_utilization")
     (assoc "utilization" (get view "session_utilization"))

     true
     (assoc "workspace" (normalize-workspace (get view "session_workspace")))

     (not-empty (get view "session_access"))
     (assoc "access" (get view "session_access"))

     (get view "session_goal_status")
     (assoc "goal_status" (get view "session_goal_status"))

     (get view "session_goal_objective")
     (assoc "goal_objective" (get view "session_goal_objective"))

     (get view "session_apps")
     (assoc "apps" (get view "session_apps"))

     (get view "session_council")
     (assoc "council" (get view "session_council"))

     ;; `session_id` repeats the top-level `id`; a leader is its own `leader_id`.
     (get view "session_agent")
     (assoc "agent"
       (let [agent (dissoc (get view "session_agent") "session_id")]
         (cond-> agent
           (= (str (get agent "leader_id")) (str (get view "session_id")))
           (dissoc "leader_id"))))

     (get view "session_env")
     (assoc "env" (get view "session_env"))

     (not-empty (get view "session_routing"))
     (assoc "routing" (get view "session_routing"))

     (not-empty (get view "session_symbols"))
     (assoc "symbols" (get view "session_symbols")))))

(def ^:private static-context-keys
  "Ambient session keys embedded once in the cached prefix. Runtime changes are
   emitted as structural deltas; access changes only on reload or workspace overlay updates.
   Goals are excluded: their status and iteration count change during a run."
  ["workspace" "access" "env" "routing" "symbols" "council" "agent"])

(defn project-ctx-static
  "`project-ctx` limited to `static-context-keys`, canonical order preserved.
   The host clock (`[:env :host :clock]`) is stripped: it ticks every render,
   so leaving it in would make the per-iteration change-diff fire every time."
  [view]
  (let [full
        (project-ctx view)

        m
        (reduce (fn [m k]
                  (if (contains? full k) (assoc m k (get full k)) m))
                (array-map)
                (concat static-context-keys (keys (extension-context view))))]

    (cond-> m
      ;; Council sends the due set with the entries. Keep the full records in the live sandbox only.
      (contains? m "council")
      (update "council" dissoc "pending_replies")

      (get-in m ["env" "host" "clock"])
      (update-in ["env" "host"] dissoc "clock"))))

(def SESSION_CONTEXT_HEADER
  "Opening line of every rendered session context block. The block names one
   session and workspace, so prompt-cache placement keeps it after the shared anchor."
  "```python\n# Your live session context (read-only — never reassign `session`).\n")

(def ^:private bb-session-context-header
  "Read-only snapshot of `vis/session`:\n```json\n")

(defn session-context-text?
  "True when `s` is a rendered session context block."
  [s]
  (and (string? s)
       (or (str/starts-with? s SESSION_CONTEXT_HEADER)
           (str/starts-with? s bb-session-context-header)
           (str/starts-with? s "```clojure\n;; Snapshot of `vis/session`. It is read-only.\n"))))

(defn- session-literal
  "The standing `session` literal with one line for each top-level key.
   Each value stays on its key's line: the provider bills every newline and
   indent, and the 100-column layout cost about 15% more tokens for the block."
  [m]
  (str "{\n"
       (str/join ",\n"
                 (map (fn [[k v]]
                        (str " " (env/ctx->python-line k) ": " (env/ctx->python-line v)))
                      m))
       "\n}"))

(defn render-ctx-map
  "Render the standing session snapshot for the provider."
  ([m] (render-ctx-map m false))
  ([m babashka?]
   (when (seq m)
     (if babashka?
       (str bb-session-context-header (wire/json-str m) "\n```")
       (str SESSION_CONTEXT_HEADER
            "# Changes arrive as later `session[...] = …` / `del session[...]` lines.\n"
            "session = " (session-literal m)
            "\n" "```")))))

(defn render-ctx-static
  "Render the standing session snapshot embedded once in the system prompt."
  [{:keys [ctx warnings]}]
  (render-ctx-map (project-ctx-static (eng/session-view ctx warnings))
                  (get ctx "engine_babashka_prompt?")))

(defn ctx-static-map
  "The standing ctx as a MAP (`project-ctx-static`) — the data behind
   `render-ctx-static`'s FROZEN `<context>` block, and the delta BASELINE seed.
   Utilization-free so the cached system prefix never churns."
  [{:keys [ctx warnings]}]
  (project-ctx-static (eng/session-view ctx warnings)))

(defn- coarse-utilization
  "Utilization for the context text. `latest_measured_input_tokens` moves in steps of a
   twentieth of `auto_compress_above`, at least 1000 tokens. Then a delta line comes when
   the input grows by a step or the hint changes, not after each request. The live sandbox
   `session` keeps the exact value."
  [util]
  (if-let [n (get util "latest_measured_input_tokens")]
    (let [step (max 1000 (quot (long (or (get util "auto_compress_above") 0)) 20))]
      (assoc util "latest_measured_input_tokens" (* step (Math/round (/ (double n) (double step))))))
    util))

(defn ctx-delta-map
  "Per-iteration CURRENT map for the structural ctx delta: `ctx-static-map`
   PLUS the live goal, the app notes and utilization. They change during a run,
   so they ride after the cached prefix rather than being frozen in the system
   message."
  [{:keys [ctx warnings]}]
  (let [view
        (eng/session-view ctx warnings)

        m
        (project-ctx-static view)]

    (cond-> m
      (get view "session_goal_status")
      (assoc "goal_status" (get view "session_goal_status"))

      (get view "session_goal_objective")
      (assoc "goal_objective" (get view "session_goal_objective"))

      (get view "session_apps")
      (assoc "apps" (get view "session_apps"))

      (get view "session_utilization")
      (assoc "utilization" (coarse-utilization (get view "session_utilization"))))))

(defn turn-boundary
  "The append-only turn boundary placed on every current user message, as
   `:text`, and the delta `:baseline` after it. It always states the current turn
   and includes utilization when available, so iteration 1 never relies on a
   stale frozen system snapshot.

   The goal status rides here for the same reason: `/goal` persists AFTER the frozen
   standing block was rendered, so without this line the very turn that sets a
   goal shows the model a session without one. When the goal leaves the view and
   `baseline` still holds its status, the boundary removes it. The goal objective rides
   with the status: each user message states it again, so a fold of the turn that set the
   goal cannot remove it, and a new objective never changes the cached prefix.

   The app notes ride here too: the newest note of each app and HTML page reaches
   the model with every user message. When the notes are gone and `baseline`
   still holds them, the boundary removes them. The new baseline holds the notes
   of the same snapshot, so iteration 1 does not repeat them as a delta."
  [{:keys [ctx warnings]} baseline]
  (let [view
        (eng/session-view ctx warnings)

        turn
        (get view "session_turn")

        utilization
        (coarse-utilization (get view "session_utilization"))

        goal-status
        (get view "session_goal_status")

        goal-objective
        (get view "session_goal_objective")

        apps
        (get view "session_apps")

        task-entry-id
        (get-in view ["session_agent" "task_entry_id"])

        old-task-entry-id
        (get-in baseline ["agent" "task_entry_id"])]

    {:text (str "session[\"turn\"] = "
                (env/ctx->python-line turn)
                (when utilization
                  (str "\nsession[\"utilization\"] = " (env/ctx->python-line utilization)))
                (cond goal-status (str "\nsession[\"goal_status\"] = "
                                       (env/ctx->python-line goal-status))
                      (contains? baseline "goal_status") "\ndel session[\"goal_status\"]")
                (cond goal-objective (str "\nsession[\"goal_objective\"] = "
                                          (env/ctx->python-line goal-objective))
                      (contains? baseline "goal_objective") "\ndel session[\"goal_objective\"]")
                (when (not= task-entry-id old-task-entry-id)
                  (if task-entry-id
                    (str "\nsession[\"agent\"][\"task_entry_id\"] = " task-entry-id)
                    "\ndel session[\"agent\"][\"task_entry_id\"]"))
                (cond apps (str "\nsession[\"apps\"] = " (env/ctx->python-line apps))
                      (contains? baseline "apps") "\ndel session[\"apps\"]"))
     :baseline (cond-> baseline
                 (not= task-entry-id old-task-entry-id)
                 (update "agent" #(if task-entry-id
                                    (assoc % "task_entry_id" task-entry-id)
                                    (dissoc % "task_entry_id")))

                 goal-status
                 (assoc "goal_status" goal-status)

                 (not goal-status)
                 (dissoc "goal_status")

                 goal-objective
                 (assoc "goal_objective" goal-objective)

                 (not goal-objective)
                 (dissoc "goal_objective")

                 apps
                 (assoc "apps" apps)

                 (not apps)
                 (dissoc "apps"))}))

(defn- ctx-path-str
  "A key path `[\"env\" \"host\" \"os\"]` → the Python subscript chain
   `[\"env\"][\"host\"][\"os\"]`. Ctx keys are canonical STRINGS already —
   no key transform exists between the delta path and the live dict."
  [path]
  (apply str (map #(str "[\"" % "\"]") path)))

(defn- ctx-delta-ops
  "RECURSIVE structural diff of `prev`→`cur` under `path`, as a seq of Python op
   strings. Descends into nested maps so only the leaf (or subtree) that actually
   moved is emitted — `session[\"env\"][\"os\"] = \"linux\"` rather than re-sending the
   whole `env`. Added key → assign its value; removed → `del`; changed map →
   recurse; changed leaf → assign."
  [path prev cur]
  (if (and (map? prev) (map? cur))
    (mapcat (fn [k]
              (let [pv
                    (get prev k ::absent)

                    cv
                    (get cur k ::absent)]

                (cond (= cv ::absent) [(str "del session" (ctx-path-str (conj path k)))]
                      (= pv cv) nil
                      (and (map? pv) (map? cv)) (ctx-delta-ops (conj path k) pv cv)
                      :else [(str "session" (ctx-path-str (conj path k))
                                  " = " (env/ctx->python-line cv))])))
            (distinct (concat (keys prev) (keys cur))))
    (when (not= prev cur) [(str "session" (ctx-path-str path) " = " (env/ctx->python-line cur))])))

(defn render-ctx-delta
  "Structural Python delta of the standing ctx between the previously-sent map
   `prev` and the current `cur` (both `ctx-static-map` shape). RECURSIVE: emits
   the minimal `session[\"a\"][\"b\"] = <repr>` / `del session[\"a\"][\"b\"]` ops for exactly
   the keys that moved, at any depth — never the whole session. nil when
   nothing changed. Append-only + cache-safe."
  [prev cur]
  (let [ops (ctx-delta-ops [] prev cur)]
    (when (seq ops) (str/join "\n" ops))))

(defn restate-ctx
  "The whole current ctx as top-level assignments, and a `del` for each of `old-keys`
   that is gone. A canonical rewrite drops earlier step deltas, so the model can no
   longer see which values it holds; a later assignment wins over each older line.
   `old-keys` are the keys of the last emitted map and of the frozen block."
  [old-keys cur]
  (render-ctx-delta (zipmap old-keys (repeat ::unknown)) cur))

(defn restated-turn-boundary
  "The turn boundary after a canonical rebuild, as `turn-boundary` gives it. Earlier
   turns come back without their deltas, so the model holds only the frozen block:
   the boundary gives the turn and each change from `block-map` to the current ctx.
   Without `block-map` it restates the whole ctx over `old-keys`."
  [{:keys [ctx warnings] :as block} block-map old-keys]
  (let [cur (ctx-delta-map block)]
    {:text (str "session[\"turn\"] = "
                (env/ctx->python-line (get (eng/session-view ctx warnings) "session_turn"))
                (some->> (if block-map (render-ctx-delta block-map cur) (restate-ctx old-keys cur))
                         (str "\n")))
     :baseline cur}))

(defonce ^:private op-index-fold-cache
  ;; Memo of op-keyword-index snapshots folded to Python call names:
  ;; `{<index-snapshot> {py-name v}}`. Registration happens at boot /
  ;; extension install, so each registry's snapshot is identical across
  ;; virtually every lookup — the fold runs once per registration burst,
  ;; not per pin/iteration. Bounded: cleared when stale snapshots pile up.
  (atom {}))

(defn fold-op-index
  "Fold an op-keyword index map (`{:shell/run v, …}` — e.g. the tag
   registry) to the sandbox call names the model writes (`{\"shell\"
   v, …}`), with the SAME fold the globals bind under
   (`env/sym->py-name`). Memoized on snapshot identity — the ONE fold
   site for head-keyed lookups (`classify-form-tag`'s tag resolver in
   loop)."
  [index]
  (or (get @op-index-fold-cache index)
      (let [folded (into {}
                         (map (fn [[op v]]
                                [(env/sym->py-name (symbol op)) v]))
                         index)]
        (swap! op-index-fold-cache (fn [m]
                                     (assoc (if (> (count m) 8) {} m) index folded)))
        folded)))

(defn render-form-value
  "THE model-facing string for one tool/form VALUE: the canonical
   STRUCTURED serialization of the result, and nothing else. Tools return
   maps or vectors and the model reads them as DATA — there is NO per-tool
   rendering, no hash-gutter file views, no rg grouping.

   `:op` (the call head) is stripped from maps since the call is already
   visible in the assistant replay; `src` is accepted for call-site
   compatibility but no longer affects the output. Structural results carry
   plain 1-based `line`/`end_line` numbers, so editing resolves straight off
   this structured data."
  ^String [_src v]
  ;; A bare STRING result is prose/markdown (`doc(name)`, a corpus document):
  ;; render it VERBATIM so newlines, headers, and pipe-tables display as written —
  ;; a Python string literal would escape `\n`/`\t` and collapse it to one line.
  ;; Structured values (maps/vectors) stay canonical Python literals.
  (cond (string? v) v
        (map? v) (env/ctx->python-str (dissoc v "op"))
        :else (env/ctx->python-str v)))
