(ns com.blockether.vis.internal.context.prompt
  "Prompt assembly.

   Provider messages are explicit blocks in send order: core system rules,
   project instructions (AGENTS.md / CLAUDE.md when present), extension
   fragments, user request. Per-iteration user-role context is the
   engine snapshot rendered by the loop."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.context.agents :as agents]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.perf :as perf]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [taoensso.telemere :as tel]))

;; Iteration context assembly

(defn- prompt-block
  [tag body]
  (when (util/non-blank-string? body)
    (str ";; -- "
         (-> (str tag)
             (str/replace "_" "-")
             str/upper-case)
         " --\n"
         body
         (when-not (str/ends-with? body "\n") "\n"))))

(defn opens-turn?
  "True when MESSAGE is the user message that opens turn TURN.
   Its text starts with the turn boundary; images come before that text."
  [message turn]
  (let [content
        (:content message)

        text
        (if (string? content)
          content
          (some #(when (= "text" (:type %)) (:text %)) (when (sequential? content) content)))]

    (and (= "user" (:role message))
         (string? text)
         (str/starts-with? text
                           (prompt-block "turn-system-context"
                                         (str "session[\"turn\"] = " turn))))))

(defn- call-extension-callback
  "Run an extension's prompt/activation callback inside THE session context."
  [ext f environment]
  (extension/with-context {:ext ext :env environment} (f environment)))

;; Initial messages

(defn prior-turn-messages
  "Provider messages that open and close one prior turn of the conversation.

   `:request` is the user message that opened turn `turn`: the turn marker and
   the user's request, in the shape the current turn is sent in. `:closing` is
   the turn's answer as an assistant message. An unfinished turn closes with
   what the model had said by then plus an explicit fork, cancellation or
   interruption notice. A finished turn without an answer closes with nothing."
  [{:keys [turn request answer partial-answer interrupted? cancelled? forked? leader-cancelled?]}]
  (let
    [trimmed
     (fn [s]
       (some-> s
               str
               str/trim
               not-empty))

     request-block
     (some->> (trimmed request)
              (prompt-block "user-request"))

     answer
     (trimmed answer)

     ;; What the model had already said when the turn was cut short. It is not
     ;; an answer; without it the next turn starts from nothing.
     partial-answer
     (when-not answer (trimmed partial-answer))

     notice
     (when-not answer
       (cond
         forked?
         "<turn_forked>Forked mid-turn. Completed tool results stay valid.</turn_forked>"
         leader-cancelled?
         "<turn_cancelled>Cancelled by the leader. Completed tool results stay valid.</turn_cancelled>"
         cancelled?
         "<turn_cancelled>Cancelled by the user. Completed tool results stay valid.</turn_cancelled>"
         interrupted?
         (if partial-answer
           "<turn_interrupted>The answer above is partial. Continue the work.</turn_interrupted>"
           "<turn_interrupted>No answer was given. Continue the work.</turn_interrupted>")))]

    {:request [(with-meta {:role "user"
                           :content (str/join "\n\n"
                                              (keep identity
                                                    [(prompt-block "turn-system-context"
                                                                   (str "session[\"turn\"] = "
                                                                        turn)) request-block]))}
                 (cond-> {::parts (when request-block [{:label "User requests" :content request-block}])}
                   request-block (assoc :vis.handoff/kind :request)))]
     ;; Only a complete answer is narrative for a child handoff.
     :closing (cond-> []
                answer
                (conj (with-meta {:role "assistant" :content answer} {:vis.handoff/kind :answer}))

                (and (not answer) partial-answer)
                (conj {:role "assistant" :content partial-answer})

                notice
                (conj {:role "user" :content notice}))}))

(def ^:private manifest-transcript-chars
  "How much of ONE recording's transcript the manifest QUOTES.

   The quote is not free and it is not temporary: it rides this message, and then
   every later request of the session, so an hour of speech would spend the context
   of every turn that follows it. The STORED transcript is whole — it is what the
   human reads under the player — and this only bounds what is repeated into the
   prompt, which is why the manifest also says how much it is not showing."
  8000)

(defn recording-transcript
  "The manifest's two lines about a recording's words: what was said, and — when
   nobody could say — why there is nothing to read.

   A status is NEVER rendered as a blank: turn 35's session had a recording whose
   transcription silently failed, and neither the model nor the human could tell
   that from a memo with no speech in it."
  [transcription transcription-status]
  (let [text
        (str transcription)

        total
        (count text)]

    (str
      (when (pos? total)
        (if (<= total (long manifest-transcript-chars))
          (str "\n  transcript of the recording: \"" text "\"")
          (str
            "\n  transcript of the recording (the first "
            manifest-transcript-chars
            " of "
            total
            " characters; the whole transcript is stored with the file and is what the human reads): \""
            (subs text 0 (long manifest-transcript-chars))
            "\"")))
      (case (str transcription-status)
        "pending"
        "\n  transcript: still being made — it is not in this message, so do not answer as if you had heard it"

        "unavailable"
        "\n  transcript: this machine could NOT transcribe the recording — treat its contents as unknown"

        "silent"
        "\n  transcript: the speech engine read the whole recording and found no words in it"

        nil))))

(defn- attached-images-block
  "Manifest for image attachments riding this user message. Lists each
   attached image (path/mime/size, in attachment order) so the model can
   pair the opaque image blocks with the paths the user mentioned, and
   names sniffed-but-skipped images with the WHY (size/count cap, or a
   text-only model) so the model doesn't hunt for an attachment that isn't
   there.

   `descriptions` is the vision fallback's `{label {:text … :model …}}`: a
   sighted model's report on an image this model cannot see. It rides under its
   row, marked second-hand.

   Directives: an anti-PIL line when images are attached; for a blind model, a
   second-hand line for described images and a use-PIL line for the rest."
  [attached skipped descriptions]
  (when (or (seq attached) (seq skipped))
    (let [described-for
          (fn [row]
            (get descriptions (:path row)))

          readable-blind
          (filter :readable-blind? skipped)

          described
          (filter described-for readable-blind)

          undescribed
          (remove described-for readable-blind)

          describers
          (into (sorted-set) (keep #(not-empty (str (:model (described-for %))))) described)]

      (prompt-block
        "attached-images"
        (str
          (when (seq attached)
            "You see these images directly. Use PIL only to transform them, not to read them.\n\n")
          (when (and (empty? attached) (seq described))
            (str
              "You have no vision. "
              (str/join ", " describers)
              " described the images below. Each report is second-hand: claim nothing it does\n   not say. Use PIL only for pixel-exact work.\n\n"))
          (when (and (empty? attached) (seq undescribed))
            (if (seq described)
              "To inspect a row with no description, open its file with PIL.\n\n"
              "You have no vision and cannot see the images below. To inspect one, open its file\n   with PIL.\n\n"))
          (str/join "\n"
                    (concat (map-indexed (fn [i {:keys [media-type size-label] :as image}]
                                           (str "- image "
                                                (inc (long i))
                                                ": "
                                                (attachments/image-label image)
                                                " ("
                                                media-type
                                                ", "
                                                size-label
                                                ") — attached to this message"))
                                         attached)
                            (map (fn [{:keys [reason transcription transcription-status] :as row}]
                                   (let [{:keys [text model]} (described-for row)]
                                     (str "- "
                                          (attachments/image-label row)
                                          " — NOT attached: "
                                          reason
                                          ;; No wire carries audio: quote the local transcript.
                                          (recording-transcript transcription transcription-status)
                                          (when text
                                            (str "\n  " model
                                                 " reported: " text)))))
                                 skipped))))))))

(defn assemble-initial-messages
  "The user message that opens the current turn.

   `:turn-context` is the current append-only turn/utilization assignment block
   and rides immediately before the current user request. Prior turns are not
   assembled here: the conversation trailer carries each one as its own request,
   step and answer messages.

   `:image-descriptions` carries the vision fallback's `{label {:text … :model …}}`
   for images this turn's target cannot see. Pure input: deciding whether that
   report is worth paying for belongs to the caller, never to message assembly."
  [{:keys [initial-user-content turn-context user-images skipped-images vision? image-descriptions]
    :or {vision? true}}]
  (let [turn-block
        (prompt-block "turn-system-context" turn-context)

        user-block
        (when initial-user-content (prompt-block "user-request" initial-user-content))

        ;; The SEND gate: every image the user attached is re-judged here, on the
        ;; way out, against THIS turn's target — decoded to prove it is pixels,
        ;; re-containered when no wire reads its format, refused (with a reason)
        ;; when it cannot become a picture, and attached to nothing at all when
        ;; the model has no vision.
        wired
        (attachments/wire-images user-images {:vision? vision?})

        attached-images
        (:attached wired)

        ;; A sniffed-but-unsent image is NAMED with the gate's own reason (size
        ;; cap, decoder verdict, or no vision) instead of silently vanishing.
        manifest-skipped
        (into (vec skipped-images) (:skipped wired))

        images-block
        (when user-block
          (attached-images-block attached-images manifest-skipped image-descriptions))

        text
        (str/join "\n\n" (keep identity [turn-block user-block images-block]))]

    (if (or turn-block user-block)
      [(with-meta (if (seq attached-images)
                    (apply svar/user
                      text
                      (map #(svar/image (:base64 %) (:media-type %)) attached-images))
                    {:role "user" :content text})
         (cond-> {::parts (when user-block [{:label "User requests" :content user-block}])}
           user-block (assoc :vis.handoff/kind :request)))]
      [])))

(defn- config-system-prompt
  "Read the optional string-keyed `system-prompt` YAML setting.
   Returns an internal `{:text ... :is-replace ...}` map or nil."
  []
  (try (let [raw
             (config/load-config-raw)

             sp
             (when (map? raw) (get raw "system_prompt"))

             [s replace?]
             (cond (string? sp) [sp false]
                   (map? sp) [(get sp "text") (boolean (get sp "is_replace"))]
                   :else [nil false])]

         (when (string? s)
           (let [t (extension/normalize-prompt-text s)]
             (when-not (str/blank? t) {:text t :is-replace replace?}))))
       (catch Throwable _ nil)))

(defn- read-prompt-file
  "Slurp + normalize a markdown prompt file. nil when absent, blank, or
   unreadable — prompt assembly never breaks on a bad file."
  [^java.io.File f]
  (try (when (.isFile f)
         (let [s (extension/normalize-prompt-text (slurp f))]
           (when-not (str/blank? s) s)))
       (catch Throwable t
         (tel/log! {:level :warn
                    :id ::system-prompt-file-read-failed
                    :data {:path (.getAbsolutePath f) :error (ex-message t)}})
         nil)))

(defn- system-prompt-file-overrides
  "pi-style SYSTEM.md / APPEND_SYSTEM.md markdown overrides.

   Replace base (first hit wins): `<workspace>/.vis/SYSTEM.md`, then
   `~/.vis/SYSTEM.md`. Appends (both apply, global first so the project
   file lands nearer the conversation): `~/.vis/APPEND_SYSTEM.md`, then
   `<workspace>/.vis/APPEND_SYSTEM.md`.

   Returns `{:replace <text|nil> :appends [text …]}`."
  []
  (let [global-dir
        (io/file (paths/vis-home))

        proj-dir
        (try (io/file (workspace/cwd) ".vis") (catch Throwable _ nil))]

    {:replace (or (when proj-dir (read-prompt-file (io/file proj-dir "SYSTEM.md")))
                  (read-prompt-file (io/file global-dir "SYSTEM.md")))
     :appends (vec (keep identity
                         [(read-prompt-file (io/file global-dir "APPEND_SYSTEM.md"))
                          (when proj-dir
                            (read-prompt-file (io/file proj-dir "APPEND_SYSTEM.md")))]))}))

(def ^:private PROGRESS_RULES
  "Rules for the notes that a person reads while the work runs. A one-shot
   `:cli` run has no reader for them, so its prompt leaves them out."
  (str
    "\n## Tell the user\n"
    "- Text next to a tool call reaches the user while you work.\n"
    "- Request that needs work -> before the first tool call, one sentence: what you understood and the first step.\n"
    "- Large work -> give a short plan when you know enough.\n"
    "- Finding, decision, blocker or changed plan -> one or two sentences: where you are and the next step. "
    "Routine reads and searches need no note.\n"))

(defn- common-rules
  [interactive?]
  (str
    "## Decide\n"
    "- Question, analysis or preview -> answer; change no files.\n"
    "- Reported bug -> reproduce it -> fix the cause with the smallest change, in local style.\n"
    "- Edits done -> run the affected tests -> answer first, concisely; name checks you could not run.\n"
    "- If the agent is not interactive, do not ask; state one assumption; skip and name a destructive step.\n"
    (when interactive? PROGRESS_RULES)
    "\n## Block\n"
    "- Each block costs a model round trip -> do the independent reads, edits and checks of a step in one block.\n"
    "- Two or more independent commands or tool calls -> run them at the same time.\n"
    "- Same code a second time -> a named helper with a one-line docstring.\n"
    "- Print only what you need. Uncertain write -> read back; do not write again.\n"
    "- Work in the project checkout, not in a copy or a temporary worktree. Secrets stay out of answers, logs and files.\n"
    "- Facts in a fold gist stay known."))

(defn- system-prompt-blocks
  "Parts of the system prompt in send order. A replacement takes the place of
   the default parts but leaves the additions in place."
  [{:keys [system-prompt workspace-root interactive? environment] :or {interactive? true}}]
  (binding [workspace/*workspace-root* (or workspace-root workspace/*workspace-root*)]
    (let [addendum (when (string? system-prompt) (extension/normalize-prompt-text system-prompt))
          cfg (config-system-prompt)
          files (system-prompt-file-overrides)
          replacement (or (:replace files) (when (:is-replace cfg) (:text cfg)))
          cfg-prompt (when (and cfg (not (:is-replace cfg))) (:text cfg))
          base-parts (if replacement
                       [{:owner "custom" :label "Custom system prompt" :content replacement}]
                       [{:owner "vis" :label "Agent name"
                         :content (str "You are "
                                       (if workspace-root (config/agent-name workspace-root) (config/agent-name))
                                       ".")}
                        {:owner "vis" :label "Common rules" :content (common-rules interactive?)}
                        {:owner (str "runtime:" (:id (runtime/session-descriptor environment)))
                         :label "Runtime rules"
                         :content (runtime/session-core-section environment interactive?)}])]
      (filterv #(util/non-blank-string? (:content %))
               (into (conj base-parts
                           {:owner "turn" :label "Turn rules (goal, voice)" :content addendum}
                           {:owner "config" :label "Config system_prompt" :content cfg-prompt})
                     (map #(hash-map :owner "file" :label "APPEND_SYSTEM.md" :content %))
                     (:appends files))))))

(defn- join-system-prompt-parts
  [parts]
  (str/join "\n\n" (map :content parts)))

(defn build-system-prompt
  "Core system prompt + optional caller addendum + config prompt +
   SYSTEM.md / APPEND_SYSTEM.md file overrides.

   Assembled in send order (later blocks positionally reinforce earlier):
   base, then the caller's `:system-prompt` addendum, then the
   `:system-prompt` pulled from Vis config (`~/.vis/config.yml` / `state.yml` /
   `<project>/vis.yml` / `.vis/config.yml`, deep-merged), then `~/.vis/APPEND_SYSTEM.md`, then
   `<workspace>/.vis/APPEND_SYSTEM.md`. The config + file hooks let a project
   append house rules without any caller having to pass them.

   Full rewrite precedence for the base: `<workspace>/.vis/SYSTEM.md` >
   `~/.vis/SYSTEM.md` > config `:system-prompt` map with `:replace? true` >
   the default base. When a file/config replaces the base, addenda and
   append files are still appended after it. `workspace-root` scopes all project
   config and file lookups; an omitted root keeps the caller's workspace binding."
  [opts]
  (join-system-prompt-parts (system-prompt-blocks opts)))

(defn- guidance-rows
  "List rows for guidance files that are not loaded. Files directly in their roots share one
   row for each file name, `- AGENTS.md in ~/a, ~/b`, so a root path is written once. A file
   below its root keeps its own row."
  [index]
  (let [rows (map (fn [{:keys [root path]}]
                    (let [root (paths/abbreviate-home root)
                          path (paths/abbreviate-home path)
                          file (last (str/split path #"/"))]
                      {:root root :path path :file (when (= (str root "/" file) path) file)}))
                  index)
        direct (filter :file rows)]
    (str/join "\n"
              (concat (for [file (distinct (map :file direct))]
                        (str "- " file " in " (str/join ", " (keep #(when (= file (:file %)) (:root %)) direct))))
                      (for [{:keys [root path]} (remove :file rows)]
                        (str "- " root " — guidance: " path))))))

(defn- project-instructions-block
  "Inline primary-workspace guidance and a metadata-only index of added-root
   guidance. Added-root file contents enter the conversation only when the model
   reads the indexed file before working in that root. Nested projects that supply
   active extensions get the same index (issue 399)."
  [environment active-extensions]
  (try
    (binding [workspace/*workspace-root*
              (or (workspace/workspace-root environment)
                  (get-in environment [:workspace :root])
                  workspace/*workspace-root*)

              sources/*config-sources*
              (if (contains? environment :config/sources)
                (:config/sources environment)
                sources/*config-sources*)

              workspace/*filesystem-roots*
              (workspace/env-filesystem-roots environment)]

      (let [{:keys [found? source path content files]}
            (agents/primary-instructions)

            files
            (or (seq files)
                (when (and found? (string? content) (not (str/blank? content)))
                  [{:scope :project
                    :source (case source
                              :repo
                              :agents-md

                              :repo:claude-md-fallback
                              :claude-md

                              source)
                    :path path
                    :content content}]))

            files
            (filter (fn [f]
                      (and (string? (:content f)) (not (str/blank? (:content f)))))
                    files)

            added
            (agents/added-root-guidance-index)

            nested
            (agents/extension-project-guidance-index (keep :ext/project-path active-extensions))]

        (when (or (seq files) (seq added) (seq nested))
          (let
            [header
             (str
               "Project rules from the primary workspace. In one filesystem scope, broader files "
               "come first and nearer files override them. CORE wins on conflict.")

             primary-body
             (when (seq files)
               (str/join "\n\n"
                         (map (fn [f]
                                (str "### " (agents/origin-label f)
                                     " — " (paths/abbreviate-home (:path f))
                                     "\n" (:content f)))
                              files)))

             added-body
             (when (seq added)
               (str "Added roots. Before any action in one (a file change, a command, browser "
                    "automation), read its guidance file in `" (:tool-name (runtime/session-descriptor environment))
                    "`; the read activates its rules:\n"
                    (guidance-rows added)))

             nested-body
             (when (seq nested)
               (str "Extension projects of this session. Before you use their tools or act in one, "
                    "read its guidance file in `" (:tool-name (runtime/session-descriptor environment))
                    "`; the read activates its rules:\n"
                    (guidance-rows nested)))]

            {:content (prompt-block "project-instructions"
                                    (str/join "\n\n"
                                              (keep identity
                                                    [header primary-body added-body nested-body])))
             :parts (cond-> (mapv (fn [f]
                                    {:owner "project"
                                     :label (str (if (= :project (:scope f)) "Main " "Workspace ")
                                                 (agents/source-file-name (:source f)))
                                     :path (paths/abbreviate-home (:path f))
                                     :content (:content f)})
                                  files)
                      (util/non-blank-string? added-body)
                      (conj {:owner "project" :label "Linked filesystem guidance index" :content added-body})

                      (util/non-blank-string? nested-body)
                      (conj {:owner "project" :label "Extension project guidance index" :content nested-body}))}))))
    (catch Throwable t
      (tel/log! {:level :warn :id ::project-instructions-error :data {:error (ex-message t)}}
                "project-instructions-block read failed")
      nil)))

(defn active-extensions
  "Returns the seq of registered extensions whose `:ext/activation-fn` returns
   truthy for `environment`, in registration order. Single source of truth for
   activation; call ONCE at the top of a turn."
  [environment]
  (when-let [exts (some-> (:extensions environment)
                          deref
                          seq)]
    (let [live (delay (scoped/live-values environment))]
      (vec
        (filter (fn [ext]
                  (try (case (scoped/engine-mode environment ext live)
                         "off"
                         false

                         "on"
                         true

                         (boolean (perf/timed (keyword "activation" (str (:ext/name ext)))
                                              (call-extension-callback ext
                                                                       (:ext/activation-fn ext)
                                                                       environment))))
                       (catch Throwable t
                         (tel/log! {:level :error
                                    :id ::ext-activation-error
                                    :data {:ext (:ext/name ext) :error (ex-message t)}}
                                   (str "Extension '" (:ext/name ext) "' activation-fn threw"))
                         false)))
                exts)))))

(defn extensions-snapshot
  "Build the active extension summary placed under `(:extensions ctx)` from a
   precomputed active-extensions vec.

   Returns a vec of compact, fully-realized data maps - NO functions,
   NO atoms, NO opaque runtime objects. The model walks this with a
   comprehension / `filter` / `any` exactly like any other Python list of
   dicts; never has to reach into an `extensions()` call just to discover
   what's loaded.

   Per element:
     :alias     - short symbol the model calls under (`'v`, `'z`,
                  `'git`, ...). nil when the extension didn't declare
                  an `:ext.engine/alias`.
     :namespace - fully-qualified ns symbol of the extension.
     :doc       - one-line LLM description from `:ext/description` (when set).
     :kind      - categorical bucket (providers, channels, foundation,
                  persistance, ...) used as the section
                  label both in this snapshot and in `vis-agent extension
                  list` (when set).
     :registry-id - canonical manifest id, usually the alias symbol.
     :symbols   - vec of bare symbol names the extension intern'd into
                  the sandbox.

   The vec is bound ONCE at turn start (see `iteration-loop`) and
   stays frozen for the rest of the turn - every iteration sees the
   same value."
  [active-extensions]
  (->> (or active-extensions [])
       (mapv
         (fn [ext]
           (let [info
                 (extension/extension-info ext)

                 registry-id
                 (:registry-id info)]

             (cond-> {:name (:name info)
                      :alias (:alias info)
                      :description (:description info)
                      :kind (:kind info)
                      :registry-id registry-id
                      :symbols (mapv :ext.symbol/symbol
                                     (remove :ext.symbol/hidden? (extension/ext-symbols ext)))}
               (nil? (:alias info))
               (dissoc :alias)

               (nil? (:description info))
               (dissoc :description)

               (nil? (:kind info))
               (dissoc :kind)

               (nil? registry-id)
               (dissoc :registry-id)))))))

(defn- extension-prompt-id
  [ext]
  (str (or (extension/advertised-alias ext) (:ext/name ext) "unknown")))

(defn- extension-prompt-fragment
  [ext body]
  (let [body (extension/normalize-prompt-text body)]
    (when (util/non-blank-string? body)
      (if (extension/ext-builtin? ext)
        ;; BUILT-IN (core kernel, e.g. foundation): render the body bare — NO
        ;; `;; -- EXTENSION … --` header — so its prompt reads as part of the
        ;; core surface, not a droppable plug-in fragment. Mirrors the bare
        ;; sandbox symbol binding.
        (str body (when-not (str/ends-with? body "\n") "\n"))
        (str ";; -- EXTENSION "
             (extension-prompt-id ext)
             " --\n"
             body
             (when-not (str/ends-with? body "\n") "\n"))))))

(defn- extension-prompt-parts
  "The labeled prompt fragments of each active extension for `audiences`, built-ins first.
   An audience is nil for the prompt that each session gets, `:leader` or `:subagent`. Each
   prompt is `(fn [env] -> string)` (normalized at registration). A blank result gives no part.

   Returns `[{:label … :content …}]` with one part per fragment, so the context breakdown
   separates built-in rules from each installed extension instead of billing them as one
   opaque runtime row. A part for one audience has `:audience`, so a handoff to a child can
   drop a leader part."
  [environment active-extensions audiences]
  (let [fragment
        (fn [ext audience]
          (let [k (extension/prompt-key (some-> audience
                                                name))]
            ;; A legacy extension can publish tools without instructions for this guest.
            (when-let [f (when-not (and (not (maintenance/invoke-if-installed! :legacy-runtime?
                                              (runtime/session-runtime-id environment)))
                                       (maintenance/invoke-if-installed! :catalog-prompt? ext))
                          (get ext k))]
              (try (let [result (call-extension-callback ext f environment)]
                     (when (util/non-blank-string? result)
                       (when-let [body (extension-prompt-fragment ext result)]
                         (cond-> {:owner (str "extension:" (:ext/name ext))
                                  :label (str (if (extension/ext-builtin? ext)
                                                "Built-in tools and rules"
                                                (str "Extension: " (extension-prompt-id ext)))
                                              (when audience (str " (" (name audience) ")")))
                                  :content body}
                           audience
                           (assoc :audience audience)))))
                   (catch Throwable t
                     (tel/log! {:level :warn
                                :id ::extension-prompt-error
                                :data {:ext (:ext/name ext) :key k :error (ex-message t)}}
                               "Extension prompt fn threw")
                     nil)))))]

    ;; Built-ins first so the core kernel prompt (foundation) leads the
    ;; block, header-less, before any third-party `;; -- EXTENSION --`.
    (vec (for [ext (sort-by (complement extension/ext-builtin?) (or active-extensions []))
               audience audiences
               :let [part (fragment ext audience)]
               :when part]
           part))))

(defn- extensions-prompt-block
  "The extension context block of one session: for each active extension, the prompt
   that each session gets, then the prompt for the role of this session.

   Returns `{:content <block> :parts [{:label … :content …}]}`."
  [environment active-extensions subagent?]
  (when-let [parts (seq (extension-prompt-parts environment
                                                active-extensions
                                                [nil (if subagent? :subagent :leader)]))]
    {:content (prompt-block "extensions" (str/join "\n\n" (map :content parts)))
     :parts (vec parts)}))

(defn subagent-extensions-message
  "The system message with each extension prompt that only a subagent gets, or nil.
   A child that starts from the handoff of its parent needs it: the prompt of the parent
   has no such text."
  [environment active-extensions]
  (when-let [parts (seq (extension-prompt-parts environment active-extensions [:subagent]))]
    (with-meta {:role "system"
                :content (prompt-block "subagent-extensions"
                                       (str/join "\n\n" (map :content parts)))}
      {::parts (vec parts)})))

(defn- sandbox-shims-prompt-block
  ([active-extensions] (sandbox-shims-prompt-block nil active-extensions))
  ([environment active-extensions]
   (prompt-block (if (maintenance/invoke-if-installed! :legacy-runtime? (runtime/session-runtime-id environment))
                   "sandbox-shims"
                   "session-runtime")
                 (runtime/session-prompt-section environment active-extensions))))

(defn- turn-system-context-block
  "Turn-scoped system context that can be rebuilt/replaced as runtime
   capabilities change.

   Keep this as ONE provider system message. Extension prompts belong here,
   not in every per-iteration trailer. When a future
   reload path recomputes active extensions mid-turn, it should replace this
   message in the rebuilt stateless provider message vector rather than append
   a second extension/context message.

   Returns `{:content <block> :parts [{:label … :content …}]}` so each built-in or
   installed extension prompt and the sandbox surface are attributed separately
   in the context breakdown."
  [environment active-extensions subagent?]
  (let [extensions
        (extensions-prompt-block environment active-extensions subagent?)

        shims
        (sandbox-shims-prompt-block environment active-extensions)

        blocks
        (->> [(:content extensions) shims]
             (filter util/non-blank-string?)
             seq)]

    (when blocks
      {:content (prompt-block "turn-system-context" (str/join "\n\n" blocks))
       :parts (cond-> (vec (:parts extensions))
                (util/non-blank-string? shims)
                (conj {:owner (str "runtime:" (:id (runtime/session-descriptor environment)))
                       :label (str "Sandbox and " (:display-name (runtime/session-descriptor environment)) " runtime")
                       :content shims}))})))

(defn- stable-prompt-message
  [content]
  (when (util/non-blank-string? content) {:role "system" :content content}))

(defn stable-prompt-text
  "Join stable prompt message contents for token budgeting and debug bindings only.
   Provider sends the original message vector; this is not a send path."
  [messages]
  (extension/normalize-prompt-text (str/join "\n\n" (keep :content messages))))

(defn assemble-stable-prompt-messages
  "Assemble provider-prefix messages.

   Send order is explicit and tested:
     `SYSTEM-PROMPT`         - Vis and runtime rules + caller addendum
     `PROJECT-INSTRUCTIONS`  - AGENTS.md / CLAUDE.md contents (when present)
     `TURN-SYSTEM-CONTEXT`   - turn-scoped runtime capability context. Today
                               it contains extension prompt fragments; future
                               message, never append a second extension
                               context.

   Extension fragments are separate from the core system prompt and are not
   repeated in per-iteration trailers.

   Required opts:
     `:active-extensions` - vec from `(active-extensions env)`. Drives
        environment, extension prompt, and hint collection.

   Optional opts:
     `:system-prompt`            - caller addendum appended to CORE.
     `:session-context`          - rendered session context block
        (standing session state: workspace / env / routing / tools). Embedded
        ONCE here as a cached system message; the loop re-emits only the
        `session[...] = …` structural delta in the conversation when it changes
        mid-turn.
     `:subagent?`                - true for a child session. It gets no leader-only
        extension prompt."
  [environment {:keys [system-prompt active-extensions session-context subagent?] :as opts}]
  (when-not (contains? opts :active-extensions)
    (throw (ex-info "assemble-stable-prompt-messages requires :active-extensions"
                    {:type :vis/missing-active-extensions})))
  (let [core-parts
        (system-prompt-blocks {:environment environment
                               :system-prompt system-prompt
                               :workspace-root (get-in environment [:workspace :root])
                               ;; A one-shot `:cli` run is not interactive (see `session.agents`).
                               :interactive? (get opts :interactive? (not= :cli (:channel environment)))})

        core-block
        (prompt-block "system-prompt" (join-system-prompt-parts core-parts))

        project-block
        (project-instructions-block environment active-extensions)

        turn-system-block
        (turn-system-context-block environment active-extensions subagent?)

        ;; Standing session context (workspace/env/routing/tools), rendered
        ;; into the cached prefix so it isn't re-billed every iteration. The
        ;; fenced `session = {…}` block is self-describing, so it rides as its own
        ;; system message (no `;; -- TAG --` wrapper).
        session-context-block
        (not-empty (some-> session-context
                           str/trim))]

    (vec (keep identity
               [(when-let [m (stable-prompt-message core-block)]
                  (with-meta m {::parts core-parts}))
                (when-let [m (stable-prompt-message (:content project-block))]
                  (with-meta m {::parts (:parts project-block)}))
                (when-let [m (stable-prompt-message (:content turn-system-block))]
                  (with-meta m {::parts (:parts turn-system-block)}))
                (when-let [m (stable-prompt-message session-context-block)]
                  (with-meta m
                    {::parts [{:owner "session"
                               :label "Session and environment context"
                               :content session-context-block}]}))]))))

(defn- message-tag
  "The `;; -- TAG --` name of a stable message, lowercase. The fenced session block has no tag."
  [content]
  (or (some-> (re-find #"^;; -- ([A-Z0-9-]+) --" content)
              second
              str/lower-case)
      "session-context"))

(defn prompt-text-stats
  "Size of prompt text `s` as the prompt route reports it: chars, lines, o200k tokens, digest."
  [s]
  {"chars" (count s)
   "lines" (count (str/split-lines s))
   "tokens" (long (svar/count-tokens "unknown" s {:tokenizer "o200k_base"}))
   "digest" (subs (util/sha256-hex s) 0 16)})

(defn prompt-map
  "The stable system messages of `environment` as wire data: each message with its parts,
   and each part with its owner, size, digest and text. This is the provider prefix the
   loop sends, without the conversation.

   Options select a variant. `:runtime-id` renders the prompt of another registered
   runtime, `:audience` is `\"leader\"` or `\"subagent\"`, `:interactive?` keeps or removes
   the progress-note rule, and `:session-context` is the rendered `session = {…}` block.
   A subagent variant is the prompt of a child that starts without a handoff."
  [environment {:keys [runtime-id audience interactive? session-context system-prompt]}]
  (let [own-id (runtime/session-runtime-id environment)
        runtime-id (or runtime-id own-id)
        environment (if (= runtime-id own-id)
                      environment
                      (if-let [adapter (get @runtime/*adapters* runtime-id)]
                        (assoc environment :runtime-id runtime-id :runtime/adapter adapter)
                        (throw (ex-info (str "Session runtime is not available: " runtime-id)
                                        {:status 400 :type :runtime-unavailable :runtime-id runtime-id}))))
        audience (or audience "leader")
        _ (when-not (#{"leader" "subagent"} audience)
            (throw (ex-info (str "Unknown prompt audience: " audience)
                            {:status 400 :type :invalid-audience :audience audience})))
        interactive? (if (some? interactive?) (boolean interactive?) (not= :cli (:channel environment)))
        environment (assoc environment :prompt/audience (keyword audience))
        messages (assemble-stable-prompt-messages environment
                                                  {:system-prompt system-prompt
                                                   :active-extensions (active-extensions environment)
                                                   :session-context session-context
                                                   :subagent? (= "subagent" audience)
                                                   :interactive? interactive?})
        rows (mapv (fn [message]
                     (let [tag (message-tag (:content message))]
                       (merge {"tag" tag
                               "role" (:role message)
                               "parts" (vec (map-indexed
                                              (fn [i {:keys [owner label path content] part-audience :audience}]
                                                (cond-> (merge {"id" (str tag "/" i)
                                                                "owner" (or owner "unknown")
                                                                "label" label
                                                                "content" content}
                                                               (prompt-text-stats content))
                                                  path (assoc "path" path)
                                                  part-audience (assoc "audience" (name part-audience))))
                                              (filter #(util/non-blank-string? (:content %))
                                                      (::parts (meta message)))))}
                              (prompt-text-stats (:content message)))))
                   messages)
        descriptor (runtime/session-descriptor environment)
        whole (str/join "\n\n" (map :content messages))]
    (merge {"runtime" {"id" (:id descriptor)
                       "display_name" (:display-name descriptor)
                       "tool_name" (:tool-name descriptor)}
            "runtimes" (vec (keep #(when (and (:available %) (or (= (:id %) own-id)
                                                                (contains? @runtime/*adapters* (:id %))))
                                     (:id %))
                                  (runtime/descriptors)))
            "audience" audience
            "interactive" interactive?
            "messages" rows}
           (prompt-text-stats whole))))

(defn- root-guidance-estimate
  "Disk-only estimate; never contributes to sent-message totals or model read status."
  [model {:keys [root]}]
  (let [row {:path (paths/abbreviate-home root)}]
    (assoc row
      :guidance (try (let [{:keys [result warnings]} (agents/scan-in (io/file root))]
                       (cond (seq warnings) {:status "error"}
                             (:found? result) {:status "available"
                                               :path (paths/abbreviate-home (:path result))
                                               :tokens (svar/count-tokens model (:content result))}
                             :else {:status "missing"}))
                     (catch Exception _ {:status "error"})))))

(defn- instruction-attribution
  "Isolated Svar content counts for the labelled instruction content this request
   actually sent, in send order. Content never leaves this function."
  [model messages]
  (into []
        (comp (filter #(contains? #{"system" "developer"} (:role %)))
              (mapcat #(::parts (meta %)))
              (keep (fn [{:keys [label path content]}]
                      (when (util/non-blank-string? content)
                        (cond-> {:label label :tokens (long (svar/count-tokens model content))}
                          path
                          (assoc :path path))))))
        messages))

(defn- capped-rows
  "Cap labelled rows in order by `budget`; return the kept rows and the unused budget."
  [budget rows]
  (reduce (fn [[kept left] row]
            (let [tokens (min (long left) (max 0 (long (:tokens row))))]
              [(cond-> kept
                 (pos? tokens)
                 (conj (assoc row :tokens tokens))) (- (long left) tokens)]))
          [[] (long budget)]
          rows))

(defn- prepared-request-parts
  "Project Svar's content-free components into UI labels without rescaling them.
   Svar sends the first system message as Responses `instructions` and each later one
   as an input message. From GPT-6.2, Svar sends no `instructions`: every system message
   is an input message, so all of them split the `:messages` total. Both totals are split
   across their labelled parts — core prompt, each injected guidance file, runtime and
   extension prompts, session context — using isolated Svar content counts. Rows are
   capped by the reported totals. The unattributed remainders stay explicit
   `System instructions` and conversation rows."
  [model messages {:keys [source projection input-tokens components] :as accounting}]
  (when-not (and (= :svar-estimate source)
                 (= :prepared-request projection)
                 (= model (:model accounting))
                 (integer? input-tokens)
                 (not (neg? (long input-tokens)))
                 (every? #(and (integer? %) (not (neg? (long %)))) (vals components))
                 (= input-tokens (reduce + 0 (vals components))))
    (throw (ex-info "Prepared request accounting unavailable" {})))
  (let [[first-system later]
        (let [i (when (pos? (long (or (:instructions components) 0)))
                  (first (keep-indexed #(when (= "system" (:role %2)) %1) messages)))]
          (if i
            [[(nth messages i)] (into (subvec (vec messages) 0 i) (subvec (vec messages) (inc i)))]
            [[] messages]))

        [instruction-rows instruction-rest]
        (capped-rows (or (:instructions components) 0) (instruction-attribution model first-system))

        [input-rows input-rest]
        (capped-rows (or (:messages components) 0) (instruction-attribution model later))

        parts
        (-> instruction-rows
            (cond->
              (pos? (long instruction-rest))
              (conj {:label "System instructions" :tokens instruction-rest}))
            (into input-rows)
            (cond->
              (pos? (long input-rest))
              (conj {:label "Conversation and tool results" :tokens input-rest}))
            (into (keep (fn [[key label]]
                          (when-let [tokens (get components key)]
                            (when (pos? tokens) {:label label :tokens tokens}))))
                  [[:tools "Tool declarations"] [:output-format "Output format"]
                   [:reply-priming "Reply framing"]]))]

    (when-not (= input-tokens (reduce + 0 (map :tokens parts)))
      (throw (ex-info "Prepared request components unavailable" {})))
    parts))

(defonce ^:private token-encoding-warmup
  (delay (doto (Thread. ^Runnable
                        (fn []
                          (let [start (System/nanoTime)]
                            (try (svar/count-tokens "unknown" "warm" {:tokenizer "o200k_base"})
                                 (tel/log! {:level :debug
                                            :id ::token-encoding-warm
                                            :data {:ms (/ (double (- (System/nanoTime) start))
                                                          1000000.0)}})
                                 (catch Throwable t
                                   (tel/log! {:level :warn
                                              :id ::token-encoding-warm-failed
                                              :data {:error (ex-message t)}
                                              :error t})))))
                        "vis-token-encoding-warmup")
           (.setDaemon true)
           (.start))))

(defn warm-token-encoding!
  "Load the default tokenizer ranks on a daemon thread, once per process.
   The first token count of a turn otherwise loads them, about 160 ms in the native image."
  []
  @token-encoding-warmup
  nil)

(defn cache-neutral
  "One message without Svar's prompt-cache marks. A marked string becomes one text
   block, so a lone plain text block prints as that string again. Breakpoints move
   every request, so a fingerprint or a count key must not see them. Svar counts a
   message with and without its marks the same."
  [message]
  (let [content (:content message)]
    (if (or (string? content)
            (not (contains? message :content))
            ;; Most blocks carry no mark. Keep such a message as it is, without a copy.
            (and (sequential? content)
                 (not (and (vector? content) (= 1 (count content))))
                 (not-any? #(and (map? %)
                                 (or (contains? % :svar/cache) (contains? % :svar/cache-ttl)))
                           content)))
      message
      (let [content (if (sequential? content)
                      (mapv #(if (map? %) (dissoc % :svar/cache :svar/cache-ttl) %) content)
                      content)
            lone (when (and (vector? content) (= 1 (count content))) (first content))]

        (assoc message
          :content
          (if (and (map? lone) (= #{:type :text} (set (keys lone))) (= "text" (:type lone)))
            (:text lone)
            content))))))

(def ^:private cached-message-tokens
  (util/bounded-memoize (fn [model message opts]
                          (svar/count-messages model [message] opts))
                        8192
                        (* 32 1024 1024)
                        ;; A long session sends more than 512 messages or 4 MiB. The scan
                        ;; then evicted each entry before its reuse and re-tokenized it all.
                        (fn [[_ message] _]
                          (+ 256 (* 2 (util/string-chars message))))
                        ;; Svar's preflight counts the marked request, and its marks move
                        ;; every request.
                        (fn [[model message opts]]
                          [model (cache-neutral message) opts])))

(defn- message-tokens
  "[[cached-message-tokens]] of `message`."
  ^long [model message opts]
  (long (cached-message-tokens model message opts)))

(defn- sum-message-tokens
  "`baseline` is the count of no messages. Add each cached message count above it."
  ^long [model messages opts ^long baseline]
  (long (reduce (fn [^long total message]
                  (+ total (- (message-tokens model message opts) baseline)))
                baseline
                messages)))

(defn request-token-counter
  "Count messages with bounded reuse by model, tokenizer options and complete content.
   Retain at most 8192 messages within a 32 MiB weight limit across requests.
   Provider usage remains the authority for an accepted request."
  ([] (request-token-counter {}))
  ([opts]
   (let [priming (memoize #(svar/count-messages % [] opts))]
     (fn ^long [model messages]
       (sum-message-tokens model messages opts (long (priming model)))))))

(defn count-request-messages
  "Return what `svar/count-messages` returns, with the message reuse of
   `request-token-counter`. Svar's preflight calls it as `:message-token-counter`."
  ^long [model messages {:keys [tokenizer]}]
  (let [opts (if tokenizer {:tokenizer tokenizer} {})]
    (sum-message-tokens model messages opts (long (svar/count-messages model [] opts)))))

(defn request-health
  "Content-free provenance for one request. Prefer Svar's final :request-accounting
   over recounting canonical messages: Responses replay filtering, tool shaping and
   body overrides have already happened. Its components are not rescaled to usage.
   Wires without prepared accounting retain explicitly labelled logical estimates.
   Neither estimate replaces same-request provider usage for utilization. Root
   guidance is disk-only; logical metadata attributes guidance without rereading it.
   An optional iteration-local message counter shares exact logical estimates with
   budgeting; prepared accounting never invokes it, splitting its instructions and
   input totals across the same labelled parts with the shared tokenizer."
  [environment messages tools & [model accounting message-token-counter]]
  (try
    (let [model
          (or model "unknown")

          count-messages
          (or message-token-counter svar/count-messages)

          priming
          (if accounting 0 (long (count-messages model [])))

          parts
          (if accounting
            (prepared-request-parts model messages accounting)
            (mapcat
              (fn [message]
                (let [total
                      (- (long (count-messages model [message])) priming)

                      ;; Only labelled parts need the framing count.
                      overhead
                      (delay (- (long (count-messages model [(assoc message :content "")]))
                                priming))

                      [known remainder]
                      (reduce (fn [[rows left] part]
                                (let [content-tokens
                                      (if (= (:content message) (:content part))
                                        (- total (long @overhead))
                                        (- (long (count-messages model
                                                                 [(assoc message
                                                                    :content (:content part))]))
                                           priming
                                           (long @overhead)))

                                      tokens
                                      (min (long left) (max 0 content-tokens))]

                                  [(conj rows
                                         (assoc (select-keys part [:label :path]) :tokens tokens))
                                   (- (long left) tokens)]))
                              [[] total]
                              (::parts (meta message)))]

                  (cond-> known
                    (pos? remainder)
                    (conj {:label (if (#{"system" "developer"} (:role message))
                                    "System instructions"
                                    "Conversation and tool results")
                           :tokens remainder}))))
              messages))

          parts
          (if accounting
            parts
            (cond-> (conj (vec parts) {:label "Message framing" :tokens priming})
              (seq tools)
              (conj {:label "Tool declarations"
                     :tokens (svar/count-tokens model (json/write-json-str tools))})))

          groups
          (group-by (juxt :label :path) parts)

          own
          (workspace/normalize-root (get-in environment [:workspace :root]))]

      {:token-count-source :svar-estimate
       :token-count-model model
       :counted-projection (if accounting :prepared-request :logical-request)
       :estimated-input-tokens (reduce + 0 (map :tokens parts))
       :breakdown (mapv (fn [key]
                          (let [rows (get groups key)]
                            (assoc (select-keys (first rows) [:label :path])
                              :tokens (reduce + 0 (map :tokens rows)))))
                        (distinct (map (juxt :label :path) parts)))
       :roots (into []
                    (comp (remove #(= own (:root %)))
                          (map (partial root-guidance-estimate model))
                          (distinct))
                    (workspace/env-filesystem-roots environment))})
    (catch Exception _
      {:token-count-source :unavailable
       :token-count-model (or model "unknown")
       :counted-projection (if accounting :prepared-request :logical-request)
       :breakdown []
       :roots []})))
