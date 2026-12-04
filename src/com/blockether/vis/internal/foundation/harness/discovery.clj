(ns com.blockether.vis.internal.foundation.harness.discovery
  "Cross-HARNESS discovery of agents + skills — the sibling of the shell
   layer's POSIX compat, for the agent/skill definitions vis' OWN project dir
   and OTHER AI coding harnesses (Claude Code, pi, opencode, the agents
   standard, …) leave on disk.

   An AGENT is a markdown file with YAML-ish `---` frontmatter
   (`name`, `description`, `model`, `tools`) + a body that IS a system
   prompt. A SKILL is a `SKILL.md` (same frontmatter, name+description) in
   its own directory, alongside bundled resource files.

   Discovery is PURE except for the directory scan: `parse-frontmatter`,
   `parse-agent`, `parse-skill-meta`, and `dedup-by-name` take strings and
   are unit-tested without the filesystem; the `discover-*` fns walk the
   known source roots. Precedence is source ORDER, first-name-wins
   (vis project-local > other harnesses' project > user > plugin; Vis and
   Claude before pi/agents/opencode)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.fff :as fff]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.workspace.fff-index :as fff-index]
            [com.blockether.vis.internal.workspace.git :as git]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]))

;; Frontmatter parsing — minimal, no YAML dependency

(defn- fold-value
  "Normalize one folded frontmatter value. Frontmatter is YAML-ISH, not YAML:
   a block-scalar indicator (`description: >`, `|`, `>-`) only OPENS the fold,
   so it must not survive as the first word of the description, and a quoted
   scalar is unwrapped once the whole fold is joined."
  [v]
  (let [v (str/trim (str/replace (str/trim (str v)) #"\A[>|][-+]?\d*(\s+|\z)" ""))]
    (if (and (>= (count v) 2) (#{\" \'} (first v)) (= (first v) (last v)))
      (str/trim (subs v 1 (dec (count v))))
      v)))

(defn parse-frontmatter
  "Split a markdown doc into `{:meta {kw str} :body str}`. A leading
   `---`-fenced block is parsed as `key: value` lines; a line with no
   `key:` head CONTINUES the previous value (folded multi-line description).
   Values pass through `fold-value`. No frontmatter → `{:meta {} :body
   <whole>}`. Keys are lower-cased keywords."
  [content]
  (let [content (str content)]
    (if-let [[_ fm body] (re-find #"(?s)\A---\r?\n(.*?)\r?\n---\r?\n?(.*)\z" content)]
      {:meta
       (update-vals
         (loop [lines (str/split-lines fm)
                k nil
                acc {}]

           (if (empty? lines)
             acc
             (let [line (first lines)]
               (if-let [[_ key val] (re-matches #"\s*([A-Za-z][\w-]*)\s*:\s*(.*)" line)]
                 (let [kw (keyword (str/lower-case key))]
                   (recur (rest lines) kw (assoc acc kw (str/trim val))))
                 (if (and k (not (str/blank? line)))
                   (recur (rest lines) k (update acc k #(str/trim (str % " " (str/trim line)))))
                   (recur (rest lines) k acc))))))
         fold-value)
       :body (str/triml body)}
      {:meta {} :body (str/triml content)})))

;; Pure entry builders (string in, entry out — testable without the fs)

(defn parse-agent
  "Build an agent entry from raw markdown `content`. `name-default` (the
   filename stem) backs a missing frontmatter `name`. Returns nil when there
   is no usable name. `tool`/`path` are provenance, carried through verbatim."
  [content {:keys [name-default tool path]}]
  (let [{:keys [meta body]}
        (parse-frontmatter content)

        nm
        (or (util/non-blank (:name meta)) (util/non-blank name-default))]

    (when nm
      {:name nm
       :description (or (util/non-blank (:description meta)) "")
       :model (util/non-blank (:model meta))
       :tools (util/non-blank (:tools meta))
       :body (str body)
       :tool tool
       :path path})))

(defn parse-skill-meta
  "Build a skill entry (sans `:resources`) from a SKILL.md `content`.
   `name-default` is the skill directory name. `dir`/`tool`/`path` are
   provenance. Returns nil when there is no usable name."
  [content {:keys [name-default tool dir path]}]
  (let [{:keys [meta body]}
        (parse-frontmatter content)

        nm
        (or (util/non-blank (:name meta)) (util/non-blank name-default))]

    (when nm
      {:name nm
       :description (or (util/non-blank (:description meta)) "")
       :body (str body)
       :dir dir
       :tool tool
       :path path
       :resources []})))

(defn dedup-by-name
  "First occurrence of each `:name` wins (precedence = input order)."
  [entries]
  (->> entries
       (reduce (fn [[seen out] e]
                 (if (contains? seen (:name e)) [seen out] [(conj seen (:name e)) (conj out e)]))
               [#{} []])
       second))

;; Source roots (filesystem)

(defn- home
  "`user.home` read per call — a top-level `def` is folded at native-image build time."
  ^String []
  (System/getProperty "user.home"))

(defn- dir ^java.io.File [& parts] (apply io/file parts))

(defn- existing-dir? [^java.io.File d] (and d (.isDirectory d)))

(defn- project-root
  "The active WORKSPACE root (falls back to process cwd outside a turn
   binding). `:rel` sources resolve against this, NOT the process cwd —
   they must follow the session's workspace."
  ^java.io.File []
  (let [cwd (workspace/cwd)]
    (util/scope-cached [::project-root cwd]
                       []
                       #(try (.getCanonicalFile cwd)
                             (catch Throwable _ (io/file (System/getProperty "user.dir")))))))

(defn- ancestor-roots
  []
  (let [root (project-root)]
    (util/scope-cached [::ancestor-roots root] [] #(workspace/ancestor-roots root))))

(defn- walk-dirs
  "`<d>/<parts…>` for the active workspace and its project ancestors, nearest
   first, bounded by `workspace/ancestor-roots`."
  [parts]
  (mapv #(apply dir % parts) (ancestor-roots)))

(defn- plugin-leaf-dirs
  "Every `<cache>/<plugin>/<version>/<leaf>` directory that exists under the
   Claude Code plugin cache — one per installed plugin/version."
  [leaf]
  (let [cache (dir (home) ".claude" "plugins" "cache")]
    (when (existing-dir? cache)
      (for [plugin (.listFiles ^java.io.File cache)
            :when (existing-dir? plugin)
            version (.listFiles ^java.io.File plugin)
            :when (existing-dir? version)
            :let [d (io/file version leaf)]
            :when (existing-dir? d)]

        d))))

;; ── cross-HARNESS source registry (extensible) ───────────────────────────────
;; Each spec is `[tool kind & parts]`; `resolve-source` expands it to existing
;; `[tool ^File dir]` pairs. Precedence = ORDER (project → user → plugins; Claude
;; before opencode). Supporting another harness is one more row — no code change.
(def agent-sources
  [[:vis :rel-walk ".vis" "agents"]       ; vis project-local (highest precedence)
   [:claude :rel-walk ".claude" "agents"] ; project
   [:claude :home ".claude" "agents"]     ; user
   [:claude :plugins "agents"] ; installed plugin caches
   [:pi :rel-walk ".pi" "agents"]         ; pi project
   [:pi :home ".pi" "agent" "agents"]     ; pi user
   [:agents :rel-walk ".agents" "agents"] ; agents-standard project
   [:agents :home ".agents" "agents"]     ; agents-standard user
   [:opencode :rel-walk ".opencode" "agents"] [:opencode :rel-walk ".opencode" "agent"]
   [:opencode :home ".config" "opencode" "agents"] [:opencode :home ".config" "opencode" "agent"]])

(def skill-sources
  [[:vis :rel-walk ".vis" "skills"] [:claude :rel-walk ".claude" "skills"]
   [:claude :home ".claude" "skills"] [:claude :plugins "skills"] [:pi :rel-walk ".pi" "skills"]
   [:pi :home ".pi" "agent" "skills"] [:agents :rel-walk ".agents" "skills"]
   [:agents :home ".agents" "skills"] [:opencode :rel-walk ".opencode" "skills"]
   [:opencode :rel-walk ".opencode" "skill"] [:opencode :home ".config" "opencode" "skills"]
   [:opencode :home ".config" "opencode" "skill"]])

(def command-sources
  "Cross-HARNESS COMMAND (prompt-template) dirs — markdown prompts a user
   invokes as `/<name> [args]`, `$ARGUMENTS`-substituted. Vis' OWN commands are
   the `.vis/prompts` FILE templates (prompt-templates ns, highest precedence);
   these rows add the OTHER harnesses' command dirs. Precedence = ORDER."
  [[:claude :rel-walk ".claude" "commands"] [:claude :home ".claude" "commands"]
   [:pi :rel-walk ".pi" "commands"] [:pi :home ".pi" "agent" "commands"]
   [:agents :rel-walk ".agents" "commands"] [:agents :home ".agents" "commands"]
   [:opencode :rel-walk ".opencode" "command"] [:opencode :rel-walk ".opencode" "commands"]
   [:opencode :home ".config" "opencode" "command"]
   [:opencode :home ".config" "opencode" "commands"]])

(def known-tools
  "Every harness tag a source row can carry. A skill an installed extension
   package ships is tagged `:vis-package` instead, outside this set."
  #{:vis :claude :pi :agents :opencode})

(defn- resolve-source
  "Expand a `[tool kind & parts]` spec into existing `[tool ^File dir]` pairs.
   `:rel` resolves against the active WORKSPACE root (absolute specs pass
   through untouched); `:rel-walk` additionally walks the root's ancestors
   up to the git repo root, nearest first."
  [[tool kind & parts]]
  (->> (case kind
         :rel
         (let [^java.io.File f (apply dir parts)]
           [(if (.isAbsolute f) f (io/file (project-root) (str f)))])

         :rel-walk
         (walk-dirs parts)

         :home
         [(apply dir (home) parts)]

         :plugins
         (plugin-leaf-dirs (first parts))

         [])
       (filter existing-dir?)
       (map (fn [d]
              [tool d]))))

(defn agent-dirs
  "Ordered `[tool ^File dir]` pairs for agents (existing dirs only)."
  []
  (mapcat resolve-source agent-sources))

(defn command-dirs
  "Ordered `[tool ^File dir]` pairs for commands (existing dirs only)."
  []
  (mapcat resolve-source command-sources))

(defn- md-files
  "Direct `*.md` children of `d`, name-sorted."
  [^java.io.File d]
  (->> (.listFiles d)
       (filter #(and (.isFile ^java.io.File %) (str/ends-with? (.getName ^java.io.File %) ".md")))
       (sort-by #(.getName ^java.io.File %))))

(defn- skill-md-files
  "`<d>/<skill>/SKILL.md` for each immediate subdir of `d`, path-sorted."
  [^java.io.File d]
  (->> (.listFiles d)
       (filter existing-dir?)
       (map #(io/file % "SKILL.md"))
       (filter #(.isFile ^java.io.File %))
       (sort-by #(.getPath ^java.io.File %))))

(defn- name-stem [^String filename] (str/replace filename #"\.md\z" ""))

(def ^:private skill-resource-max-depth
  "Depth bound for the bundled-resource walk. `fff/list-directory` takes a
   POSITIVE bound (its own `0` lists the immediate children only), and no skill
   nests resources anywhere near this deep."
  64)

(defn- skill-resources
  "Relative paths of every file in a skill dir EXCEPT SKILL.md — the bundled
   resources the model reads with the existing file tools.

   ONE stateless `fff/list-directory` walk: the same Rust engine every other
   traversal in vis goes through, with no `Fff` instance, no index and no pool
   slot to evict the workspace's own. Hidden files are included and ignore files
   are OFF — a bundled resource belongs to its skill even when the repository
   ignores its path, which is exactly how a nested project's skill ships."
  [^java.io.File skill-dir]
  (->> (fff/list-directory
         (.getPath skill-dir)
         {:max-depth skill-resource-max-depth :include-hidden? true :respect-ignore-files? false})
       (remove :dir?)
       (map :relative-path)
       (remove #(= "SKILL.md" (peek (str/split % #"/"))))
       (sort)
       (vec)))

(defn read-package-skills
  "Read the explicitly declared skills from an admitted package snapshot.
   Names are package/skill; duplicate names fail the entire load. Resource files
   remain beside SKILL.md. No project-root: a procedure never changes the workspace.
   An entry declared with `settings = false` gets `:settings? false`: it has no
   switch of its own and follows its extension instead."
  [^java.io.File snapshot metadata]
  (let [package-name
        (get metadata "name")

        entries
        (mapv (fn [{path "path" settings "settings"}]
                (let [dir
                      (io/file snapshot path)

                      file
                      (io/file dir "SKILL.md")

                      skill
                      (parse-skill-meta (slurp file)
                                        {:name-default (.getName dir)
                                         :tool :vis-package
                                         :dir (.getPath dir)
                                         :path (.getPath file)})]

                  (when-not (and skill (re-matches #"[A-Za-z0-9][A-Za-z0-9_-]*" (:name skill)))
                    (throw (ex-info
                             "Packaged skill names use letters, digits, underscores and hyphens"
                             {:package package-name :path path})))
                  (cond-> (assoc skill
                            :name (str package-name "/" (:name skill))
                            :package {:name package-name :version (get metadata "version")}
                            :resources (skill-resources dir))
                    (false? settings)
                    (assoc :settings? false))))
              (get metadata "skills" []))]

    (when-not (= (count entries) (count (dedup-by-name entries)))
      (throw (ex-info "Duplicate skill name in extension package" {:package package-name})))
    entries))

(defn- registered-package-skills
  ([] (registered-package-skills (workspace/cwd-root)))
  ([root]
   (vec (mapcat :ext/skills (sort-by :ext/name (extension/registered-extensions root))))))

;; Discovery (filesystem → deduped entries)

(defn discover-agents
  "Parse every agent file across `agent-dirs`, first-name-wins, tagged by tool."
  []
  (dedup-by-name (for [[tool ^java.io.File d]
                       (agent-dirs)

                       ^java.io.File f
                       (md-files d)

                       :let [e
                             (try (parse-agent (slurp f)
                                               {:name-default (name-stem (.getName f))
                                                :tool tool
                                                :path (.getPath f)})
                                  (catch Throwable _ nil))]
                       :when e]

                   e)))

(defn- repository-root
  "Nearest Git root for the active workspace, or nil outside a repository."
  ^java.io.File []
  (when-let [^java.io.File root (last (ancestor-roots))]
    (let [^java.io.File canonical-root (.getCanonicalFile root)]
      (when (.exists (io/file canonical-root ".git")) canonical-root))))

(def ^:private dependency-dir-names
  "Directory names that hold installed third-party packages. A skill below one of them
   ships with a dependency, so its directory is never a nested project."
  #{".venv" "venv" "site-packages" "dist-packages" "__pypackages__" "node_modules" ".tox" ".nox"})

(defn- dependency-owner?
  [^String owner]
  (boolean (some dependency-dir-names (str/split owner #"/"))))

(defn- git-ignored-owners
  "Owners that Git ignores, also below an ignored directory or through a nested ignore
   file such as the `*` in a uv `.venv/.gitignore`. Empty when Git cannot answer."
  [^java.io.File repo owners]
  (if (empty? owners)
    #{}
    (let [{:keys [exit out]}
          (git/run-git repo (into ["-c" "core.quotePath=false" "check-ignore" "--"] owners))]
      (if (= 0 exit) (set (remove str/blank? (str/split-lines (or out "")))) #{}))))

(def ^:private max-owner-dirs
  "Most directories that one nested-skill lookup reads from the pooled index."
  1000000)

(defn- nested-skill-files
  "Project-skill files below a repository-root session, discovered through Vis' one
   pooled fff index. Each directory of the index is a candidate owner. A match is a
   `<owner>/<harness>/<kind>/<name>/SKILL.md` file. The harness directory can be
   ignored by Git; the owner directory cannot.

   The index keeps every ignore rule and reads paths only. Thus it never walks an
   ignored tree such as `target/`, `node_modules/` or an extension venv. A re-include
   glob like `**/.agents/**` made fff walk those trees without ignore rules. In this
   repository that cost 2.7 to 5 s on the first turn of each gateway.

   An owner below a dependency directory never counts. Prompt assembly runs this on
   every turn, so it skips the read-your-writes rescan. The watcher keeps the
   directories current (Blockether/vis#384, Blockether/vis#385)."
  []
  (let [^java.io.File repo
        (repository-root)

        ^java.io.File active-root
        (project-root)

        ^java.io.File active
        (.getCanonicalFile active-root)]

    (when (and repo (= (.getPath repo) (.getPath active)))
      (let [specs
            (->> skill-sources
                 (filter #(= :rel-walk (second %)))
                 distinct
                 vec)

            owners
            (fff-index/with-index
              [idx (fff-index/lease repo true nil {:content-indexing? false :resync? false})]
              (->> (:items (fff/search-directories idx {:query "" :page-size max-owner-dirs}))
                   (map :relative-path)
                   (remove dependency-owner?)
                   sort
                   vec))

            owner-dir
            (fn [owner]
              (if (str/blank? owner) repo (io/file repo owner)))

            ;; One stat for each owner and harness; most owners have no harness directory.
            harness-owners
            (into {}
                  (map (fn [harness]
                         [harness
                          (filterv #(.isDirectory (io/file ^java.io.File (owner-dir %)
                                                           ^String harness))
                            owners)]))
                  (distinct (map #(nth % 2) specs)))

            matches
            (vec (mapcat (fn [[tool _ harness & kinds]]
                           (sort-by #(.getPath ^java.io.File (:file %))
                                    (for [owner
                                          (harness-owners harness)

                                          :let [^java.io.File kind-dir
                                                (apply io/file (owner-dir owner) harness kinds)]
                                          :when (.isDirectory kind-dir)
                                          ^java.io.File skill-dir
                                          (.listFiles kind-dir)

                                          :let [file
                                                (io/file skill-dir "SKILL.md")]
                                          :when (.isFile file)]

                                      {:tool tool :owner owner :file file})))
                         specs))

            ignored
            (git-ignored-owners repo (vec (distinct (remove str/blank? (map :owner matches)))))]

        (vec (for [{:keys [tool owner ^java.io.File file]}
                   matches

                   :when (not (contains? ignored owner))]

               [tool file]))))))

(defn- skill-candidates
  "Ordered `[tool SKILL.md]` candidates. Active/ancestor project definitions win,
   then descendant projects when the session is at the Git root, then user/plugin
   definitions."
  ([] (skill-candidates false))
  ([global?]
   (let [project?
         #(#{:rel :rel-walk} (second %))

         files-for
         (fn [specs]
           (for [spec
                 specs

                 [tool ^java.io.File d]
                 (resolve-source spec)

                 ^java.io.File f
                 (skill-md-files d)]

             [tool f]))]

     (concat (when-not global?
               (concat (files-for (filter project? skill-sources)) (nested-skill-files)))
             (files-for (remove project? skill-sources))))))

(defn- skill-project-root
  "Owning project for a repository-local skill file. The skill directory sits at
   `<project>/<harness>/skills/<name>` (or `skill` for OpenCode). User-level and
   plugin-cache skills return nil and never re-root a turn."
  [^java.io.File skill-md]
  (when-let [^java.io.File repo (repository-root)]
    (let [^java.io.File skill-dir (.getParentFile skill-md)
          ^java.io.File skills-dir (some-> skill-dir
                                           .getParentFile)
          ^java.io.File harness-dir (some-> skills-dir
                                            .getParentFile)
          ^java.io.File owner (some-> harness-dir
                                      .getParentFile
                                      .getCanonicalFile)
          harness-name (some-> harness-dir
                               .getName)
          leaf-name (some-> skills-dir
                            .getName)
          ^java.nio.file.Path owner-path (some-> owner
                                                 .toPath)
          ^java.nio.file.Path repo-path (.toPath repo)]

      (when (and owner-path
                 (contains? #{".vis" ".claude" ".pi" ".agents" ".opencode"} harness-name)
                 (contains? #{"skill" "skills"} leaf-name)
                 (.startsWith owner-path repo-path))
        (.getPath owner)))))

(defn- parse-skills
  [candidates package-skills global?]
  (dedup-by-name
    (concat (for [[tool ^java.io.File f]
                  candidates

                  :let [sdir
                        (.getParentFile f)

                        project-root
                        (when-not global? (skill-project-root f))

                        e
                        (try (some-> (parse-skill-meta (slurp f)
                                                       {:name-default (.getName sdir)
                                                        :tool tool
                                                        :dir (.getPath sdir)
                                                        :path (.getPath f)})
                                     (assoc :resources (skill-resources sdir))
                                     (cond->
                                       project-root
                                       (assoc :project-root project-root)))
                             (catch Throwable _ nil))]
                  :when e]

              e)
            package-skills)))

(defn discover-skills
  "Parse project, nested-project, user and plugin skills in precedence order, then package
   skills. First name wins. Repository skills name the project that runs their turns."
  []
  (parse-skills (skill-candidates) (registered-package-skills) false))

(defn discover-commands
  "Parse every command markdown across `command-dirs`, first-name-wins, tagged by
   tool. Each entry's `:body` IS the prompt template (`$ARGUMENTS`-aware at expand
   time); `:model`/`:tools` frontmatter is carried through but currently unused."
  []
  (dedup-by-name (for [[tool ^java.io.File d]
                       (command-dirs)

                       ^java.io.File f
                       (md-files d)

                       :let [e
                             (try (parse-agent (slurp f)
                                               {:name-default (name-stem (.getName f))
                                                :tool tool
                                                :path (.getPath f)})
                                  (catch Throwable _ nil))]
                       :when e]

                   e)))

;; Cache + accessors — marker-revalidated, so a skill/agent added (or edited)
;; mid-session is picked up without a process restart. The marker is a cheap
;; stat pass over the candidate files; content is re-parsed only on change.

(defonce ^:private cache (atom {}))

(defn- file-mark [^java.io.File f] [(.getPath f) (.lastModified f) (.length f)])

(defn- source-marker
  []
  {:root (.getPath (project-root))
   :agents (vec (for [[tool ^java.io.File d]
                      (agent-dirs)

                      ^java.io.File f
                      (md-files d)]

                  [tool (file-mark f)]))
   :skills (vec (for [[tool ^java.io.File f] (skill-candidates)]
                  [tool (file-mark f)]))
   :package-skills (registered-package-skills)
   :commands (vec (for [[tool ^java.io.File d]
                        (command-dirs)

                        ^java.io.File f
                        (md-files d)]

                    [tool (file-mark f)]))})

(defn- global-skills
  "Read only machine skills, without scanning a gateway workspace or parsing agents."
  []
  (let [candidates (vec (skill-candidates true))
        packages (registered-package-skills nil)
        marker [(mapv (fn [[tool file]] [tool (file-mark file)]) candidates) packages]
        entry (get @cache ::global-skills)]
    (if (= marker (:marker entry))
      (:skills entry)
      (let [skills (parse-skills candidates packages true)]
        (swap! cache assoc ::global-skills {:marker marker :skills skills})
        skills))))

(defn- ensure!
  []
  (let [m
        (source-marker)

        root
        (:root m)

        c
        (get @cache root)]

    (if (and c (= m (:marker c)))
      c
      (let [fresh {:marker m
                   :generation (inc (long (:generation c 0)))
                   :agents (vec (discover-agents))
                   :skills (vec (discover-skills))
                   :commands (vec (discover-commands))}]
        (swap! cache assoc root fresh)
        fresh))))

(defn reload!
  "Rescan every workspace-root cache on its next access, then return the active
   workspace's `{:agents :skills :commands}` discovery result."
  []
  (reset! cache {})
  (select-keys (ensure!) [:agents :skills :commands]))

(defn generation
  "How many times THIS workspace's agents, skills and commands have actually
   been re-read. A cheap freshness token — it costs the stat pass `ensure!`
   already pays and changes exactly when the discovered set would, which is
   what lets the doc corpus memoize entries built from `skills`."
  []
  (:generation (ensure!)))

(defn agents [] (:agents (ensure!)))

(defn own-setting?
  "True when `skill` has its own availability switch in settings. A packaged skill
   declared with `settings = false` has none: its extension's Auto/On/Off decides."
  [skill]
  (not (false? (:settings? skill))))

(defn- skill-source
  "Configuration tier of a skill file: project for a repository skill, global for
   one under the home directory. Nil for a packaged skill, which follows its extension."
  [skill]
  (when-not (= :vis-package (:tool skill)) (if (:project-root skill) "project" "global")))

(defn- owner-enabled?
  "True when the extension `owner` is not Off. Reads Auto/On/Off only until the
   extension that OWNS it, in registry order, and no further: the mode of an extension
   no skill in the list follows answers no question."
  [env owner live]
  (boolean (some #(and (= owner (:ext/name %))
                       (not= "off" (scoped/engine-mode env % live)))
                 (extension/registered-extensions))))

(defn- enabled-packages
  "`{<extension name> <not Off>}` for the OWNERS of a list of skills, resolved ONCE for
   the whole list: a packaged skill follows its extension, and asking each skill its own
   way scanned the registry per skill. A list whose skills all carry their own switch has
   no owner and scans nothing; a list with one packaged skill reads as far as that
   extension and stops, exactly like a single [[skill-enabled?]] check."
  [env skills live]
  (into {}
        (map (fn [owner] [owner (delay (owner-enabled? env owner live))]))
        (distinct (into [] (comp (remove own-setting?) (keep #(get-in % [:package :name]))) skills))))

(defn- skill-enabled*?
  "[[skill-enabled?]] with the owners' modes read ONCE into `owners`, a map of
   `{<extension name> <delay of a boolean>}`. Only a skill without its own switch looks
   at it, and only its own owner is forced."
  [env skill live owners]
  (cond (some->> (skill-source skill)
                 (scoped/source-enabled? env)
                 not)
        false
        (own-setting? skill) (scoped/resource-enabled? env :skills (:name skill) live)
        :else (boolean (force (get owners (get-in skill [:package :name]))))))

(defn skill-enabled?
  "Live gate for one discovered skill. A skill from a configuration tier that the
   session does not read is off. A skill without its own switch follows its
   extension: Off removes it, Auto and On keep it. Pass a delay of
   [[scoped/live-values]] when checking several skills; [[skills]] reads the
   extensions' modes once for the whole list."
  ([env skill] (skill-enabled? env skill nil))
  ([env skill live]
   (if (own-setting? skill)
     (skill-enabled*? env skill live nil)
     (owner-enabled? env (get-in skill [:package :name]) live))))

(defonce ^:private registered-skills
  ;; `{:skills <the discovered list> :names [...]}`. The corpus asks `skills` on
  ;; every `doc()` and `apropos()`, and each ask re-registered a toggle per skill
  ;; although a registration is idempotent. One registration per discovered list:
  ;; `ensure!` hands back the same list until a file changes, and a `/reload`
  ;; builds a new one.
  (atom nil))

(defn- register-skills!
  "Register the switch of each skill that has one, once per discovered list."
  [skills]
  (let [{registered :skills} @registered-skills]
    (when-not (identical? skills registered)
      (run! #(scoped/register-resource! :skills %) (into [] (comp (filter own-setting?) (map :name)) skills))
      (reset! registered-skills {:skills skills})))
  skills)

(defn all-skills
  "Discovered skills before availability filtering. Registers each skill's switch.
   Use `:global` to exclude project skills before names are deduplicated."
  ([] (all-skills :project))
  ([scope]
   (register-skills! (if (= :global scope) (global-skills) (:skills (ensure!))))))

(defn skills
  "Only skills available to this callback's session, including exact-name doc reads."
  []
  (let [env
        extension/*current-environment*

        skills
        (all-skills)

        live
        (delay (scoped/live-values env))

        owners
        (delay (enabled-packages env skills live))]

    (filterv #(skill-enabled*? env % live @owners) skills)))

(defn commands [] (:commands (ensure!)))
