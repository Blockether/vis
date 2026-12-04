(ns com.blockether.vis.internal.foundation.harness.discovery-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.harness.discovery :as d]
            [com.blockether.vis.internal.workspace.git :as git]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.workspace.fff-index :as fff-index]
            [lazytest.core :refer [defdescribe it expect throws?]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- harness-skills
  "Skills discovered through harness source rows. A skill bundled with an
   installed extension package is discovered too and carries `:vis-package`;
   these fixtures pin their own directories, not the machine's packages."
  [skills]
  (remove #(= :vis-package (:tool %)) skills))

(def ^:private agent-md
  (str "---\n" "name: code-reviewer\n"
       "description: Elite reviewer. Masters static analysis\n"
       "  and security scanning. Use PROACTIVELY.\n"
       "model: opus\n" "tools: Read, Grep\n"
       "---\n\n" "You are an elite code review expert.\n\n## Purpose\nReview code.\n"))

(defdescribe
  parse-frontmatter-test
  (it "splits the --- fenced head from the body"
      (let [{:keys [meta body]} (d/parse-frontmatter agent-md)]
        (expect (= "code-reviewer" (:name meta)))
        (expect (= "opus" (:model meta)))
        (expect (= "Read, Grep" (:tools meta)))
        (expect (re-find #"elite code review expert" body))
        (expect (not (re-find #"(?m)^---" body)))))
  (it "drops a YAML block-scalar indicator instead of rendering it"
      (let [{:keys [meta]} (d/parse-frontmatter
                             (str "---\n"
                                  "name: ponytail\n" "description: >\n"
                                  "  Forces the laziest solution that actually works,\n"
                                  "  simplest and shortest.\n"
                                  "---\n\n" "body\n"))]
        (expect (= "Forces the laziest solution that actually works, simplest and shortest."
                   (:description meta)))))
  (it "unwraps a quoted scalar after the fold is joined"
      (let [{:keys [meta]} (d/parse-frontmatter (str "---\n" "name: triage\n"
                                                     "description: \"Triage issues ONE AT A TIME,\n"
                                                     "  reproduction-first.\"\n"
                                                     "---\n\n" "body\n"))]
        (expect (= "Triage issues ONE AT A TIME, reproduction-first." (:description meta)))))
  (it "no frontmatter → empty meta, whole content is the body"
      (let [{:keys [meta body]} (d/parse-frontmatter "# Just a doc\nhello")]
        (expect (= {} meta))
        (expect (= "# Just a doc\nhello" body)))))

(defdescribe parse-agent-test
             (it "builds an agent entry from frontmatter + body"
                 (let [a (d/parse-agent agent-md
                                        {:name-default "fallback" :tool :claude :path "/x.md"})]
                   (expect (= "code-reviewer" (:name a)))
                   (expect (= "opus" (:model a)))
                   (expect (re-find #"Elite reviewer" (:description a)))
                   (expect (re-find #"elite code review expert" (:body a)))
                   (expect (= :claude (:tool a)))
                   (expect (= "/x.md" (:path a)))))
             (it "falls back to the filename stem when frontmatter has no name"
                 (let [a (d/parse-agent "no frontmatter here" {:name-default "my-agent"})]
                   (expect (= "my-agent" (:name a)))
                   (expect (= "" (:description a)))
                   (expect (nil? (:model a)))))
             (it "nil when there is no usable name at all"
                 (expect (nil? (d/parse-agent "body only" {:name-default "  "})))))

(defdescribe
  parse-skill-meta-test
  (it "builds a skill entry (no resources yet) from SKILL.md"
      (let [s
            (d/parse-skill-meta
              "---\nname: setup-pre-commit\ndescription: Set up hooks.\n---\n# Setup\nsteps"
              {:name-default "dir-name" :tool :claude :dir "/skills/x" :path "/skills/x/SKILL.md"})]
        (expect (= "setup-pre-commit" (:name s)))
        (expect (= "Set up hooks." (:description s)))
        (expect (re-find #"# Setup" (:body s)))
        (expect (= [] (:resources s))))))

(defdescribe dedup-by-name-test
             (it "keeps the FIRST occurrence of each name (precedence = order)"
                 (let [out (d/dedup-by-name [{:name "a" :tool :p} {:name "b"}
                                             {:name "a" :tool :u}])]
                   (expect (= ["a" "b"] (mapv :name out)))
                   (expect (= :p (:tool (first out)))))))

(defdescribe
  cross-tool-source-test
  (it "resolve-source tags an existing dir with its tool and drops a missing one"
      (let [home (System/getProperty "user.home")]
        (expect (= [:opencode] (map first ((deref #'d/resolve-source) [:opencode :rel home]))))
        (expect (empty? ((deref #'d/resolve-source) [:claude :rel "/no/such/dir/xyz-zzz"])))))
  (it "resolve-source expands a :home spec against the user home"
      (let [pairs ((deref #'d/resolve-source) [:pi :home "."])] ; ~/. always exists
        (expect (= [:pi] (map first pairs))))))

(defdescribe
  skill-resources-test
  ;; `skill-resources` is what a resolved skill dir (e.g. .vis/skills/<name>)
  ;; hands the model: every bundled file EXCEPT SKILL.md, as `/`-relative paths.
  (it "lists bundled resource paths recursively, excluding SKILL.md, unix-slashed"
      (let [root (.toFile (Files/createTempDirectory "vis-skill" (make-array FileAttribute 0)))]
        (try (spit (io/file root "SKILL.md") "---\nname: demo\ndescription: d\n---\nbody")
             (io/make-parents (io/file root "scripts" "run.sh"))
             (spit (io/file root "scripts" "run.sh") "echo hi")
             (spit (io/file root "template.json") "{}")
             (let [rs ((deref #'d/skill-resources) root)]
               (expect (= ["scripts/run.sh" "template.json"] rs))
               (expect (not-any? #(= "SKILL.md" %) rs)))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  ;; Regression: the bundled-resource walk was Clojure `file-seq` instead of the
  ;; Rust engine every other traversal uses, and an ignore-aware walk would drop
  ;; exactly the files a nested project's (routinely gitignored) skill ships.
  (it "walks hidden and repository-ignored bundled files too"
      (let [root (.toFile (Files/createTempDirectory "vis-skill-hidden"
                                                     (make-array FileAttribute 0)))]
        (try (spit (io/file root "SKILL.md") "---\nname: demo\ndescription: d\n---\nbody")
             (spit (io/file root ".gitignore") "ignored/\n")
             (io/make-parents (io/file root "ignored" "asset.txt"))
             (spit (io/file root "ignored" "asset.txt") "x")
             (io/make-parents (io/file root "refs" "deep" "note.md"))
             (spit (io/file root "refs" "deep" "note.md") "n")
             (expect (= [".gitignore" "ignored/asset.txt" "refs/deep/note.md"]
                        ((deref #'d/skill-resources) root)))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root))))))))

(defdescribe opencode-layout-discovery-test
             (it "discovers skills from .opencode/skills/<name>/SKILL.md"
                 (let [root
                       (.toFile (Files/createTempDirectory "vis-opencode-skill"
                                                           (make-array FileAttribute 0)))

                       skill-md
                       (io/file root ".opencode" "skills" "demo" "SKILL.md")]

                   (try (io/make-parents skill-md)
                        (spit skill-md "---\nname: demo\ndescription: Example skill\n---\nBODY")
                        (with-redefs-fn {#'d/project-root (fn []
                                                            root)
                                         #'d/skill-sources [[:opencode :rel ".opencode" "skills"]]}
                          (fn []
                            (let [skills
                                  (d/discover-skills)

                                  demo
                                  (first (filter #(= "demo" (:name %)) skills))]

                              (expect (= "demo" (:name demo)))
                              (expect (= :opencode (:tool demo)))
                              (expect (re-find #"BODY" (:body demo))))))
                        (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root))))))))

(defdescribe
  command-discovery-test
  (it
    "discovers a claude command from .claude/commands/<name>.md with its $ARGUMENTS body preserved"
    (let [root
          (.toFile (Files/createTempDirectory "vis-cmd" (make-array FileAttribute 0)))

          cmd-md
          (io/file root ".claude" "commands" "review.md")]

      (try (io/make-parents cmd-md)
           (spit cmd-md "---\ndescription: Review a PR\n---\nReview the diff for $ARGUMENTS.")
           (with-redefs-fn {#'d/project-root (fn []
                                               root)
                            #'d/command-sources [[:claude :rel ".claude" "commands"]]}
             (fn []
               (let [c (first (filter #(= "review" (:name %)) (d/discover-commands)))]
                 (expect (= "review" (:name c)))
                 (expect (= :claude (:tool c)))
                 (expect (re-find #"Review a PR" (:description c)))
                 (expect (re-find #"\$ARGUMENTS" (:body c))))))
           (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root))))))))

(defdescribe
  nested-project-discovery-test
  ;; Regression: a session rooted in a monorepo app only saw the gateway's launch-root
  ;; skills, and gitignored harness directories were incorrectly assumed undiscoverable.
  (it
    "walks explicit project sources to the nearest git root, nearest first, regardless of gitignore"
    (let [root
          (.toFile (Files/createTempDirectory "vis-nested-project" (make-array FileAttribute 0)))

          app
          (io/file root "apps" "companion")

          root-skill
          (io/file root ".agents" "skills" "inherited" "SKILL.md")

          root-shadow
          (io/file root ".agents" "skills" "layered" "SKILL.md")

          app-shadow
          (io/file app ".agents" "skills" "layered" "SKILL.md")]

      (try (.mkdirs (io/file root ".git"))
           (spit (io/file root ".gitignore") ".agents/\n")
           (doseq [f [root-skill root-shadow app-shadow]]
             (io/make-parents f))
           (spit root-skill "---\nname: inherited\ndescription: root\n---\nROOT")
           (spit root-shadow "---\nname: layered\ndescription: root\n---\nROOT-SHADOW")
           (spit app-shadow "---\nname: layered\ndescription: app\n---\nAPP-SHADOW")
           (binding [workspace/*workspace-root* (.getCanonicalPath app)]
             (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
               (let [skills (harness-skills (d/discover-skills))
                     by-name (into {} (map (juxt :name identity)) skills)]

                 (expect (= #{"inherited" "layered"} (set (keys by-name))))
                 (expect (= "app" (:description (by-name "layered"))))
                 (expect (.startsWith ^String (:path (by-name "layered"))
                                      (.getCanonicalPath app))))))
           (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  ;; Regression: a repository-root session could not see a skill owned by a nested app,
  ;; and moving the skill to the repository root made its relative instructions run there.
  (it
    "discovers gitignored descendant-project skills from the repository root and records their owner"
    (let [root
          (.toFile (Files/createTempDirectory "vis-root-skill-discovery"
                                              (make-array FileAttribute 0)))

          app
          (io/file root "apps" "companion")

          skill-md
          (io/file app ".agents" "skills" "app-design" "SKILL.md")]

      (try (.mkdirs (io/file root ".git"))
           (io/make-parents skill-md)
           (spit (io/file root ".gitignore") ".agents/\n")
           (spit skill-md "---\nname: app-design\ndescription: nested\n---\nAPP")
           (binding [workspace/*workspace-root* (.getCanonicalPath root)]
             (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
               (let [skill (first (filter #(= "app-design" (:name %)) (d/discover-skills)))]
                 (expect (some? skill))
                 (expect (= (.getCanonicalPath app) (:project-root skill)))
                 (expect (= (.getCanonicalPath skill-md)
                            (.getCanonicalPath (io/file (:path skill))))))))
           (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  ;; Regression for Blockether/vis#374: a package in a virtual environment shipped
  ;; `.agents/skills`, and the repository-root scan listed it as a nested project skill.
  (it "skips skills that a dependency directory ships, also without an ignore rule"
      (let [root
            (.toFile (Files/createTempDirectory "vis-dependency-skill"
                                                (make-array FileAttribute 0)))

            dependency-skill
            (io/file root
                     "flows" ".venv"
                     "lib" "python3.12"
                     "site-packages" "typer"
                     ".agents" "skills"
                     "typer" "SKILL.md")

            modules-skill
            (io/file root "web" "node_modules" "pkg" ".agents" "skills" "pkg-skill" "SKILL.md")

            project-skill
            (io/file root "flows" ".agents" "skills" "flows-skill" "SKILL.md")]

        (try (.mkdirs (io/file root ".git"))
             (doseq [[f skill-name] [[dependency-skill "typer"] [modules-skill "pkg-skill"]
                                     [project-skill "flows-skill"]]]
               (io/make-parents f)
               (spit f (str "---\nname: " skill-name "\ndescription: d\n---\nBODY")))
             (binding [workspace/*workspace-root* (.getCanonicalPath root)]
               (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
                 (expect (= ["flows-skill"]
                            (filterv #{"typer" "pkg-skill" "flows-skill"}
                              (map :name (d/discover-skills)))))))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  ;; Regression: the first turn in this repository waited 2.7 to 5 s for skill discovery.
  ;; Re-include globs such as `**/.agents/**` made fff walk `target/` and extension venvs.
  (it "finds a gitignored nested harness through an index that keeps every ignore rule"
      (let [root
            (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-skill-index-scope"
                                                                   (make-array FileAttribute 0))))

            skill-md
            (io/file root "apps" "web" ".agents" "skills" "web-skill" "SKILL.md")]

        (try (expect (= 0 (:exit (git/run-git root ["init" "-q"]))))
             (spit (io/file root ".gitignore") ".agents/\ntarget/\n")
             (io/make-parents skill-md)
             (spit skill-md "---\nname: web-skill\ndescription: d\n---\nBODY")
             (binding [workspace/*workspace-root* (.getPath root)]
               (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
                 (expect (some #{"web-skill"} (map :name (d/discover-skills))))))
             (let [entries (filterv #(= (.getPath root) (first (:pool-key %)))
                             (:entries (fff-index/pool-stats)))]
               (expect (seq entries))
               (expect (every? #(empty? (last (nth (:pool-key %) 2))) entries)))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  (it "skips skills whose owner directory Git ignores, through root and nested ignore files"
      (let [root
            (.toFile (Files/createTempDirectory "vis-ignored-owner-skill"
                                                (make-array FileAttribute 0)))

            vendored-skill
            (io/file root "vendored" "pkg" ".agents" "skills" "vendored-skill" "SKILL.md")

            nested-ignore-skill
            (io/file root "envs" "py" "pkg" ".agents" "skills" "env-skill" "SKILL.md")

            project-skill
            (io/file root "apps" "web" ".agents" "skills" "web-skill" "SKILL.md")]

        (try (expect (= 0 (:exit (git/run-git root ["init" "-q"]))))
             (spit (io/file root ".gitignore") "vendored/\n.agents/\n")
             (io/make-parents (io/file root "envs" "py" ".gitignore"))
             (spit (io/file root "envs" "py" ".gitignore") "*\n")
             (doseq [[f skill-name] [[vendored-skill "vendored-skill"]
                                     [nested-ignore-skill "env-skill"] [project-skill "web-skill"]]]
               (io/make-parents f)
               (spit f (str "---\nname: " skill-name "\ndescription: d\n---\nBODY")))
             (binding [workspace/*workspace-root* (.getCanonicalPath root)]
               (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
                 (expect (= ["web-skill"]
                            (filterv #{"vendored-skill" "env-skill" "web-skill"}
                              (map :name (d/discover-skills)))))))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root)))))))
  (it "treats skill resources as opaque and ignores implementation-specific command metadata"
      (let [root
            (.toFile (Files/createTempDirectory "vis-skill-resources" (make-array FileAttribute 0)))

            skill-md
            (io/file root ".agents" "skills" "demo" "SKILL.md")

            metadata
            (io/file root ".agents" "skills" "demo" "scripts" "command-metadata.json")]

        (try (.mkdirs (io/file root ".git"))
             (io/make-parents skill-md)
             (io/make-parents metadata)
             (spit skill-md "---\nname: demo\ndescription: Demo\n---\nBODY")
             (spit metadata "{\"audit\":{\"description\":\"Audit it\"}}")
             (binding [workspace/*workspace-root* (.getCanonicalPath root)]
               (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
                 (let [skill (first (d/discover-skills))]
                   (expect (nil? (:commands skill)))
                   (expect (some #{"scripts/command-metadata.json"} (:resources skill))))))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root))))))))

;; Regression: a skill dropped into `.agents/skills` while a session was running
;; stayed unknown until the process restarted — the cache kept answering the set it
;; had read when the session started.
(defdescribe skills-cache-revalidates-test
             (it "sees a SKILL.md that appeared after the cache was warm, with no explicit reload"
                 (let [root
                       (.toFile (Files/createTempDirectory "vis-skill-midsession"
                                                           (make-array FileAttribute 0)))

                       early
                       (io/file root ".agents" "skills" "already-here" "SKILL.md")

                       late
                       (io/file root ".agents" "skills" "arrived-later" "SKILL.md")]

                   (try (.mkdirs (io/file root ".git"))
                        (io/make-parents early)
                        (spit early "---\nname: already-here\ndescription: First\n---\nFIRST")
                        (binding [workspace/*workspace-root* (.getCanonicalPath root)]
                          (with-redefs [d/skill-sources [[:agents :rel-walk ".agents" "skills"]]]
                            (let [warm (set (map :name (harness-skills (d/skills))))
                                  generation (d/generation)]

                              (expect (= #{"already-here"} warm))
                              (io/make-parents late)
                              (spit late
                                    "---\nname: arrived-later\ndescription: Second\n---\nSECOND")
                              (expect (= #{"already-here" "arrived-later"}
                                         (set (map :name (harness-skills (d/skills))))))
                              (expect (< (long generation) (long (d/generation)))))))
                        (finally (run! #(.delete ^java.io.File %) (reverse (file-seq root))))))))

(defdescribe
  package-skill-conflicts-test
  ;; #176: duplicates fail admission; local qualified overrides retain precedence.
  (it "rejects duplicate or invalid names within one package"
      (let [snapshot
            (.toFile (Files/createTempDirectory "vis-package-skill" (make-array FileAttribute 0)))

            metadata
            {"name" "vis-fixture"
             "version" "1.0.0"
             "skills" [{"path" "skills/a" "settings" true} {"path" "skills/b" "settings" true}]}]

        (try
          (doseq [{path "path"} (get metadata "skills")]
            (let [file (io/file snapshot path "SKILL.md")]
              (io/make-parents file)
              (spit file "---\nname: repeated\ndescription: Procedure.\n---\nBody.")))
          (expect (throws? clojure.lang.ExceptionInfo #(d/read-package-skills snapshot metadata)))
          (spit (io/file snapshot "skills/b/SKILL.md") "---\nname: bad/name\n---\nBody.")
          (expect (throws? clojure.lang.ExceptionInfo #(d/read-package-skills snapshot metadata)))
          (finally (run! #(.delete ^java.io.File %) (reverse (file-seq snapshot)))))))
  (it "keeps an exact local override without hiding another package's skill"
      (let [directory
            (.toFile (Files/createTempDirectory "vis-skill-override" (make-array FileAttribute 0)))

            local
            (io/file directory "SKILL.md")]

        (try (spit local "---\nname: vis-fixture/review\ndescription: Local override.\n---\nLOCAL")
             (with-redefs-fn {#'d/skill-candidates (constantly [[:vis local]])
                              #'d/registered-package-skills
                              (constantly [{:name "vis-fixture/review" :body "PACKAGE"}
                                           {:name "vis-other/review" :body "OTHER"}])}
               (fn []
                 (let [skills (into {} (map (juxt :name :body)) (d/discover-skills))]
                   (expect (= "LOCAL" (get skills "vis-fixture/review")))
                   (expect (= "OTHER" (get skills "vis-other/review"))))))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq directory))))))))

(defdescribe
  package-skill-settings-test
  (it "marks a skill declared with settings = false as one without its own switch"
      (let [snapshot
            (.toFile (Files/createTempDirectory "vis-package-skill" (make-array FileAttribute 0)))

            metadata
            {"name" "vis-fixture"
             "version" "1.0.0"
             "skills" [{"path" "skills/guide" "settings" false}
                       {"path" "skills/review" "settings" true}]}]

        (try (doseq [{path "path"} (get metadata "skills")]
               (let [file (io/file snapshot path "SKILL.md")]
                 (io/make-parents file)
                 (spit file
                       (str "---\nname: "
                            (.getName (io/file path))
                            "\ndescription: Procedure.\n---\nBody."))))
             (let [[guide review] (d/read-package-skills snapshot metadata)]
               (expect (= "vis-fixture/guide" (:name guide)))
               (expect (false? (:settings? guide)))
               (expect (not (d/own-setting? guide)))
               (expect (= "vis-fixture/review" (:name review)))
               (expect (not (contains? review :settings?)))
               (expect (d/own-setting? review)))
             (finally (run! #(.delete ^java.io.File %) (reverse (file-seq snapshot))))))))

(defdescribe
  skill-toggle-registration-test
  "The corpus asks for the skills on every `doc()` and `apropos()`, and each ask
   registered a switch per skill again. A registration is idempotent, so that was
   pure work on the hot path: it is now one registration per discovered list."
  (let [skills [{:name "alpha" :description "A." :body "Body."}
                {:name "beta" :description "B." :body "Body." :settings? false}]
        register (fn [calls f]
                   (fn [kind name]
                     (swap! calls conj [kind name])
                     (f kind name)))]
    (it "registers each switch that a skill owns once per discovered list"
        (let [calls (atom [])
              real scoped/register-resource!]
          (with-redefs-fn {#'d/ensure! (fn [] {:skills skills})
                           #'scoped/register-resource! (register calls real)}
            (fn []
              (expect (= skills (d/all-skills)))
              (expect (= skills (d/all-skills)))
              ;; One call for `alpha`, the only skill with its own switch.
              (expect (= [[:skills "alpha"]] @calls)))))
    (it "registers again when discovery hands back a new list, as a reload does"
        (let [calls (atom [])
              real scoped/register-resource!
              lists (atom skills)]
          (with-redefs-fn {#'d/ensure! (fn [] {:skills @lists})
                           #'scoped/register-resource! (register calls real)}
            (fn []
              (d/all-skills)
              (reset! lists (into [] (map identity) skills))
              (d/all-skills)
              (expect (= 2 (count @calls))))))))))

(defdescribe
  skill-extension-mode-test
  "A packaged skill follows its extension's Auto/On/Off, and that answer was read
   per skill: one scan of every registered extension per packaged skill, on every
   `apropos`."
  (it "reads the extensions' modes once for a whole list of skills"
      (let [modes (atom 0)
            packaged (fn [nm] {:name nm
                               :description "Packaged."
                               :body "Body."
                               :settings? false
                               :tool :vis-package
                               :package {:name "vis-ext"}})
            registry [{:ext/name "vis-ext" :ext/engine {}} {:ext/name "other-ext"}]]
        (with-redefs-fn {#'d/ensure! (fn [] {:skills [(packaged "a") (packaged "b") (packaged "c")]})
                         #'extension/registered-extensions (fn [] registry)
                         #'scoped/engine-mode (fn [& _] (swap! modes inc) "auto")}
          (fn []
            (binding [extension/*current-environment* {}]
              (expect (= ["a" "b" "c"] (mapv :name (d/skills))))
              ;; Three skills, ONE owner, one mode read: theirs.
              (expect (= 1 @modes)))))))
  (it "reads only as far as the owner of a list's one packaged skill"
      (let [modes (atom 0)
            registry [{:ext/name "other-a"} {:ext/name "other-b"} {:ext/name "vis-ext"}]]
        (with-redefs-fn {#'d/ensure! (fn [] {:skills [{:name "a" :description "A." :body "Body."}
                                                      {:name "b" :description "B." :body "Body."}
                                                      {:name "solo"
                                                       :description "Packaged."
                                                       :body "Body."
                                                       :settings? false
                                                       :tool :vis-package
                                                       :package {:name "vis-ext"}}]})
                         #'extension/registered-extensions (fn [] registry)
                         #'scoped/engine-mode (fn [& _] (swap! modes inc) "auto")}
          (fn []
            (binding [extension/*current-environment* {}]
              (expect (= ["a" "b" "solo"] (mapv :name (d/skills))))
              ;; ONE read: only the owner's mode is asked for, and no local skill asks.
              (expect (= 1 @modes)))))))
  (it "reads no extension mode for a list of skills that all carry their own switch"
      (let [modes (atom 0)]
        (with-redefs-fn {#'d/ensure! (fn [] {:skills [{:name "local-a" :description "A." :body "Body."}
                                                      {:name "local-b" :description "B." :body "Body."}]})
                         #'extension/registered-extensions (fn [] [{:ext/name "vis-ext"}])
                         #'scoped/engine-mode (fn [& _] (swap! modes inc) "auto")}
          (fn []
            (binding [extension/*current-environment* {}]
              (expect (= ["local-a" "local-b"] (mapv :name (d/skills))))
              ;; Nothing follows a package, so nothing scans the registry.
              (expect (= 0 @modes)))))))
  (it "reads the registry only as far as ONE packaged skill's own extension"
      (let [modes (atom 0)
            registry [{:ext/name "other-a"} {:ext/name "vis-ext"} {:ext/name "other-b"}]]
        (with-redefs-fn {#'extension/registered-extensions (fn [] registry)
                         #'scoped/engine-mode (fn [& _] (swap! modes inc) "auto")}
          (fn []
            (binding [extension/*current-environment* {}]
              (expect (d/skill-enabled? {} {:name "solo"
                                            :description "Packaged."
                                            :body "Body."
                                            :settings? false
                                            :tool :vis-package
                                            :package {:name "vis-ext"}}))
              ;; Stops at its owner: ONE read, not one per registered extension.
              (expect (= 1 @modes))))))))

(defdescribe config-source-skill-test
             (it "maps a skill file to its configuration tier"
                 (let [skill-source (deref #'d/skill-source)]
                   (expect (= "project" (skill-source {:name "a" :project-root "/repo"})))
                   (expect (= "global" (skill-source {:name "a"})))
                   (expect (nil? (skill-source {:name "a" :tool :vis-package})))))
             (it "turns off a skill from a tier that the session does not read"
                 (expect (false? (d/skill-enabled? {:config/sources #{"global"}}
                                                   {:name "a" :project-root "/repo"})))
                 (expect (false? (d/skill-enabled? {:config/sources #{}} {:name "a"})))))
