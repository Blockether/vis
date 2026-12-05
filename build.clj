(ns build
  "Build script for vis: ONE jar at `com.blockether/vis`, plus a jar for
   every library under `packages/`.

   Earlier this monorepo published three host packages (vis-sdk, vis-runtime,
   vis-main). They've been merged into a single namespace at
   `src/com/blockether/vis/core.clj` shipped as `com.blockether/vis`.

   Tasks
   =====

     clojure -T:build jar              # build every jar
     clojure -T:build install          # build + install all into ~/.m2
     clojure -T:build deploy           # build + deploy all to Clojars
     clojure -T:build clean            # delete target/

     clojure -T:build jar     :package vis-contract    # one only
     clojure -T:build install :package vis-contract
     clojure -T:build deploy  :package vis-contract

   The `:package` selector matches `:lib` short name (after the slash)."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.build.api :as b]
            [com.blockether.vis.internal.python.sdk-payload :as sdk-payload]
            [deps-deploy.deps-deploy :as dd])
  (:import (java.net URL URLClassLoader)))

(def version
  "Single source of truth for the published version: the repo-root VIS_VERSION
   file, verbatim. No env override, no snapshot suffix, no git sha — the jar
   coordinates, the native image, the container and `vis-agent --version` all
   report this one string."
  (str/trim (slurp "VIS_VERSION")))

(defn- git-line
  "One line of `git` output from this checkout, or nil when git cannot answer — a
   container build copies source without its history and has no `.git` at all."
  [args]
  (try (some-> (b/git-process {:git-args args})
               str/trim
               not-empty)
       (catch Exception _ nil)))

(def release-tracks
  "Native build provenance accepted by VIS_RELEASE_TRACK.

   release: a stable version tag; beta: an immutable beta tag from green main CI.
   dev: an unlabelled local build; dry-run: an unpublished workflow experiment.
   These build stamps do not select how an installed command runs: the dev update
   track always runs source on the JVM, even when a local native build exists."
  #{"release" "beta" "dev" "dry-run"})

(defn- release-track
  "VIS_RELEASE_TRACK, refused unless it names a `release-tracks` entry. The stamp
   is ONE space-separated line, so an unvetted value — a typo, or anything with a
   space in it — shifts every field behind it and every reader misidentifies the
   build it needed identified. Unset means `dev`: an unlabelled build is yours."
  []
  (let [track (str/trim (str (System/getenv "VIS_RELEASE_TRACK")))]
    (cond (str/blank? track) (get release-tracks "dev")
          (contains? release-tracks track) track
          :else (throw (ex-info
                         (str "VIS_RELEASE_TRACK=" (json/write-json-str track) " is not a distribution track")
                         {:track track :tracks (sort release-tracks)})))))

(def build-stamp
  "IDENTITY of ONE native build, on one line: `<version> <commit> <track> <built-at>`.
   Written into the image (`vis/BUILD`) and beside it (`target/vis.build`), so
   `vis-agent runtime` can report which commit a binary came from WITHOUT
   executing it — the binary whose provenance you need most is the one that
   aborts on every command.

   Not a second version source: `--version` reports `version` and nothing else,
   and no reader takes a version from here. `<commit>` carries a `-dirty` suffix
   for a worktree with uncommitted changes and is `unknown` where history is
   unavailable. `<track>` is one of `release-tracks`, which owns that vocabulary."
  (delay (let [commit
               (or (git-line "rev-parse HEAD") (System/getenv "VIS_BUILD_COMMIT") "unknown")

               dirty?
               (some? (git-line "status --porcelain"))]

           (str/join " "
                     [version (if dirty? (str commit "-dirty") commit) (release-track)
                      (str (java.time.Instant/now))]))))

(def sdk-version
  "PyPI version of the Python SDK (`vis-agent`) that ONE native build bundles:
   `bin/sdk-version` for this build's `release-track`. A release bundles VIS_VERSION;
   every other build bundles the development release of its commit, which
   python-publish.yml publishes for each beta. Written into the image as
   `vis/SDK_VERSION`, so `VIS_PYTHON_SDK_VERSION` names a version that pip installs."
  (delay (let [track
               (release-track)

               {:keys [exit out err]}
               (b/process
                 {:command-args ["bash" "bin/sdk-version" track] :out :capture :err :capture})]

           (when-not (zero? exit)
             (throw (ex-info (str "bin/sdk-version " track " failed: " (str/trim (str err)))
                             {:track track :exit exit})))
           (str/trim out))))

;; Package catalog

(def ^:private subproject-patterns
  "Where a publishable subproject's own deps.edn sits: a library shared with
   the outside world is `packages/<name>`. Each is a jar on Clojars; none is
   listed by hand."
  {"packages" #"packages/[^/]+/deps\.edn"})

(defn- subproject-deps-file?
  [^java.io.File f]
  (let [path (str/replace (.getPath f) "\\" "/")]
    (and (.isFile f)
         (= "deps.edn" (.getName f))
         (boolean (some #(re-matches % path) (vals subproject-patterns))))))

(defn- subproject-dirs
  "Every subproject that declares its own deps.edn. New packages are publishable
   automatically — no hard-coded package list to remember when adding
   `packages/<name>/deps.edn`."
  []
  (->> (mapcat #(file-seq (io/file %)) (keys subproject-patterns))
       (filter subproject-deps-file?)
       (map #(-> ^java.io.File %
                 .getParentFile
                 .getPath))
       sort))

(defn- subproject-dir->package
  [dir]
  {:lib (symbol "com.blockether" (.getName (io/file dir))) :dir dir})

(def packages
  "Every publishable jar in the monorepo. Deploy builds every selected package
  with local-root deps first, then rewrites publish POMs to same-version Maven
  coords and pushes the jars to Clojars. Packages are discovered from
  `packages/*/deps.edn`, so adding one automatically includes it in `jar`,
  `install`, and `deploy`."
  (into [{:lib 'com.blockether/vis :dir "."}] (map subproject-dir->package) (subproject-dirs)))

(def ^:private sibling-versions
  "Map of every monorepo lib -> mvn coord at the shared version. Passed
   as `:override-deps` to each per-package basis so `:local/root` sibling
   deps are emitted into the published POM as `<dependency>` entries
   referencing Clojars artifacts instead of pointing at relative paths."
  (into {}
        (map (fn [{:keys [lib]}]
               [lib {:mvn/version version}]))
        packages))

(defn- pkg-by-name
  "Resolve a `:package` selector (short name) to a package descriptor.
   Throws with the available list when missing."
  [pkg-name]
  (let [needle (name pkg-name)]
    (or (some (fn [{:keys [lib] :as p}]
                (when (= needle (name lib)) p))
              packages)
        (throw (ex-info (str "Unknown :package '" pkg-name
                             "'. Available: " (str/join ", " (map (comp name :lib) packages)))
                        {:package pkg-name :available (mapv (comp name :lib) packages)})))))

(defn- target-paths
  "All build artifacts for a single package live under
   `target/<short-name>/`."
  [{:keys [lib]}]
  (let [short
        (name lib)

        cls-dir
        (str "target/" short "/classes")

        jar-file
        (format "target/%s/%s-%s.jar" short short version)]

    {:class-dir cls-dir :jar-file jar-file}))

(def ^:private base-pom-data
  "Fields shared by every published POM."
  [[:url "https://github.com/Blockether/vis"]
   [:licenses
    [:license [:name "Apache License, Version 2.0"]
     [:url "https://www.apache.org/licenses/LICENSE-2.0"]]]
   [:scm [:url "https://github.com/Blockether/vis"]
    [:connection "scm:git:https://github.com/Blockether/vis.git"]
    [:developerConnection "scm:git:ssh://git@github.com/Blockether/vis.git"]]])

(def ^:private package-descriptions
  {'com.blockether/vis "vis - single-namespace SDK + iteration runtime + binary entry point."
   'com.blockether/vis-foundation-exa "Exa MCP web/code search tools for the Vis SCI sandbox."})

(defn- build-pom-data
  [lib]
  (into [[:description (or (get package-descriptions lib) (str lib " - vis monorepo package."))]]
        base-pom-data))

;; Per-package build

(defn- absolute-local-root
  "Resolve a `:local/root` coord relative to its package deps.edn dir."
  [dir root]
  (let [f (io/file root)]
    (if (.isAbsolute f) (.getCanonicalPath f) (.getCanonicalPath (io/file dir root)))))

(defn- prepare-package-deps
  "Normalize package deps for basis creation. Local roots must be absolute
  because release builds pass an in-memory deps map to tools.deps; publish POMs
  additionally rewrite listed sibling packages to same-version Maven coords."
  [dir publish? deps]
  (into {}
        (map (fn [[lib coord]]
               [lib
                (cond
                  (and publish? (contains? sibling-versions lib) (map? coord) (:local/root coord))
                  (get sibling-versions lib)
                  (and (map? coord) (:local/root coord))
                  (update coord :local/root #(absolute-local-root dir %))
                  :else coord)]))
        deps))

(defn- read-package-deps
  [dir & {:keys [publish?] :or {publish? false}}]
  (let [edn (-> (str dir "/deps.edn")
                slurp
                read-string)]
    (cond-> edn
      (:deps edn)
      (update :deps #(prepare-package-deps dir publish? %))

      (:aliases edn)
      (update :aliases
              (fn [aliases]
                (update-vals aliases
                             (fn [a]
                               (cond-> a
                                 (:extra-deps a)
                                 (update :extra-deps #(prepare-package-deps dir publish? %))))))))))

(defn- package-basis [pkg] (b/create-basis {:project (read-package-deps (:dir pkg))}))

(defn- package-publish-basis
  [pkg]
  (b/create-basis {:project (read-package-deps (:dir pkg) :publish? true)}))

(defn- src-dirs
  [{:keys [dir]}]
  (mapv #(absolute-local-root dir %) (:paths (read-package-deps dir))))

(defn- install-local!
  [{:keys [lib class-dir jar-file]}]
  (dd/deploy
    {:installer :local :artifact jar-file :pom-file (b/pom-path {:lib lib :class-dir class-dir})}))

(defn- write-package-pom!
  [{:keys [lib dir]} class-dir basis]
  (b/write-pom {:class-dir class-dir
                :lib lib
                :version version
                :basis basis
                :src-dirs [(str dir "/src")]
                :pom-data (build-pom-data lib)}))

(def ^:private jail-classes "target/vis-jail")

(def ^:private jail-platforms
  {"darwin-arm64" ["libvisjail.dylib"]
   "darwin-x64" ["libvisjail.dylib"]
   "linux-arm64" ["libvisjail.so"]
   "linux-x64" ["libvisjail.so"]
   "windows-x64" ["visjail.dll" "visjail-ui.exe"]})

(defn- jail-platform []
  (let [os (str/lower-case (System/getProperty "os.name"))
        arch (str/lower-case (System/getProperty "os.arch"))
        platform (cond (str/includes? os "mac") "darwin"
                       (str/includes? os "linux") "linux"
                       (str/includes? os "windows") "windows")
        machine (cond (#{"aarch64" "arm64"} arch) "arm64"
                      (#{"amd64" "x86_64" "x64"} arch) "x64")
        token (str platform "-" machine)]
    (when-not (contains? jail-platforms token)
      (throw (ex-info "No jail prebuild for this host." {:os os :arch arch})))
    token))

(def ^:private jail-lock-file (io/file "resources/vis-jail/release.json"))

(defn- jail-lock
  []
  (let [{:strs [commit tag sha256]} (json/read-json (slurp jail-lock-file :encoding "UTF-8"))]
    (when-not (and (string? commit) (re-matches #"[0-9a-f]{40}" commit))
      (throw (ex-info "No source commit is pinned for vis-jail." {})))
    {:commit commit :tag tag :sha256 sha256}))

(defn- jail-prebuild-dir [platform]
  (io/file jail-classes "vis-jail" "prebuilds" platform))

(defn- sha256-file [f]
  (.formatHex (java.util.HexFormat/of)
              (.digest (java.security.MessageDigest/getInstance "SHA-256")
                       (java.nio.file.Files/readAllBytes (.toPath ^java.io.File f)))))

(defn- compile-jail! [basis]
  (b/javac {:basis basis :src-dirs ["src/java"] :class-dir jail-classes
            :javac-opts ["--release" "22" "-Xlint:all,-restricted"]}))

(defn- check-jail-prebuild! [platform]
  (let [dir (jail-prebuild-dir platform)
        pin (io/file dir "release-lock.sha256")]
    (when-not (and (.isFile pin) (= (sha256-file jail-lock-file) (str/trim (slurp pin))))
      (throw (ex-info "Missing or out-of-date jail prebuild. Run clojure -T:build jail-prebuild."
                      {:platform platform})))
    (doseq [name (jail-platforms platform)]
      (let [file (io/file dir name)
            digest (io/file dir (str name ".sha256"))]
        (when-not (and (.isFile file) (.isFile digest)
                       (= (sha256-file file) (str/trim (slurp digest))))
          (throw (ex-info "Missing or invalid jail prebuild. Run clojure -T:build jail-prebuild."
                          {:file (str file)})))))))

(defn- run-jail-command! [args]
  (let [{:keys [exit]} (b/process {:command-args args})]
    (when-not (zero? exit)
      (throw (ex-info "vis-jail command failed." {:program (first args) :exit exit})))))

(defn- extract-jail-release! [archive platform dir]
  ;; Read only the release files Vis ships. Do not follow links or unpack paths
  ;; chosen by the archive. The Linux source archives are copied as files.
  (let [windows? (str/starts-with? platform "windows-")
        names (set (conj (jail-platforms platform) "LICENSE"))]
    (with-open [raw (io/input-stream archive)
                ^org.apache.commons.compress.archivers.ArchiveInputStream stream
                (if windows?
                  (org.apache.commons.compress.archivers.zip.ZipArchiveInputStream. raw)
                  (org.apache.commons.compress.archivers.tar.TarArchiveInputStream.
                    (java.util.zip.GZIPInputStream. raw)))]
      (loop [seen #{}]
        (when-let [^org.apache.commons.compress.archivers.ArchiveEntry entry (.getNextEntry stream)]
          (let [name (.getName entry)
                wanted? (or (names name)
                            (and (str/starts-with? platform "linux-")
                                 (re-matches #"(?:licenses|sources)/[a-zA-Z0-9._-]+" name)))
                file? (if windows?
                        (not (.isUnixSymlink ^org.apache.commons.compress.archivers.zip.ZipArchiveEntry entry))
                        (.isFile ^org.apache.commons.compress.archivers.tar.TarArchiveEntry entry))]
            (if (and wanted? (not (.isDirectory entry)))
              (let [file (io/file dir name)]
                (when (or (not file?) (seen name) (#{"." ".."} (.getName file)))
                  (throw (ex-info "Unexpected jail archive entry." {:entry name})))
                (io/make-parents file)
                (with-open [out (io/output-stream file)]
                  (io/copy stream out))
                (recur (conj seen name)))
              (recur seen))))))))

(defn- jail-release-input! [{:keys [tag sha256]} platform tmp archive]
  (let [expected (get sha256 platform)
        asset (str "vis-jail-" platform (if (str/starts-with? platform "windows-") ".zip" ".tar.gz"))
        file (io/file (or archive (io/file tmp asset)))
        input (io/file tmp "archive")]
    (when-not (and (string? tag) (re-matches #"v[0-9]+\.[0-9]+\.[0-9]+" tag)
                   (string? expected) (re-matches #"[0-9a-f]{64}" expected))
      (throw (ex-info "No release digest is pinned for this jail archive."
                      {:tag tag :platform platform})))
    (when-not archive
      (let [url (str "https://github.com/Blockether/vis-jail/releases/download/" tag "/" asset)]
        (println "-> fetching" url)
        (run-jail-command! ["curl" "--fail" "--silent" "--show-error" "--location"
                            "--retry" "3" "--output" (str file) url])))
    (when-not (= expected (sha256-file file))
      (throw (ex-info "Jail release archive failed SHA-256 verification."
                      {:tag tag :platform platform :archive (str file)})))
    (extract-jail-release! file platform input)
    input))

(defn- jail-source-input! [commit platform source tmp]
  (let [checkout (io/file (if (true? source)
                            (io/file (System/getProperty "user.home") "vis-jail")
                            source))
        git (fn [& args]
              (b/git-process {:dir (str checkout) :git-args (vec args)}))
        head (git "rev-parse" "HEAD")
        windows? (str/starts-with? platform "windows-")
        script (.getAbsolutePath (io/file checkout (if windows? "build.ps1" "build.sh")))]
    (when-not (and (= commit head) (str/blank? (git "status" "--porcelain")))
      (throw (ex-info "Expected a clean checkout of the pinned vis-jail commit."
                      {:checkout (str checkout) :expected commit :actual head})))
    (run-jail-command! (if windows?
                         ["pwsh" "-NoProfile" "-File" script "-OutputDirectory" (str tmp)]
                         ["bash" script (str tmp)]))
    (io/copy (io/file checkout "LICENSE") (io/file tmp "LICENSE"))
    tmp))

(defn- stage-jail! [lock-sha256 platform input]
  (let [dir (jail-prebuild-dir platform)
        files (jail-platforms platform)]
    (doseq [name (cond-> (conj files "LICENSE")
                   (str/starts-with? platform "linux-")
                   (into ["licenses/bubblewrap-LGPL-2.1-or-later.txt" "licenses/libcap-license.txt"]))]
      (when-not (.isFile (io/file input name))
        (throw (ex-info "Incomplete jail prebuild." {:file (str (io/file input name))}))))
    (when (and (str/starts-with? platform "linux-")
               (not= 2 (count (filter #(.isFile ^java.io.File %) (.listFiles (io/file input "sources"))))))
      (throw (ex-info "Missing Linux jail source archives." {:platform platform})))
    (b/delete {:path (str dir)})
    (.mkdirs dir)
    (doseq [name (conj files "LICENSE")]
      (io/copy (io/file input name) (io/file dir name)))
    (doseq [name files]
      (spit (io/file dir (str name ".sha256")) (str (sha256-file (io/file dir name)) "\n")))
    (doseq [name ["licenses" "sources"]
            :let [from (io/file input name)]
            :when (.isDirectory from)]
      (b/copy-dir {:src-dirs [(str from)] :target-dir (str (io/file dir name))}))
    (spit (io/file dir "release-lock.sha256") (str lock-sha256 "\n"))))

(defn jail-prebuild
  "Verify and stage the pinned vis-jail release for this host. Use :all true to
   stage all release platforms for the JVM distribution. Use :archive to stage
   a local copy of the pinned host archive. Use :source true for a clean, pinned
   ~/vis-jail checkout, or give :source an explicit path. Use :artifact-dir for
   an extracted host archive that the caller has already verified. Use
   :reuse true to keep a valid local prebuild and update the Java classes."
  [{:keys [source archive artifact-dir all reuse]}]
  (when (< 1 (count (filter identity [source archive artifact-dir all reuse])))
    (throw (ex-info "Select only one jail prebuild option." {})))
  (when-not (and reuse (try (check-jail-prebuild! (jail-platform)) true
                           (catch clojure.lang.ExceptionInfo _ false)))
    (let [lock-sha256 (sha256-file jail-lock-file)
          {:keys [commit] :as lock} (jail-lock)]
      (doseq [platform (if all (sort (keys jail-platforms)) [(jail-platform)])]
        (let [tmp (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-jail-build-" (make-array java.nio.file.attribute.FileAttribute 0)))]
          (try
            (stage-jail! lock-sha256 platform (cond source (jail-source-input! commit platform source tmp)
                                               artifact-dir (io/file artifact-dir)
                                               :else (jail-release-input! lock platform tmp archive)))
            (finally (b/delete {:path (str tmp)})))))))
  (check-jail-prebuild! (jail-platform))
  (compile-jail! (b/create-basis {:project "deps.edn"})))

(defn- build-one!
  [{:keys [lib] :as pkg}]
  (let [{:keys [class-dir jar-file]}
        (target-paths pkg)

        basis
        (package-basis pkg)

        ;; Maven cannot represent Git coordinates. Ship their prepared classpath
        ;; roots (including Java classes and metadata) inside the library instead.
        srcs
        (into (src-dirs pkg)
              (comp (filter :git/sha) (mapcat :paths) (distinct))
              (vals (:libs basis)))]

    (b/delete {:path (str "target/" (name lib))})
    (when (= lib 'com.blockether/vis)
      (check-jail-prebuild! (jail-platform))
      (compile-jail! basis))
    (write-package-pom! pkg class-dir basis)
    (b/copy-dir {:src-dirs srcs :target-dir class-dir})
    ;; TLA+ models live in resources/tla/ of Vis and of runtime libraries. They are not product files.
    (b/delete {:path (str class-dir "/tla")})
    (b/jar {:class-dir class-dir :jar-file jar-file})
    (let [result {:pkg pkg :lib lib :class-dir class-dir :jar-file jar-file}]
      (install-local! result)
      (println "  ->" jar-file "(installed to ~/.m2)")
      result)))

(defn- selected-packages [{:keys [package]}] (if package [(pkg-by-name package)] packages))

(defn- deploy-build-order
  "Build sibling packages before the root `com.blockether/vis` jar. The root
   publish POM rewrites its `:local/root` deps to same-version Maven
   coordinates, so a fresh tag release must have already installed those
   sibling jars into ~/.m2 before `package-publish-basis` resolves the root POM."
  [pkgs]
  (sort-by #(if (= 'com.blockether/vis (:lib %)) 1 0) pkgs))

;; Public tasks

(defn clean
  "Remove the entire `target/` tree."
  [_]
  (b/delete {:path "target"})
  (println "Cleaned target/"))

(defn jar
  "Build a jar for every package (or just `:package` if given)."
  [opts]
  (println "Building" (count (selected-packages opts)) "package(s) at version" version)
  (doseq [pkg (selected-packages opts)]
    (println "[" (name (:lib pkg)) "]")
    (build-one! pkg)))

(defn install
  "Build + install every package into the local Maven repo (`~/.m2`)."
  [opts]
  (jar opts))

(defn deploy
  "Build and install every selected package locally, then deploy them to Clojars.

  The publish POMs rewrite in-repo `:local/root` sibling deps to same-version
  Maven coords. We generate those publish POMs only after the full selected set
  has been installed locally so a fresh release can resolve same-version sibling
  artifacts before they exist on Clojars."
  [opts]
  (let [ordered (deploy-build-order (selected-packages opts))
        _ (when (some #(= 'com.blockether/vis (:lib %)) ordered)
            (doseq [platform (sort (keys jail-platforms))]
              (check-jail-prebuild! platform)))
        built (doall (for [pkg ordered]
                       (do (println "[" (name (:lib pkg)) "] build") (build-one! pkg))))]
    (doseq [{:keys [pkg lib class-dir jar-file]} built]
      (println "[" (name lib) "] deploy")
      (write-package-pom! pkg class-dir (package-publish-basis pkg))
      (dd/deploy {:installer :remote
                  :artifact jar-file
                  :pom-file (b/pom-path {:lib lib :class-dir class-dir})})
      (println "  -> deployed" lib version "to Clojars"))))

;; GraalVM native-image build
;;
;; The Vis Agent application (`bin/vis-agent` = `clojure -M:vis`) compiles to a
;; private native runtime used behind the shipped Bash wrapper. Pipeline: AOT
;; EVERY namespace (core + every extension; the closed manifest initializes their
;; lightweight entrypoints at runtime, so every lazy handler must remain reachable) -> uberjar -> native-image.
;;
;; Embedded CPython + dynamic extension loading make this non-trivial; see the
;; `:native` alias (graal-build-time) and `native-image-args`. Cross-platform:
;; the same `uber`/`native` tasks run on Linux/macOS; CI matrixes them.

(def ^:private native-class-dir "target/native-classes")

(def ^:private native-uber "target/vis.jar")

(def ^:private uber-exclusions
  "Entry patterns dropped from the build-only uberjar. The jar DELIBERATELY keeps
   every platform's JNI libs — sherpa-onnx, Microsoft ONNX Runtime, DJL
   tokenizers and sqlite-jdbc — because the native image extracts the relevant
   libraries at runtime. Exclude only dep-jar warts and ORT debug symbols:
   the macOS dSYM is not needed to load the native library and adds 16 MB."
  [;; dep-jar warts: babashka/http-client ships scratch.clj and sci ships
   ;; scratch.cljs at the classpath ROOT of their published jars
   "scratch\\.cljs?"
   ;; oh-my-claudecode agent session state — recreated whenever an agent
   ;; runs with its cwd inside a source tree; must never ship
   ".*\\.omc/.*"
   ;; Microsoft's macOS debug symbols do not participate in JNI loading.
   "ai/onnxruntime/native/.*\\.dSYM/.*"])

(def ^:private native-bin "target/vis")

(defn- write-build-stamp!
  "Records the build identity beside the binary as target/vis.build.
   bin/stage-release-bundle ships it for inspection without starting the image."
  []
  (spit (str native-bin ".build") (str @build-stamp "\n"))
  (println "-> stamped" (str native-bin ".build") (str "(" @build-stamp ")")))

(defn- native-image-command
  "The native-image launcher to invoke via `b/process` (Java ProcessBuilder).
   Resolve the concrete launcher from GRAALVM_HOME / JAVA_HOME
   (…/bin/native-image); fall back to the bare name on PATH."
  []
  (let [home
        (or (System/getenv "GRAALVM_HOME") (System/getenv "JAVA_HOME"))

        launcher
        (when home (io/file home "bin" "native-image"))]

    (if (and launcher (.isFile launcher)) (.getAbsolutePath launcher) "native-image")))

(def ^:private graal-pin
  "The `.graalvm-version` pin, parsed. That file is the SINGLE source of truth for
   which JDK vis is built with; the CI action, the Dockerfile and bin/require-graalvm
   read the same file, so this check can never drift from what CI installs."
  (delay (let [f (io/file ".graalvm-version")]
           (when (.isFile f)
             (into {}
                   (keep (fn [line]
                           (when-let [[_ k v] (re-matches #"\s*([A-Z0-9_]+)=\"?([^\"#]*)\"?\s*"
                                                          line)]
                             [k (str/trim v)])))
                   (str/split-lines (slurp f)))))))

(defn- assert-graal-pin!
  "Reject a half-updated native-build pin. The shell resolver and CI enforce
   the same lock; ordinary JVM launches are independent of this build toolchain."
  []
  (when-let [{:strs [GRAAL_VERSION GRAAL_MAX_VERSION GRAAL_PIN_LOCKED]} @graal-pin]
    (when (and (= "true" GRAAL_PIN_LOCKED) (not= GRAAL_VERSION GRAAL_MAX_VERSION))
      (throw (ex-info (str ".graalvm-version is LOCKED at " (or GRAAL_MAX_VERSION "<unset>")
                           " (NOT UPGRADABLE), but GRAAL_VERSION=" GRAAL_VERSION
                           ".\n  Move GRAAL_MAX_VERSION deliberately, or set "
                           "GRAAL_PIN_LOCKED=\"false\" — see .graalvm-version.")
                      {:locked GRAAL_MAX_VERSION :got GRAAL_VERSION})))))

(def ^:private graalvm-script
  "The one resolver/installer — the same file CI, the Dockerfile and humans use.
   Printing a home on stdout means success; every diagnostic goes to stderr."
  "bin/require-graalvm")

(defn- custom-truststore
  "The keystore this build must trust, or nil — `bin/require-graalvm
   --truststore` decides, we only forward the answer.

   A freshly installed JDK trusts the public roots and NOTHING else, so behind
   a TLS-intercepting corporate proxy dependency resolution and native-image
   both die with `SunCertPathBuilderException: unable to find valid
   certification path`, while the system JDK (whose cacerts the corporate
   installer patched) works. Set VIS_CA_CERT=/path/ca.pem or
   VIS_TRUSTSTORE=/path/store.p12; the script imports a PEM into a cached COPY
   of that JDK's cacerts and never modifies the JDK itself."
  [home]
  (let [script (io/file graalvm-script)]
    (when (and (.isFile script) (or (System/getenv "VIS_CA_CERT") (System/getenv "VIS_TRUSTSTORE")))
      (let [{:keys [exit out]} (b/process (cond-> {:command-args ["bash" (.getPath script)
                                                                  "--truststore"]
                                                   :out :capture}
                                            home
                                            (assoc :env {"JAVA_HOME" home})))]
        (when (zero? exit) (not-empty (str/trim (or out ""))))))))

(defn- truststore-properties
  "`-Djavax.net.ssl.trustStore*` for the resolved keystore, or nil. A store the
   user supplied keeps the user's type/password; one generated from a PEM is
   always a PKCS12 copy of cacerts under the JDK default password."
  [home]
  (when-let [store (custom-truststore home)]
    (let [supplied? (some? (System/getenv "VIS_TRUSTSTORE"))]
      [(str "-Djavax.net.ssl.trustStore=" store)
       (str "-Djavax.net.ssl.trustStoreType="
            (or (when supplied? (System/getenv "VIS_TRUSTSTORE_TYPE")) "PKCS12"))
       (str "-Djavax.net.ssl.trustStorePassword="
            (or (when supplied? (System/getenv "VIS_TRUSTSTORE_PASSWORD")) "changeit"))])))

(defn- resolve-pinned-graalvm
  "Where the pinned GraalVM CE home is, according to `bin/require-graalvm`.
   With `install?` false the script only SEARCHES what is already on this
   machine — no download, no network; with true it may fetch + checksum +
   install it. Returns the home path, or nil when nothing usable was found."
  [install?]
  (let [script (io/file graalvm-script)]
    (when (.isFile script)
      (let [{:keys [exit out]} (b/process {:command-args (cond-> ["bash" (.getPath script)]
                                                           install?
                                                           (conj "--install"))
                                           :out :capture})]
        (when (zero? exit) (not-empty (str/trim (or out ""))))))))

(defn- auto-install-graalvm?
  "May this build install the pinned JDK by itself? YES by default: a missing
   GraalVM CE is a machine-setup detail, and `bin/require-graalvm --install`
   downloads, checksums and installs exactly the pin — so `clojure -T:build
   native` just works on a stock JDK, and on Oracle GraalVM too (Oracle is not
   a CE substitute, so it is installed alongside rather than accepted).
   Opt OUT with `:auto-install-graalvm false` or VIS_AUTO_INSTALL_GRAALVM=0
   (also `false`/`no`), which turns the missing JDK back into a hard refusal."
  [opts]
  (let [env (some-> (System/getenv "VIS_AUTO_INSTALL_GRAALVM")
                    str/trim
                    str/lower-case)]
    (cond (contains? opts :auto-install-graalvm) (boolean (:auto-install-graalvm opts))
          (contains? #{"0" "false" "no"} env) false
          :else true)))

(defn- rerun-under-graalvm!
  "Re-run THIS build task in a child process rooted at `home` — the `nvm use`
   move. SVM reads the RUNNING JDK, so switching JDKs means a new
   process, never a new system property; the child is marked so a still-wrong
   JVM fails hard instead of forking forever. Never returns: the child's exit
   code becomes ours."
  [home task]
  (println (str "· " home))
  (println (str "· re-running :" (name task) " under the pinned GraalVM CE"))
  ;; Both native tasks only use :auto-install-graalvm, which has already
  ;; been handled. The child does not need any task options.
  (let [trust
        (truststore-properties home)

        {:keys [exit]}
        (b/process
          {:command-args ["clojure" "-T:build" (name task)]
           :env (cond-> {"JAVA_HOME" home
                         "GRAALVM_HOME" home
                         ;; The clojure CLI prefers JAVA_CMD over JAVA_HOME, and
                         ;; `bin/vis-agent` exports it — without pinning it here the child
                         ;; silently starts on the INHERITED JDK and dies on the
                         ;; hard refusal below (VIS_GRAALVM_SWITCHED already set).
                         "JAVA_CMD" (str home "/bin/java")
                         "PATH"
                         (str home "/bin" java.io.File/pathSeparator (or (System/getenv "PATH") ""))
                         "VIS_GRAALVM_SWITCHED" "1"}
                  ;; Corporate CA: the child resolves dependencies over TLS under a
                  ;; JDK that trusts only the public roots. JAVA_TOOL_OPTIONS (not
                  ;; JDK_JAVA_OPTIONS) because every JVM the child forks — clojure,
                  ;; native-image, its builder — must inherit the same trust.
                  (seq trust)
                  (assoc "JAVA_TOOL_OPTIONS"
                    (str/join " "
                              (remove nil?
                                (cons (not-empty (System/getenv "JAVA_TOOL_OPTIONS")) trust)))))})]

    (System/exit (or exit 1))))

(defn- assert-graalvm-ce!
  "Refuse to build on anything but the pinned GraalVM COMMUNITY Edition — but
   switch to it by itself when it is already on this machine. Three JDKs get
   this far and each fails later and more expensively: a stock JDK 25 has no
   `native-image` at all; Oracle GraalVM builds a binary that is no longer
   GPL+CE-licensed (audit/README.md §4.1 promises CE only); a near CE version
   is hard-rejected by SVM against the checked-in reachability metadata —
   usually minutes into the image build.

   `java.vendor.version` is the one property that separates all three
   (GraalVM CE vs Oracle GraalVM vs a stock JDK).

   Wrong JVM, in order: already installed → re-exec the task under it;
   not installed → install the pin with `bin/require-graalvm --install`, then
   re-exec under it; installation declined (`:auto-install-graalvm false` /
   VIS_AUTO_INSTALL_GRAALVM=0) or failed → the hard refusal."
  [task opts]
  (assert-graal-pin!)
  (when-let [{want "GRAAL_VENDOR_VERSION" edition "GRAAL_EDITION" version "GRAAL_VERSION"}
             @graal-pin]
    (let [got (or (System/getProperty "java.vendor.version") "unknown JDK")]
      (if (= got want)
        (println (str "· " edition " " version " (" got ")"))
        (let [switched? (= "1" (System/getenv "VIS_GRAALVM_SWITCHED"))
              installed (when-not switched? (resolve-pinned-graalvm false))
              home (or installed
                       (when (and (not switched?) (auto-install-graalvm? opts))
                         (println (str "· " edition " " version " is missing — installing it"))
                         (resolve-pinned-graalvm true)))]

          (if home
            (rerun-under-graalvm! home task)
            (throw
              (ex-info
                (str
                  "this build requires "
                  edition
                  " "
                  version
                  " — the build JVM reports \""
                  got
                  "\"\n"
                  "  expected java.vendor.version: \""
                  want
                  "\"\n"
                  "  install it here:  clojure -T:build "
                  (name task)
                  " :auto-install-graalvm true\n"
                  "           or:      VIS_AUTO_INSTALL_GRAALVM=1 clojure -T:build " (name task)
                  "\n" "  install it yourself:  bin/require-graalvm --install\n"
                  "  then:                 sdk env   (or: eval \"$(bin/require-graalvm --export)\")\n"
                  "  An already-installed pinned JDK is picked up and used automatically, and a\n"
                  "  missing one is installed automatically unless VIS_AUTO_INSTALL_GRAALVM=0.\n"
                  "  Stock JDKs and Oracle GraalVM are NOT substitutes — see .graalvm-version.")
                {:expected want :actual got :task task}))))))))

;; ── One engine distribution ────────────────────────────────────────────────
 ;; Every built-in ships. The standalone TUI is a separate executable; speech
 ;; models are downloaded on first use rather than embedded in the engine.

(defn- root-deps-edn
  "The engine dependency map; there are no selectable build profiles."
  []
  (read-string (slurp "deps.edn")))

(defn- all-source-roots
  "Every production directory on the Vis classpath: the repo root's own
   `:paths` plus each local first-party package's. AOT covers all of them and copies
   every resource, and a package's compiled Java classes, into the class directory.
   The roots come from deps.edn, never a second hand-maintained list."
  []
  (let [deps
        (root-deps-edn)

        roots
        (->> (:deps deps)
             vals
             (keep :local/root))

        dirs
        (into (vec (:paths deps)) (mapcat #(src-dirs {:dir %})) roots)]

    (filterv #(.exists (io/file %)) dirs)))

(defn- prepare-native-classes!
  "AOT-compile every engine namespace into `native-class-dir`,
   copy all resources. Shared by `uber` and
   `native`; returns the `:native`-alias basis."
  []
  (let [{:keys [exit]}
        (b/process {:command-args ["bin/stage-display-pack" "--verify" "packages/vis-display/target/pack"]})]
    (when-not (zero? exit)
      (throw (ex-info "The staged display pack does not match the pin." {:exit exit}))))
  (b/delete {:path native-class-dir})
  (let [basis
        (b/create-basis {:project (root-deps-edn) :aliases [:native]})

        srcs
        (all-source-roots)]

    (check-jail-prebuild! (jail-platform))
    (compile-jail! basis)
    (println "AOT compiling every ns across" (count srcs) "source roots…")
    ;; copy source resources, including the one closed Vis manifest
    (b/copy-dir {:src-dirs srcs :target-dir native-class-dir})
    ;; The native classpath omits directories from transitive local dependencies.
    (b/copy-dir {:src-dirs ["packages/vis-display/target/pack/public"] :target-dir native-class-dir})
    ;; TLA+ models are not product files.
    (b/delete {:path (str native-class-dir "/tla")})
    ;; sweep agent-session state (.omc/) that lands INSIDE source trees when
    ;; an agent runs with its cwd there — copy-dir happily copies it, and it
    ;; once shipped agent-replay transcripts in the uberjar. Deleted here so
    ;; neither the jar nor the image can ever carry it.
    (doseq [^java.io.File f
            (file-seq (io/file native-class-dir))

            :when (and (.isDirectory f) (= ".omc" (.getName f)))]

      (b/delete {:path (.getPath f)})
      (println "Swept agent-state dir from class-dir:" (.getPath f)))
    ;; `vis/VERSION` resource: what `vis-agent --version` prints and the gateway
    ;; advertises. The repo-root VIS_VERSION file is the ONLY version source, so
    ;; its contents ship verbatim. Which build produced an artifact is the image
    ;; tag's job, never the version string's.
    (let [vfile (io/file native-class-dir "vis" "VERSION")]
      (io/make-parents vfile)
      (spit vfile version))
    ;; `vis/BUILD`: the build's IDENTITY beside its version — see `build-stamp`.
    ;; Read by nothing that reports a version; it answers "which commit is this
    ;; binary", which VIS_VERSION deliberately cannot.
    (let [bfile (io/file native-class-dir "vis" "BUILD")]
      (io/make-parents bfile)
      (spit bfile @build-stamp))
    ;; `vis/SDK_VERSION`: the PyPI version of the bundled Python SDK — see `sdk-version`.
    (let [sfile (io/file native-class-dir "vis" "SDK_VERSION")]
      (io/make-parents sfile)
      (spit sfile @sdk-version))
    ;; No :ns-compile: compile every namespace in the source roots. Warn on reflection
    ;; in each namespace, so that the CI gate also sees namespaces without `set!`:
    ;; native-image cannot resolve a reflective call at run time.
    (b/compile-clj {:basis basis :src-dirs srcs :class-dir native-class-dir
                    :bindings {#'clojure.core/*warn-on-reflection* true}})
    basis))

(defn uber
  "Build the all-in-one vis uberjar (`target/vis.jar`) with Main-Class
   `com.blockether.vis.core`. Handy for `java -jar target/vis.jar --version` to
   sanity-check the AOT'd app. NOTE: the native build does NOT use this jar —
   a jar's own META-INF/native-image config and module-info are what the image
   build reads, and a flat uberjar flattens them away; `native` builds from a
   classpath of real jars."
  [_opts]
  (b/delete {:path native-uber})
  (let [basis (prepare-native-classes!)]
    (b/uber {:class-dir native-class-dir
             :uber-file native-uber
             :basis basis
             :main 'com.blockether.vis.core
             :exclude uber-exclusions})
    (println "->" native-uber)))

(defn- native-lib-token
  "Host-platform suffix for the blockether FFM native artifacts
   (`<lib>-native-<token>`): darwin-arm64 / darwin-x64 / linux-x64 / linux-arm64."
  []
  (let [os
        (str/lower-case (System/getProperty "os.name"))

        arch
        (str/lower-case (System/getProperty "os.arch"))

        a
        (cond (#{"aarch64" "arm64"} arch) "arm64"
              (#{"x86_64" "amd64" "x64"} arch) "x64"
              :else arch)

        o
        (cond (str/includes? os "mac") "darwin"
              :else "linux")]

    (str o "-" a)))

(defn- native-platform-token
  "sherpa-onnx native-lib dir token for the BUILD host (e.g. `osx-aarch64`,
   `linux-x64`) — the directory name inside `sherpa-onnx-native-lib-<platform>`
   that sherpa's own LibraryUtils resolves its two dylibs from."
  []
  (let [os
        (str/lower-case (System/getProperty "os.name"))

        arch
        (str/lower-case (System/getProperty "os.arch"))

        a
        (cond (#{"aarch64" "arm64"} arch) "aarch64"
              (#{"x86_64" "amd64" "x64"} arch) "x64"
              :else arch)]

    (cond (str/includes? os "mac") (str "osx-" a)
          :else (str "linux-" a))))

(defn- native-lib-jars
  "Resolve every host-platform FFM artifact at the exact version of its main jar
   in `basis`. Only the host native jar enters the image classpath, so each
   platform image embeds only its own fff/imaging library.

   Native images cannot use the runtime tools.deps downloader. A missing main
   dependency, failed resolution, or missing direct native jar is therefore a
   hard build failure, never a warning."
  [basis]
  (let [tok
        (native-lib-token)

        native-artifacts
        {'com.blockether/fff (str "fff-native-" tok)
         'com.blockether/imaging (str "imaging-native-" tok)}

        missing-mains
        (->> (keys native-artifacts)
             (remove #(get-in basis [:libs % :mvn/version]))
             vec)]

    (when (seq missing-mains)
      (throw (ex-info "Native build requires every FFM main artifact." {:artifacts missing-mains})))
    (let [deps
          (into {}
                (map (fn [[main artifact]]
                       [(symbol "com.blockether" artifact)
                        {:mvn/version (get-in basis [:libs main :mvn/version])}]))
                native-artifacts)

          native-basis
          (b/create-basis {:project nil :extra {:deps deps}})

          jars-by-artifact
          (into {}
                (map (fn [artifact]
                       [artifact
                        (->> (get-in native-basis [:libs artifact :paths])
                             (filter #(str/ends-with? % ".jar"))
                             vec)]))
                (keys deps))

          missing-natives
          (->> jars-by-artifact
               (keep (fn [[artifact jars]]
                       (when (empty? jars) artifact)))
               vec)]

      (when (seq missing-natives)
        (throw (ex-info "Native build requires every FFM native artifact for its target platform."
                        {:artifacts missing-natives :platform tok})))
      (->> (keys deps)
           (mapcat jars-by-artifact)
           vec))))

(def ^:private python-sidecar-dir
  "The embedded CPython distribution, staged BESIDE the image as
   `target/vis-agent-python/`: a cdylib plus a vendored interpreter tree that
   `bin/vis-agent` points `VIS_PYTHON_NATIVE_PATH` at. Tens of megabytes that
   deliberately stay out of the executable — a release bundle ships the
   directory, and a binary without it answers every Python block with a
   library-not-found."
  "target/vis-agent-python")

(defn- python-runtime-version
  "The version resource produced by the git dependency's prep step. Resolve it
   through the basis classpath rather than a Maven coordinate: this dependency is
   source plus prepared Java classes, not a published jar."
  [basis]
  (or (some->> (:classpath-roots basis)
               (map #(io/file % "vis-python-runtime" "VERSION"))
               (filter #(.isFile ^java.io.File %))
               first
               slurp
               str/trim
               not-empty)
      (throw (ex-info "The prepared Python runtime has no version resource."
                      {:hint "Run clojure -X:deps prep before building."}))))

(defn- python-archive
  "The platform archive for the pinned runtime, cached under
   `~/.vis/python/archives/`. The interpreter is tens of megabytes and a machine
   runs exactly one platform's copy, so it is not a Maven dependency: it is the
   runtime repository's release asset, fetched once per version and reused by
   every later build."
  [basis]
  (let [version
        (python-runtime-version basis)

        tok
        (native-lib-token)

        name
        (format "vis-python-runtime-%s-%s.tar.gz" tok version)

        archive
        (io/file (System/getProperty "user.home") ".vis" "python" "archives" name)

        url
        (str "https://github.com/Blockether/vis-python-runtime/releases/download/v" version
             "/" name)]

    (when-not (.isFile archive)
      (io/make-parents archive)
      (println "-> fetching" url)
      (let [partial
            (io/file (str archive ".part"))

            run
            (fn [args]
              (try (:exit (b/process {:command-args args})) (catch java.io.IOException _ 127)))

            ;; The web download path of github.com can fail for hours with HTTP 504.
            ;; The API path of `gh release download` stays available.
            exit
            (let [exit (run ["curl" "-fsSL" "--retry" "5" "--retry-all-errors" "--retry-delay" "10"
                             "-o" (str partial) url])]
              (if (zero? exit)
                exit
                (run ["gh" "release" "download" (str "v" version) "-R"
                      "Blockether/vis-python-runtime" "-p" name "-O" (str partial) "--clobber"])))]

        (when-not (zero? exit)
          (throw (ex-info "Could not download the embedded CPython for this platform."
                          {:url url :exit exit})))
        (.renameTo partial archive)))
    archive))

(def ^:private sdk-runtime-packages
  "The `vis-agent` dependencies that `blockether.vis` imports. An extension that uses
   `vis.sessions` or `vis.council` needs them, so the sidecar ships them (#405)."
  #{"jsonschema" "pydantic" "referencing"})

(defn- sdk-runtime-specs
  "The requirement strings of `sdk-runtime-packages`, read from the SDK `pyproject.toml`."
  [resource]
  (let [toml
        (slurp (resource "vis-sdk/project.toml"))

        block
        (or (second (re-find #"(?s)\ndependencies = \[(.*?)\n\]" toml))
            (throw (ex-info "The SDK pyproject.toml has no dependencies list." {})))

        specs
        (->> (re-seq #"\"([^\"]+)\"" block)
             (map second)
             (filter #(contains? sdk-runtime-packages (re-find #"^[A-Za-z0-9_.-]+" %))))]

    (when-not (= (count sdk-runtime-packages) (count specs))
      (throw (ex-info "The SDK pyproject.toml misses a runtime package."
                      {:expected sdk-runtime-packages :found specs})))
    (vec (sort specs))))

(defn- install-sdk-packages!
  "Install the SDK runtime packages into `python/lib/vis-sdk-packages` of the staged interpreter.
   `vis_sdk.load` adds that directory last to `sys.path`, so installed packages take precedence.
   `-B` and `--no-compile` keep pip from writing bytecode into the shipped tree: pip's own run
   compiled the standard library it imported and every installed package (675 `.pyc` files in
   v0.5.12). The runtime gives each user a `pycache_prefix`, so bytecode beside a source is unused."
  [specs]
  (let [python
        (io/file python-sidecar-dir "python" "bin" "python3")

        target
        (io/file python-sidecar-dir "python" "lib" "vis-sdk-packages")]

    (when-not (.canExecute python)
      (throw (ex-info "The CPython sidecar has no interpreter." {:dir python-sidecar-dir})))
    (let [{:keys [exit]} (b/process {:command-args (into
                                                     [(str python) "-B" "-m" "pip" "install"
                                                      "--no-compile" "--disable-pip-version-check"
                                                      "--no-input" "--no-warn-script-location"
                                                      "--only-binary=:all:" "--target" (str target)]
                                                     specs)})]
      (when-not (zero? exit)
        (throw (ex-info "Could not install the SDK packages into the CPython sidecar."
                        {:specs specs :exit exit}))))
    (println "->" (str target) specs)))

(defn- stage-python-sidecar!
  "Put the embedded CPython for this platform into `target/vis-agent-python/`.

   A source checkout of the runtime has it as a classpath directory and `cp -R`
   keeps the tree's symlinks and executable bits; otherwise the release archive
   is unpacked with `tar`, which keeps the same. Missing is a hard build
   failure: a binary without the sidecar answers every Python block with a
   library-not-found. The SDK runtime packages are then installed into it."
  [basis]
  (let [tok
        (native-lib-token)

        prefix
        (str "prebuilds/" tok "/")

        dir
        (->> (:classpath-roots basis)
             (map #(io/file % prefix))
             (filter #(.isDirectory ^java.io.File %))
             first)]

    (b/delete {:path python-sidecar-dir})
    (if dir
      (let [{:keys [exit]} (b/process {:command-args ["cp" "-R" (str dir) python-sidecar-dir]})]
        (when-not (zero? exit)
          (throw (ex-info "Could not stage the CPython sidecar." {:from (str dir) :exit exit}))))
      (let [archive (or (python-archive basis)
                        (throw
                          (ex-info
                            "Native build requires the embedded CPython for its target platform."
                            {:platform tok :resource prefix})))]
        (.mkdirs (io/file python-sidecar-dir))
        (let [{:keys [exit]} (b/process {:command-args ["tar" "xzf" (str archive) "-C"
                                                        python-sidecar-dir]})]
          (when-not (zero? exit)
            (throw (ex-info "Could not unpack the CPython sidecar."
                            {:archive (str archive) :exit exit}))))))
    ;; The build tool has its own classpath. Read the payload from the product basis.
    (with-open [loader (URLClassLoader. (into-array URL (map #(.toURL (.toURI (io/file %)))
                                                           (:classpath-roots basis)))
                                       nil)]
      (let [resource #(io/resource % loader)]
        (sdk-payload/stage! python-sidecar-dir (io/file native-class-dir) resource)
        (install-sdk-packages! (sdk-runtime-specs resource))))
    (println "->" python-sidecar-dir)))

(defn- sherpa-native-jars
  "The BUILD HOST's sherpa-onnx native jar, at the version `basis` pins for the
   API jar. Core depends on that 187 KB API jar ALONE — its five platform jars
   are 51 MB and a machine loads exactly one of them, which `sherpa.clj`
   downloads on demand — so the image build is where the host pair has to come
   back: `-H:IncludeResources` bakes in this jar's one directory and sherpa's
   loader then finds the libraries as resources, with nothing to fetch.

   Native images cannot use the runtime tools.deps downloader, so a missing
   artifact is a hard build failure, never a warning."
  [basis]
  (let [version
        (get-in basis [:libs 'com.github.k2-fsa.sherpa-onnx/sherpa-onnx-jvm :mvn/version])

        platform
        (native-platform-token)

        artifact
        (symbol "com.github.k2-fsa.sherpa-onnx" (str "sherpa-onnx-native-lib-" platform))]

    (when-not version
      (throw (ex-info "Native build requires the sherpa-onnx API jar."
                      {:artifact 'com.github.k2-fsa.sherpa-onnx/sherpa-onnx-jvm})))
    (let [native-basis
          (b/create-basis {:project nil
                           :extra {:mvn/repos {"jitpack" {:url "https://jitpack.io"}}
                                   :deps {artifact {:mvn/version version}}}})

          jars
          (->> (get-in native-basis [:libs artifact :paths])
               (filter #(str/ends-with? % ".jar"))
               vec)]

      (when (empty? jars)
        (throw (ex-info "Native build requires sherpa-onnx's native jar for its target platform."
                        {:artifact artifact :platform platform})))
      jars)))

(defn- tokenizer-platform-token
  "The DJL tokenizers native directory token for the BUILD host."
  []
  (let [tok (native-platform-token)]
    (case tok
      "linux-x64" "linux-x86_64"
      "win-x64" "win-x86_64"
      tok)))

(def ^:private stripped-jar-dir "target/native-stripped")

(defn- host-jni-entry?
  "True for a JNI library of platform `tok` that the image embeds: ONNX Runtime,
   its Java JNI, DJL tokenizers (directory `tokenizer-tok`) and the macOS Sherpa
   JNI. The dSYM data is excluded. The Linux Sherpa JNI stays as it is:
   `sherpa.clj` checks its SHA-256 before it patches the ONNX Runtime symbol version."
  [tok tokenizer-tok ^String entry]
  (and (re-find #"\.(dylib|so)$" entry)
       (not (str/includes? entry ".dSYM/"))
       (or (str/starts-with? entry (str "ai/onnxruntime/native/" tok "/"))
           (str/starts-with? entry (str "native/lib/" tokenizer-tok "/cpu/"))
           (and (str/starts-with? tok "osx-")
                (str/starts-with? entry (str "sherpa-onnx/native/" tok "/libsherpa-onnx-jni."))))))

(defn- strip-library!
  "Remove the local and debug symbols of one library. The exported symbols that
   JNI, dlsym and the Linux ELF patch of `sherpa.clj` read stay. On macOS `strip`
   writes a new ad-hoc signature; `codesign --verify` makes sure it is valid."
  [^java.io.File f]
  (let [mac? (str/includes? (str/lower-case (System/getProperty "os.name")) "mac")
        exec! (fn [args]
               (let [{:keys [exit err]} (b/process {:command-args args :out :capture :err :capture})]
                 (when-not (zero? exit)
                   (throw (ex-info "Could not strip a JNI library" {:args args :exit exit :err err})))))]
    (exec! (if mac? ["strip" "-x" (.getPath f)] ["strip" "--strip-unneeded" (.getPath f)]))
    (when mac? (exec! ["codesign" "--verify" "--strict" (.getPath f)]))))

(defn- strip-native-jar
  "A copy of `jar` with each host JNI library stripped, or `jar` itself when it
   holds none. The image embeds these libraries as resources, so their symbols
   only make the binary larger."
  [^String jar]
  (with-open [zip (java.util.zip.ZipFile. jar)]
    (let [entries (enumeration-seq (.entries zip))
          host? (partial host-jni-entry? (native-platform-token) (tokenizer-platform-token))]
      (if-not (some #(host? (.getName ^java.util.zip.ZipEntry %)) entries)
        jar
        (let [out (io/file stripped-jar-dir (.getName (io/file jar)))]
          (io/make-parents out)
          (with-open [zout (java.util.zip.ZipOutputStream. (io/output-stream out))]
            (doseq [^java.util.zip.ZipEntry e entries
                    :let [name (.getName e)]]
              (.putNextEntry zout (java.util.zip.ZipEntry. name))
              (if (host? name)
                ;; A new file for each library: macOS caches the signature of a
                ;; file, so a rewritten file fails `codesign --verify`.
                (let [tmp (io/file stripped-jar-dir (str (random-uuid) "-" (.getName (io/file name))))]
                  (with-open [in (.getInputStream zip e)] (io/copy in tmp))
                  (strip-library! tmp)
                  (println "Stripped" name (.getSize e) "->" (.length tmp) "bytes")
                  (io/copy tmp zout)
                  (.delete tmp))
                (with-open [in (.getInputStream zip e)] (io/copy in zout)))
              (.closeEntry zout)))
          (.getPath out))))))

(defn- native-classpath
  "Classpath for the native build: the AOT classes dir FIRST (so compiled app +
   merged manifest win), then prepared git dependency roots, then dependency JARs.
   We deliberately DROP :local/root source/resource dirs — their compiled+copied
   form already lives in `native-class-dir`, and re-adding them would resurrect
   the per-extension manifest collision. A git dependency is different: its
   `:deps/prep-lib` output and native-image metadata exist only in its declared
   roots, so all of those roots must reach the builder. Keeping other deps as
   separate jars lets native-image honor each jar's module-info and metadata."
  [basis]
  (let
    [git-roots
     (->> (:libs basis)
          vals
          (filter :git/sha)
          (mapcat :paths)
          distinct)

     jars
     (->>
       (:classpath-roots basis)
       (filter #(str/ends-with? % ".jar"))
       ;; Drop the tools.deps runtime download-fallback (+ any
       ;; cognitect.aws S3 transporter tail) from the NATIVE classpath
       ;; ONLY. A native image bundles/locates natives explicitly and
       ;; never downloads — and cognitect.aws is not native-image-safe
       ;; (objects land in the image heap → build failure). The plain-JVM
       ;; classpath (deps.edn) keeps tools.deps so download still works.
       ;; deps.edn now also :exclusions the maven-s3-transporter, so the aws
       ;; jars are never resolved, downloaded or logged in the first place;
       ;; the pattern stays as belt-and-braces against a transitive re-entry.
       ;; NOTE the AWS-scoped `/com/cognitect/aws/` (NOT /com/cognitect/):
       ;; the broad form also stripped cognitect/transit-clj, which
       ;; clj-kondo.impl.cache requires — that silently failed the whole
       ;; clj-kondo build-time preload chain and left the language-clojure
       ;; extension UNBOUND in the native binary.
       ;; The whole tools.deps TAIL goes with it: tools.deps.edn and the
       ;; Apache maven-resolver stack are reachable only FROM tools.deps, so
       ;; once it is gone they are ~15 dead jars the image builder would
       ;; still scan and build-time-initialize. slf4j-api deliberately STAYS
       ;; (telemere-slf4j binds it).
       (remove
         #(re-find
            #"/org/clojure/tools\.deps/|/org/clojure/tools\.deps\.edn/|/tools\.deps\.maven-s3-transporter/|/com/cognitect/aws/|/org/apache/maven/"
            %)))]

    (b/delete {:path stripped-jar-dir})
    (->> (concat git-roots jars (native-lib-jars basis) (sherpa-native-jars basis))
         (map #(if (str/ends-with? % ".jar") (strip-native-jar %) %))
         (into [native-class-dir])
         distinct
         (str/join java.io.File/pathSeparator))))

(defn- native-image-args
  "native-image CLI args. Config travels INSIDE the classpath jars
   (META-INF/native-image/…); here we add only classpath/main/output, the
    manifest/docs/db resource includes, and the host-platform JNI libraries for
    speech and typed decisions. The models themselves ship separately."
  [basis]
  (let [tok
        (native-platform-token)

        tokenizer-tok
        (tokenizer-platform-token)

        ;; ── Builder JVM heap ────────────────────────────────────────────────
        ;; WHO sizes the builder JVM is one env var, VIS_NATIVE_BUILDER_HEAP:
        ;;   unset       this machine's RAM decides (75%, clamped 6-26 GiB), half
        ;;               of it committed up front as -Xms.
        ;;   "natural"   NEITHER -J flag is passed and native-image sizes its own
        ;;               builder heap. This is the only way to measure the tool's
        ;;               untuned configuration: every CI run so far recorded as
        ;;               "no extra args" still carried the computed pair below,
        ;;               so nothing has ever actually built on the defaults.
        ;;   "<n>g"      exactly that ceiling (half of it as -Xms), for a runner
        ;;               whose RAM is not the constraint its build is.
        ;; The points-to analysis live set for this image peaks around 12 GiB, and a
        ;; ceiling only a little above the live set is what kills the build: the old
        ;; generation fills, full GCs take over and native-image dies with "GC
        ;; overhead limit exceeded" after ~20 wasted minutes. native-image's own
        ;; default derives the ceiling from physical RAM, which on a big machine
        ;; lets the builder page instead; GraalVM 25.2.x makes both failure modes
        ;; dramatically worse (see .graalvm-version). So the default here is a
        ;; deterministic, RAM-clamped ceiling with real headroom over the live set,
        ;; started high enough that the builder is not growing the heap while the
        ;; analysis is already hot.
        ;; VIS_NATIVE_EXTRA_ARGS is spliced LAST and overrides both.
        total-ram
        (try (.getTotalMemorySize ^com.sun.management.OperatingSystemMXBean
                                  (java.lang.management.ManagementFactory/getOperatingSystemMXBean))
             (catch Throwable _ 0))

        builder-heap
        (some-> (System/getenv "VIS_NATIVE_BUILDER_HEAP")
                str/trim
                not-empty
                str/lower-case)

        natural-heap?
        (= "natural" builder-heap)

        heap-gib
        (long (or (some-> builder-heap
                          (->> (re-find #"^(\d+)g?$"))
                          second
                          parse-long)
                  (max 6 (min 26 (long (/ (* 0.75 (double total-ram)) 1073741824.0))))))

        init-gib
        (max 2 (quot heap-gib 2))

        ;; Extra native-image args spliced from the environment (space-separated).
        ;; Lets CI tune the builder JVM per-runner (e.g. -J-Xmx6g -J-Xms2g to fit a
        ;; RAM-constrained free macOS runner), applied AFTER everything computed
        ;; here.
        extra
        (some-> (System/getenv "VIS_NATIVE_EXTRA_ARGS")
                str/trim
                not-empty
                (str/split #"\s+"))

        ;; Corporate CA (VIS_CA_CERT / VIS_TRUSTSTORE): the builder JVM and every
        ;; JVM it forks must trust the same roots as the rest of the build, or a
        ;; TLS-intercepting proxy turns a 20-minute image build into a
        ;; SunCertPathBuilderException. `-J` passes them to the builder JVM.
        trust
        (mapv #(str "-J" %) (truststore-properties nil))]

    (cond-> ["-cp" (native-classpath basis) "-o" native-bin
             ;; Unsafe caches its memory-access policy during image initialization.
             ;; Set it in the builder JVM; runtime launcher flags cannot change it.
             "-J--sun-misc-unsafe-memory-access=allow"
             ;; Restricted native access (java.lang.foreign): fff, imaging and the
             ;; embedded CPython bridge use downcalls. A future JDK blocks them unless the
             ;; application opts in explicitly.
             "--enable-native-access=ALL-UNNAMED"
             ;; The heap ceiling of the JVM gateway (`:vis` in deps.edn). Without it the
             ;; Serial GC takes 80 % of RAM as the maximum heap and lets garbage grow
             ;; toward it: 4.4 GB of a 6.2 GB gateway was garbage on a 36 GB Mac (#544).
             ;; With 5 GB, a busy gateway stopped a turn with OutOfMemoryError: a burst of
             ;; allocation filled the heap before a full collection. A runtime `-Xmx` still
             ;; overrides it.
             "-R:MaxHeapSize=8g"
             ;; Enable stack dumps and diagnostic attach without restarting the gateway.
             "--enable-monitoring=threaddump,jcmd"
             ;; ── Embedded CPython ────────────────────────────────────────────
             ;; The interpreter itself is a cdylib plus a vendored tree, resolved
             ;; at RUNTIME (VIS_PYTHON_NATIVE_PATH / VIS_PYTHON_HOME, which the
             ;; shipped wrapper points at the distribution's own copy) — the tens
             ;; of megabytes that stay OUT of the binary. The Python the host
             ;; EXECUTES inside it — the runtime bootstrap, the async runtime and
             ;; the SOURCES manifest addressing them — is declared by the runtime
             ;; jar's own reachability metadata and needs nothing here.
             ;; A CPython call runs on the very host thread that made the
             ;; downcall, so the image keeps the deep stack it expects.
             "-H:+UnlockExperimentalVMOptions" "-R:StackSize=16777216"
             ;; Include the locales that Vis supports. The runtime uses the
             ;; user's locale when the image has its data. Use full tags:
             ;; `zh` does not include `zh-TW`.
             (str "-H:IncludeLocales="
                  (str/join "," ["en-US" "en-GB" "en-IN" "pl-PL" "de-DE" "zh-CN" "zh-TW" "hi-IN"]))]
      ;; Embed only the host JNI libraries. The release platforms stage one
      ;; ONNX Runtime 1.30.0 for both Java decisions and Sherpa speech; exclude
      ;; Sherpa's older bundled copy. Other platforms keep upstream's pair.
      ;; Microsoft's macOS dSYM bundles are debugging data, not JNI libraries.
      :always
      (conj
        (str "-H:IncludeResources=sherpa-onnx/native/" tok "/.*")
        (str "-H:IncludeResources=ai/onnxruntime/native/" tok "/.*")
        "-H:ExcludeResources=sherpa-onnx/native/(osx-aarch64|linux-x64|linux-aarch64)/libonnxruntime\\.(dylib|so)"
        "-H:ExcludeResources=ai/onnxruntime/native/.*\\.dSYM/.*"
        "-H:IncludeResources=native/lib/tokenizers\\.properties"
        (str "-H:IncludeResources=native/lib/" tokenizer-tok "/cpu/.*"))

      ;; Builder heap ceiling (see the block above); VIS_NATIVE_EXTRA_ARGS,
      ;; spliced right after, can still override both -J flags. `natural` passes
      ;; neither and leaves the sizing to native-image itself.
      (not natural-heap?)
      (conj (str "-J-Xmx" heap-gib "g") (str "-J-Xms" init-gib "g"))

      (seq trust)
      (into trust)

      (seq extra)
      (into extra)

      :always
      (conj "com.blockether.vis.core"))))

(defn native-image-only
  "FAST native-image iteration: re-run native-image ONLY, reusing the existing
   `target/native-classes` from a prior `native` build (no re-AOT). For tuning
   native-image flags; run `native` once first to populate the AOT classes."
  [opts]
  (assert-graalvm-ce! :native-image-only opts)
  (let [basis (b/create-basis {:project (root-deps-edn) :aliases [:native]})]
    ;; A prior `package`/uber run can leave a target/vis DIRECTORY behind; the
    ;; builder then dies at [8/8] Creating image with "Path exists as directory".
    (b/delete {:path native-bin})
    (stage-python-sidecar! basis)
    (println "native-image (reusing target/native-classes)…")
    (let [{:keys [exit]} (b/process {:command-args (into [(native-image-command)]
                                                         (native-image-args basis))})]
      (if (zero? exit)
        (do (write-build-stamp!) (println "-> built" native-bin))
        (throw (ex-info "native-image build failed" {:exit exit}))))))

(defn native
  "Build the private Vis Agent native runtime and its intermediate AOT jar:
     1. `target/vis.jar`  — build artifact, never a selectable distribution
     2. `target/vis`      — private native runtime behind `bin/vis-agent`
   They share one AOT pass. Requires the GraalVM CE pinned in `.graalvm-version`
   and ≥16 GB RAM for the builder JVM. Releases always package
   `bin/vis-agent` together with the native runtime.

   Options:
     :auto-install-graalvm false — keep a missing GraalVM CE a hard error instead of
                           installing the pin (VIS_AUTO_INSTALL_GRAALVM=0 does the same).
                           By default a missing pin is downloaded + installed, and an
                           already-installed pinned JDK is switched to automatically."
  [opts]
  (assert-graalvm-ce! :native opts)
  (let [basis (prepare-native-classes!)]
    ;; (1) Intermediate AOT uberjar for build tooling. Never shipped or selected at runtime.
    (b/delete {:path native-uber})
    (b/uber {:class-dir native-class-dir
             :uber-file native-uber
             :basis basis
             :main 'com.blockether.vis.core
             :exclude uber-exclusions})
    (println "->" native-uber)
    ;; A prior `package`/uber run can leave a target/vis DIRECTORY behind; the
    ;; builder then dies at [8/8] Creating image with "Path exists as directory".
    (b/delete {:path native-bin})
    ;; (2) Private native runtime. Built from a classpath of real jars (NOT the
    ;; uberjar) so every jar keeps its module-info + native-image.properties.
    (stage-python-sidecar! basis)
    (println "native-image:" native-bin "(this takes several minutes)…")
    (let [{:keys [exit]} (b/process {:command-args (into [(native-image-command)]
                                                         (native-image-args basis))})]
      (if (zero? exit)
        (do (write-build-stamp!) (println "-> built" native-bin))
        (throw (ex-info "native-image build failed" {:exit exit}))))))
