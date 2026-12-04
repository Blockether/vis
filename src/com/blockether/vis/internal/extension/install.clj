(ns com.blockether.vis.internal.extension.install
  "Prepare one package implementation for the gateway's selected runtime."
  (:require [babashka.http-client :as http]
            [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.package-store :as package-store]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.extensions :as python]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.io File IOException InputStream]
           [java.net URI]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]
           [java.util.regex Pattern]
           [java.lang ProcessBuilder$Redirect]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private attributes (make-array FileAttribute 0))
(def ^:private name-pattern
  (delay (re-pattern (get-in (document/schema-document "extension")
                             ["$defs" "package_name" "pattern"]))))
(def ^:private sha-pattern #"[0-9a-f]{40}")
(def ^:private release-pattern #"(0|[1-9][0-9]{0,8})\.(0|[1-9][0-9]{0,8})\.(0|[1-9][0-9]{0,8})(?:(a|b|rc)(0|[1-9][0-9]{0,8}))?")
(def ^:dynamic ^:private *child-path* nil)

(defn- fail! [message] (implementation/refuse! message {}))

(defn- folder!
  [value]
  (cond
    (or (nil? value) (#{"" "."} value)) ""
    (and (string? value) (document/valid? "extension" "relative_path" value)) value
    :else (fail! "Use a portable project folder inside the repository.")))

(def ^:private listing-prefix "https://vis.blockether.com/extensions/")
(def ^:private repository-pattern
  #"(?:https://github\.com/)?([A-Za-z0-9][A-Za-z0-9-]{0,38})/([A-Za-z0-9_.-]{1,100})(?:/(.*))?")

(defn- repository-name
  [repo]
  (let [name (some-> repo (str/replace #"\.git$" ""))]
    (when (and (seq name) (not (#{"." ".."} name))) name)))

(defn- remote-source?
  [source]
  (or (str/starts-with? source listing-prefix)
      (str/starts-with? source "https://github.com/")
      (let [[_ _ repo suffix] (re-matches repository-pattern source)]
        ;; A bare slug is never a local path, even if a directory exists.
        (and (repository-name repo) (re-matches #"/*" (or suffix ""))))))

(defn- repository-source!
  [source subdirectory]
  (let [source (if (str/starts-with? source listing-prefix)
                 (let [^URI uri (try (URI/create source)
                                (catch IllegalArgumentException _ (fail! "Use a valid Extension Center listing URL.")))]
                   (when (or (.getRawQuery uri) (.getRawFragment uri) (re-find #"(?i)%2f" (.getRawPath uri)))
                     (fail! "Use an Extension Center listing without a query or fragment."))
                   (subs (.getPath uri) (count "/extensions/")))
                 source)
        [_ owner repo suffix] (re-matches repository-pattern source)
        repo (repository-name repo)
        folder (folder! (some-> suffix (str/replace #"/+$" "")))
        explicit (folder! subdirectory)]
    (when-not repo
      (fail! "Use a GitHub owner/repository or Extension Center listing."))
    (when (and (seq folder) (seq explicit) (not= folder explicit))
      (fail! "Name the project folder once, in the source or with --subdirectory."))
    [(str "https://github.com/" (str/lower-case owner) "/" (str/lower-case repo))
     (if (seq explicit) explicit folder)]))

(def ^:private catalog-client (delay (http/client {:connect-timeout 20000 :follow-redirects :never})))

(defn- catalog-releases!
  [repository folder]
  (let [id (subs (util/sha256-hex (str repository "\n" folder)) 0 24)
        response (try (http/get (str "https://vis.blockether.com/api/extensions/" id)
                                {:client @catalog-client :as :stream :timeout 20000 :throw false})
                      (catch Exception _ (fail! "Could not reach Extension Center.")))]
    (with-open [^InputStream in (:body response)]
      (case (long (:status response))
        200 (let [limit (* 4 1024 1024)
                  data (.readNBytes in (inc limit))]
              (when (> (alength data) limit) (fail! "Extension Center response exceeds 4 MiB."))
              (try (get (json/read-json (String. data StandardCharsets/UTF_8)) "releases")
                   (catch Exception _ (fail! "Extension Center returned invalid release data."))))
        404 (fail! "Extension Center has no approved release for this project.")
        (fail! "Could not reach Extension Center.")))))

(defn- validated-releases!
  [repository folder]
  (let [releases (catalog-releases! repository folder)]
    (when-not (and (vector? releases)
                   (every? (fn [item]
                             (let [{:strs [repository_url subdirectory revision version name prerelease]} item]
                               (and (= repository_url repository) (= (or subdirectory "") folder)
                                    (string? name) (string? revision) (re-matches sha-pattern revision)
                                    (string? version) (re-matches release-pattern version)
                                    (boolean? prerelease))))
                           releases)
                   (= (count releases) (count (set (map #(get % "version") releases)))))
      (fail! "Extension Center returned invalid release data."))
    releases))

(defn- approved-release!
  [repository folder version]
  ;; The Center sends approved stable versions first, in descending version order.
  (or (some #(when (if version (= version (get % "version")) (false? (get % "prerelease"))) %)
            (validated-releases! repository folder))
      (fail! (if version "The requested version is not approved in Extension Center."
                 "No approved stable release. Select a prerelease with --version."))))

(defn- run-command!
  "Run a host-owned command. Do not copy publisher output into errors."
  [args ^File directory environment message capture?]
  (let [builder (doto (ProcessBuilder. ^java.util.List args)
                  (.directory directory)
                  (.redirectError ProcessBuilder$Redirect/DISCARD))
        env (.environment builder)]
    (doseq [key (vec (keys env))
            :when (or (str/starts-with? key "GIT_") (str/starts-with? key "BABASHKA_"))]
      (.remove env key))
    (when *child-path* (.put env "PATH" *child-path*))
    (.putAll env environment)
    (when-not capture? (.redirectOutput builder ProcessBuilder$Redirect/DISCARD))
    (let [^Process process (try (.start builder)
                       (catch IOException _ (fail! message)))]
      (try
        (.close (.getOutputStream process))
        (when-not (and (.waitFor process 120 TimeUnit/SECONDS) (zero? (.exitValue process)))
          (fail! message))
        (when capture?
          (with-open [^InputStream in (.getInputStream process)]
            (str/trim (String. (.readNBytes in 128) StandardCharsets/UTF_8))))
        (finally (when (.isAlive process) (.destroyForcibly process)))))))

(defn- git!
  [^File directory args capture?]
  (run-command! (into ["git" "-c" (str "core.hooksPath=" (if (= File/separator "\\") "NUL" "/dev/null"))
               "-c" "credential.helper=" "-c" "credential.interactive=never"] args)
        directory
        {"GIT_CONFIG_NOSYSTEM" "1" "GIT_CONFIG_GLOBAL" (if (= File/separator "\\") "NUL" "/dev/null")
         "GIT_ALLOW_PROTOCOL" "https" "GIT_TERMINAL_PROMPT" "0" "GIT_LFS_SKIP_SMUDGE" "1"}
        "Could not fetch the GitHub commit. Check Git, the repository URL, and the connection."
        capture?))

(defn- checkout!
  [repository revision ^File directory]
  (git! directory ["init" "--quiet"] false)
  (git! directory ["fetch" "--quiet" "--depth=1" "--" repository revision] false)
  (when-not (= revision (git! directory ["rev-parse" "--verify" "FETCH_HEAD^{commit}"] true))
    (fail! "The fetched commit does not match the reviewed GitHub commit."))
  (git! directory ["checkout" "--quiet" "--detach" revision] false))

(defn- delete-tree!
  [^Path path]
  (when (Files/exists path no-follow)
    (with-open [entries (Files/walk path (make-array java.nio.file.FileVisitOption 0))]
      (doseq [^Path child (reverse (vec (iterator-seq (.iterator entries))))]
        (Files/deleteIfExists child)))))

(defn- copy-file!
  [^Path source ^Path target]
  (Files/copy source target ^"[Ljava.nio.file.CopyOption;" (into-array CopyOption [LinkOption/NOFOLLOW_LINKS])))

(defn- copy-tree!
  ([source target] (copy-tree! source target [0 0]))
  ([^Path source ^Path target size]
    (with-open [entries (Files/walk source (make-array java.nio.file.FileVisitOption 0))]
      (reduce (fn [[n bytes] ^Path path]
                (let [directory? (Files/isDirectory path no-follow)
                      _ (when-not (or directory? (Files/isRegularFile path no-follow))
                          (fail! "Babashka package files must not be links or special files."))
                      next-bytes (+ (long bytes) (if directory? 0 (Files/size path)))]
                  (when (or (>= (long n) 4096) (> next-bytes (* 64 1024 1024)))
                    (fail! "The Babashka implementation exceeds 4096 entries or 64 MiB."))
                  (let [out (.resolve target (.relativize source path))]
                    (if directory?
                      (Files/createDirectory out attributes)
                      (copy-file! path out)))
                  [(inc (long n)) next-bytes]))
              size
              (iterator-seq (.iterator entries))))))

(defn- move!
  [^Path from ^Path to]
  (Files/move from to (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING])))

(defn- babashka-executable!
  ^File []
  (let [adapter (runtime/adapter {:runtime-id "babashka"})
        ;; Admission already checked availability. The installed adapter returns its verified directory.
        directory (runtime/install! adapter nil)
        file (io/file directory (if (= File/separator "\\") "bb.exe" "bb"))]
    (when-not (.canExecute file) (fail! "The installed Babashka executable is not available."))
    file))

(defn- cache-roots
  []
  (mapv #(.toPath (.getCanonicalFile (io/file (System/getProperty "user.home") %)))
        [".m2/repository" ".gitlibs/libs"]))

(defn- vendor-classpath!
  [^Path snapshot classpath]
  (let [entries (if (str/blank? classpath) [] (distinct (str/split classpath (re-pattern (Pattern/quote File/pathSeparator)))))
        total (volatile! 0)
        roots (cache-roots)
        dependencies (.resolve snapshot "deps")]
    (when (> (count entries) 256) (fail! "The package has more than 256 classpath entries."))
    (into []
          (keep-indexed
            (fn [index entry]
              (let [source (.toPath (.getCanonicalFile (io/file entry)))]
                (cond
                  (.startsWith source snapshot)
                  (when (Files/exists source no-follow) (str source))

                  (not-any? #(.startsWith source ^Path %) roots)
                  (fail! "A Babashka dependency is outside the package or the Maven and Git caches.")

                  :else
                  (let [directory? (Files/isDirectory source no-follow)
                        target (.resolve dependencies (str index (when-not directory? ".jar")))]
                    (when-not (or directory? (and (str/ends-with? (str source) ".jar")
                                                  (Files/isRegularFile source no-follow)))
                      (fail! "A Babashka dependency is not a classpath directory or a JAR."))
                    (Files/createDirectories dependencies attributes)
                    (let [size (if directory?
                                 (second (copy-tree! source target))
                                 (let [size (Files/size source)]
                                   (when (> size (* 256 1024 1024)) (fail! "A Babashka dependency exceeds 256 MiB."))
                                   (copy-file! source target)
                                   size))]
                      (when (> (vswap! total + size) (* 256 1024 1024))
                        (fail! "The Babashka package dependencies exceed 256 MiB.")))
                    (str target))))))
          entries)))

(defn- bb-settings
  [^Path config]
  (edn/read-string (slurp (.toFile config) :encoding "UTF-8")))

(defn- prepare-babashka!
  [^Path snapshot ^Path stage]
  (let [config (.resolve snapshot "babashka/bb.edn")
        settings (bb-settings config)
        exe (babashka-executable!)
        command [(.getAbsolutePath exe) "--config" (str config)]
        cwd (.toFile (.getParent config))
        exported (.resolve stage "classpath.json")]
    (run-command! (conj command "prepare") cwd {}
                  "Babashka could not prepare the package dependencies." false)
    (run-command! (into command ["-e" (str "(do (require 'babashka.classpath 'cheshire.core)"
                                           " (spit (System/getenv \"VIS_PACKAGE_CLASSPATH_JSON\")"
                                           " (cheshire.core/generate-string (babashka.classpath/get-classpath))))")])
                  cwd {"VIS_PACKAGE_CLASSPATH_JSON" (str exported)}
                  "Babashka could not report the prepared classpath." false)
    (let [classpath (try
                      (when (and (Files/isRegularFile exported no-follow) (<= (Files/size exported) (* 256 1024)))
                        {:value (json/read-json (slurp (.toFile exported) :encoding "UTF-8"))})
                      (catch Exception _ nil))]
      (when-not (and classpath (or (nil? (:value classpath)) (string? (:value classpath))))
        (fail! "Babashka returned invalid classpath data."))
      (let [paths (vendor-classpath! snapshot (:value classpath))
            default-src (.resolve snapshot "babashka/src")
            paths (cond-> paths
                    (and (nil? (:paths settings)) (Files/isDirectory default-src no-follow)
                         (not (some #{(str default-src)} paths)))
                    (conj (str default-src)))]
        (spit (.toFile (.resolve snapshot "classpath.json"))
              (wire/json-str paths) :encoding "UTF-8")))))

(defn- ensure-directory!
  ^File [^File parent name]
  (let [file (io/file parent name)
        path (.toPath file)]
    (try (Files/createDirectory path attributes)
         (catch java.nio.file.FileAlreadyExistsException _))
    (when-not (Files/isDirectory path no-follow)
      (fail! "The extension install path must be a directory, not a link."))
    file))

(defn directory
  "Return the extension store for one install scope."
  ^File [scope]
  (case scope
    :global (config/global-extensions-dir)
    :project (io/file (workspace/cwd) ".vis" "extensions")
    (fail! "Choose the project or global install scope.")))

(defn- snapshot-data
  [^Path snapshot]
  (let [receipt (.resolve snapshot "receipt.json")]
    (when (and (Files/isDirectory snapshot no-follow)
               (Files/isRegularFile receipt no-follow)
               (<= (Files/size receipt) 16384))
      (try (let [data (json/read-json (slurp (.toFile receipt) :encoding "UTF-8"))]
             (when (and (= (str (.getFileName snapshot)) (get data "version"))
                        (= (str (.getFileName (.getParent snapshot))) (get data "name")))
               data))
           (catch Exception _ nil)))))

(defn- pointer-version
  ^Path [^Path pointer]
  (when (Files/isSymbolicLink pointer)
    (let [target (Files/readSymbolicLink pointer)]
      (when (and (= target (.getFileName target))
                 (not (#{"." ".." "current"} (str target))))
        target))))

(defn- point!
  [^Path stage ^Path destination ^Path version]
  (let [link (.resolve stage (str (.getFileName destination)))]
    (Files/createSymbolicLink link version attributes)
    (move! link destination)))

(defn- snapshot-private-path?
  [name]
  (contains? #{".git" "deps" "receipt.json" "classpath.json"} (str/lower-case name)))

(defn- classpath-source!
  ^Path [^Path root ^Path base ^String entry]
  (let [path (.toPath (io/file entry))
        error (str "Babashka classpath path " (wire/json-str entry))]
    (when (or (.getRoot path) (str/includes? entry File/pathSeparator))
      (fail! (str error " must be relative to babashka/ and inside the package root.")))
    (let [source (reduce (fn [^Path parent ^Path part]
                           (let [path (.normalize (.resolve parent part))]
                             (when-not (.startsWith path root)
                               (fail! (str error " leaves the package root.")))
                             (when (Files/isSymbolicLink path)
                               (fail! (str error " uses a symbolic link. Use a package file or directory.")))
                             path))
                         base path)
          relative (.relativize root source)]
      (when (snapshot-private-path? (str (.getName relative 0)))
        (fail! (str error " uses a reserved package path.")))
      (when-not (or (Files/isDirectory source no-follow) (Files/isRegularFile source no-follow))
        (fail! (str error " does not name a package file or directory.")))
      source)))

(defn- stage-package-paths!
  [^Path root ^Path prepared paths size]
  (let [copy-paths!
        (fn [paths]
          (reduce (fn [size ^Path path]
                    (when (.startsWith prepared path)
                      (fail! "A Babashka classpath directory contains the install directory."))
                    (let [target (.resolve prepared (.relativize root path))]
                      (Files/createDirectories (.getParent target) attributes)
                      (copy-tree! path target size)))
                  size paths))
        copied #{(.resolve root "babashka") (.resolve root "vis-extension.json")}]
    ;; Overlapping classpath and skill directories need only one copy.
    (if (some #{root} paths)
      (with-open [children (Files/list root)]
        (copy-paths! (remove #(or (copied %) (snapshot-private-path? (str (.getFileName ^Path %))))
                             (iterator-seq (.iterator children)))))
      (copy-paths! (reduce (fn [parents ^Path path]
                             (cond-> parents
                               (not-any? #(.startsWith path ^Path %) (concat copied parents)) (conj path)))
                           [] (sort-by #(.getNameCount ^Path %) paths))))))

(defn- skill-source!
  ^Path [^File project skill]
  (let [path (if (string? skill) skill (get skill "path"))
        top (first (str/split path #"/"))]
    (when (or (snapshot-private-path? top) (#{"babashka" "vis-extension.json"} (str/lower-case top)))
      (fail! "Put shared skills in a separate directory, such as skills/."))
    (.toPath (.getParentFile (implementation/regular-file! project (str path "/SKILL.md")
                                                           "A skill needs a regular SKILL.md file.")))))

(defn- stage-babashka!
  [^Path stage ^Path snapshot ^File project ^File entry receipt source]
  (let [{:keys [contract json?]} source
        prepared (.resolve stage "snapshot")
        base (.toPath (.getParentFile entry))
        root (.toPath project)]
    (Files/createDirectory prepared attributes)
    (when json?
      (io/copy (implementation/regular-file! project "vis-extension.json"
                                             "Add a regular vis-extension.json file to the project.")
               (.toFile (.resolve prepared "vis-extension.json"))))
    (let [size (copy-tree! base (.resolve prepared "babashka"))
          settings (bb-settings (.resolve prepared "babashka/bb.edn"))
          paths (:paths settings)]
      (when-not (and (map? settings)
                     (or (nil? paths) (and (sequential? paths) (every? string? paths))))
        (fail! "Use a list of path strings in Babashka bb.edn :paths."))
      (when (> (count paths) 256)
        (fail! "The package has more than 256 classpath entries."))
      (when-not (= (select-keys source [:contract :json?]) (implementation/source! (.toFile prepared)))
        (fail! "The declaration changed during install. Install the package again."))
      (stage-package-paths!
        root prepared
        (into (mapv #(classpath-source! root base %) paths)
              (map #(skill-source! project %) (get contract "skills")))
        size))
    (spit (.toFile (.resolve prepared "receipt.json")) (wire/json-str receipt) :encoding "UTF-8")
    (move! prepared snapshot)))

(defn- install-babashka!
  [^File destination {:keys [contract entry] :as source} ^File project repository folder revision
   {:keys [plan managed expected]}]
  (let [{:strs [name version]} contract
        _ (when-not (re-matches release-pattern version)
            (fail! "Use a Babashka package version such as 1.2.0 or 1.2.0rc1."))
        scope (-> destination (ensure-directory! ".runtimes") (ensure-directory! "babashka"))
        package (ensure-directory! scope name)
        package-path (.toPath package)
        current (.resolve package-path "current")
        owner (.resolve package-path ".sync-current")
        snapshot (.resolve package-path ^String version)
        receipt {"name" name "version" version "repository_url" repository
                 "subdirectory" (if repository folder "") "revision" revision
                 "source" (when-not repository (.getPath project))}
        declaration (cond-> {"source" (or repository (.getPath project))}
                      revision (assoc "revision" revision)
                      (and repository (seq folder)) (assoc "subdirectory" folder))
        saved (paths/with-claim-lock
                scope
                (fn []
                  (let [previous (pointer-version current)
                        previous-owner (pointer-version owner)
                        previous-receipt (when previous (snapshot-data (.resolve package-path previous)))
                        existing? (Files/exists snapshot no-follow)]
                    (when (and (Files/exists current no-follow) (not previous-receipt))
                      (fail! "An unmanaged current path exists. No files replaced."))
                    (when (and previous-receipt
                               (not= (select-keys receipt ["repository_url" "subdirectory" "source"])
                                     (select-keys previous-receipt ["repository_url" "subdirectory" "source"])))
                      (fail! "This name already has a different active source. Remove its link first."))
                    (when (and previous (or plan managed) (not= previous previous-owner)
                               (not= receipt previous-receipt))
                      (fail! "This active package is not owned by sync or does not match the declared source."))
                    (when (and expected (not= expected (str previous)))
                      (fail! "The installation changed. Run the command again."))
                    (when (and existing? (not= receipt (snapshot-data snapshot)))
                      (fail! "An installed name and version cannot change its source or revision."))
                    (when (and (or plan managed) (Files/exists owner no-follow) (nil? previous-owner))
                      (fail! "An unmanaged ownership path exists. No files replaced."))
                    (let [stage (Files/createTempDirectory package-path ".stage-" attributes)
                          changed? (volatile! false)
                          owner-changed? (volatile! false)
                          created? (volatile! false)]
                      (try
                        (when-not existing?
                          (stage-babashka! stage snapshot project entry receipt source)
                          (vreset! created? true)
                          ;; Prepare at the final path. Babashka can cache absolute dependency paths.
                          (prepare-babashka! snapshot stage))
                        (when (and existing? (not (Files/isRegularFile (.resolve snapshot "classpath.json") no-follow)))
                          (fail! "The installed snapshot has no prepared classpath."))
                        (when (not= previous (.getFileName snapshot))
                          (point! stage current (.getFileName snapshot))
                          (vreset! changed? true))
                        (when (and (or plan managed (and previous previous-owner (= previous previous-owner)))
                                   (not= previous-owner (.getFileName snapshot)))
                          (point! stage owner (.getFileName snapshot))
                          (vreset! owner-changed? true))
                        (when plan (config/save-extension-declaration! plan name declaration))
                        (catch Throwable t
                          (when @owner-changed?
                            (if previous-owner (point! stage owner previous-owner) (Files/deleteIfExists owner)))
                          (when @changed?
                            (if previous (point! stage current previous) (Files/deleteIfExists current)))
                          (when @created? (delete-tree! snapshot))
                          (throw t))
                        (finally (delete-tree! stage)))))))]
    (cond-> {"name" name "version" version "repository" (some-> repository (subs (count "https://github.com/")))
             "subdirectory" folder "revision" revision "path" (str snapshot) "mode" (if repository "github" "source")
             "next" "Start Vis or reload to load the Babashka extension."}
      saved (assoc "saved_config" saved))))

(defn- project!
  ^File [^File directory folder]
  (let [base (.getCanonicalFile directory)
        project (.getCanonicalFile (if (seq folder) (io/file base folder) base))]
    (when-not (and (.isDirectory project) (.startsWith (.toPath project) (.toPath base)))
      (fail! "The selected project folder must be inside the source."))
    project))

(defn check-runtime!
  "Refuse a runtime that cannot prepare extension packages."
  [runtime]
  (implementation/check-runtime! runtime)
  (when-not (#{"python" "babashka"} runtime) (fail! "Use the python or babashka runtime.")))

(defn install!
  "Install one runtime's implementation. Scope is :project or :global."
  [{:keys [source scope runtime trust subdirectory revision version save managed expected expected-name expected-version]
    override-directory :directory}]
  (when-not (= true trust) (fail! "Review the source and pass --trust to install."))
  (check-runtime! runtime)
  (when (and revision (not (and (string? revision) (re-matches sha-pattern revision))))
    (fail! "Use a full lowercase Git commit SHA."))
  (when (and revision version) (fail! "Choose --revision or --version, not both."))
  (when-not (and (string? source) (not (str/blank? source))) (fail! "Give an extension source."))
  (let [destination (.getCanonicalFile (io/file (or override-directory (directory scope))))
        local (when-not (remote-source? source)
                (let [input (.getCanonicalFile (io/file (paths/expand-home source)))]
                  (cond (.isDirectory input) input
                        (and (.isFile input) (#{"vis-extension.json" "pyproject.toml"} (.getName input)))
                        (.getParentFile input))))
        [repository folder] (if local [nil (folder! subdirectory)] (repository-source! source subdirectory))
        _ (when (and local (or revision version)) (fail! "Select a revision or version only for GitHub sources."))
        release (when (and repository (not revision)) (approved-release! repository folder version))
        commit (or revision (get release "revision"))
        plan (when (and (= runtime "babashka") save) (config/prepare-extension-save {:project (= scope :project)}))
        temporary (when repository (Files/createTempDirectory "vis-extension-" attributes))]
    (try
      (let [project (if local
                      (project! local folder)
                      (let [checkout (.toFile ^Path temporary)]
                        (checkout! repository commit checkout)
                        (project! checkout folder)))
            selected (implementation/select! project runtime)]
        (when (and expected-name (not= expected-name (get-in selected [:contract "name"])))
          (fail! "The package contract does not match the installed or configured name."))
        (when (and expected-version (not= expected-version (get-in selected [:contract "version"])))
          (fail! "The package contract does not match the approved version."))
        (when (and release (not= (select-keys release ["name" "version"])
                                 (select-keys (:contract selected) ["name" "version"])))
          (fail! "The package contract does not match the reviewed release."))
        (case runtime
          "python" (python/install-package! (or repository (.getPath project))
                                            {:directory (.getPath destination) :trust true :save save
                                             :project (= scope :project) :revision commit
                                             :subdirectory (if repository folder "")})
          "babashka" (do (package-store/prepare-directory! destination)
                         (install-babashka! destination selected project repository folder commit
                                            {:plan plan :managed managed :expected expected}))))
      (finally (when temporary (delete-tree! temporary))))))

(defn- babashka-store
  ^File [^File destination]
  (let [runtimes (io/file destination ".runtimes")
        store (io/file runtimes "babashka")]
    (when (and (Files/isDirectory (.toPath runtimes) no-follow)
               (Files/isDirectory (.toPath store) no-follow))
      store)))

(defn- installed-package
  [runtime ^File container]
  (let [name (.getName container)
        folder (.toPath container)
        current (.resolve folder "current")]
    (when (and (re-matches @name-pattern name) (Files/isDirectory folder no-follow))
      (when-let [version (pointer-version current)]
        (let [^Path snapshot (.resolve folder ^Path version)
              receipt (snapshot-data snapshot)
              babashka? (= "babashka" runtime)]
          (when (if babashka? receipt (.isFile (io/file (.toFile snapshot) "extension.py")))
            (merge {"name" name "version" (str version)} receipt
                   {"path" (str snapshot) "mode" (if (get receipt "repository_url") "github" "source")}
                   (when babashka?
                     {"managed" (= version (pointer-version (.resolve folder ".sync-current")))}))))))))

(defn installed
  "List active package pointers in the selected store. Do not load either implementation."
  [runtime ^File destination]
  (let [destination (.getCanonicalFile destination)
        store (if (= "babashka" runtime) (babashka-store destination) destination)]
    (->> (some-> store .listFiles)
         (keep #(installed-package runtime %))
         (sort-by #(get % "name"))
         vec)))

(defn- active-babashka
  [^File destination source subdirectory]
  (let [rows (installed "babashka" destination)
        matches (if (re-matches @name-pattern source)
                  (filter #(= source (get % "name")) rows)
                  (let [[repository folder] (repository-source! source subdirectory)]
                    (filter #(and (= repository (get % "repository_url"))
                                  (or (and (empty? folder) (nil? subdirectory))
                                      (= folder (get % "subdirectory")))) rows)))]
    (case (count matches)
      0 nil
      1 (first matches)
      (fail! "Several Babashka packages match. Give the installed name or project folder."))))

(defn- release-key
  [version]
  (let [[_ major minor patch stage number] (re-matches release-pattern version)]
    [(parse-long major) (parse-long minor) (parse-long patch)
     ({"a" 0 "b" 1 "rc" 2 nil 3} stage) (if number (parse-long number) 0)]))

(defn versions-babashka
  [source {:keys [directory subdirectory]}]
  (let [[repository folder] (repository-source! source subdirectory)
        active (active-babashka directory source subdirectory)
        releases (validated-releases! repository (or (get active "subdirectory") folder))
        latest (some #(when (false? (get % "prerelease")) (get % "version")) releases)
        current (get active "version")]
    {"releases" releases "latest" latest "installed" current
     "update_available" (boolean (and current latest (pos? (compare (release-key latest) (release-key current)))))}))

(defn change-babashka!
  "Change a Babashka pointer to a reviewed version. Do not write declarations."
  [action source {:keys [directory scope trust version subdirectory]}]
  (when-not (= true trust) (fail! "Review the source and pass --trust to change the installation."))
  (let [{:strs [name repository_url revision] current "version" folder "subdirectory" :as installed}
        (or (active-babashka directory source subdirectory)
            (fail! "No active Babashka installation matches this extension."))]
    (when-not repository_url (fail! "Local Babashka sources do not have approved releases."))
    (when (and (= action :rollback) (nil? version))
      (fail! "Select an older approved Babashka release with --version."))
    (let [release (approved-release! repository_url folder version)
          target (get release "version")
          order (compare (release-key target) (release-key current))]
      (when (and (= action :rollback) (not (neg? order)))
        (fail! "Select an approved release older than the active version."))
      (when (and (= action :update) version (neg? order))
        (fail! "Use extension rollback to select an older version."))
      (if (and (= action :update) (not (pos? order)))
        (do (when (and (= target current) (not= revision (get release "revision")))
              (fail! "A published version cannot change its approved commit."))
            (assoc installed "repository" (subs repository_url (count "https://github.com/"))
                   "next" "No newer approved release. No files replaced."))
        (install! {:source repository_url :scope scope :runtime "babashka" :directory directory
                   :trust trust :subdirectory folder :revision (get release "revision")
                   :expected current :expected-name name :expected-version target})))))

(defn- unlink-babashka!
  [^File store name prune?]
  (when store
    (paths/with-claim-lock
      store
      (fn []
        (let [container (io/file store name)
              current (.toPath (io/file container "current"))
              owner (.toPath (io/file container ".sync-current"))]
          (when-let [installed (installed-package "babashka" container)]
            (when (or (not prune?) (get installed "managed"))
              (Files/delete current)
              (when (Files/isSymbolicLink owner) (Files/delete owner))
              (assoc installed "next" "The active link was removed. Its source is unchanged."))))))))

(defn remove-babashka!
  "Unlink an active Babashka package without deleting its snapshots or declaration."
  [name ^File destination]
  (when-not (and (string? name) (re-matches @name-pattern name)) (fail! "Use the installed extension name."))
  (or (unlink-babashka! (babashka-store (.getCanonicalFile destination)) name false)
      (fail! "No active Babashka installation matches this extension.")))

(defn- reusable?
  [{:strs [source subdirectory revision version]} active refresh]
  (let [local (.getCanonicalFile (io/file (paths/expand-home source)))
        version (when-not (= "latest" version) version)]
    (and active
         (if (.exists local)
           (and (not refresh) (nil? (get active "repository_url"))
                (= (.getCanonicalPath (io/file (if (.isFile local) (.getParentFile local) local)
                                               (or subdirectory "")))
                   (get active "source")))
           (let [[repository folder] (repository-source! source subdirectory)]
             (and (= repository (get active "repository_url")) (= folder (get active "subdirectory"))
                  (cond revision (= revision (get active "revision"))
                        version (= version (get active "version"))
                        :else (not refresh))))))))

(defn- sync-babashka-package!
  [directory scope name {:strs [source subdirectory revision version] :as spec} active
   {:keys [trust refresh dry-run]}]
  (let [row {"scope" scope "name" name}
        version (when-not (= "latest" version) version)]
    (try
      (cond
        (and (get active "managed") (reusable? spec active refresh))
        (assoc row "status" "current" "version" (get active "version"))

        dry-run (assoc row "status" (if active "would-update" "would-install"))

        :else (-> (install! {:source source :subdirectory subdirectory :revision revision :version version
                             :runtime "babashka" :scope (keyword scope) :directory directory :trust trust
                             :managed true :expected-name name :expected (get active "version" "")})
                  (select-keys ["version"])
                  (merge row {"status" "installed"})))
      (catch Exception e
        (assoc row "status" "failed" "error" (if (:vis/user-error (ex-data e)) (ex-message e)
                                               "Could not prepare the Babashka package."))))))

(defn sync-babashka!
  "Reconcile one runtime from the shared YAML declarations. Leave other pointers and old snapshots unchanged."
  [{:keys [trust project global prune dry-run] :as opts}]
  (check-runtime! "babashka")
  (when (and project global) (fail! "Choose --project or --global, not both."))
  (when-not (or dry-run (= true trust)) (fail! "Review the declared sources and pass --trust to sync."))
  (into []
        (mapcat
          (fn [{:keys [scope directory packages]}]
            (let [destination (.getCanonicalFile (io/file directory))
                  store (babashka-store destination)
                  active (into {} (map (juxt #(get % "name") identity)) (installed "babashka" destination))]
              (concat
                (map (fn [[name spec]] (sync-babashka-package! destination scope name spec (get active name) opts))
                     (sort-by key packages))
                (when prune
                  (for [[name row] (sort-by key active)
                        :when (and (get row "managed") (not (contains? packages name)))
                        :when (or dry-run (unlink-babashka! store name true))]
                    {"scope" scope "name" name "status" (if dry-run "would-prune" "pruned")}))))))
        (cond->> (config/extension-package-scopes)
          project (filter #(= "project" (:scope %)))
          global (filter #(= "global" (:scope %))))))
