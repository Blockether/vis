(ns com.blockether.vis.internal.extension.install
  "Prepare one package implementation for the gateway's selected runtime."
  (:require [babashka.http-client :as http]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.extensions :as python]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File IOException InputStream]
           [java.net URI]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent TimeUnit]
           [java.lang ProcessBuilder$Redirect]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private attributes (make-array FileAttribute 0))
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

(defn- repository-source!
  [source subdirectory]
  (let [source (if (str/starts-with? source "https://vis.blockether.com/extensions/")
                 (let [^URI uri (try (URI/create source)
                                (catch IllegalArgumentException _ (fail! "Use a valid Extension Center listing URL.")))]
                   (when (or (.getRawQuery uri) (.getRawFragment uri) (re-find #"(?i)%2f" (.getRawPath uri)))
                     (fail! "Use an Extension Center listing without a query or fragment."))
                   (subs (.getPath uri) (count "/extensions/")))
                 source)
        [_ owner repo suffix] (re-matches #"(?:https://github\.com/)?([A-Za-z0-9][A-Za-z0-9-]{0,38})/([A-Za-z0-9_.-]{1,100})(?:/(.*))?" source)
        repo (some-> repo (str/replace #"\.git$" ""))
        folder (folder! (some-> suffix (str/replace #"/+$" "")))
        explicit (folder! subdirectory)]
    (when-not (and owner (seq repo) (not (#{"." ".."} repo)))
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

(defn- approved-release!
  [repository folder version]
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
    ;; The Center sends approved stable versions first, in descending version order.
    (or (some #(when (if version (= version (get % "version")) (false? (get % "prerelease"))) %) releases)
        (fail! (if version "The requested version is not approved in Extension Center."
                   "No approved stable release. Select a prerelease with --version.")))))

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
  [^Path source ^Path target]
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
            [0 0]
            (iterator-seq (.iterator entries)))))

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

(defn- prepare-babashka!
  [^File config]
  (let [exe (babashka-executable!)]
    (run-command! [(.getAbsolutePath exe) "--config" (.getAbsolutePath config) "prepare"]
          (.getParentFile config) {} "Babashka could not prepare the package dependencies." false)))

(defn- ensure-directory!
  ^File [^File parent name]
  (let [file (io/file parent name)
        path (.toPath file)]
    (try (Files/createDirectory path attributes)
         (catch java.nio.file.FileAlreadyExistsException _))
    (when-not (Files/isDirectory path no-follow)
      (fail! "The extension install path must be a directory, not a link."))
    file))

(defn- install-babashka!
  [^File destination {:keys [contract entry]} ^File project repository folder revision]
  (let [{:strs [name version]} contract
        _ (when-not (re-matches release-pattern version)
            (fail! "Use a Babashka package version such as 1.2.0 or 1.2.0rc1."))
        scope (-> destination (ensure-directory! ".runtimes") (ensure-directory! "babashka"))
        package (ensure-directory! scope name)
        package-path (.toPath package)
        current (.resolve package-path "current")
        snapshot (.resolve package-path ^String version)
        contract-file (io/file project "vis-extension.json")]
    (paths/with-claim-lock
      scope
      (fn []
        (when (and (Files/exists current no-follow) (not (Files/isSymbolicLink current)))
          (fail! "An unmanaged current path exists. No files replaced."))
        (when (Files/exists snapshot no-follow)
          (fail! "This Babashka package version is already installed. No files replaced."))
        (let [stage (Files/createTempDirectory package-path ".stage-" attributes)
              prepared (.resolve stage "snapshot")
              pointer (.resolve stage "current")]
          (try
            (Files/createDirectory prepared attributes)
            (copy-file! (.toPath contract-file) (.resolve prepared "vis-extension.json"))
            (copy-tree! (.toPath (.getParentFile ^File entry)) (.resolve prepared "babashka"))
            (doseq [skill (get contract "skills")
                    :let [path (if (string? skill) skill (get skill "path"))]]
              (when (or (= "babashka" path) (str/starts-with? path "babashka/"))
                (fail! "Put shared skills outside the babashka directory."))
              (let [skill-file (implementation/regular-file! project (str path "/SKILL.md") "A skill needs a regular SKILL.md file.")
                    target (.resolve prepared ^String path)]
                (Files/createDirectories (.getParent target) attributes)
                (copy-tree! (.toPath (.getParentFile skill-file)) target)))
            (spit (.toFile (.resolve prepared "receipt.json"))
                  (wire/json-str {"name" name "version" version "repository_url" repository
                                  "subdirectory" folder "revision" revision}) :encoding "UTF-8")
            (move! prepared snapshot)
            (try
              ;; Prepare at the final path. Babashka can cache absolute dependency paths.
              (prepare-babashka! (io/file (.toFile snapshot) "babashka" "bb.edn"))
              (Files/createSymbolicLink pointer (.getFileName snapshot) attributes)
              (move! pointer current)
              (catch Throwable t (delete-tree! snapshot) (throw t)))
            (finally (delete-tree! stage))))))
    {"name" name "version" version "repository" (some-> repository (subs (count "https://github.com/")))
     "subdirectory" folder "revision" revision "path" (str snapshot) "mode" (if repository "github" "source")
     "next" "Start Vis or reload to load the Babashka extension."}))

(defn- project!
  ^File [^File directory folder]
  (let [base (.getCanonicalFile directory)
        project (.getCanonicalFile (if (seq folder) (io/file base folder) base))]
    (when-not (and (.isDirectory project) (.startsWith (.toPath project) (.toPath base)))
      (fail! "The selected project folder must be inside the source."))
    project))

(defn install!
  "Install one runtime's implementation. Scope is :project or :global."
  [{:keys [source scope runtime trust subdirectory revision version save directory]}]
  (when-not (= true trust) (fail! "Review the source and pass --trust to install."))
  (implementation/check-runtime! runtime)
  (when-not (#{"python" "babashka"} runtime) (fail! "Use the python or babashka runtime."))
  (when (and (= runtime "babashka") save) (fail! "Babashka install does not yet support --save."))
  (when (and revision (not (and (string? revision) (re-matches sha-pattern revision))))
    (fail! "Use a full lowercase Git commit SHA."))
  (when (and revision version) (fail! "Choose --revision or --version, not both."))
  (when-not (and (string? source) (not (str/blank? source))) (fail! "Give an extension source."))
  (let [input (.getCanonicalFile (io/file (paths/expand-home source)))
        directory (.getCanonicalFile (io/file (or directory
                                                  (io/file (case scope
                                                             :global (paths/vis-home)
                                                             :project (io/file (System/getProperty "user.dir") ".vis")
                                                             (fail! "Choose the project or global install scope."))
                                                           "extensions"))))
        local (cond (.isDirectory input) input
                    (and (.isFile input) (#{"vis-extension.json" "pyproject.toml"} (.getName input)))
                    (.getParentFile input))
        [repository folder] (if local [nil (folder! subdirectory)] (repository-source! source subdirectory))
        _ (when (and local (or revision version)) (fail! "Select a revision or version only for GitHub sources."))
        release (when (and repository (not revision)) (approved-release! repository folder version))
        commit (or revision (get release "revision"))
        temporary (when repository (Files/createTempDirectory "vis-extension-" attributes))]
    (try
      (let [project (if local
                      (project! local folder)
                      (let [checkout (.toFile ^Path temporary)]
                        (checkout! repository commit checkout)
                        (project! checkout folder)))
            selected (implementation/select! project runtime)]
        (when (and release (not= (select-keys release ["name" "version"])
                                 (select-keys (:contract selected) ["name" "version"])))
          (fail! "The package contract does not match the reviewed release."))
        (case runtime
          "python" (python/install-package! (or repository (.getPath project))
                                            {:directory (.getPath directory) :trust true :save save
                                             :project (= scope :project) :revision commit
                                             :subdirectory (if repository folder "")})
          "babashka" (do (Files/createDirectories (.toPath directory) attributes)
                         (install-babashka! directory selected project repository folder commit))))
      (finally (when temporary (delete-tree! temporary))))))
