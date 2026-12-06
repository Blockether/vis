(ns com.blockether.vis.internal.extension.install
  "Prepare one package implementation for the gateway's selected runtime."
  (:require [babashka.http-client :as http]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.extension-ids :as ids]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.extension.artifact :as artifact]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.legacy-store :as legacy-store]
            [com.blockether.vis.internal.extension.package-store :as package-store]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace])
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
                               (and (string? repository_url)
                                    (= (str/lower-case repository_url) repository)
                                    (= (or subdirectory "") folder)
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
    ;; This command runs Git, not a package tool. Apply Git's own overrides below.
    (doseq [key (vec (keys env))
            :when (str/starts-with? key "GIT_")]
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
  ([source target size] (copy-tree! source target size (* 64 1024 1024)))
  ([^Path source ^Path target size max-bytes]
    (with-open [entries (Files/walk source (make-array java.nio.file.FileVisitOption 0))]
      (reduce (fn [[n bytes] ^Path path]
                (let [directory? (Files/isDirectory path no-follow)
                      _ (when-not (or directory? (Files/isRegularFile path no-follow))
                          (fail! "Package files must not be links or special files."))
                      next-bytes (+ (long bytes) (if directory? 0 (Files/size path)))]
                  (when (or (>= (long n) 4096) (> next-bytes (long max-bytes)))
                    (fail! "The package files exceed the entry or size limit."))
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

(defn- runtime-package!
  [id]
  (or (packages/descriptor id)
      (fail! "Install the runtime package first.")))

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
  (when (and (Files/exists destination no-follow) (nil? (pointer-version destination)))
    (fail! "An unmanaged package pointer exists. No files replaced."))
  (if version
    (let [link (.resolve stage (str (.getFileName destination)))]
      (Files/deleteIfExists link)
      (Files/createSymbolicLink link version attributes)
      (move! link destination))
    (Files/deleteIfExists destination)))

(def ^:private host-paths #{".git" "receipt.json" "prepared.json"})

(defn- snapshot-private-path?
  [name]
  (contains? (into host-paths ["deps" "classpath.json"]) (str/lower-case name)))

(defn- confined-source!
  ^Path [^Path root ^String entry reserved?]
  (when-not (and (document/valid? "runtime-package" "relative_path" entry) (not= "." entry))
    (fail! "Use a relative path inside the package."))
  (let [path (.normalize (.toPath (io/file entry)))]
    (when (or (str/blank? (str path)) (reserved? (str (.getName path 0))))
      (fail! "The package tool selected a reserved path."))
    (let [^Path source (reduce (fn [^Path parent ^Path part]
                           (let [child (.resolve parent part)]
                             (when (Files/isSymbolicLink child)
                               (fail! "The package path uses a symbolic link."))
                             child))
                         root path)]
      (when-not (and (.startsWith source root)
                     (or (Files/isDirectory source no-follow) (Files/isRegularFile source no-follow)))
        (fail! "The package path must name a file or directory inside the package."))
      source)))

(defn- stage-package-paths!
  [^Path root ^Path destination paths copied max-bytes initial-size]
  (let [selected (reduce (fn [parents ^Path path]
                           (cond-> parents
                             (not-any? #(.startsWith path ^Path %) (concat copied parents)) (conj path)))
                         [] (sort-by #(.getNameCount ^Path %) paths))]
    (reduce (fn [size ^Path path]
              (when (.startsWith destination path)
                (fail! "A package path contains the install directory."))
              (let [target (.resolve destination (.relativize root path))]
                (Files/createDirectories (.getParent target) attributes)
                (copy-tree! path target size max-bytes)))
            initial-size selected)))

(defn- skill-source!
  ^Path [^File project ^Path runtime-root skill]
  (let [path (if (string? skill) skill (get skill "path"))
        top (str/lower-case (first (str/split path #"/")))]
    (when (or (snapshot-private-path? top)
              (= "vis-extension.json" top)
              (= (str/lower-case (str (.getFileName runtime-root))) top))
      (fail! "Put shared skills in a separate directory, such as skills/."))
    (.toPath (.getParentFile (implementation/regular-file! project (str path "/SKILL.md")
                                                           "A skill needs a regular SKILL.md file.")))))

(defn- package-tool!
  [id operation request options]
  (let [reply (packages/tool! id operation request options)]
    (when-not (document/valid? "runtime-protocol" (str (name operation) "_reply") reply)
      (fail! "The package tool returned an invalid reply."))
    reply))

(defn- stage-package!
  [id ^Path stage ^File project ^File entry receipt contract request]
  (let [prepared (.resolve stage "snapshot")
        base (.toPath (.getParentFile entry))
        root (.toPath project)
        manifest (.resolve root "vis-extension.json")
        reply (package-tool! id :files (assoc request "root" (str root)) {:read [root]})
        files (mapv #(confined-source! root % snapshot-private-path?) (get reply "paths"))]
    (Files/createDirectory prepared attributes)
    (copy-file! (.toPath (implementation/regular-file! project "vis-extension.json"
                                                       "Add a regular vis-extension.json file to the project."))
                (.resolve prepared "vis-extension.json"))
    (stage-package-paths! root prepared
                          (into files (map #(skill-source! project base %) (get contract "skills")))
                          #{manifest} (* 64 1024 1024) [0 0])
    (when-not (= contract (implementation/read-source! (.toFile prepared)))
      (fail! "The declaration changed during install. Install the package again."))
    (spit (.toFile (.resolve prepared "receipt.json")) (wire/json-str receipt) :encoding "UTF-8")
    prepared))

(defn- prepare-package!
  [id descriptor ^Path snapshot ^Path stage request review]
  (let [limits
        (config/extension-artifact-limits)

        out
        (Files/createDirectory (.resolve stage "out") attributes)

        cache
        (Files/createDirectory (.resolve stage "cache") attributes)

        reply
        (package-tool! id
                       :prepare
                       (assoc request
                         "snapshot" (str snapshot)
                         "out_dir" (str out)
                         "cache_dir" (str cache))
                       {:read [snapshot]
                        :write [out cache]
                        :trusted? (true? (get review "trust"))
                        :network (some-> (get-in descriptor ["sandbox" "network" "prepare"])
                                         keyword)})

        payload
        (wire/json-str (get reply "prepared"))

        reserve?
        #(contains? host-paths (str/lower-case %))

        artifacts
        (mapv #(confined-source! out % reserve?) (get reply "artifacts"))]

    (when (> (alength (.getBytes payload StandardCharsets/UTF_8)) (* 64 1024))
      (fail! "The prepared package data exceeds 64 KiB."))
    (let [dropped
          (get reply "dropped_files" [])

          measure
          (artifact/stage! out snapshot artifacts limits)]

      (spit (.toFile (.resolve snapshot "prepared.json")) payload :encoding "UTF-8")
      (when (or (seq artifacts) (seq dropped)) (assoc measure "dropped_files" dropped)))))

(defn- install-scope
  ^File [^Path package-path]
  (-> package-path .getParent .getParent .getParent .toFile))

(defn- recover-transaction!
  "Finish a stopped publication, or discard the new approval if the pointer did not move.
   The caller holds the store claim lock."
  [id ^Path package-path]
  (let [stage
        (.resolve package-path ".transaction")

        journal
        (.resolve stage "journal.json")]

    (when (Files/exists stage no-follow)
      (when-not (Files/isDirectory stage no-follow)
        (fail! "The package transaction path is not a directory."))
      (when (Files/exists journal no-follow)
        (when-not (and (Files/isRegularFile journal no-follow) (<= (Files/size journal) 4096))
          (fail! "The package transaction journal is invalid."))
        (let [{:keys [previous next owner created migration runtime-version runtime-digest]}
              (json/read-json (slurp (.toFile journal) :encoding "UTF-8") :key-fn keyword)

              descriptor
              {"version" runtime-version :digest runtime-digest}

              current-link
              (.resolve package-path "current")

              current
              (some-> (pointer-version current-link)
                      str)

              owner-link
              (.resolve package-path ".sync-current")]

          (when (and (nil? current) (Files/exists current-link no-follow))
            (fail! "An unmanaged current path exists. No files replaced."))
          (when-not (every? #(or (nil? %) (and (string? %) (re-matches release-pattern %)))
                            [previous next owner])
            (fail! "The package transaction contains an invalid version."))
          (when (and migration (or previous (not created) (nil? next)))
            (fail! "The package migration journal is invalid."))
          (cond (and migration (= current next)
                     (not (legacy-store/migration (install-scope package-path)
                                                  (str (.getFileName package-path)))))
                (do (point! stage current-link nil)
                    (point! stage owner-link nil)
                    (let [snapshot (.resolve package-path ^String next)]
                      (Files/deleteIfExists (approval/receipt-path id descriptor snapshot))
                      (delete-tree! snapshot)))
                (= current next)
                (do (when (not= owner
                                (some-> (pointer-version owner-link)
                                        str))
                      (point! stage
                              owner-link
                              (some-> owner
                                      (io/file)
                                      .toPath)))
                    (when (and previous (not= previous next))
                      (approval/retire! id (.resolve package-path ^String previous))))
                (= current previous) (when next
                                       (let [snapshot (.resolve package-path ^String next)]
                                         (Files/deleteIfExists
                                           (approval/receipt-path id descriptor snapshot))
                                         (when created (delete-tree! snapshot))))
                :else (fail!
                        "The active package changed during a transaction. No files replaced."))))
      (delete-tree! stage))))

(defn- package-transaction!
  [id descriptor ^Path package-path next next-owner created? prepare! save! migration?]
  (let [current
        (.resolve package-path "current")

        owner
        (.resolve package-path ".sync-current")

        previous
        (pointer-version current)

        previous-owner
        (pointer-version owner)

        stage
        (Files/createDirectory (.resolve package-path ".transaction") attributes)

        previous-snapshot
        (when (and previous (not= previous next)) (.resolve package-path previous))

        journal
        (.resolve stage "journal.json")

        recorded
        (volatile! nil)

        retired
        (volatile! nil)]

    (try (let [draft (.resolve stage "draft.json")]
           (spit (.toFile draft)
                 (wire/json-str {"previous" (some-> previous
                                                    str)
                                 "next" (some-> next
                                                str)
                                 "owner" (some-> next-owner
                                                 str)
                                 "created" created?
                                 "migration" (boolean migration?)
                                 "runtime-version" (get descriptor "version")
                                 "runtime-digest" (:digest descriptor)})
                 :encoding
                 "UTF-8")
           (move! draft journal))
         (when prepare! (vreset! recorded (prepare! stage)))
         (when (not= previous next) (point! stage current next))
         (when (not= previous-owner next-owner) (point! stage owner next-owner))
         (when previous-snapshot
           (vreset! retired (approval/retire! id previous-snapshot)))
         (when save! (save!))
         (catch Throwable t
           (try (approval/restore! @retired)
                (when (not= previous-owner (pointer-version owner))
                  (point! stage owner previous-owner))
                (when (not= previous (pointer-version current)) (point! stage current previous))
                (when-let [^Path path @recorded]
                  (Files/deleteIfExists path))
                (when created? (delete-tree! (.resolve package-path ^Path next)))
                (delete-tree! stage)
                (catch Throwable rollback-error (.addSuppressed t rollback-error)))
           (throw t)))
    (delete-tree! stage)))

(defn- check-legacy-files!
  [^Path staged ^Path old]
  (with-open [files (Files/walk staged (make-array java.nio.file.FileVisitOption 0))]
    (doseq [^Path file (iterator-seq (.iterator files))
            :let [relative (.relativize staged file)]
            :when (and (Files/isRegularFile file no-follow) (not= "receipt.json" (str relative)))]
      (let [source (.resolve old relative)]
        (when-not (and (Files/isRegularFile source no-follow)
                       (= source (.toRealPath source (make-array LinkOption 0)))
                       (= (Files/size file) (Files/size source))
                       (= (Files/isExecutable file) (Files/isExecutable source))
                       (= -1 (Files/mismatch file source)))
          (fail! "The installed files differ from the exact source. No legacy files changed."))))))

(defn- check-legacy-bind!
  [id snapshot contract]
  (let [pool (worker/pool)]
    (try (let [entry (worker/register! pool {:scope [::migration]
                                            :package-root snapshot
                                            :runtime-id id
                                            :approved-install? true})
               bound (set (get @(:binding entry) "bound"))]
           (when-not (every? bound (ids/callbacks contract))
             (fail! "The package worker did not bind every declared callback.")))
         (finally (worker/close! pool)))))

(defn- prepare-install!
  [id descriptor ^Path snapshot ^Path stage existing? project entry receipt
   {:keys [contract implementation]} revision trusted? review-artifact! reviewed-details legacy]
  (let [request
        {"implementation" implementation}

        inspect
        (package-tool! id
                       :inspect
                       (assoc request
                         "root" (str project)
                         "declaration" contract)
                       {:read [project]})]

    (when-let [problems (seq (get inspect "problems"))]
      (fail! (str/join "\n" problems)))
    (let
      [staged
       (stage-package! id stage project entry receipt contract request)

       _ (when legacy
           (when-not (Files/isRegularFile (.resolve ^Path staged
                                                    (.relativize (.toPath ^File project) (.toPath ^File entry)))
                                           no-follow)
             (fail! "The package tool omitted the legacy entry."))
           (check-legacy-files! staged (:snapshot legacy)))

       review
       (cond-> (approval/review! id descriptor snapshot staged contract revision trusted?)
         legacy (assoc "legacy_migration" true))

       frozen
       (when existing? (approval/frozen-preparation id descriptor snapshot))

       [digest artifact]
       (if (and frozen (= (get frozen "reviewed_digest") (get review "reviewed_digest")))
         [(get frozen "snapshot_digest") (get frozen "prepared_artifact")]
         (let [prepared
               (if existing? staged (move! staged snapshot))

               artifact
               (prepare-package! id descriptor prepared stage request review)

               digest
               (approval/digest! prepared artifact)]

           (when (and existing? (not= digest (approval/digest! snapshot artifact)))
             (fail!
               "The installed snapshot differs from the reviewed package. Install an approved new version."))
           [digest artifact]))

       review
       (cond-> review
         artifact
         (assoc "prepared_artifact" artifact))]

      (when legacy (check-legacy-bind! id (.toFile snapshot) contract))
      (when-not (= descriptor (packages/descriptor id))
        (fail! "The runtime package changed during install. Install again."))
      (when (and artifact review-artifact!) (review-artifact! artifact))
      (vreset! reviewed-details (select-keys review ["executables" "prepared_artifact"]))
      (approval/record! review digest))))

(defn- install-runtime-package!
  [id ^File destination {:keys [contract entry] :as source} ^File project repository folder revision
   {:keys [plan managed expected trusted? review-artifact! legacy]}]
  (let [{:strs [name version]}
        contract

        _
        (when-not (re-matches release-pattern version)
          (fail! "Use a package version such as 1.2.0 or 1.2.0rc1."))

        scope
        (-> destination
            (ensure-directory! ".runtimes")
            (ensure-directory! id))

        package
        (ensure-directory! scope name)

        package-path
        (.toPath package)

        current
        (.resolve package-path "current")

        owner
        (.resolve package-path ".sync-current")

        snapshot
        (.resolve package-path ^String version)

        receipt
        {"name" name
         "version" version
         "repository_url" repository
         "subdirectory" (if repository folder "")
         "revision" revision
         "source" (when-not repository (.getPath project))}

        declaration
        (cond-> {"source" (or repository (.getPath project))}
          revision
          (assoc "revision" revision)

          (and repository (seq folder))
          (assoc "subdirectory" folder))

        descriptor
        (runtime-package! id)

        reviewed-details
        (volatile! nil)

        saved-config
        (volatile! nil)

        saved
        (when plan
          #(vreset! saved-config (config/save-extension-declaration! plan name declaration)))]

    (paths/with-claim-lock
      scope
      (fn []
        (recover-transaction! id package-path)
        (let [previous
              (pointer-version current)

              previous-owner
              (pointer-version owner)

              previous-receipt
              (when previous (snapshot-data (.resolve package-path previous)))

              next
              (.getFileName snapshot)

              existing?
              (Files/exists snapshot no-follow)

              managed?
              (or plan managed)

              next-owner
              (if (or managed? (and previous (= previous previous-owner))) next previous-owner)]

          (when (and legacy (or previous previous-owner existing?))
            (fail! "A package install already uses this name or version. Remove the conflict before migration."))
          (when (and (Files/exists current no-follow) (not previous-receipt))
            (fail! "An unmanaged current path exists. No files replaced."))
          (when (and previous-receipt
                     (not= (select-keys receipt ["repository_url" "subdirectory" "source"])
                           (select-keys previous-receipt
                                        ["repository_url" "subdirectory" "source"])))
            (fail! "This name already has a different active source. Remove its link first."))
          (when
            (and previous managed? (not= previous previous-owner) (not= receipt previous-receipt))
            (fail!
              "This active package is not owned by sync or does not match the declared source."))
          (when (and expected (not= expected (str previous)))
            (fail! "The installation changed. Run the command again."))
          (when (and existing? (not= receipt (snapshot-data snapshot)))
            (fail! "An installed name and version cannot change its source or revision."))
          (when (and managed? (Files/exists owner no-follow) (nil? previous-owner))
            (fail! "An unmanaged ownership path exists. No files replaced."))
          (let [approved
                (when (= previous next) (approval/receipt id descriptor snapshot))

                renewed
                (when approved
                  (let [installed (:contract (implementation/select! (.toFile snapshot) id))]
                    (when (or (seq (get installed "executables"))
                              (approval/workspace-request installed))
                      (approval/review-grants! approved installed))))]

            (package-transaction!
              id
              descriptor
              package-path
              next
              next-owner
              (not existing?)
              (when-not approved
                #(prepare-install! id
                                   descriptor
                                   snapshot
                                   %
                                   existing?
                                   project
                                   entry
                                   receipt
                                   source
                                   revision
                                   trusted?
                                   review-artifact!
                                   reviewed-details
                                   legacy))
              (when (or saved renewed legacy)
                (fn []
                  (when saved (saved))
                  (when renewed
                    (approval/record! renewed (get approved "snapshot_digest"))
                    (vreset! reviewed-details
                             (select-keys renewed ["executables" "prepared_artifact"])))
                  (when legacy
                    (when-not (= (:link legacy) (legacy-store/link destination name))
                      (fail! "The legacy link or receipt changed. Run sync again."))
                    (legacy-store/mark! destination name id (:project-path legacy)))))
              (some? legacy))))))
    (cond-> (merge @reviewed-details
                   {"name" name
                    "version" version
                    "repository" (some-> repository
                                         (subs (count "https://github.com/")))
                    "subdirectory" folder
                    "revision" revision
                    "path" (str snapshot)
                    "mode" (if repository "github" "source")
                    "next" "Start Vis or reload to load the extension."})
      plan
      (assoc "saved_config" @saved-config))))

(defn- project!
  ^File [^File directory folder]
  (let [base (.getCanonicalFile directory)
        project (.getCanonicalFile (if (seq folder) (io/file base folder) base))]
    (when-not (and (.isDirectory project) (.startsWith (.toPath project) (.toPath base)))
      (fail! "The selected project folder must be inside the source."))
    project))

(def check-runtime! implementation/check-runtime!)

(defn install!
  "Install one runtime's implementation. Scope is :project or :global."
  [{:keys [source scope runtime trust subdirectory revision version save managed expected
           expected-name expected-version review-artifact!]
    override-directory :directory}]
  (when-not (= true trust) (fail! "Review the source and pass --trust to install."))
  (check-runtime! runtime)
  (packages/require-operation! (packages/descriptor runtime) :package)
  (when (and revision (not (and (string? revision) (re-matches sha-pattern revision))))
    (fail! "Use a full lowercase Git commit SHA."))
  (when (and revision version) (fail! "Choose --revision or --version, not both."))
  (when-not (and (string? source) (not (str/blank? source))) (fail! "Give an extension source."))
  (let [destination
        (.getCanonicalFile (io/file (or override-directory (directory scope))))

        local
        (when-not (remote-source? source)
          (let [input (.getCanonicalFile (io/file (paths/expand-home source)))]
            (cond (.isDirectory input) input
                  (and (.isFile input) (#{"vis-extension.json" "pyproject.toml"} (.getName input)))
                  (.getParentFile input))))

        [repository folder]
        (if local [nil (folder! subdirectory)] (repository-source! source subdirectory))

        _
        (when (and local (or revision version))
          (fail! "Select a revision or version only for GitHub sources."))

        release
        (when (and repository (not revision)) (approved-release! repository folder version))

        commit
        (or revision (get release "revision"))

        plan
        (when save (config/prepare-extension-save {:project (= scope :project)}))

        temporary
        (when repository (Files/createTempDirectory "vis-extension-" attributes))]

    (try
      (let [project
            (if local
              (project! local folder)
              (let [checkout (.toFile ^Path temporary)]
                (checkout! repository commit checkout)
                (project! checkout folder)))

            selected
            (implementation/select! project runtime)]

        (when (and expected-name (not= expected-name (get-in selected [:contract "name"])))
          (fail! "The package contract does not match the installed or configured name."))
        (when (and expected-version (not= expected-version (get-in selected [:contract "version"])))
          (fail! "The package contract does not match the approved version."))
        (when (and release
                   (not= (select-keys release ["name" "version"])
                         (select-keys (:contract selected) ["name" "version"])))
          (fail! "The package contract does not match the reviewed release."))
        (package-store/prepare-directory! destination)
        (install-runtime-package! runtime
                                  destination
                                  selected
                                  project
                                  repository
                                  folder
                                  commit
                                  {:plan plan
                                   :managed managed
                                   :expected expected
                                   :trusted? trust
                                   :review-artifact! review-artifact!}))
      (finally (when temporary (delete-tree! temporary))))))

(defn- runtime-store
  ^File [^File destination id]
  (let [runtimes (io/file destination ".runtimes")
        store (io/file runtimes id)]
    (when (and (Files/isDirectory (.toPath runtimes) no-follow)
               (Files/isDirectory (.toPath store) no-follow))
      store)))

(defn- installed-package
  [^File container]
  (let [name (.getName container)
        folder (.toPath container)
        current (.resolve folder "current")]
    (when (and (re-matches @name-pattern name) (Files/isDirectory folder no-follow))
      (when-let [version (pointer-version current)]
        (let [^Path snapshot (.resolve folder ^Path version)]
          (when-let [receipt (snapshot-data snapshot)]
            (merge {"name" name "version" (str version)} receipt
                   {"path" (str snapshot) "mode" (if (get receipt "repository_url") "github" "source")
                    "managed" (= version (pointer-version (.resolve folder ".sync-current")))})))))))

(defn installed
  "List active package pointers in the selected store without loading code."
  [runtime ^File destination]
  (->> (some-> (runtime-store (.getCanonicalFile destination) runtime) .listFiles)
       (keep installed-package)
       (sort-by #(get % "name"))
       vec))

(defn approved-install
  "Return a valid installer receipt for this installed package, or nil."
  [id {:strs [path name]}]
  (let [snapshot (.toPath (io/file path))
        receipt (approval/receipt id (packages/descriptor id) snapshot)]
    (when (or (not (get receipt "legacy_migration"))
              (= id (get (legacy-store/migration (install-scope (.getParent snapshot)) name) "runtime_id")))
      receipt)))

(defn- active-package
  [id ^File destination source subdirectory]
  (let [rows (installed id destination)
        matches (if (re-matches @name-pattern source)
                  (filter #(= source (get % "name")) rows)
                  (let [[repository folder] (repository-source! source subdirectory)]
                    (filter #(and (= repository (get % "repository_url"))
                                  (or (and (empty? folder) (nil? subdirectory))
                                      (= folder (get % "subdirectory")))) rows)))]
    (case (count matches)
      0 nil
      1 (first matches)
      (fail! "Several packages match. Give the installed name or project folder."))))

(defn- release-key
  [version]
  (let [[_ major minor patch stage number] (re-matches release-pattern version)]
    [(parse-long major) (parse-long minor) (parse-long patch)
     ({"a" 0 "b" 1 "rc" 2 nil 3} stage) (if number (parse-long number) 0)]))

(defn versions
  "List the approved releases for one package runtime and install scope."
  [id source {:keys [directory subdirectory]}]
  (implementation/check-runtime! id)
  (let [active (active-package id directory source subdirectory)
        [repository folder] (if active
                              [(get active "repository_url") (get active "subdirectory")]
                              (repository-source! source subdirectory))
        _ (when-not repository (fail! "Local sources do not have approved releases."))
        releases (validated-releases! repository folder)
        latest (some #(when (false? (get % "prerelease")) (get % "version")) releases)
        current (get active "version")]
    {"releases" releases "latest" latest "installed" current
     "update_available" (boolean (and current latest (pos? (compare (release-key latest) (release-key current)))))}))

(defn change!
  "Change a package pointer to a reviewed version. Do not write declarations."
  [id action source {:keys [directory scope trust version subdirectory review-artifact!]}]
  (when-not (= true trust) (fail! "Review the source and pass --trust to change the installation."))
  (implementation/check-runtime! id)
  (let [{:strs [name repository_url revision] current "version" folder "subdirectory" :as installed}
        (or (active-package id directory source subdirectory)
            (fail! "No active installation matches this extension."))]
    (when-not repository_url (fail! "Local sources do not have approved releases."))
    (when (and (= action :rollback) (nil? version))
      (fail! "Select an older approved release with --version."))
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
            (assoc installed
              "repository" (subs repository_url (count "https://github.com/"))
              "next" "No newer approved release. No files replaced."))
        (install! {:source repository_url
                   :scope scope
                   :runtime id
                   :directory directory
                   :trust trust
                   :subdirectory folder
                   :revision (get release "revision")
                   :expected current
                   :expected-name name
                   :expected-version target
                   :review-artifact! review-artifact!})))))

(defn- unlink-package!
  [id ^File store name prune-version]
  (when store
    (paths/with-claim-lock
      store
      (fn []
        (let [container (io/file store name)
              package-path (.toPath container)]
          (when (Files/isDirectory package-path no-follow)
            (recover-transaction! id package-path)
            (when-let [installed (installed-package container)]
              (when (or (nil? prune-version)
                        (and (get installed "managed") (= prune-version (get installed "version"))))
                (package-transaction! id (packages/descriptor id) package-path nil nil false nil nil nil)
                (assoc installed "next" "The active link was removed. Its source is unchanged.")))))))))

(defn remove!
  "Unlink an active package without deleting the snapshot or declaration."
  [id name ^File destination]
  (implementation/check-runtime! id)
  (when-not (and (string? name) (re-matches @name-pattern name)) (fail! "Use the installed extension name."))
  (or (unlink-package! id (runtime-store (.getCanonicalFile destination) id) name nil)
      (fail! "No active installation matches this extension.")))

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

(defn- sync-package!
  [id directory scope name {:strs [source subdirectory revision version] :as spec} active
   {:keys [trust refresh dry-run review-artifact!]}]
  (let [row
        {"scope" scope "name" name}

        version
        (when-not (= "latest" version) version)]

    (try (cond (and (get active "managed")
                    (reusable? spec active refresh)
                    (approved-install id active))
               (assoc row
                 "status" "current"
                 "version" (get active "version"))
               dry-run (assoc row "status" (if active "would-update" "would-install"))
               :else (-> (install! {:source source
                                    :subdirectory subdirectory
                                    :revision revision
                                    :version version
                                    :runtime id
                                    :scope (keyword scope)
                                    :directory directory
                                    :trust trust
                                    :managed true
                                    :expected-name name
                                    :expected (get active "version" "")
                                    :review-artifact! review-artifact!})
                         (select-keys ["version"])
                         (merge row {"status" "installed"})))
         (catch Exception e
           (assoc row
             "status" "failed"
             "error"
             (if (:vis/user-error (ex-data e)) (ex-message e) "Could not prepare the package."))))))

(defn- recover-store!
  [id ^File store]
  (paths/with-claim-lock
    store
    (fn []
      (doseq [^File container (.listFiles store)
              :let [path (.toPath container)]
              :when (and (re-matches @name-pattern (.getName container)) (Files/isDirectory path no-follow))]
        (recover-transaction! id path)))))

(defn- same-legacy-source?
  [{:keys [receipt source version]} spec]
  (or (nil? spec)
      (let [{declared :source folder :subdirectory pin :revision release :version}
            (update-keys spec keyword)]
        (if receipt
          (let [[repository folder] (repository-source! declared folder)]
            (and (= repository (get receipt "repository_url"))
                 (= folder (get receipt "subdirectory"))
                 (or (nil? pin) (= pin (get receipt "revision")))
                 (or (nil? release) (= "latest" release) (= release version))))
          (and (nil? pin)
               (nil? release)
               (let [local (.getCanonicalFile (io/file (paths/expand-home declared)))
                     directory (if (.isFile local) (.getParentFile local) local)]

                 (= source (.getPath (project! directory (folder! folder))))))))))

(defn- legacy-managed?
  [link record]
  (when record
    (let [{:strs [target result] old-spec "spec"}
          record

          {:strs [mode version revision subdirectory repository]}
          result

          {:keys [source receipt snapshot]}
          link]

      (when-not (and (map? old-spec)
                     (same-legacy-source? link old-spec)
                     (= (:version link) version)
                     (string? target)
                     (if receipt
                       (let [recorded (io/file target)]
                         (and (= mode "github")
                              (.isAbsolute recorded)
                              (= version (.getName recorded))
                              (= (get receipt "name")
                                 (some-> recorded
                                         .getParentFile
                                         .getName))
                              (= revision (get receipt "revision"))
                              (= subdirectory (get receipt "subdirectory"))
                              (= (str "https://github.com/" repository)
                                 (get receipt "repository_url"))))
                       (and (= mode "source") (= target source) (= (str snapshot) source))))
        (fail! "The legacy sync record and active link disagree."))
      true)))

(defn- migration-repository!
  [{:keys [receipt]}]
  (when receipt
    (let [{:strs [repository_url subdirectory revision]}
          receipt

          [repository folder]
          (repository-source! repository_url subdirectory)]

      (when-not (and (= repository repository_url)
                     (= folder subdirectory)
                     (string? revision)
                     (re-matches sha-pattern revision))
        (fail! "The legacy receipt does not identify an exact Git commit."))
      [repository folder revision])))

(defn- migration-source!
  [id destination name {:keys [version snapshot]} project]
  (let [{:keys [contract entry] :as selected}
        (implementation/select! project id)

        entry-path
        (.resolve ^Path snapshot (.relativize (.toPath ^File project) (.toPath ^File entry)))

        legacy-entry
        (maintenance/invoke! :legacy-entry destination name)]

    (when-not (and legacy-entry (= (.toFile entry-path) (.getCanonicalFile ^File legacy-entry)))
      (fail! "The package implementation does not match the legacy entry."))
    (when-not (and (re-matches release-pattern version)
                   (= name (get contract "name"))
                   (= version (get contract "version")))
      (fail! "The legacy name or version does not match the declaration."))
    (when (seq (get contract "executables"))
      (fail! "Review executables with an explicit package install before switching."))
    [selected entry-path]))

(defn- migration-link!
  [destination name spec records]
  (let [link (or (legacy-store/link destination name)
                 (fail! "The legacy active link or receipt is not valid."))]
    (when-not (and records (same-legacy-source? link spec))
      (fail! "The legacy receipt does not match the configured source or pin."))
    {:link link :managed? (legacy-managed? link (get records name))}))

(defn- preview-migration!
  [id ^File destination name {:keys [version snapshot] :as link}]
  (migration-repository! link)
  (migration-source! id destination name link (.toFile ^Path snapshot))
  (let [runtimes
        (io/file destination ".runtimes")

        store
        (io/file runtimes id)

        parent
        (io/file store name)]

    (when (some (fn [^File directory]
                  (let [path (.toPath directory)]
                    (and (Files/exists path no-follow) (not (Files/isDirectory path no-follow)))))
                [runtimes store parent])
      (fail! "The package store has an invalid directory. Review it before migration."))
    (when (some #(Files/exists (.toPath (io/file parent %)) no-follow)
                ["current" ".sync-current" version])
      (fail!
        "A package install already uses this name or version. Remove the conflict before migration."))))

(defn- migrate-source!
  [id ^File destination scope name link managed? review-artifact!]
  (let [{:keys [receipt source snapshot]}
        link

        [repository folder revision]
        (migration-repository! link)

        temporary
        (when receipt (Files/createTempDirectory "vis-migrate-" attributes))]

    (try
      (let [project
            (if receipt
              (let [checkout (.getCanonicalFile (.toFile ^Path temporary))]
                (checkout! repository revision checkout)
                (project! checkout folder))
              (io/file source))

            [selected entry-path]
            (migration-source! id destination name link project)

            root
            (when (= scope "project") (workspace/cwd-root))]

        (package-store/prepare-directory! destination)
        (paths/with-claim-lock destination
                               (fn []
                                 (if (legacy-store/migration destination name)
                                   "current"
                                   (do (install-runtime-package!
                                         id
                                         destination
                                         selected
                                         project
                                         repository
                                         folder
                                         revision
                                         {:managed managed?
                                          :trusted? true
                                          :review-artifact! review-artifact!
                                          :legacy {:link link
                                                   :snapshot snapshot
                                                   :project-path
                                                   (paths/entry-project-path entry-path root)}})
                                       "migrated")))))
      (finally (when temporary (delete-tree! temporary))))))

(defn- migrate-package!
  [id destination scope name spec records {:keys [dry-run review-artifact!]}]
  (let [row {"scope" scope "name" name}]
    (try (let [{:keys [link managed?]} (migration-link! destination name spec records)]
           (assoc row
             "version" (:version link)
             "status" (if dry-run
                        (do (preview-migration! id destination name link) "would-migrate")
                        (migrate-source! id destination scope name link managed? review-artifact!))))
         (catch Exception e
           (assoc row
             "status" "legacy"
             "error" (str "Kept the legacy extension. "
                          (if (:vis/user-error (ex-data e))
                            (ex-message e)
                            "Could not verify the package. Review the source and receipt.")))))))

(def ^:private port-remedy
  "Port the source with a vis-extension.json and install it, or remove the old entry.")

(defn- glob-inventory
  [{:keys [name source error]}]
  (let [row {:kind "configured glob" :name name :path source :remedy port-remedy}]
    (try (if error
           [(assoc row
              :status "blocked"
              :error error)]
           (if-let [files (seq (maintenance/invoke-if-installed! :legacy-glob-files source))]
             (mapv #(assoc row
                      :status "loose"
                      :path (str %)
                      :pattern source)
                   files)
             [(assoc row
                :status "blocked"
                :error "The glob has no extension entries."
                :remedy "Correct the glob in the configuration, or remove it.")]))
         (catch Exception e
           [(assoc row
              :status "blocked"
              :error (ex-message e)
              :remedy "Correct the glob in the configuration, or remove it.")]))))

(defn- link-inventory
  [id destination scope packages records {:keys [name path receipt-link?]}]
  (let [row {:kind "legacy link" :name name :path path}]
    (cond
      (not receipt-link?) (assoc row
                            :status "blocked"
                            :error "This current path is not a legacy version link."
                            :remedy port-remedy)
      (legacy-store/migration destination name) (assoc row
                                                  :status "migrated"
                                                  :remedy
                                                  "Remove the old link if you no longer need it.")
      (not (maintenance/invoke-if-installed! :legacy-runtime? id))
      (assoc row
        :status "blocked"
        :error "The selected runtime cannot migrate this link."
        :remedy
        "Select the runtime of the old source and run vis extension sync --dry-run again, or remove the old entry.")
      :else (let [{:strs [status error version]} (migrate-package! id
                                                                   destination
                                                                   scope
                                                                   name
                                                                   (get packages name)
                                                                   records
                                                                   {:dry-run true})]
              (if (= status "would-migrate")
                (assoc row
                  :status "candidate"
                  :version version
                  :remedy (str "Review the source, then run vis extension sync --trust --"
                               scope
                               (when (= scope "project") " from this project")
                               "."))
                (assoc row
                  :status "blocked"
                  :error error
                  :remedy port-remedy))))))

(defn- inventory-scope
  [id scope root]
  (let [default-directory
        (if root (io/file root ".vis" "extensions") (config/global-extensions-dir))

        {:keys [directory entries packages config-error]}
        (try (first (config/extension-package-scopes scope))
             (catch Exception e {:directory (str default-directory) :config-error (ex-message e)}))]

    (when directory
      (let [destination
            (.getCanonicalFile (io/file directory))

            links
            (legacy-store/inventory-links destination)

            records
            (when (and (seq links) (not config-error)) (legacy-store/records destination))]

        {:scope scope
         :project-root root
         :directory (str destination)
         :rows (into
                 []
                 cat
                 [(when config-error
                    [{:kind "configuration"
                      :status "blocked"
                      :error config-error
                      :remedy "Correct the extension configuration and run the preview again."}])
                  (map (fn [^File file]
                         {:kind "loose file"
                          :path (str file)
                          :status (if (Files/isSymbolicLink (.toPath file)) "symbolic link" "loose")
                          :remedy port-remedy})
                       (maintenance/invoke-if-installed! :legacy-loose-files destination))
                  (mapcat glob-inventory entries)
                  (map #(link-inventory id destination scope packages records %) links)])}))))

(defn legacy-inventory
  "List old extension sources and migration candidates. Read metadata only; do not bind or install.
   With no scope flag, include the current directory and each known project root."
  [id known-roots {:keys [project global]}]
  (when (and project global) (fail! "Choose --project or --global, not both."))
  (let [current
        (workspace/cwd-root)

        roots
        (cond global []
              project [current]
              :else (into (sorted-set)
                          (map #(.getCanonicalPath (io/file %)))
                          (cons current known-roots)))]

    (into []
          (keep identity)
          (cons (when-not project (inventory-scope id "global" nil))
                (for [root roots]
                  (if (.isDirectory (io/file root))
                    (binding [workspace/*workspace-root* root]
                      (inventory-scope id "project" root))
                    {:scope "project"
                     :project-root root
                     :rows
                     [{:kind "project directory"
                       :status "blocked"
                       :error "The directory does not exist."
                       :remedy
                       "Restore the project directory, or remove the project from Vis."}]}))))))

(defn sync!
  "Migrate exact legacy receipts, then reconcile one runtime from the shared YAML declarations."
  [id {:keys [trust project global prune dry-run] :as opts}]
  (implementation/check-runtime! id)
  (when (and project global) (fail! "Choose --project or --global, not both."))
  (when-not (or dry-run (= true trust)) (fail! "Review the declared sources and pass --trust to sync."))
  (into []
        (mapcat
          (fn [{:keys [scope directory packages]}]
            (let [destination (.getCanonicalFile (io/file directory))
                  store (runtime-store destination id)
                  _ (when (and store (not dry-run)) (recover-store! id store))
                  active (into {} (map (juxt #(get % "name") identity)) (installed id destination))
                  legacy (when (maintenance/invoke-if-installed! :legacy-runtime? id)
                           (into #{} (remove #(legacy-store/migration destination %))
                                 (legacy-store/linked-names destination)))
                  records (when (seq legacy) (legacy-store/records destination))]
              (concat
                (map (fn [name] (migrate-package! id destination scope name (get packages name) records opts))
                     (sort legacy))
                (map (fn [[name spec]] (sync-package! id destination scope name spec (get active name) opts))
                     (remove #(contains? legacy (key %)) (sort-by key packages)))
                (when prune
                  (for [[name row] (sort-by key active)
                        :when (and (get row "managed") (not (contains? packages name)))
                        :when (or dry-run (unlink-package! id store name (get row "version")))]
                    {"scope" scope "name" name "status" (if dry-run "would-prune" "pruned")}))))))
        (cond->> (config/extension-package-scopes)
          project (filter #(= "project" (:scope %)))
          global (filter #(= "global" (:scope %))))))
