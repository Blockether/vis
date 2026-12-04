(ns package-tool
  (:require [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [extension-bindings :as bindings])
  (:import [java.io File PushbackReader]
           [java.lang ProcessHandle]
           [java.net URI]
           [java.nio.file CopyOption Files FileVisitOption LinkOption]
           [java.nio.file.attribute FileAttribute]
           [java.util.regex Pattern]))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private attributes (make-array FileAttribute 0))
(def ^:private reserved #{".git" "deps" "receipt.json" "classpath.json" "prepared.json"})
(def ^:private max-paths 256)
(def ^:private max-files 4096)
(def ^:private mib (* 1024 1024))

(defn- fail!
  [code message]
  (throw (ex-info message {:code code})))

(defn- directory!
  [request key]
  (let [value (get request key)]
    (when-not (and (string? value) (not (str/blank? value)))
      (fail! "invalid-request" (str "Give a directory in " key ".")))
    (let [path (.toPath (io/file value))]
      (when-not (Files/isDirectory path no-follow)
        (fail! "invalid-request" (str key " must be a directory, not a link.")))
      (.toRealPath path (make-array LinkOption 0)))))

(defn- relative
  [root path]
  (let [value (str/replace (str (.relativize root path)) File/separator "/")]
    (when (or (> (count value) 1024) (re-find #"[\\\x00-\x1f\x7f]" value)
              (re-find #"^[A-Za-z]:" value))
      (fail! "invalid-path" "A classpath path cannot be stored as a package-relative path."))
    (if (empty? value) "." value)))

(defn- confined!
  [root base path]
  (reduce (fn [parent part]
            (let [child (.normalize (.resolve parent part))]
              (when-not (.startsWith child root)
                (fail! "invalid-path" "A classpath path leaves its root."))
              (when (Files/isSymbolicLink child)
                (fail! "invalid-path" "A classpath path uses a symbolic link."))
              child))
          base path))

(defn- confined-source!
  [root source]
  (if (= root source)
    root
    ;; Do not normalize before checking each component. A link can precede `..`.
    (confined! root root (.subpath source (.getNameCount root) (.getNameCount source)))))

(defn- package-path!
  [root base entry]
  (let [path (.toPath (io/file entry))]
    (when (or (.getRoot path) (str/includes? entry File/pathSeparator))
      (fail! "invalid-path" "Use one path relative to babashka/ in each bb.edn :paths entry."))
    (let [source (confined! root base path)
          top (first (str/split (relative root source) #"/"))]
      (when (reserved (str/lower-case top))
        (fail! "invalid-path" "A classpath path uses a reserved package name."))
      (when-not (or (Files/isDirectory source no-follow) (Files/isRegularFile source no-follow))
        (fail! "invalid-path" "A classpath path must name a package file or directory."))
      source)))

(defn- settings!
  [root]
  (let [config (package-path! root root "babashka/bb.edn")]
    (when-not (and (Files/isRegularFile config no-follow) (<= (Files/size config) mib))
      (fail! "invalid-config" "bb.edn must be a regular file of at most 1 MiB."))
    (let [settings (try
                     (with-open [reader (PushbackReader. (io/reader (.toFile config) :encoding "UTF-8"))]
                       (let [eof (Object.)
                             form (edn/read {:eof eof} reader)]
                         (when (identical? eof (edn/read {:eof eof} reader)) form)))
                     (catch Exception _ nil))
          paths (:paths settings)]
      (when-not (and (map? settings)
                     (or (nil? paths) (and (sequential? paths) (every? string? paths))))
        (fail! "invalid-config" "Use a bb.edn map with a list of path strings in :paths."))
      (when (> (count paths) max-paths)
        (fail! "invalid-config" "Use at most 256 classpath entries."))
      {:config config :paths paths :deps (:deps settings)})))

(defn- walk!
  [root f]
  (with-open [paths (Files/walk root (make-array FileVisitOption 0))]
    (reduce (fn [[n bytes] path]
              (let [directory? (Files/isDirectory path no-follow)]
                (when-not (or directory? (Files/isRegularFile path no-follow))
                  (fail! "invalid-path" "A classpath tree must not contain links or special files."))
                (let [bytes (+ bytes (if directory? 0 (Files/size path)))]
                  (when (or (>= n max-files) (> bytes (* 64 mib)))
                    (fail! "package-limit" "A classpath tree exceeds 4096 entries or 64 MiB."))
                  (f path directory?)
                  [(inc n) bytes])))
            [0 0] (iterator-seq (.iterator paths)))))

(defn- package-files
  [request]
  (let [root (directory! request "root")
        {:keys [config paths]} (settings! root)
        base (.getParent config)
        sources (mapv #(package-path! root base %) paths)
        sources (if (some #{root} sources)
                  (with-open [children (Files/list root)]
                    (->> (iterator-seq (.iterator children))
                         (remove #(reserved (str/lower-case (str (.getFileName %)))))
                         (take (inc max-files))
                         (sort-by str)
                         vec))
                  (into [base] sources))
        sources (reduce (fn [parents path]
                          (cond-> parents
                            (not-any? #(.startsWith path %) parents) (conj path)))
                        [] (sort-by #(.getNameCount %) sources))]
    (when (> (count sources) max-files)
      (fail! "package-limit" "Too many paths to copy into the snapshot."))
    (doseq [source sources] (walk! source (fn [_ _])))
    {:paths (mapv #(relative root %) sources)}))

(def ^:private classpath-probe
  "(prn (babashka.classpath/get-classpath))")

(defn- run-bb!
  [command options args message]
  (let [result @(process/process (into command args) options)]
    (when-not (zero? (:exit result)) (fail! "prepare-failed" message))
    result))

(def ^:private tools-version "1.12.4.1582")

(defn- prepare-proxy!
  [cache environment]
  (if-let [proxy (some-> (get environment "HTTPS_PROXY") URI/create)]
    (let [[user password] (str/split (or (.getUserInfo proxy) "") #":" 2)]
      (if (and (seq user) (seq password))
        (let [tools (Files/createDirectories (.resolve cache "tools") attributes)
              zip (.resolve tools "clojure-tools.zip")
              url (str "https://github.com/clojure/brew-install/releases/download/"
                       tools-version "/clojure-tools.zip")
              settings (.resolve cache "settings.xml")]
          ;; The tool bootstrapper does not send proxy credentials. Fetch both files
          ;; with curl; the bootstrapper verifies the checksum before it opens the archive.
          (doseq [[source target] [[url zip] [(str url ".sha256") (str zip ".sha256")]]]
            (run-bb! ["curl" "--disable" "--fail" "--silent" "--show-error" "--location"
                      "--proto" "=https" "--proto-redir" "=https"]
                     {:env environment :out :discard :err :inherit}
                     ["--output" (str target) source]
                     "Could not download the Clojure dependency tools through the proxy."))
          (spit (str settings)
                (str "<settings><proxies><proxy><id>vis</id><active>true</active>"
                     "<protocol>http</protocol><host>${env.VIS_MAVEN_PROXY_HOST}</host>"
                     "<port>" (.getPort proxy) "</port><username>${env.VIS_MAVEN_PROXY_USER}</username>"
                     "<password>${env.VIS_MAVEN_PROXY_PASSWORD}</password></proxy></proxies></settings>"))
          (assoc environment
            "VIS_MAVEN_PROXY_HOST" (.getHost proxy)
            "VIS_MAVEN_PROXY_USER" user
            "VIS_MAVEN_PROXY_PASSWORD" password
            "DEPS_CLJ_TOOLS_VERSION" tools-version
            "JAVA_TOOL_OPTIONS" (str (get environment "JAVA_TOOL_OPTIONS")
                                     " \"-Dorg.apache.maven.user-settings=" settings "\"")))
        environment))
    environment))

(defn- resolve-classpath!
  [config cache deps]
  (let [exe (-> (ProcessHandle/current) .info .command (.orElse nil))
        command [exe "--config" (str config) "-Sdeps"
                 (pr-str {:mvn/local-repo (str (.resolve cache "maven"))})]
        options {:dir (str (.getParent config))
                 :err :inherit
                 :env (let [env (merge (dissoc (into {} (System/getenv)) "BABASHKA_CLASSPATH" "BABASHKA_PRELOADS")
                                       {"BABASHKA_PODS_DIR" (str (.resolve cache "pods"))
                                        "GITLIBS" (str (.resolve cache "gitlibs"))
                                        "CLJ_CACHE" (str (.resolve cache "classpath"))
                                        "CLJ_CONFIG" (str (.resolve cache "config"))
                                        "DEPS_CLJ_TOOLS_DIR" (str (.resolve cache "tools"))})]
                        (if (seq deps)
                          (prepare-proxy! cache env)
                          env))}
        _ (run-bb! command (assoc options :out :discard) ["prepare"]
                   (if (str/blank? (System/getenv "JAVA_HOME"))
                     "Babashka could not prepare the dependencies. Set JAVA_HOME to a JDK directory."
                     "Babashka could not prepare the package dependencies."))
        text (:out (run-bb! command (assoc options :out :string) ["-e" classpath-probe]
                            "Babashka could not report the prepared classpath."))
        classpath (try (when (<= (count text) (* 256 1024))
                         (edn/read-string text))
                       (catch Exception _ ::invalid))]
    (when-not (or (and (nil? classpath) (= "nil" (str/trim text))) (string? classpath))
      (fail! "prepare-failed" "Babashka returned invalid classpath data."))
    (if (str/blank? classpath)
      []
      (vec (distinct (str/split classpath (re-pattern (Pattern/quote File/pathSeparator))))))))

(defn- copy-file!
  [source target]
  (Files/copy source target (into-array CopyOption [LinkOption/NOFOLLOW_LINKS])))

(defn- vendor!
  [out source index total]
  (let [directory? (Files/isDirectory source no-follow)
        target (confined! out out (.toPath (io/file "deps" (str index (when-not directory? ".jar")))))]
    (when-not (or directory? (and (str/ends-with? (str source) ".jar")
                                  (Files/isRegularFile source no-follow)))
      (fail! "invalid-path" "A dependency must be a classpath directory or a JAR."))
    (Files/createDirectories (.getParent target) attributes)
    (let [add! (fn [bytes]
                 (when (> (vswap! total + bytes) (* 256 mib))
                   (fail! "package-limit" "The package dependencies exceed 256 MiB.")))]
      (if directory?
        (walk! source (fn [path directory?]
                        (let [dest (.resolve target (.relativize source path))]
                          (if directory?
                            (Files/createDirectory dest attributes)
                            (do (add! (Files/size path)) (copy-file! path dest))))))
        (do (add! (Files/size source)) (copy-file! source target))))
    {:root "out_dir" :path (relative out target)}))

(defn- prepare-package!
  [request]
  (let [snapshot (directory! request "snapshot")
        out (directory! request "out_dir")
        cache (directory! request "cache_dir")
        _ (when (or (.startsWith out snapshot) (.startsWith cache snapshot)
                    (.startsWith out cache) (.startsWith cache out))
            (fail! "invalid-request" "Use separate output and cache directories outside the snapshot."))
        {:keys [config paths deps]} (settings! snapshot)
        base (.getParent config)
        ;; Check lexical paths before Babashka can normalize them.
        _ (doseq [path paths] (package-path! snapshot base path))
        entries (resolve-classpath! config cache deps)
        allowed-caches [(.resolve cache "maven") (.resolve cache "gitlibs/libs")]
        total (volatile! 0)
        default-src (.resolve base "src")]
    (when (> (count entries) max-paths)
      (fail! "package-limit" "Use at most 256 classpath entries."))
    (let [classpath (into []
                          (keep-indexed (fn [index entry]
                                          (let [source (.resolve base (.toPath (io/file entry)))]
                                            (cond
                                              (.startsWith source snapshot)
                                              (let [checked (confined-source! snapshot source)]
                                                (when (Files/exists checked no-follow)
                                                  {:root "snapshot" :path (relative snapshot checked)}))

                                              (some #(.startsWith source %) allowed-caches)
                                              (let [checked (confined-source! cache source)]
                                                (when-not (some #(.startsWith checked %) allowed-caches)
                                                  (fail! "invalid-path" "A dependency leaves its cache."))
                                                (vendor! out checked index total))

                                              :else (fail! "invalid-path" "A dependency is outside the snapshot and dependency caches.")))))
                          (cond-> entries
                            (and (nil? paths) (Files/isDirectory default-src no-follow)
                                 (not (some #{(str default-src)} entries)))
                            (conj (str default-src))))
          prepared {:classpath (vec (distinct classpath))}]
      (when (> (alength (.getBytes (json/generate-string prepared) "UTF-8")) (* 64 1024))
        (fail! "package-limit" "The prepared classpath exceeds 64 KiB."))
      ;; The legacy worker still needs absolute paths. The installer promotes each
      ;; artifact to the same relative path in the final snapshot.
      (spit (.toFile (confined! out out (.toPath (io/file "classpath.json"))))
            (json/generate-string (mapv #(str (.resolve snapshot (:path %))) (:classpath prepared)))
            :encoding "UTF-8")
      {:prepared prepared
       :artifacts (into ["classpath.json"] (map :path) (filter #(= "out_dir" (:root %)) classpath))})))

(defn- inspect-package
  [request]
  (let [declaration (get request "declaration")]
    (when-not (map? declaration)
      (fail! "invalid-request" "Give the validated extension declaration."))
    {:problems (bindings/inspect (str (directory! request "root"))
                                 (get request "implementation") declaration)}))

(defn- reply
  [operation]
  (try
    (let [run (case operation
                "inspect" inspect-package
                "files" package-files
                "prepare" prepare-package!
                (fail! "unsupported-operation" "Use the inspect, files or prepare operation."))
          request (try (let [[request :as values] (take 2 (json/parsed-seq *in*))]
                         (when (= 1 (count values)) request))
                       (catch Exception _ nil))]
      (when-not (map? request)
        (fail! "invalid-request" "Give one JSON object on standard input."))
      (let [implementation (get request "implementation")]
        (when-not (and (string? implementation) (not (str/blank? implementation)))
          (fail! "invalid-request" "Give an implementation path with an optional fragment.")))
      (assoc (run request) :ok true))
    (catch Exception e
      (let [code (:code (ex-data e))]
        {:ok false :error (if code
                            {:code code :message (ex-message e)}
                            {:code "package-error" :message "Babashka could not process the package."})}))))

(println (json/generate-string (reply (first *command-line-args*))))
