(ns package-tool-test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import [java.io File FileOutputStream]
           [java.lang ProcessHandle]
           [java.util.jar JarEntry JarOutputStream]))

(def ^:private descriptor (json/parse-string (slurp "vis-runtime.json")))

(def ^:private implementation "babashka/extension.bb#ns")

(defn- tool!
  [op request]
  (let [exe (-> (ProcessHandle/current) .info .command (.orElse nil))
        root (str (fs/absolutize "."))
        argv (mapv #(.replace % "${runtime_dir}" root) (get-in descriptor ["commands" "package"]))
        result @(process/process (into (assoc argv 0 exe) [op])
                                  {:in (if (string? request) request (json/generate-string request))
                                   :out :string :err :string})]
    (when-not (zero? (:exit result)) (throw (ex-info (:err result) result)))
    (json/parse-string-strict (:out result) true)))

(defn- fixture!
  [root settings]
  (fs/create-dirs (fs/path root "babashka/src"))
  (spit (fs/file root "babashka/bb.edn") settings)
  root)

(def ^:dynamic *root* nil)

(set-ns-context!
  [(around-each [run]
     (binding [*root* (fs/create-temp-dir {:prefix "vis-bb-package-test-"})]
       (try (run)
            (finally (fs/delete-tree *root*)))))])

(defdescribe files-operation
  (it "includes sources and shared directories once, in package-relative form"
      (fixture! *root* "{:paths [\"src\" \"../shared/sub\" \"../shared\"]}")
      (fs/create-dirs (fs/path *root* "shared/sub"))
      (expect (= {:ok true :paths ["babashka" "shared"]}
                 (tool! "files" {:root (str *root*) :implementation implementation}))))

  (it "omits private names when the classpath includes the package root"
      (fixture! *root* "{:paths [\"..\"]}")
      (doseq [name [".git" "deps" "shared"]] (fs/create-dir (fs/path *root* name)))
      (expect (= {:ok true :paths ["babashka" "shared"]}
                 (tool! "files" {:root (str *root*) :implementation implementation}))))

  (it "rejects malformed configuration and paths outside the package"
      (doseq [[settings error] [["{:paths \"src\"}" "invalid-config"]
                                ["{} {}" "invalid-config"]
                                ["{:paths [\"../..\"]}" "invalid-path"]
                                ["{:paths [\"../deps\"]}" "invalid-path"]
                                [(pr-str {:paths [(str "src" File/pathSeparator "other")]}) "invalid-path"]
                                ["{:paths [\"missing\"]}" "invalid-path"]
                                [(pr-str {:paths (vec (repeat 257 "src"))}) "invalid-config"]]]
        (fixture! *root* settings)
        (let [reply (tool! "files" {:root (str *root*) :implementation implementation})]
          (expect (= false (:ok reply)))
          (expect (= error (get-in reply [:error :code]))))))

  (it "rejects symbolic links in a path and in a copied directory"
      (fixture! *root* "{:paths [\"link/../src\"]}")
      (fs/create-sym-link (fs/path *root* "babashka/link") (fs/path *root* "babashka/src"))
      (expect (= "invalid-path" (get-in (tool! "files" {:root (str *root*) :implementation implementation}) [:error :code])))
      (fixture! *root* "{}")
      (expect (= "invalid-path" (get-in (tool! "files" {:root (str *root*) :implementation implementation}) [:error :code])))))

(defn- prepare-request!
  [root settings]
  (let [snapshot (fixture! (fs/path root "snapshot") settings)
        out (fs/create-dirs (fs/path root "out"))
        cache (fs/create-dirs (fs/path root "cache"))]
    {:snapshot (str snapshot) :out_dir (str out) :cache_dir (str cache) :implementation implementation}))

(defn- cache-jar!
  [cache]
  (let [dir (fs/create-dirs (fs/path cache "maven/fixture/fixture/1.0"))
        jar (fs/path dir "fixture-1.0.jar")]
    (spit (fs/file dir "fixture-1.0.pom")
          (str "<project><modelVersion>4.0.0</modelVersion><groupId>fixture</groupId>"
               "<artifactId>fixture</artifactId><version>1.0</version></project>"))
    (with-open [out (JarOutputStream. (FileOutputStream. (fs/file jar)))]
      (.putNextEntry out (JarEntry. "data.txt"))
      (.write out (.getBytes "Vendored data." "UTF-8")))
    jar))

(defdescribe prepare-operation
  (it "keeps shared paths in order and does not change the snapshot"
      (let [request (prepare-request! *root* "{:paths [\"../shared\" \"src\" \"../shared\"]}")
            snapshot (:snapshot request)]
        (fs/create-dir (fs/path snapshot "shared"))
        (let [before (set (fs/glob snapshot "**"))]
          (expect (= {:ok true :artifacts ["classpath.json"]
                      :prepared {:classpath [{:root "snapshot" :path "shared"}
                                             {:root "snapshot" :path "babashka/src"}]}}
                     (tool! "prepare" request)))
          (expect (= before (set (fs/glob snapshot "**")))))))

  (it "uses default src only when paths are absent"
      (expect (= [{:root "snapshot" :path "babashka/src"}]
                 (get-in (tool! "prepare" (prepare-request! *root* "{}")) [:prepared :classpath])))
      (expect (= []
                 (get-in (tool! "prepare" (prepare-request! *root* "{:paths []}")) [:prepared :classpath]))))

  (it "copies resolved cache entries into out_dir and returns relative artifacts"
      (let [{:keys [cache_dir out_dir] :as request}
            (prepare-request! *root* "{:paths [\"src\"] :deps {fixture/fixture {:mvn/version \"1.0\"}}}")
            jar (cache-jar! cache_dir)
            reply (tool! "prepare" request)]
        (expect (= {:ok true :artifacts ["classpath.json" "deps/1.jar"]
                    :prepared {:classpath [{:root "snapshot" :path "babashka/src"}
                                           {:root "out_dir" :path "deps/1.jar"}]}}
                   reply))
        (expect (= (mapv #(str (fs/canonicalize (fs/path (:snapshot request) %))) ["babashka/src" "deps/1.jar"])
                   (json/parse-string (slurp (fs/file out_dir "classpath.json")))))
        (expect (= (seq (fs/read-all-bytes jar))
                   (seq (fs/read-all-bytes (fs/path out_dir "deps/1.jar")))))))

  (it "rejects a write directory in the snapshot"
      (let [{:keys [snapshot] :as request} (prepare-request! *root* "{}")]
        (expect (= "invalid-request"
                   (get-in (tool! "prepare" (assoc request :out_dir snapshot)) [:error :code]))))))

(defdescribe request-envelope
  (it "rejects an implementation object"
      (let [request {:root (str (fixture! *root* "{}")) :implementation {}}]
        (expect (= "invalid-request" (get-in (tool! "files" request) [:error :code])))))
  (it "rejects more than one object and unknown operations"
      (expect (= "invalid-request" (get-in (tool! "files" "{} {}") [:error :code])))
      (expect (= "unsupported-operation" (get-in (tool! "unknown" {}) [:error :code])))))

(defdescribe inspect-operation
  (it "checks the names of private handlers without running the entry"
      (fixture! *root* "{}")
      (spit (fs/file *root* "babashka/extension.bb")
            "(ns fixture.core) (defn- greet-user [name] name) (throw (Exception. \"Do not run.\"))")
      (let [request {:root (str *root*) :implementation "babashka/extension.bb#fixture.core"
                     :declaration {:tools [{:id "greet_user"}]}}]
        (expect (= {:ok true :problems []} (tool! "inspect" request)))
        (expect (= {:ok true :problems ["Missing declared handler missing."]}
                   (tool! "inspect" (assoc request :declaration {:tools [{:id "missing"}]}))))))
  (it "requires the validated declaration"
      (expect (= "invalid-request" (get-in (tool! "inspect" {:root (str *root*)
                                                             :implementation implementation})
                                           [:error :code])))))
