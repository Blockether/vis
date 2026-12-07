(ns com.blockether.vis.internal.extension.install-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import [java.io File RandomAccessFile]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]
           [java.util.jar JarFile]))

(set! *warn-on-reflection* true)

(def ^:private greeter (io/file "test/resources/extensions/dual-greeter"))
(def ^:private attributes (make-array FileAttribute 0))
(def ^:private sha (apply str (repeat 40 "a")))

(defn- with-test-directory [f]
  (let [directory (.toRealPath (Files/createTempDirectory "vis-install-test-" attributes)
                               (make-array java.nio.file.LinkOption 0))]
    (try (with-redefs [paths/extension-approvals-dir (constantly (str (.resolve directory "receipts")))]
           (f (.toFile directory)))
         (finally (#'install/delete-tree! directory)))))

(defn- copy-greeter! ^File [^File destination]
  (#'install/copy-tree! (.toPath ^File greeter) (.toPath destination))
  destination)

(defn- edit-contract! [project f]
  (let [file (io/file project "vis-extension.json")]
    (spit file (wire/json-str (f (json/read-json (slurp file)))) :encoding "UTF-8")))

(defn- message [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- runtimes [& ids]
  (fn [] (mapv (fn [id] {:id id :available true}) ids)))

(defn- request
  ([source directory] (request source directory "fixture"))
  ([source directory runtime-id]
  {:source (.getPath ^File source) :directory directory :scope :project :runtime runtime-id
    :trust true}))

(defn- copy-pinned-greeter!
  ^File [^File destination]
  (let [source (runtime-fixture/extension-fixture "greeter")]
    (#'install/copy-tree! (.toPath source) (.toPath destination))
    (io/copy (io/file greeter "extension.py") (io/file destination "extension.py"))
    (edit-contract! destination #(update % "implementations" assoc "python" "extension.py")))
  destination)

(set-ns-context! [(around-each [run] (binding [packages/*registry* (atom {})] (run)))])

(defn- fake-package-tool [on-prepare]
  (fn [_ op request _]
    (case op
      :inspect {"ok" true "problems" []}
      :files {"ok" true "paths" ["guest"]}
      :prepare (do (on-prepare request) {"ok" true "prepared" {} "artifacts" []}))))

(defn- artifact-source! [directory]
  (let [source (copy-greeter! (io/file directory "source"))]
    (spit (io/file source "entry.txt") "Fixture implementation.")
    (edit-contract! source #(assoc % "implementations" {"toy-extension" "entry.txt"}))
    source))

(defn- artifact-tool
  [write!]
  (fn [_ op {:strs [out_dir]} _]
    (case op
      :inspect
      {"ok" true "problems" []}

      :files
      {"ok" true "paths" ["entry.txt"]}

      :prepare
      (let [artifact (io/file out_dir "artifact")]
        (.mkdir artifact)
        (write! artifact)
        {"ok" true "prepared" {} "artifacts" ["artifact"] "dropped_files" ["artifact/hook.cfg"]}))))

(defdescribe
  prepared-artifact
  (it
    "reviews and publishes a prepared artifact larger than the old copy bound"
    (with-test-directory
      (fn [directory]
        (let [source
              (artifact-source! directory)

              target
              (io/file directory "extensions")

              current
              (io/file target ".runtimes/toy-extension/vis-greeter/current")

              length
              (inc (* 321 1024 1024))

              expected
              {"bytes" length
               "entries" 2
               "largest_file_bytes" length
               "dropped_files" ["artifact/hook.cfg"]}

              reviews
              (atom [])]

          (with-redefs [packages/descriptor
                        (constantly {"id" "toy-extension" "version" "1.0.0" "roles" ["extension"]})

                        packages/require-operation!
                        (constantly nil)

                        packages/tool!
                        (artifact-tool #(with-open [f (RandomAccessFile. (io/file % "data") "rw")]
                                          (.setLength f length)))]

            (let [result
                  (install/install! (assoc (assoc (request source target) :runtime "toy-extension")
                                      :review-artifact! (fn [review]
                                                          (swap! reviews conj
                                                            [(.exists current) review]))))

                  approval
                  (install/approved-install "toy-extension" result)]

              (expect (= [[false expected]] @reviews))
              (expect
                (= expected (get result "prepared_artifact") (get approval "prepared_artifact")))
              (expect (document/valid? "runtime-protocol" "prepared_artifact" expected))
              (expect (= length (.length (io/file current "artifact/data"))))
              (expect (not (.exists (io/file current "artifact/hook.cfg"))))))))))
  (it "refuses either configured artifact limit with measurements, without publishing"
      (with-test-directory
        (fn [directory]
          (let [source
                (artifact-source! directory)

                target
                (io/file directory "extensions")]

            (with-redefs [packages/descriptor
                          (constantly {"id" "toy-extension" "version" "1.0.0" "roles" ["extension"]})

                          packages/require-operation!
                          (constantly nil)

                          packages/tool!
                          (artifact-tool #(spit (io/file % "data") "12345678"))]

              (doseq [limits [{"max_bytes" 7} {"max_entries" 1}]]
                (with-redefs [config/load-global-yaml-config-raw
                              (constantly {"extension_artifact_limits" limits})]
                  (let [error (message #(install/install! (assoc (request source target) :runtime "toy-extension")))]
                    (expect (some-> error
                                    (str/includes? "8 bytes, 2 entries, largest file 8 bytes")))
                    (expect (empty? (install/installed "toy-extension" target))))))))))))

(defdescribe extension-install
  (it "selects the requested implementation from the contract"
      (expect (= "extension.py" (:implementation (implementation/select! greeter "python"))))
      (expect (= "guest/entry.ext#fixture.core"
                 (:implementation (implementation/select! greeter "fixture")))))
  (it "rejects an unavailable runtime, before touching the source"
      (with-redefs [runtime/descriptors (runtimes "python")]
        (expect (str/includes? (message #(install/install! {:source "absent" :runtime "fixture" :trust true}))
                               "Runtime \"fixture\" is not available for extensions"))))
  (it "accepts an installed runtime with the extension role without a session adapter"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")
                locator "extension.py#opaque/../value"
                seen (atom [])]
            (edit-contract! source #(assoc % "implementations" {"toy-extension" locator}))
            (binding [packages/*registry* (atom {"toy-extension" {"1.0.0" {"version" "1.0.0" "roles" ["extension"]}}
                                                "session-only" {"1.0.0" {"version" "1.0.0" "roles" ["session"]}}})]
              (with-redefs [packages/tool! (fn [id op data _]
                                             (swap! seen conj [id op (get data "implementation")])
                                             (case op
                                               :inspect {"ok" true "problems" []}
                                               :files {"ok" true "paths" ["extension.py"]}
                                               :prepare {"ok" true "prepared" {} "artifacts" []}))]
                (expect (= "vis-greeter" (get (install/install! (assoc (request source target)
                                                                  :runtime "toy-extension")) "name")))
                (expect (= (mapv #(vector "toy-extension" % locator) [:inspect :files :prepare]) @seen))
                (expect (str/includes? (message #(install/check-runtime! "session-only")) "not available"))))))))
  (it "does not substitute Python when the fixture file or declaration is missing"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")]
            (with-redefs [packages/descriptor (constantly {"roles" ["extension"]})]
              (io/delete-file (io/file source "guest/entry.ext"))
              (expect (str/includes? (message #(install/install! (request source target)))
                                     "no fixture entry"))
              (edit-contract! source #(update % "implementations" dissoc "fixture"))
              (expect (str/includes? (message #(install/install! (request source target)))
                                     "has no fixture implementation"))
              (expect (not (.exists target))))))))
  (it "requires the extension role even for the default session runtime"
      (with-redefs [runtime/descriptors (runtimes "python")
                    packages/descriptor (constantly {"roles" ["session"]})]
        (expect (str/includes? (message #(install/install! {:source "absent" :runtime "python" :trust true}))
                               "not available for extensions"))))
  (when-let [archive (runtime-fixture/pinned-archive)]
    (it "refuses paths that leave the package during the confined files operation"
        (with-test-directory
          (fn [directory]
            (let [source (copy-pinned-greeter! (io/file directory "source"))
                  target (io/file directory "extensions")
                  outside (doto (io/file directory "outside") .mkdir)
                  shared (io/file source "shared")
                  adapter (runtime-fixture/package-adapter! archive (io/file directory "runtime"))]
              (Files/createSymbolicLink (.toPath shared) (.toPath outside) attributes)
              (binding [runtime/*adapters* (atom {(runtime-fixture/pinned-id) adapter})]
                (doseq [[path reason] [["../../outside" "leaves its root"]
                                       ["../shared/nested" "uses a symbolic link"]
                                       [(.getAbsolutePath outside)
                          (str "relative to "
                               (.getParent (io/file (:settings (runtime-fixture/extension-paths))))
                               "/")]]]
                  (spit (io/file source (:settings (runtime-fixture/extension-paths))) (pr-str {:paths (conj (:source-paths (runtime-fixture/extension-paths))
                                              path)}))
                  (expect (str/includes? (message #(install/install! (request source target (runtime-fixture/pinned-id)))) reason)))
                (expect (empty? (install/installed (runtime-fixture/pinned-id) target))))))))
    (it "installs Greeter with shared paths and keeps the old pointer if preparation fails"
        (with-test-directory
          (fn [directory]
            (let [root (.getCanonicalFile ^File directory)
                  source (copy-pinned-greeter! (io/file root "source"))
                  target (io/file root "extensions")
                  scope (io/file target ".runtimes" (runtime-fixture/pinned-id) "vis-greeter")
                  pointer (.toPath (io/file scope "current"))
                  adapter (runtime-fixture/package-adapter! archive (io/file directory "runtime"))
                  ignore (io/file target ".gitignore")
                  expected-ignore "/local-data\n# Installed packages and private installer state.\n/*/\n/.*\n"]
              (io/make-parents ignore)
              (spit ignore "/local-data")
              (io/make-parents (io/file source "shared/message.txt"))
              (spit (io/file source "shared/message.txt") "Shared message.")
              (spit (io/file source (:settings (runtime-fixture/extension-paths)))
                  (:shared-paths (runtime-fixture/extension-paths)))
              (binding [runtime/*adapters* (atom {(runtime-fixture/pinned-id) adapter})]
                (expect (= "1.0.0" (get (install/install! (request source target (runtime-fixture/pinned-id))) "version")))
                (expect (= expected-ignore (slurp ignore)))
                (expect (Files/isSymbolicLink pointer))
                (expect (not (.exists (io/file scope "current/extension.py"))))
                (expect (= "Shared message." (slurp (io/file scope "current/shared/message.txt"))))
                (expect (= {"classpath" [{"root" "snapshot" "path" (:source-directory
                                                 (runtime-fixture/extension-paths))}
                                         {"root" "snapshot" "path" "shared"}]}
                           (json/read-json (slurp (io/file scope "current/prepared.json")))))
                (expect (= (mapv #(.getCanonicalPath (io/file scope "current" %)) [(:source-directory (runtime-fixture/extension-paths)) "shared"])
                           (json/read-json (slurp (io/file scope "current/classpath.json")))))
                (edit-contract! source #(assoc % "version" "1.1.0"))
                (let [tool! packages/tool!]
                  (with-redefs [packages/tool! (fn [id op request options]
                                                (if (= :prepare op)
                                                  (implementation/refuse! "Could not prepare." {})
                                                  (tool! id op request options)))]
                    (expect (= "Could not prepare." (message #(install/install! (request source target (runtime-fixture/pinned-id))))))))
                (expect (= "1.0.0" (str (Files/readSymbolicLink pointer))))
                (expect (not (.exists (io/file scope "1.1.0"))))
                (expect (= "1.1.0" (get (install/install! (request source target (runtime-fixture/pinned-id))) "version")))
                (expect (= "1.1.0" (str (Files/readSymbolicLink pointer))))))))))
  ;; This test reads Maven Central and GitHub. A release check must not depend on them,
  ;; so it runs only when VIS_TEST_LIVE_NETWORK is set (main pushes in CI).
  (when-let [archive (and (seq (System/getenv "VIS_TEST_LIVE_NETWORK"))
                          (runtime-fixture/pinned-archive))]
    (it "prepares a cold Maven dependency through the install proxy"
        (with-test-directory
          (fn [directory]
            (let [source (copy-pinned-greeter! (io/file directory "source"))
                  target (io/file directory "extensions")
                  adapter (runtime-fixture/package-adapter! archive (io/file directory "runtime"))]
              (spit (io/file source (:settings (runtime-fixture/extension-paths)))
                    (pr-str (:dependency-config (runtime-fixture/extension-paths))))
              (let [network {"exclude_domains" ["github.com" "githubusercontent.com"]
                             "rules" [{"host" "repo.maven.apache.org" "methods" ["GET" "HEAD"]}]}]
                (with-redefs [config/load-config-raw (constantly {"jail" {"enabled" true "network" network}})]
                  (binding [runtime/*adapters* (atom {(runtime-fixture/pinned-id) adapter})]
                    ;; Show the standard error of the package tool when the install fails.
                    (let [stderr (atom [])
                          snapshot (try (with-redefs-fn {#'packages/read-diagnostics!
                                                         (fn [stream _ _ _] (swap! stderr conj (slurp stream)))}
                                          #(get (install/install! (request source target (runtime-fixture/pinned-id)))
                                                "path"))
                                        (catch clojure.lang.ExceptionInfo e
                                          (throw (ex-info (str (ex-message e) " stderr: " (str/join "\n" @stderr))
                                                          {} e))))]
                      (expect (some (fn [^File file]
                                      (when (str/ends-with? (.getName file) ".jar")
                                        (with-open [jar (JarFile. file)]
                                          (.getEntry jar "clojure/data/csv.clj"))))
                                    (file-seq (io/file snapshot "deps")))))))))))))
  (it "stores opaque prepared data and refuses a linked artifact"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")
                outside (io/file directory "outside")
                link? (atom true)
                data {"other" [true nil 3]}]
            (spit outside "Do not copy this.")
            (with-redefs [runtime/descriptors (runtimes "fixture")
                          packages/descriptor (constantly {"roles" ["extension"]})
                          packages/tool! (fn [_ op {:strs [out_dir]} _]
                                           (case op
                                             :inspect {"ok" true "problems" []}
                                             :files {"ok" true "paths" ["guest"]}
                                             :prepare
                                             (let [artifact (io/file out_dir "artifact")]
                                               (if @link?
                                                 (Files/createSymbolicLink (.toPath artifact) (.toPath outside) attributes)
                                                 (spit artifact "Artifact."))
                                               {"ok" true "prepared" data "artifacts" ["artifact"]})))]
              (expect (str/includes? (message #(install/install! (request source target))) "symbolic link"))
              (expect (empty? (install/installed "fixture" target)))
              (reset! link? false)
              (let [snapshot (get (install/install! (request source target)) "path")]
                (expect (= data (json/read-json (slurp (io/file snapshot "prepared.json")))))
                (expect (= "Artifact." (slurp (io/file snapshot "artifact"))))))))))
  (it
    "saves one runtime-independent declaration and changes only the fixture link on sync or removal"
    (with-test-directory
        (fn [directory]
          (let [root (.getCanonicalFile ^File directory)
                source (copy-greeter! (io/file root "source"))
                target (io/file root "extensions")
                python-package (io/file target "vis-greeter")
                python-snapshot (doto (io/file python-package "9.0.0") .mkdirs)
                python-current (.toPath (io/file python-package "current"))

              fixture-package
              (io/file target ".runtimes/fixture/vis-greeter")
                declaration (atom nil)
                specs (atom {})
                save! (atom (fn [_ name spec]
                              (reset! declaration [name spec])
                              (swap! specs assoc name spec)
                              "vis.yml"))
                prepare (atom [])
                opts (request source target)]
            (spit (io/file python-snapshot "extension.py") "")
            (Files/createSymbolicLink python-current (.getFileName (.toPath python-snapshot)) attributes)
            (with-redefs-fn {#'runtime/descriptors (runtimes "fixture")
                             #'config/prepare-extension-save identity
                             #'config/save-extension-declaration! (fn [& args] (apply @save! args))
                             #'config/extension-package-scopes (fn [] [{:scope "project" :directory target :packages @specs}])
                             #'packages/descriptor (fn [id] (when (= id "fixture") {"roles" ["extension"]}))
                             #'packages/tool! (fake-package-tool (fn [{:strs [snapshot]}]
                                                                   (swap! prepare conj (get (json/read-json (slurp (io/file snapshot "vis-extension.json"))) "version"))))}
              (fn []
                (let [result (install/install! (assoc opts :save true))]
                  (expect (= "vis.yml" (get result "saved_config")))
                  (expect (= ["vis-greeter" {"source" (.getPath source)}] @declaration)))
                (expect (= ["1.0.0"] (mapv #(get % "version") (install/installed "fixture" target))))
                (expect (empty? (install/installed "python" target)))
                (expect (= ["current"] (mapv #(get % "status") (install/sync! "fixture" {:trust true}))))
                (#'install/delete-tree! (.toPath (io/file (paths/extension-approvals-dir))))
                (expect (= ["would-update"] (mapv #(get % "status") (install/sync! "fixture" {:dry-run true}))))
                (expect (nil? (install/approved-install "fixture"
                                                      (first (install/installed "fixture"
                                                                                target)))))
                (expect (= ["installed"] (mapv #(get % "status") (install/sync! "fixture" {:trust true}))))
                (expect (install/approved-install "fixture"
                                                (first (install/installed "fixture" target))))
                (edit-contract! source #(assoc % "version" "1.1.0"))
                (let [previous @save!]
                  (reset! save! (fn [& _] (implementation/refuse! "YAML changed." {})))
                  (expect (= "YAML changed." (message #(install/install! (assoc opts :save true)))))
                  (let [active (first (install/installed "fixture" target))]
                    (expect (= "1.0.0" (get active "version")))
                    (expect (some? (install/approved-install "fixture" active)))
                    (expect (true? (get active "managed"))))
                  (expect (not (.exists (io/file fixture-package "1.1.0"))))
                  (reset! save! previous))
                (expect (= "1.0.0" (get (install/remove! "fixture" "vis-greeter" target) "version")))
                (expect (empty? (install/installed "fixture" target)))
                (expect (.isDirectory (io/file fixture-package "1.0.0")))
                (expect (= ["would-install"] (mapv #(get % "status") (install/sync! "fixture" {:dry-run true}))))
                (expect (= ["1.0.0" "1.0.0" "1.1.0"] @prepare))
                (expect (= ["installed"] (mapv #(get % "status") (install/sync! "fixture" {:trust true}))))
                (reset! specs {})
                (expect (= ["would-prune"] (mapv #(get % "status") (install/sync! "fixture" {:dry-run true :prune true}))))
                (expect (= ["pruned"] (mapv #(get % "status") (install/sync! "fixture" {:trust true :prune true}))))
                (expect (= "9.0.0" (str (Files/readSymbolicLink python-current))))
                (expect (empty? (install/installed "fixture" target)))))))))
  (it
    "updates and rolls back only the active fixture release"
    (with-test-directory
        (fn [directory]
          (let [root (.getCanonicalFile ^File directory)
                target (io/file root "extensions")
                repository "https://github.com/example/greeter"
                next-sha (apply str (repeat 40 "b"))
                release (fn [version revision]
                          {"repository_url" repository "subdirectory" "" "revision" revision
                           "version" version "name" "vis-greeter" "prerelease" false})
                requests (atom [])
                options {:directory target :scope :global :trust true}]
            (with-redefs-fn {#'runtime/descriptors (runtimes "fixture")
                             #'install/catalog-releases! (fn [_ _] [(release "1.1.0" next-sha) (release "1.0.0" sha)])
                             #'install/checkout! (fn [_ revision path]
                                                   (let [fixture (io/file path "fixture")]
                                                     (copy-greeter! fixture)
                                                     (doseq [^File file (.listFiles fixture)]
                                                       (Files/move (.toPath file) (.toPath (io/file path (.getName file)))
                                                                   (make-array java.nio.file.CopyOption 0))))
                                                   (swap! requests conj revision)
                                                   (when (= revision next-sha)
                                                     (edit-contract! path #(assoc % "version" "1.1.0"))))
                             #'packages/descriptor (constantly {"roles" ["extension"]})
                             #'packages/tool! (fake-package-tool (constantly nil))}
              (fn []
                (install/install! (assoc options :source repository :runtime "fixture"
                                  :revision sha))
                (expect (true? (get (install/versions "fixture" repository options) "update_available")))
                (expect (= "1.1.0" (get (install/change! "fixture" :update repository options) "version")))
                (expect (false? (get (install/versions "fixture" repository options) "update_available")))
                (expect (str/includes? (message #(install/change! "fixture"
                                                                :update repository (assoc options :version "1.0.0")))
                                       "Use extension rollback"))
                (expect (= "1.0.0" (get (install/change! "fixture"
                                               :rollback repository (assoc options :version "1.0.0")) "version")))
                (expect (= [sha next-sha sha] @requests))
                (expect (empty? (install/installed "python" target)))))))))
  (it "selects a bare repository slug even when a local checkout has the same path"
      (let [^Path root (.toPath (.getCanonicalFile (io/file ".")))
            owner (Files/createTempDirectory root "vis-slug-" attributes)]
        (try
          (let [local (copy-greeter! (io/file (.toFile owner) "greeter"))
                slug (str (.getFileName owner) "/greeter")
                repository (str "https://github.com/" slug)
                listing (str "https://vis.blockether.com/extensions/" slug)
                release {"repository_url" repository "subdirectory" "" "revision" sha
                         "name" "vis-greeter" "version" "1.0.0" "prerelease" false}
                opts (assoc (request local (io/file (.toFile owner) "installed")) :runtime "python")]
            (with-redefs-fn {#'runtime/descriptors (runtimes "python")
                             #'install/catalog-releases! (fn [url folder]
                                                          (expect (= [repository ""] [url folder]))
                                                          [release])
                             #'install/checkout! (fn [_ _ path]
                                                   (doseq [name ["vis-extension.json" "extension.py"]]
                                                     (io/copy (io/file greeter name) (io/file path name))))
                             #'packages/descriptor (constantly {"roles" ["extension"]})
                              #'install/install-runtime-package! (fn [_ _ _ project repository _ revision _]
                                                                   [(or repository (.getCanonicalPath ^File project)) revision])}
              (fn []
                (doseq [source [slug repository listing]]
                  (expect (= [repository sha] (install/install! (assoc opts :source source))) source))
                (expect (= [(.getCanonicalPath local) nil]
                           (install/install! (assoc opts :source (str "./" slug)))))
                (expect (= "Select a revision or version only for GitHub sources."
                           (message #(install/install! (assoc opts :source (str "./" slug) :revision sha))))))))
          (finally (#'install/delete-tree! owner)))))
  (it "verifies an approved release before the package installer receives its commit"
      (with-test-directory
        (fn [directory]
          (let [repository "https://github.com/example/greeter"
                folder "example"
                release {"repository_url" "https://github.com/Example/Greeter"
                         "subdirectory" folder "revision" sha
                         "name" "vis-greeter" "version" "1.0.0" "prerelease" false}
                installs (atom [])
                approved (atom release)
                checkout (atom [])
                opts (assoc (request (io/file "unused") (io/file directory "extensions"))
                            :source "example/greeter/example" :runtime "python" :version "1.0.0")]
            (with-redefs-fn {#'runtime/descriptors (runtimes "python")
                             #'install/catalog-releases! (fn [url path]
                                                          (expect (= [repository folder] [url path]))
                                                          [@approved])
                             #'install/checkout! (fn [url commit root]
                                                   (swap! checkout conj [url commit])
                                                   (copy-greeter! (io/file root folder)))
                             #'packages/descriptor (constantly {"roles" ["extension"]})
                              #'install/install-runtime-package! (fn [_ _ _ _ url path commit _]
                                                                   (swap! installs conj [url commit path])
                                                                   {"mode" "github"})}
              (fn []
                (swap! approved assoc "name" "other")
                (expect (str/includes? (message #(install/install! opts)) "does not match the reviewed release"))
                (expect (empty? @installs))
                (reset! approved release)
                (expect (= "github" (get (install/install! opts) "mode")))
                (expect (= [[repository sha folder]] @installs))
                (expect (= [[repository sha] [repository sha]] @checkout))))))))
  (it "never checks out a commit that does not match the reviewed SHA"
      (let [commands (atom [])]
        (with-redefs-fn {#'install/git! (fn [_ args capture?]
                                          (swap! commands conj args)
                                          (when capture? (apply str (repeat 40 "b"))))}
          (fn []
            (expect (str/includes? (message #(#'install/checkout! "https://github.com/example/greeter" sha greeter))
                                   "does not match the reviewed GitHub commit"))
            (expect (= ["init" "fetch" "rev-parse"] (mapv first @commands))))))))
