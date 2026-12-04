(ns com.blockether.vis.internal.extension.install-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.python.extensions :as python]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute]))

(set! *warn-on-reflection* true)

(def ^:private greeter (io/file "test/resources/extensions/babashka-v1"))
(def ^:private attributes (make-array FileAttribute 0))
(def ^:private sha (apply str (repeat 40 "a")))

(defn- with-test-directory [f]
  (let [directory (Files/createTempDirectory "vis-install-test-" attributes)]
    (try (f (.toFile directory)) (finally (#'install/delete-tree! directory)))))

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

(defn- request [source directory]
  {:source (.getPath ^File source) :directory directory :scope :project :runtime "babashka" :trust true})

(defdescribe extension-install
  (it "selects the requested implementation from the contract"
      (with-redefs [runtime/descriptors (runtimes "python" "babashka")]
        (expect (= "extension.py" (get-in (implementation/select! greeter "python") [:implementation "entry"])))
        (expect (= "babashka/bb.edn" (get-in (implementation/select! greeter "babashka") [:implementation "entry"])))))
  (it "rejects a package with both a v2 JSON and a terminal declaration before preparing it"
      (with-test-directory
        (fn [directory]
          (let [source
                (io/file "apps/vis-docs/examples/vis-greeter")

                project
                (io/file directory "source")

                target
                (io/file directory "extensions")]

            (#'install/copy-tree! (.toPath source) (.toPath project))
            (io/copy (io/file "test/resources/extensions/babashka-v2/babashka/extension.bb")
                     (io/file project "babashka/extension.bb"))
            (with-redefs [runtime/descriptors (runtimes "babashka")]
              (expect (str/includes? (message #(install/install! (request project target)))
                                     "Delete the {:vis/extension ...} map or delete vis-extension.json."))
              (expect (not (.exists target))))))))
  (it "rejects an unavailable runtime, before touching the source"
      (with-redefs [runtime/descriptors (runtimes "python")]
        (expect (str/includes? (message #(install/install! {:source "absent" :runtime "babashka" :trust true}))
                               "Runtime \"babashka\" is not available"))))
  (it "does not substitute Python when the Babashka file or declaration is missing"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")]
            (with-redefs [runtime/descriptors (runtimes "python" "babashka")
                          python/install-package! (fn [& _] (throw (AssertionError. "Unexpected Python call")))]
              (io/delete-file (io/file source "babashka/bb.edn"))
              (expect (str/includes? (message #(install/install! (request source target))) "no babashka entry"))
              (edit-contract! source #(update % "implementations" dissoc "babashka"))
              (expect (str/includes? (message #(install/install! (request source target))) "does not match the extension schema"))
              (expect (not (.exists target))))))))
  (it "delegates a Python project without preparing Babashka"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")]
            (io/delete-file (io/file source "babashka/bb.edn"))
            (with-redefs [runtime/descriptors (runtimes "python")
                          python/install-package! (fn [path opts] [path opts])]
              (let [[path opts] (install/install! (assoc (request source target) :runtime "python"))]
                (expect (= (.getCanonicalPath source) path))
                (expect (= (.getCanonicalPath target) (:directory opts)))
                (expect (not (contains? opts :runtime)))))))))
  (it "refuses classpath paths that leave the package before it runs Babashka"
      (with-test-directory
        (fn [directory]
          (let [source (copy-greeter! (io/file directory "source"))
                target (io/file directory "extensions")
                outside (doto (io/file directory "outside") .mkdir)
                shared (io/file source "shared")]
            (Files/createSymbolicLink (.toPath shared) (.toPath outside) attributes)
            (with-redefs-fn {#'runtime/descriptors (runtimes "babashka")
                             #'install/babashka-executable! (fn [] (throw (AssertionError. "Unexpected Babashka call")))}
              (fn []
                (doseq [[path reason] [["../../outside" "leaves the package root"]
                                       ["../shared/nested" "uses a symbolic link"]
                                       [(.getAbsolutePath outside) "must be relative"]]]
                  (spit (io/file source "babashka/bb.edn") (pr-str {:paths ["src" path]}))
                  (expect (str/includes? (message #(install/install! (request source target)))
                                         (str "Babashka classpath path " (wire/json-str path) " " reason))))
                (expect (empty? (install/installed "babashka" target)))))))))
  (it "installs Greeter without Python and keeps the old pointer until preparation succeeds"
      (with-test-directory
        (fn [directory]
          (let [root (.getCanonicalFile ^File directory)
                source (copy-greeter! (io/file root "source"))
                target (io/file root "extensions")
                no-path (doto (io/file root "empty-path") .mkdir)
                scope (io/file target ".runtimes/babashka/vis-greeter")
                pointer (.toPath (io/file scope "current"))
                executable (io/file root "bb")
                prepare (atom [])
                real-run @#'install/run-command!
                ignore (io/file target ".gitignore")
                expected-ignore "/local-data\n# Installed packages and private installer state.\n/*/\n/.*\n"]
            (io/make-parents ignore)
            (spit ignore "/local-data")
            ;; The fixture child checks its own PATH, the config argument, and the command.
            (let [script (str "#!/bin/sh\n"
                              "if command -v python >/dev/null || command -v python3 >/dev/null; then exit 90; fi\n"
                              "[ \"$1\" = --config ] && [ -f \"$2\" ] || exit 91\n"
                              "case \"$3\" in\n"
                              "  prepare) exit 0;;\n"
                              "  -e) printf '\"%s/src\"' \"$PWD\" > \"$VIS_PACKAGE_CLASSPATH_JSON\";;\n"
                              "  *) exit 92;;\n"
                              "esac\n")]
              (spit executable script))
            (.setExecutable executable true)
            (with-redefs-fn {#'runtime/descriptors (runtimes "babashka")
                             #'python/install-package! (fn [& _] (throw (AssertionError. "Python is not available")))
                             #'install/babashka-executable! (constantly executable)
                             #'install/run-command!
                             (fn [args & more]
                               (when (= "prepare" (last args))
                                 (swap! prepare conj (when (Files/isSymbolicLink pointer)
                                                       (str (Files/readSymbolicLink pointer)))))
                               (apply real-run args more))}
              (fn []
                (with-bindings {#'install/*child-path* (.getPath no-path)}
                  (let [script (slurp executable)
                        first-install (install/install! (request source target))]
                    (expect (= "1.0.0" (get first-install "version")))
                    (expect (= expected-ignore (slurp ignore)))
                    (expect (Files/isSymbolicLink pointer))
                    (expect (.isFile (io/file scope "current/babashka/src/vis_greeter/core.clj")))
                    (expect (not (.exists (io/file scope "current/extension.py"))))
                    (expect (= [(.getCanonicalPath (io/file scope "current/babashka/src"))]
                               (json/read-json (slurp (io/file scope "current/classpath.json")))))
                  (edit-contract! source #(assoc % "version" "1.1.0"))
                  (spit executable "#!/bin/sh\nexit 1\n")
                  (expect (str/includes? (message #(install/install! (request source target))) "could not prepare"))
                  (expect (= "1.0.0" (str (Files/readSymbolicLink pointer))))
                  (expect (not (.exists (io/file scope "1.1.0"))))
                  (spit executable script)
                  (expect (= "1.1.0" (get (install/install! (request source target)) "version")))
                  (expect (= [nil "1.0.0" "1.0.0"] @prepare))
                  (expect (= expected-ignore (slurp ignore)))
                  (expect (= "1.1.0" (str (Files/readSymbolicLink pointer))))))))))))
  (it "copies cache dependencies and keeps only absolute package paths in the classpath"
      (with-test-directory
        (fn [directory]
          (let [root (.getCanonicalFile ^File directory)
                snapshot (doto (io/file root "snapshot") .mkdir)
                sources (doto (io/file snapshot "src") .mkdir)
                cache (doto (io/file root "cache") .mkdir)
                git-src (doto (io/file cache "git-src") .mkdir)
                jar (io/file cache "test.jar")
                outside (io/file root "outside.jar")]
            (spit jar "jar bytes")
            (spit outside "not a dependency")
            (spit (io/file git-src "source.clj") "(ns source)")
            (with-redefs-fn {#'install/cache-roots (constantly [(.toPath cache)])}
              (fn []
                (let [[src copied-jar copied-git]
                      (#'install/vendor-classpath! (.toPath snapshot)
                        (str/join File/pathSeparator (map str [sources jar git-src jar])))]
                  (expect (= (str sources) src))
                  (expect (= "jar bytes" (slurp copied-jar)))
                  (expect (= "(ns source)" (slurp (io/file copied-git "source.clj"))))
                  (expect (every? #(.startsWith (.toPath (io/file %)) (.toPath snapshot))
                                  [src copied-jar copied-git]))
                  (expect (str/includes? (message #(#'install/vendor-classpath! (.toPath snapshot) (str outside)))
                                         "outside the package")))))))))
  (it "saves one runtime-independent declaration and changes only the Babashka link on sync or removal"
      (with-test-directory
        (fn [directory]
          (let [root (.getCanonicalFile ^File directory)
                source (copy-greeter! (io/file root "source"))
                target (io/file root "extensions")
                python-package (io/file target "vis-greeter")
                python-snapshot (doto (io/file python-package "9.0.0") .mkdirs)
                python-current (.toPath (io/file python-package "current"))
                bb-package (io/file target ".runtimes/babashka/vis-greeter")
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
            (with-redefs-fn {#'runtime/descriptors (runtimes "babashka")
                             #'config/prepare-extension-save identity
                             #'config/save-extension-declaration! (fn [& args] (apply @save! args))
                             #'config/extension-package-scopes (fn [] [{:scope "project" :directory target :packages @specs}])
                             #'install/prepare-babashka! (fn [^Path snapshot _]
                                                          (swap! prepare conj (str (.getFileName snapshot)))
                                                          (spit (.toFile (.resolve snapshot "classpath.json")) "[]"))}
              (fn []
                (let [result (install/install! (assoc opts :save true))]
                  (expect (= "vis.yml" (get result "saved_config")))
                  (expect (= ["vis-greeter" {"source" (.getPath source)}] @declaration)))
                (expect (= ["1.0.0"] (mapv #(get % "version") (install/installed "babashka" target))))
                (expect (= ["9.0.0"] (mapv #(get % "version") (install/installed "python" target))))
                (expect (= ["current"] (mapv #(get % "status") (install/sync-babashka! {:trust true}))))
                (edit-contract! source #(assoc % "version" "1.1.0"))
                (let [previous @save!]
                  (reset! save! (fn [& _] (implementation/refuse! "YAML changed." {})))
                  (expect (= "YAML changed." (message #(install/install! (assoc opts :save true)))))
                  (expect (= "1.0.0" (get (first (install/installed "babashka" target)) "version")))
                  (reset! save! previous))
                (expect (= "1.0.0" (get (install/remove-babashka! "vis-greeter" target) "version")))
                (expect (empty? (install/installed "babashka" target)))
                (expect (.isDirectory (io/file bb-package "1.0.0")))
                (expect (= ["would-install"] (mapv #(get % "status") (install/sync-babashka! {:dry-run true}))))
                (expect (= ["1.0.0" "1.1.0"] @prepare))
                (expect (= ["installed"] (mapv #(get % "status") (install/sync-babashka! {:trust true}))))
                (reset! specs {})
                (expect (= ["would-prune"] (mapv #(get % "status") (install/sync-babashka! {:dry-run true :prune true}))))
                (expect (= ["pruned"] (mapv #(get % "status") (install/sync-babashka! {:trust true :prune true}))))
                (expect (= "9.0.0" (str (Files/readSymbolicLink python-current))))
                (expect (empty? (install/installed "babashka" target)))))))))
  (it "updates and rolls back only the active Babashka release"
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
            (with-redefs-fn {#'runtime/descriptors (runtimes "babashka")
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
                             #'install/prepare-babashka! (fn [^Path snapshot _]
                                                          (spit (.toFile (.resolve snapshot "classpath.json")) "[]"))}
              (fn []
                (install/install! (assoc options :source repository :runtime "babashka" :revision sha))
                (expect (true? (get (install/versions-babashka repository options) "update_available")))
                (expect (= "1.1.0" (get (install/change-babashka! :update repository options) "version")))
                (expect (false? (get (install/versions-babashka repository options) "update_available")))
                (expect (str/includes? (message #(install/change-babashka! :update repository (assoc options :version "1.0.0")))
                                       "Use extension rollback"))
                (expect (= "1.0.0" (get (install/change-babashka! :rollback repository (assoc options :version "1.0.0")) "version")))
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
                             #'python/install-package! (fn [source args] [source (:revision args)])}
              (fn []
                (doseq [source [slug repository listing]]
                  (expect (= [repository sha] (install/install! (assoc opts :source source))) source))
                (expect (= [(.getCanonicalPath local) nil]
                           (install/install! (assoc opts :source (str "./" slug)))))
                (expect (= "Select a revision or version only for GitHub sources."
                           (message #(install/install! (assoc opts :source (str "./" slug) :revision sha))))))))
          (finally (#'install/delete-tree! owner)))))
  (it "verifies an approved release before the Python installer receives its commit"
      (with-test-directory
        (fn [directory]
          (let [repository "https://github.com/example/greeter"
                folder "example"
                release {"repository_url" repository "subdirectory" folder "revision" sha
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
                             #'python/install-package! (fn [url args]
                                                         (swap! installs conj [url (:revision args) (:subdirectory args)])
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
