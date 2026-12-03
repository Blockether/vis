(ns com.blockether.vis.internal.extension.install-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.python.extensions :as python]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(set! *warn-on-reflection* true)

(def ^:private greeter (io/file "apps/vis-docs/examples/vis-greeter"))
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
              (expect (str/includes? (message #(install/install! (request source target))) "no babashka implementation"))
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
                real-run @#'install/run-command!]
            ;; The fixture child checks its own PATH, the config argument, and the command.
            (spit executable (str "#!/bin/sh\n"
                                  "if command -v python >/dev/null || command -v python3 >/dev/null; then exit 90; fi\n"
                                  "[ \"$1\" = --config ] && [ -f \"$2\" ] && [ \"$3\" = prepare ]\n"))
            (.setExecutable executable true)
            (with-redefs-fn {#'runtime/descriptors (runtimes "babashka")
                             #'python/install-package! (fn [& _] (throw (AssertionError. "Python is not available")))
                             #'install/babashka-executable! (constantly executable)
                             #'install/run-command!
                             (fn [args & more]
                               (swap! prepare conj (when (Files/isSymbolicLink pointer)
                                                     (str (Files/readSymbolicLink pointer))))
                               (apply real-run args more))}
              (fn []
                (with-bindings {#'install/*child-path* (.getPath no-path)}
                  (let [first-install (install/install! (request source target))]
                    (expect (= "1.0.0" (get first-install "version")))
                    (expect (Files/isSymbolicLink pointer))
                    (expect (.isFile (io/file scope "current/babashka/src/vis_greeter/core.clj")))
                    (expect (not (.exists (io/file scope "current/extension.py")))))
                  (edit-contract! source #(assoc % "version" "1.1.0"))
                  (spit executable "#!/bin/sh\nexit 1\n")
                  (expect (str/includes? (message #(install/install! (request source target))) "could not prepare"))
                  (expect (= "1.0.0" (str (Files/readSymbolicLink pointer))))
                  (expect (not (.exists (io/file scope "1.1.0"))))
                  (spit executable "#!/bin/sh\nexit 0\n")
                  (expect (= "1.1.0" (get (install/install! (request source target)) "version")))
                  (expect (= [nil "1.0.0" "1.0.0"] @prepare))
                  (expect (= "1.1.0" (str (Files/readSymbolicLink pointer)))))))))))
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
