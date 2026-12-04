(ns com.blockether.vis.internal.python.extension-center-test
  "SDK source installer -> uv -> trusted worker -> source reload.
   All storage and dependency indexes are test-owned. No live gateway or PyPI."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [com.blockether.vis.internal.python.extensions-test :as fixtures]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it throws?]])
  (:import [java.io ByteArrayOutputStream]
           [java.net InetSocketAddress]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip ZipEntry ZipOutputStream]
           [com.sun.net.httpserver HttpServer HttpHandler HttpExchange]))

(defn- zip-bytes
  [entries]
  (let [buffer (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. buffer)]
      (doseq [[path text] entries]
        (.putNextEntry zip (ZipEntry. ^String path))
        (.write zip (.getBytes ^String text StandardCharsets/UTF_8))
        (.closeEntry zip)))
    (.toByteArray buffer)))

(defn- wheel
  [name version module source]
  (let [dist (str name "-" version ".dist-info/")]
    (zip-bytes {module source
                (str dist "METADATA")
                (str "Metadata-Version: 2.1\nName: " name "\nVersion: " version "\n")
                (str dist "WHEEL") "Wheel-Version: 1.0\nRoot-Is-Purelib: true\nTag: py3-none-any\n"
                (str dist "RECORD") ""})))

(defdescribe
  versioned-layout-discovers-only-active-package
  (it "versioned layout discovers only active package"
      (let [directory
            (#'fixtures/temp-dir)

            package
            (io/file directory "vis-layout")

            active
            (#'fixtures/write-ext! directory "vis-layout/1.1.0/extension.py" "# Active")

            loose
            (#'fixtures/write-ext! directory "loose.py" "# Authored entry")]

        (#'fixtures/write-ext! directory "vis-layout/1.0.0/extension.py" "# Inactive")
        (#'fixtures/write-ext! directory "obsolete/extension.py" "# Not a supported layout")
        (#'fixtures/write-ext!
         directory
         ".versions/obsolete/install-old/project/extension.py"
         "# Ignored")
        (#'fixtures/write-ext! directory "test_loose.py" "# Test, not an entry")
        (Files/createSymbolicLink (.toPath (io/file package "current"))
                                  (.toPath (io/file "1.1.0"))
                                  (make-array FileAttribute 0))
        (expect (= #{(.getCanonicalPath active) (.getCanonicalPath loose)}
                   (set (map #(.getCanonicalPath ^java.io.File %) (#'pyx/scan [directory]))))))))

(defdescribe
  install-subdirectory-prepare-call-and-reload
  (it
    "install subdirectory prepare call and reload"
    (doseq [declarative? [false true]]
      (#'fixtures/with-shared-packages
       (fn [_]
         (#'fixtures/with-fresh-loaded
          {}
          (fn [_ {:keys [ext-dir]}]
            (let
              [index (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)
               wheels {"vis_agent-0.1.0-py3-none-any.whl" (wheel "vis_agent" "0.1.0"
                                                                 "sdk_fixture.py" "VALUE = 1\n")
                       "vis_center_dep-1.0.0-py3-none-any.whl"
                       (wheel "vis_center_dep" "1.0.0" "vis_center_dep.py" "VALUE = 42\n")}
               repository (io/file ext-dir "repository")
               source (doto (io/file repository "plugins/greeting") .mkdirs)
               opts {:dirs [(str (io/file ext-dir ".vis/extensions"))]}
               calls (atom [])
               diagnostics (atom [])
               code
               "import vis_center_dep\ndef greet():\n    \"Return the installed dependency value.\"\n    return vis_center_dep.VALUE\n"
               run-uv
               (fn [project args]
                 (let [builder (doto (ProcessBuilder. ^java.util.List args)
                                 (.directory project)
                                 (#'python-runtime/automatic-environment!)
                                 (.redirectErrorStream true))]
                   ;; Upstream uv reads its own settings, not Vis pip configuration.
                   (.put (.environment builder)
                         "UV_DEFAULT_INDEX"
                         (str "http://127.0.0.1:" (.getPort (.getAddress index)) "/simple"))
                   (.put (.environment builder) "UV_CACHE_DIR" (str (io/file ext-dir "uv-cache")))
                   (.put (.environment builder) "UV_PYTHON_DOWNLOADS" "never")
                   (let [process (.start builder)
                         output (slurp (.getInputStream process))
                         exit (.waitFor process)]

                     (swap! diagnostics conj {:exit exit :output output})
                     (when-not (zero? exit) (throw (ex-info "Fixture uv failed" {})))
                     output)))]

              (.createContext
                index
                "/"
                (reify
                  HttpHandler
                    (handle [_ exchange]
                      (let [^HttpExchange exchange exchange
                            file (last (str/split (.getPath (.getRequestURI exchange)) #"/"))
                            bytes (or (get wheels file)
                                      (.getBytes
                                        (str/join ""
                                                  (for [name (keys wheels)
                                                        :when (str/starts-with?
                                                                name
                                                                (str (str/replace file "-" "_")
                                                                     "-"))]

                                                    (str "<a href='/files/" name "'>" name "</a>")))
                                        StandardCharsets/UTF_8))]

                        (.set (.getResponseHeaders exchange)
                              "Content-Type"
                              (if (get wheels file) "application/octet-stream" "text/html"))
                        (.sendResponseHeaders exchange 200 (alength ^bytes bytes))
                        (with-open [out (.getResponseBody exchange)]
                          (.write out ^bytes bytes))
                        (.close exchange)))))
              (.start index)
              (try
                ;; The installer executes Git in its trusted interpreter, not the model sandbox.
                (expect (str/starts-with? (#'pyx/package-call "_git('version')") "git version"))
                (spit (io/file source "pyproject.toml")
                      (str "[project]\nname='vis-center-greeter'\nversion='1.0.0'\n"
                           "description='End-to-end greeting tools'\nrequires-python='>=3.11'\n"
                           "dependencies=['vis-agent>=0.1.0','vis-center-dep==1.0.0']\n"
                           "[tool.vis]\ncategory='tools'\nsource_paths=['src']\n"))
                (spit
                  (io/file source "extension.py")
                  (str
                    "from blockether import vis\nfrom center_logic import greet\n"
                    "ext = vis.Extension(name='vis-center-greeter', description='Greeting tools', alias='center')\next.tool(greet)\n"))
                (.mkdirs (io/file source "src"))
                (spit (io/file source "src/center_logic.py") code)
                (when-not declarative?
                  (expect (= "source"
                             (get (pyx/install-package! (str repository)
                                                        {:trust true
                                                         :subdirectory "plugins/greeting"
                                                         :directory (first (:dirs opts))})
                                  "mode"))))
                (spit
                  (io/file ext-dir "vis.yml")
                  "extensions:
  vis-center-greeter:
    source: ./repository
    subdirectory: plugins/greeting
")
                (with-redefs [config/config-dir (constantly (str (io/file ext-dir "global")))
                              config/global-extensions-dir
                              (constantly (io/file ext-dir "global/extensions"))
                              workspace/cwd (constantly (str ext-dir))
                              python-runtime/run-uv! (fn [project args]
                                                       (swap! calls conj args)
                                                       (run-uv project args))]

                  (let [invoke #(:result ((#'fixtures/symbol-fn
                                           (#'fixtures/registered "vis-center-greeter")
                                           'greet)))]
                    (expect (not (.exists (io/file source "uv.lock"))))
                    (when declarative?
                      (expect (= ["would-sync"]
                                 (mapv #(get % "status") (pyx/sync-packages! {:dry-run true}))))
                      (expect (empty? @calls))
                      (let [result (pyx/sync-packages! {:trust true})]
                        (expect (= ["installed"] (mapv #(get % "status") result)) (pr-str result))
                        (expect (every? #(true? (get % "prepared")) result)))
                      (expect (nil? (#'fixtures/registered "vis-center-greeter"))
                              "Sync never imports entrypoints")
                      (expect (= ["sync" "run"] (filterv #{"sync" "run"} (map second @calls))))
                      (reset! calls []))
                    (when-not declarative?
                      (expect (= 1 (:failed (pyx/reload-python-extensions! opts))))
                      (expect (str/includes? (:error (first (pyx/load-failures)))
                                             "ModuleNotFoundError"))
                      (expect (not (.exists (io/file source
                                                     (#'python-runtime/automatic-environment)))))
                      (expect (not (.exists (io/file source "uv.lock"))))
                      (expect
                        (= ["workspace"] (mapv second @calls))
                        "A missing environment uses shared packages without installing dependencies")
                      (reset! calls []))
                    (let [result (pyx/reload-python-extensions! (cond-> opts
                                                                  (not declarative?)
                                                                  (assoc :sync-projects? true)))]
                      (expect (= 0 (:failed result))
                              (pr-str {:failures (pyx/load-failures) :uv @diagnostics})))
                    (expect (= 42 (invoke)))
                    (when-not declarative?
                      (expect (not (.exists (io/file (first (:dirs opts)) ".sync.json")))
                              "Explicit directory reload does not transfer source ownership"))
                    (expect (.isFile (io/file source "uv.lock")))
                    (expect (.isDirectory (io/file source
                                                   (#'python-runtime/automatic-environment))))
                    ;; Reload finds the environment. Issue #407: the stamp of the sync that
                    ;; prepared it replaces uv's check while the project and lock are unchanged.
                    (expect
                      (= (if declarative? [] ["sync" "run"])
                         (filterv #{"sync" "run"} (map second @calls)))
                      "Explicit cold preparation installs; a stamped environment is not checked again")
                    (reset! calls [])
                    (when declarative?
                      (expect (= ["cached"]
                                 (mapv #(get % "status") (pyx/sync-packages! {:trust true}))))
                      (expect (= [] (mapv second @calls)))
                      (reset! calls []))
                    (expect (= {:failed 0 :reloaded 0}
                               (select-keys (pyx/reload-python-extensions! opts)
                                            [:failed :reloaded])))
                    (expect (not-any? #{"sync" "run"} (map second @calls))
                            "A reload keeps the environment of an unchanged extension (#393)")
                    (reset! calls [])
                    (spit (io/file source "src/center_logic.py")
                          (str/replace code
                                       "return vis_center_dep.VALUE"
                                       "return vis_center_dep.VALUE + 1"))
                    (expect (= 42 (invoke)))
                    (expect (= 0 (:failed (pyx/reload-python-extensions! opts))))
                    (expect (= 43 (invoke)))
                    ;; Issue #407: a source edit keeps the stamped environment, so uv only locates it.
                    (expect (= ["workspace"] (mapv second @calls)))
                    (spit (io/file source "extension.py") "raise ValueError('broken edit')\n")
                    (expect (= 1 (:failed (pyx/reload-python-extensions! opts))))
                    (expect (= 43 (invoke)))))
                (finally (config/invalidate-config-cache!) (.stop index 0)))))))))))

(defdescribe
  approved-release-lifecycle-crosses-the-embedded-host
  (it
    "approved release lifecycle crosses the embedded host"
    (#'fixtures/with-shared-packages
     (fn [packages]
       (#'fixtures/with-fresh-loaded
        {}
        (fn [_ {:keys [ext-dir]}]
          (let
            [directory
             (str (io/file ext-dir "extensions"))

             invoke
             #'pyx/package-call

             setup
             (str
               "def _catalog(repository, folder):\n"
               "    return {'releases': [{'repository_url': repository, 'subdirectory': folder,"
               " 'name': 'vis-release-fixture', 'version': version, 'revision': digit * 40,"
               " 'release_tag': 'v' + version} for version, digit in [('1.0.0', 'a'), ('1.1.0', 'b')]]}\n"
               "def _checkout(repository, directory, revision):\n"
               "    selected = directory / 'plugins' / 'greeting'\n"
               "    selected.mkdir(parents=True)\n"
               "    version = '1.0.0' if revision == 'a' * 40 else '1.1.0'\n"
               "    (selected / 'extension.py').write_text("
               (#'pyx/python-string-literal
                "from blockether import vis\nVERSION = SELECTED_VERSION\ndef current_version():\n    \"Return the active release.\"\n    return VERSION\next = vis.Extension(name='vis-release-fixture', description='Release fixture', alias='release')\next.tool(current_version, activity=vis.activity.Activity(label='Read active release', show_start=False))\n")
               ".replace('SELECTED_VERSION', repr(version)))\n"
               "    (selected / 'pyproject.toml').write_text("
               "'[project]\\nname=\"vis-release-fixture\"\\nversion=\"' + version + '\"\\n'"
               " + 'description=\"Release fixture\"\\nrequires-python=\">=3.11\"\\n'"
               " + 'dependencies=[\"vis-agent>=0.1.0\"]\\n[tool.vis]\\ncategory=\"tools\"\\n')\n"
               "    return revision\n"
               "def _count_download(repository, folder):\n" "    return None\n")

             package-call
             @invoke

             options
             {:directory directory :trust true :version "1.0.0" :subdirectory "plugins/greeting"}

             active-version
             #(:result ((#'fixtures/symbol-fn
                         (#'fixtures/registered "vis-release-fixture")
                         'current_version)))

             reload-release
             (fn []
               (let [result (pyx/reload-python-extensions! {:dirs [directory]})]
                 (expect (= 0 (:failed result))
                         (pr-str {:result result :failures (pyx/load-failures)}))))]

            (with-redefs-fn {invoke (fn [expression]
                                      (package-call (str "exec(" (#'pyx/python-string-literal setup)
                                                         ", install.__globals__) or " expression)))
                             ;; The preceding test covers real uv. Here only dependency preparation
                             ;; and remote transport are replaced; discovery and trusted workers are real.
                             #'python-runtime/ensure-project! (constantly packages)}
              (fn []
                (expect (= "1.0.0"
                           (get (pyx/install-package! "example/extensions" options) "version")))
                (reload-release)
                (expect (= "1.0.0" (active-version)))
                ;; Issue #444: sync --prune in another process keeps a snapshot that this one loaded.
                (expect (= :held
                           (paths/claim-state (io/file directory "vis-release-fixture" "1.0.0"))))
                (let [status (pyx/package-versions "Example/Extensions" {:directory directory})]
                  (expect (= "1.0.0" (get status "installed")))
                  (expect (= "1.1.0" (get status "latest")))
                  (expect (true? (get status "update_available"))))
                (expect (= "1.1.0"
                           (get (pyx/update-package! "example/extensions" (dissoc options :version))
                                "version")))
                (expect (= "1.0.0" (active-version)) "Installed code changes only after reload")
                (reload-release)
                (expect (= "1.1.0" (active-version)))
                (expect (= "1.0.0"
                           (get (pyx/rollback-package! "example/extensions"
                                                       (dissoc options :version))
                                "version")))
                (expect (= "1.1.0" (active-version)))
                (reload-release)
                (expect (= "1.0.0" (active-version)))
                (expect (= #{"1.0.0" "1.1.0" "current"}
                           (set (.list (io/file directory "vis-release-fixture")))))
                (expect (.isFile (io/file directory "vis-release-fixture" "1.0.0" "receipt.json")))
                (expect
                  (.isFile
                    (io/file directory "vis-release-fixture" "current" "extension.py"))))))))))))

(defdescribe
  explicit-update-keeps-a-machine-pin
  (it
    "moves a state.yml pin and names a hand-written pin that sync restores (#526)"
    (let [home
          (.toFile (Files/createTempDirectory "vis-pin" (make-array FileAttribute 0)))

          global
          (doto (io/file home "global") .mkdirs)

          extensions
          (io/file global "extensions")

          state
          (io/file global "state.yml")

          selected
          (fn [name]
            {"name" name "version" "0.2.0" "revision" (apply str (repeat 40 "b")) "next" "Done."})]

      (spit state
            "extensions:\n  vis-saved:\n    source: https://github.com/example/saved\n    version: 0.1.40\n")
      (spit (io/file global "config.yml")
            "extensions:\n  vis-written:\n    source: https://github.com/example/written\n    version: 0.1.0\n")
      (with-redefs [workspace/cwd (constantly (str home))
                    config/config-dir (constantly (str global))
                    config/global-extensions-dir (constantly extensions)]
        (with-redefs-fn {#'pyx/package-operation (fn [_ {:keys [source]}] (selected source))}
          (fn []
            (expect (= "Done." (get (pyx/update-package! "vis-saved" {:directory (str extensions)}) "next")))
            (expect (= "0.2.0"
                       (get-in (first (filter #(= "global" (:scope %)) (config/extension-package-scopes)))
                               [:packages "vis-saved" "version"])))
            (expect (str/includes? (get (pyx/rollback-package! "vis-written" {:directory (str extensions)})
                                        "next")
                                   "pins version 0.1.0, so the next extension sync restores it"))
            (expect (str/includes? (slurp (io/file global "config.yml")) "version: 0.1.0")
                    "A hand-written pin stays as the person wrote it")))))))

(defdescribe runtime-local-python-package-operations
  (it "can change the Python pointer without editing a shared declaration"
      (let [operations (atom [])
            selected {"name" "vis-greeter" "version" "1.1.0"}]
        (with-redefs-fn {#'pyx/package-operation (fn [op options] (swap! operations conj [op options]) selected)
                         #'pyx/follow-declared-pin! (fn [& _] (throw (AssertionError. "Shared pin must not change")))}
          (fn []
            (doseq [operation [pyx/update-package! pyx/rollback-package!]]
              (expect (= selected (operation "example/greeter" {:directory "extensions" :no-pin-write true}))))
            (expect (= ["update" "rollback"] (mapv first @operations)))
            (expect (not-any? #(contains? (second %) :no-pin-write) @operations))))))
  (it "removes a Python installation through the real SDK bridge"
      (#'fixtures/with-shared-packages
       (fn [_]
         (let [directory (.toFile (Files/createTempDirectory "vis-python-remove" (make-array FileAttribute 0)))
               source (io/file "apps/vis-docs/examples/vis-greeter")
               options {:directory (str directory) :trust true}
               result (pyx/install-package! (.getCanonicalPath source) options)
               current (.toPath (io/file directory "vis-greeter" "current"))]
           (expect (= "# Installed packages and private installer state.\n/*/\n/.*\n"
                      (slurp (io/file directory ".gitignore"))))
           (expect (Files/isSymbolicLink current))
           (expect (= (get result "version") (get (pyx/remove-package! "vis-greeter" options) "version")))
           (expect (not (Files/isSymbolicLink current)))
           (expect (.isFile (io/file (get result "path") "extension.py")))))))
  (it "refuses an invalid descriptor through the real SDK bridge"
      (#'fixtures/with-shared-packages
       (fn [_]
         (let [directory (.toFile (Files/createTempDirectory "vis-python-invalid" (make-array FileAttribute 0)))
               source (.toFile (Files/createTempDirectory "vis-python-source" (make-array FileAttribute 0)))
               greeter (io/file "apps/vis-docs/examples/vis-greeter")]
           (doseq [file ["pyproject.toml" "extension.py"]]
             (io/copy (io/file greeter file) (io/file source file)))
           (spit (io/file source "vis-extension.json")
                 (str/replace-first (slurp (io/file greeter "vis-extension.json"))
                                    "\"category\"" "\"kind\""))
           (expect (str/includes?
                     (try (pyx/install-package! (.getCanonicalPath source) {:directory (str directory) :trust true})
                          (catch Exception error (.getMessage error)))
                     "Invalid vis-extension.json: / - missing required property \"category\" (required)")))))))

(defdescribe
  install-save-project-and-sync-roundtrip
  (it
    "install save project and sync roundtrip"
    (#'fixtures/with-shared-packages
     (fn [_]
       (#'fixtures/with-fresh-loaded
        {}
        (fn [_ {:keys [ext-dir]}]
          (let [source
                (doto (io/file ext-dir "source") .mkdirs)

                directory
                (str (io/file ext-dir ".vis/extensions"))

                yaml
                (io/file ext-dir "vis.yml")]

            (spit (io/file source "pyproject.toml")
                  (str "[project]\nname='vis-saved-fixture'\nversion='1.0.0'\n"
                       "description='Saved extension fixture'\nrequires-python='>=3.11'\n"
                       "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\n"))
            (spit (io/file source "extension.py") "# Source admission must not import this file.\n")
            (spit yaml "# Keep project notes.\nextensions: {}\n")
            (with-redefs [workspace/cwd
                          (constantly (str ext-dir))

                          config/config-dir
                          (constantly (str (io/file ext-dir "global")))

                          config/global-extensions-dir
                          (constantly (io/file ext-dir "global/extensions"))

                          python-runtime/ensure-project!
                          identity]

              (expect (throws? Exception
                               #(pyx/install-package!
                                  (str source)
                                  {:save true :project true :directory directory})))
              (expect (= "# Keep project notes.\nextensions: {}\n" (slurp yaml)))
              (with-redefs [config/save-extension-declaration!
                            (fn [& _]
                              (throw (ex-info "Fixture save failure" {})))]
                (expect (= "Fixture save failure"
                           (try (pyx/install-package!
                                  (str source)
                                  {:trust true :save true :project true :directory directory})
                                nil
                                (catch Exception error (.getMessage error))))))
              (expect (not (.exists (io/file directory "vis-saved-fixture" "current")))
                      "A failed config write removes only the newly admitted link")
              (expect (= "# Keep project notes.\nextensions: {}\n" (slurp yaml)))
              (let [manual (pyx/install-package! (str source)
                                                 {:trust true :project true :directory directory})]
                (expect (nil? (get manual "saved_config")))
                (expect (= "# Keep project notes.\nextensions: {}\n" (slurp yaml))))
              (let [result
                    (pyx/install-package!
                      (str source)
                      {:trust true :save true :project true :directory directory})

                    project
                    (first (filter #(= "project" (:scope %)) (config/extension-package-scopes)))]

                (expect (= (str yaml) (get result "saved_config")))
                (expect (nil? (get result "save_state")) "Rollback internals stay inside the host")
                (expect (str/includes? (slurp yaml) "# Keep project notes."))
                (expect (= (.getCanonicalPath source)
                           (get-in project [:packages "vis-saved-fixture" "source"])))
                (expect (= ["cached"]
                           (mapv #(get % "status")
                                 (pyx/sync-packages! {:trust true :project true})))))))))))))

(defdescribe
  sync-reports-removed-declaration-as-orphaned
  (it
    "sync reports removed declaration as orphaned"
    (#'fixtures/with-shared-packages
     (fn [_]
       (#'fixtures/with-fresh-loaded
        {}
        (fn [_ {:keys [ext-dir]}]
          (let [source
                (doto (io/file ext-dir "source") .mkdirs)

                directory
                (str (io/file ext-dir ".vis/extensions"))

                yaml
                (io/file ext-dir "vis.yml")

                empty-root
                (doto (io/file ext-dir "empty") .mkdirs)

                statuses
                #(mapv (fn [result]
                         (get result "status"))
                       (pyx/sync-packages! %))]

            (spit (io/file source "pyproject.toml")
                  (str "[project]\nname='vis-orphan-fixture'\nversion='1.0.0'\n"
                       "description='Orphan extension fixture'\nrequires-python='>=3.11'\n"
                       "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\n"))
            (spit (io/file source "extension.py") "# Source admission must not import this file.\n")
            (spit yaml "extensions: {}\n")
            (with-redefs [workspace/cwd
                          (constantly (str ext-dir))

                          config/config-dir
                          (constantly (str (io/file ext-dir "global")))

                          config/global-extensions-dir
                          (constantly (io/file ext-dir "global/extensions"))

                          python-runtime/ensure-project!
                          identity]

              (pyx/install-package! (str source)
                                    {:trust true :save true :project true :directory directory})
              (expect (= ["cached"] (statuses {:trust true :project true})))
              (spit yaml "extensions: {}\n")
              (expect (= ["orphaned"] (statuses {:trust true :project true}))
                      "Removing a declaration reports the installed package without --prune")
              (expect (.exists (io/file directory "vis-orphan-fixture" "current"))
                      "Sync without --prune keeps the installed link"))
            (with-redefs [workspace/cwd
                          (constantly (str empty-root))

                          config/config-dir
                          (constantly (str (io/file empty-root "global")))

                          config/global-extensions-dir
                          (constantly (io/file empty-root "global/extensions"))]

              (spit (io/file empty-root "vis.yml") "extensions: {}\n")
              (expect (= [] (statuses {:trust true})))
              (expect (not (.exists (io/file empty-root ".vis")))
                      "An empty scope without a sync receipt creates no directory or lock")
              (expect (not (.exists (io/file empty-root "global"))))))))))))

(defdescribe
  project-open-prepares-each-package-environment-once
  (it
    "opening a project checks each declared package environment once"
    (#'fixtures/with-shared-packages
     (fn [packages]
       (#'fixtures/with-fresh-loaded
        {}
        (fn [_ {:keys [ext-dir]}]
          (let [source
                (doto (io/file ext-dir "source") .mkdirs)

                directory
                (str (io/file ext-dir ".vis/extensions"))

                checked
                (atom [])]

            (spit (io/file source "pyproject.toml")
                  (str "[project]\nname='vis-once-fixture'\nversion='1.0.0'\n"
                       "description='Single preparation fixture'\nrequires-python='>=3.11'\n"
                       "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\n"))
            (spit (io/file source "extension.py")
                  (str "from blockether import vis\n"
                       "def ping():\n    \"Answer a fixed reply.\"\n    return 'pong'\n"
                       "ext = vis.Extension(name='vis-once-fixture', description='Single preparation fixture', alias='once')\next.tool(ping, activity=vis.activity.Activity(label='Ping fixture', show_start=False))\n"))
            (spit (io/file ext-dir "vis.yml") "extensions: {}\n")
            (with-redefs [workspace/cwd
                          (constantly (str ext-dir))

                          config/config-dir
                          (constantly (str (io/file ext-dir "global")))

                          config/global-extensions-dir
                          (constantly (io/file ext-dir "global/extensions"))

                          python-runtime/ensure-project!
                          (fn [project]
                            (swap! checked conj (.getCanonicalPath (io/file project)))
                            packages)]

              (pyx/install-package! (str source)
                                    {:trust true :save true :project true :directory directory})
              (reset! checked [])
              (let [result (pyx/prepare-project! (str ext-dir))]
                (expect (zero? (:failed result)) (pr-str result)))
              ;; Sync checks the package environment; the loader reuses that result.
              (expect (= 1 (count @checked)) (pr-str @checked))
              (expect (some? (#'fixtures/registered "vis-once-fixture")))))))))))
