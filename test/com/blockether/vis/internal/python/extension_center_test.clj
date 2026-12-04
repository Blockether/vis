(ns com.blockether.vis.internal.python.extension-center-test
  "Legacy package sync, dependency preparation, and source reload.
   All storage and dependency indexes are test-owned. No live gateway or PyPI."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [com.blockether.vis.internal.python.extensions-test :as fixtures]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]])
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
                  (let [current (io/file (first (:dirs opts)) "vis-center-greeter/current")]
                    (io/make-parents current)
                    (Files/createSymbolicLink (.toPath current) (.toPath source)
                                              (make-array FileAttribute 0))))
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

(defdescribe retains-the-claim-for-a-loaded-release
  (it "keeps a claim on a loaded release so prune cannot remove it (#444)"
      (let [directory (#'fixtures/temp-dir)
            snapshot (doto (io/file directory "vis-release-fixture" "1.0.0") .mkdirs)
            current (io/file directory "vis-release-fixture" "current")]
        (spit (io/file snapshot "receipt.json") "{}")
        (Files/createSymbolicLink (.toPath current) (.getFileName (.toPath snapshot))
                                  (make-array FileAttribute 0))
        (#'pyx/claim-package-snapshot! current)
        (expect (= :held (paths/claim-state snapshot))))))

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
             (spit yaml "extensions:
  vis-orphan-fixture:
    source: ./source
")
            (with-redefs [workspace/cwd
                          (constantly (str ext-dir))

                          config/config-dir
                          (constantly (str (io/file ext-dir "global")))

                          config/global-extensions-dir
                          (constantly (io/file ext-dir "global/extensions"))

                          python-runtime/ensure-project!
                          identity]

               (expect (= ["installed"] (statuses {:trust true :project true})))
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
             (spit (io/file ext-dir "vis.yml") "extensions:
  vis-once-fixture:
    source: ./source
")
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

               (expect (= ["installed"] (mapv #(get % "status") (pyx/sync-packages! {:trust true :project true}))))
              (reset! checked [])
              (let [result (pyx/prepare-project! (str ext-dir))]
                (expect (zero? (:failed result)) (pr-str result)))
              ;; Sync checks the package environment; the loader reuses that result.
              (expect (= 1 (count @checked)) (pr-str @checked))
              (expect (some? (#'fixtures/registered "vis-once-fixture")))))))))))
