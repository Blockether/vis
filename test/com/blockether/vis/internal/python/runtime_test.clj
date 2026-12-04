(ns com.blockether.vis.internal.python.runtime-test
  "Getting the interpreter onto a machine that has none.

   The download itself is not exercised here — a suite that fetched 25 MB to
   prove HTTP works would be testing GitHub. What IS exercised is everything
   around it: the asset a version and platform name, the unpack that has to keep
   symlinks and execute bits, and the promise that a runtime already resolvable
   is never touched."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis-python-runtime :as runtime]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.gateway.runtime :as gateway-runtime]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [around defdescribe expect it set-ns-context!]])
  (:import [com.blockether.vispython Interpreter]
           [com.sun.net.httpserver HttpServer HttpHandler HttpExchange]
           [java.net InetSocketAddress]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir
  ^java.io.File [prefix]
  (test-temp/temp-dir prefix))

(set-ns-context! [(around [f]
                          ;; Preparation copies the interpreter to a stable store. Keep it out of `~/.vis`.
                          (let [store (temp-dir "vis-interpreter-store")]
                            (try (with-redefs-fn {#'python-runtime/interpreter-store
                                                  (constantly (io/file store "interpreters"))
                                                  #'python-runtime/base-pythons (atom {})}
                                   f)
                                 (finally (#'python-runtime/delete-tree! store)))))])

(defn- sample-archive
  "A tar.gz shaped like a platform release: a library, an executable under
   `bin/`, and a symlink — the three things a jar could not have carried."
  ^java.io.File []
  (let [source
        (temp-dir "vis-python-archive-src")

        out
        (io/file (temp-dir "vis-python-archive") "runtime.tar.gz")]

    (spit (io/file source "libvispython.dylib") "cdylib")
    (.mkdirs (io/file source "python" "bin"))
    (spit (io/file source "python" "bin" "python3") "#!/bin/sh\n")
    (.setExecutable (io/file source "python" "bin" "python3") true false)
    (Files/createSymbolicLink (.toPath (io/file source "python" "bin" "python"))
                              (.toPath (io/file "python3"))
                              (make-array FileAttribute 0))
    (let [^java.util.List command
          ["tar" "czf" (.getAbsolutePath out) "-C" (.getAbsolutePath source) "."]

          process
          (.start (ProcessBuilder. command))]

      (.waitFor process))
    out))

(defdescribe archive-url-names-the-release-asset-test
             (it "the asset a version and platform resolve to, on the runtime's own release"
                 (expect (= (str
                              "https://github.com/Blockether/vis-python-runtime/releases/download"
                              "/v0.1.0/vis-python-runtime-darwin-arm64-0.1.0.tar.gz")
                            (python-runtime/archive-url "0.1.0" "darwin-arm64")))))

(defdescribe install-archive-keeps-what-an-interpreter-needs-test
             (it "modes and symlinks survive, because `tar` unpacks and a jar never could"
                 (let [home (io/file (temp-dir "vis-python-home") "0.1.0")]
                   (#'python-runtime/install-archive! (sample-archive) home)
                   (expect (.isFile (io/file home "libvispython.dylib")))
                   (expect (.canExecute (io/file home "python" "bin" "python3"))
                           "pip runs the interpreter as a program")
                   (expect (Files/isSymbolicLink (.toPath (io/file home "python" "bin" "python")))
                           "the vendored tree links its own names")))
             (it "the staging directory is gone, so an installation is whole or absent"
                 (let [home (io/file (temp-dir "vis-python-home") "0.1.0")]
                   (#'python-runtime/install-archive! (sample-archive) home)
                   (expect (empty? (filter #(re-find #"\.tmp\." (.getName ^java.io.File %))
                                           (.listFiles (.getParentFile home))))))))

(defdescribe
  concurrent-cold-library-provisioning-test
  (it
    "concurrent cold library provisioning"
    ;; Startup extension loading and an HTTP MCP probe can provision concurrently.
    (let [home
          (temp-dir "vis-concurrent-runtime")

          prior-home
          (System/getProperty "user.home")

          selected
          (atom nil)

          downloads
          (atom 0)

          installs
          (atom 0)

          entered
          (promise)

          release
          (promise)

          second-thread
          (promise)]

      (try (System/setProperty "user.home" (str home))
           (with-redefs-fn {#'python-runtime/resolved-library #(deref selected)
                            #'python-runtime/download! (fn [_ archive]
                                                         (swap! downloads inc)
                                                         (deliver entered true)
                                                         @release
                                                         (io/make-parents archive)
                                                         (spit archive "fixture"))
                            #'python-runtime/install-archive!
                            (fn [_ destination]
                              (swap! installs inc)
                              (.mkdirs ^java.io.File destination)
                              (spit (io/file destination (runtime/library-name (runtime/platform)))
                                    "fixture"))
                            #'runtime/use-library!
                            (fn [destination]
                              (reset! selected (str (io/file destination
                                                             (runtime/library-name
                                                               (runtime/platform))))))}
             (fn []
               (let [first-call (future (python-runtime/ensure-library!))]
                 (try (expect (true? (deref entered 5000 false)))
                      (let [second-call (future (deliver second-thread (Thread/currentThread))
                                                (python-runtime/ensure-library!))]
                        (try (let [thread (deref second-thread 5000 nil)]
                               (expect (some? thread))
                               ;; Wait for either the protected monitor or an overlapping download.
                               (loop [remaining 5000]
                                 (when (and (pos? remaining)
                                            (= 1 @downloads)
                                            (not= Thread$State/BLOCKED (.getState ^Thread thread)))
                                   (Thread/sleep 1)
                                   (recur (dec remaining))))
                               (expect (= Thread$State/BLOCKED (.getState ^Thread thread)))
                               (expect (= 1 @downloads)))
                             (deliver release true)
                             (expect (= (deref first-call 5000 ::timeout)
                                        (deref second-call 5000 ::timeout)
                                        @selected))
                             (expect (= 1 @installs))
                             (expect (= @selected (python-runtime/ensure-library!)))
                             (expect (= 1 @downloads))
                             (finally (deliver release true) (future-cancel second-call))))
                      (finally (deliver release true) (future-cancel first-call))))))
           (finally (System/setProperty "user.home" prior-home)
                    (#'python-runtime/delete-tree! home))))))

(defdescribe
  failed-library-provisioning-can-retry-test
  (it
    "failed library provisioning can retry"
    (let [home
          (temp-dir "vis-runtime-retry")

          prior-home
          (System/getProperty "user.home")

          selected
          (atom nil)

          attempts
          (atom 0)]

      (try (System/setProperty "user.home" (str home))
           (with-redefs-fn
             {#'python-runtime/resolved-library #(deref selected)
              #'python-runtime/download! (fn [_ _]
                                           (when (= 1 (swap! attempts inc))
                                             (throw (ex-info "fixture download failure" {}))))
              #'python-runtime/install-archive!
              (fn [_ destination]
                (.mkdirs ^java.io.File destination)
                (spit (io/file destination (runtime/library-name (runtime/platform))) "fixture"))
              #'runtime/use-library! (fn [destination]
                                       (reset! selected (str (io/file destination
                                                                      (runtime/library-name
                                                                        (runtime/platform))))))}
             (fn []
               (expect (= "fixture download failure"
                          (try (python-runtime/ensure-library!)
                               (catch clojure.lang.ExceptionInfo error (ex-message error)))))
               ;; Retry from a different thread: an unreleased lock must not pass.
               (let [retry (future (python-runtime/ensure-library!))]
                 (try (expect (= (deref retry 5000 ::timeout) @selected))
                      (expect (= 2 @attempts))
                      (finally (future-cancel retry))))))
           (finally (System/setProperty "user.home" prior-home)
                    (#'python-runtime/delete-tree! home))))))

(defdescribe
  ensure-library-answers-a-real-runtime-test
  (it
    "the interpreter this machine runs — already resolvable, or fetched once — and the same one on the next call"
    (let [library (python-runtime/ensure-library!)]
      (expect (.isFile (io/file library)))
      (expect (= library (python-runtime/ensure-library!)))
      (expect (= library (:path (runtime/resolve-library)))))))

(defdescribe runtime-claim-test
  (it "refuses to return a cached interpreter when it cannot acquire its claim"
      (let [dir (temp-dir "vis-python-claim")
            library (io/file dir "libvispython.fixture")]
        (try
          (spit library "fixture")
          (.mkdir (io/file dir ".vis-live"))
          (with-redefs-fn {#'python-runtime/resolved-library (constantly (str library))
                           #'python-runtime/store-version-dir (fn [kind _] (when (= "runtime" kind) dir))
                           #'paths/with-claim-lock (fn [_ f] (f))}
            #(expect (= :vis/claim-unavailable
                        (try (python-runtime/ensure-library!)
                             (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
          (finally (#'python-runtime/delete-tree! dir))))))

(defdescribe
  pip-index-from-vis-yaml-test
  (it
    "pip index from vis yaml"
    (let [dir
          (temp-dir "vis-pip-config")

          yml
          (io/file dir "vis.yml")

          calls
          (atom [])

          refreshes
          (atom 0)]

      (try (with-redefs [config/load-config-raw
                         #(@#'config/read-yaml-config-map (str yml))

                         runtime/pip-install!
                         (fn [opts specs]
                           (swap! calls conj [opts specs])
                           {:exit 0 :out ""})

                         runtime/exec!
                         (fn [& _]
                           (swap! refreshes inc))]

             (spit yml "python:\n  index_url: https://gateway.example.com/simple\n")
             (expect (= "https://gateway.example.com/simple"
                        (get-in (config/load-config false) [:runtime-settings "python" "index_url"])))
             (expect (= 0 (:exit (python-runtime/pip-install! ["pytest==8.4.0"]))))
             (expect (= [{} ["--index-url" "https://gateway.example.com/simple" "pytest==8.4.0"]]
                        (last @calls)))
             (spit yml "python:\n  index_url: https://gateway.example.com/other/simple\n")
             (python-runtime/pip-install! ["six"])
             (expect (= [{} ["--index-url" "https://gateway.example.com/other/simple" "six"]]
                        (last @calls)))
             (spit yml "python: {}\n")
             (python-runtime/pip-install! ["six"])
             (expect (= [{} ["six"]] (last @calls)))
             (expect (= 3 @refreshes)))
           (finally (io/delete-file yml true) (io/delete-file dir true))))))

(defdescribe pip-index-invalid-config-does-not-install-test
             (it "pip index invalid config does not install"
                 ;; The live config reader is lenient; the install boundary must still refuse
                 ;; invalid settings rather than silently installing from a different index.
                 (doseq [value [nil "" " " 42 ["https://gateway.example.com/simple"] "--no-index"
                                "https://user:password@gateway.example.com/simple"
                                "https://gateway.example.com/simple?token=fixture"
                                "https://gateway.example.com/simple#fragment"]]
                   (let [calls (atom 0)]
                     (with-redefs [config/load-config-raw (constantly {"runtime_settings" {"python" {"index_url"
                                                                                 value}}})
                                   runtime/pip-install! (fn [& _]
                                                          (swap! calls inc))]

                       (expect (re-find #"python.index_url"
                                        (try (python-runtime/pip-install! ["six"])
                                             "no error"
                                             (catch clojure.lang.ExceptionInfo e (ex-message e)))))
                       (expect (zero? @calls)))))))

(defdescribe
  pip-requests-index-from-vis-yaml-test
  (it "pip requests index from vis yaml"
      ;; Exercise the real runtime/pip boundary against an offline index. A 404 is
      ;; deliberate: the fixture must never fetch or install a distribution.
      (python-runtime/ensure-library!)
      (let [dir
            (temp-dir "vis-pip-index")

            yml
            (io/file dir "vis.yml")

            requests
            (atom [])

            server
            (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)

            install!
            runtime/pip-install!]

        (.createContext server
                        "/"
                        (reify
                          HttpHandler
                            (handle [_ exchange]
                              (let [^HttpExchange exchange exchange]
                                (swap! requests conj (str (.getRequestURI exchange)))
                                (.sendResponseHeaders exchange 404 -1)
                                (.close exchange)))))
        (.start server)
        (try (spit yml
                   (str "python:\n  index_url: http://127.0.0.1:"
                        (.getPort (.getAddress server))
                        "/simple\n"))
             (with-redefs [config/load-config-raw
                           #(@#'config/read-yaml-config-map (str yml))

                           runtime/pip-install!
                           (fn [opts specs]
                             (install! (assoc opts :target (str (io/file dir "packages"))) specs))]

               (let [result (python-runtime/pip-install! ["--isolated" "--proxy" "" "--retries" "0"
                                                          "--timeout" "3" "--no-cache-dir"
                                                          "vis-index-fixture-missing"])]
                 (expect (= 1 (:exit result)))
                 (expect (= ["/simple/vis-index-fixture-missing/"] @requests))
                 (expect (some #{"--only-binary=:all:"} (:command result)))))
             (finally (.stop server 0)
                      (doseq [f (reverse (file-seq dir))]
                        (io/delete-file f true)))))))

(defdescribe
  manual-project-uses-uv-check-test
  (it "manual project uses uv check"
      ;; #183: readiness belongs to uv, not Vis fingerprints or a shared-package marker.
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-manual-uv")

            packages
            (doto (io/file project "custom-env/site-packages") .mkdirs)

            calls
            (atom [])]

        (try (with-redefs-fn {#'python-runtime/shared-project? (constantly false)
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/bundled-uv! (constantly "/bundled/uv")
                              #'python-runtime/run-uv!
                              (fn [cwd args]
                                (expect (= project cwd))
                                (swap! calls conj args)
                                (when (= "run" (second args))
                                  (str "VIS_PROJECT_SITE=" (pr-str (str packages)) "\n")))}
               (fn []
                 (expect (= (.getCanonicalFile packages) (python-runtime/prepared-project project)))
                 (expect (= (into ["/bundled/uv" "sync" "--check"]
                                  (#'python-runtime/embedded-python))
                            (first @calls)))
                 (expect (= ["/bundled/uv" "run" "--no-sync" "--python"
                             (com.blockether.vispython.Interpreter/pythonExecutable)
                             "--no-python-downloads" "python" "-I" "-B" "-c"]
                            (vec (take 10 (second @calls)))))
                 (expect (= 2 (count @calls)))))
             (finally (doseq [file (reverse (file-seq project))]
                        (io/delete-file file true)))))))

(defdescribe
  manual-project-sync-advice-uses-current-directory-test
  (it "manual project sync advice uses current directory"
      (python-runtime/ensure-library!)
      (let [current
            (.getCanonicalFile (io/file (System/getProperty "user.dir")))

            elsewhere
            (temp-dir "vis manual uv other")]

        (try (with-redefs-fn {#'python-runtime/shared-project? (constantly false)
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/bundled-uv! (constantly "/bundled/uv")
                              #'python-runtime/run-uv! (fn [_ _]
                                                         (throw (ex-info "uv sync failed" {})))}
               (fn []
                 (let [same-dir
                       (try (python-runtime/prepared-project current)
                            (catch clojure.lang.ExceptionInfo e e))

                       other-dir
                       (try (python-runtime/prepared-project elsewhere)
                            (catch clojure.lang.ExceptionInfo e e))]

                   (expect (= (str "uv sync failed\nRun vis-agent python uv sync --project ."
                                   " --python "
                                   (paths/shell-path
                                     (com.blockether.vispython.Interpreter/pythonExecutable))
                                   " --no-python-downloads, then /reload.")
                              (.getMessage same-dir)))
                   (expect (= (str "uv sync failed\nRun vis-agent python uv sync --project "
                                   (paths/shell-path (.getCanonicalPath elsewhere))
                                   " --python "
                                   (paths/shell-path
                                     (com.blockether.vispython.Interpreter/pythonExecutable))
                                   " --no-python-downloads, then /reload.")
                              (.getMessage other-dir)))
                   (expect (= ::python-runtime/project-sync-required (:type (ex-data same-dir)))))))
             (finally (doseq [file (reverse (file-seq elsewhere))]
                        (io/delete-file file true)))))))

(defdescribe
  manual-project-refuses-a-foreign-interpreter-test
  (it "rejects a foreign interpreter before the package probe or any installation"
      ;; uv sync --check alone accepts an environment from another Python.
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-manual-foreign-python")

            packages
            (doto (io/file project ".venv/site-packages") .mkdirs)

            config
            (io/file project ".venv/pyvenv.cfg")

            calls
            (atom [])]

        (try (spit config "home = /foreign/python/bin\n")
             (with-redefs-fn {#'python-runtime/bundled-uv! (constantly "/bundled/uv")
                              #'python-runtime/run-uv!
                              (fn [_ args]
                                (swap! calls conj args)
                                (case (second args)
                                  "workspace"
                                  (str project)

                                  "export"
                                  (do (spit (nth args
                                                 (inc (.indexOf ^java.util.List args
                                                                "--output-file")))
                                            "fixture-dependency==1.0\n")
                                      "")

                                  "run"
                                  (str "VIS_PROJECT_SITE=" (pr-str (str packages)) "\n")

                                  ""))}
               (fn []
                 (let [error (try (python-runtime/prepared-project project)
                                  nil
                                  (catch clojure.lang.ExceptionInfo e e))]
                   (expect (= ::python-runtime/project-sync-required (:type (ex-data error))))
                   (expect (str/includes? (str (ex-message error)) "--no-python-downloads"))
                   (expect (not-any? #(contains? #{"sync" "run"} (second %)) @calls))
                   (expect (= "home = /foreign/python/bin\n" (slurp config))))))
             (finally (#'python-runtime/delete-tree! project))))))

(defdescribe cached-interpreter-build-test
  (it "reuses the build digest after a restart and detects an updated uv"
      (let [root (temp-dir "vis-cached-build")
            python (io/file root "python3")
            uv (io/file root "uv")
            build-digest @#'python-runtime/build-digest
            calls (atom 0)]
        (try (spit python "python build")
             (spit uv "uv build")
             (with-redefs-fn {#'python-runtime/build-digest (fn [file]
                                                               (swap! calls inc)
                                                               (build-digest file))}
               (fn []
                 (let [first-name (#'python-runtime/environment-name (.getPath python))]
                   (reset! @#'python-runtime/interpreter-identities {})
                   (expect (= first-name (#'python-runtime/environment-name (.getPath python))))
                   (expect (= 1 @calls) "the next process does not hash the files again")
                   (spit uv "updated uv build")
                   (expect (not= first-name (#'python-runtime/environment-name (.getPath python))))
                   (expect (= 2 @calls)))))
             (finally (#'python-runtime/delete-tree! root))))))

(defdescribe shared-sdk-preparation-test
  (it "uses the installed interpreter for export and keeps the shared decision across calls"
      (let [project (temp-dir "vis-only-sdk")
            packages (io/file project "shared-packages")
            python (io/file project "python3")
            lock (io/file project "uv.lock")
            calls (atom [])]
        (try (.mkdirs packages)
             (spit python "embedded python")
             (spit lock "version = 1\n")
             (spit (io/file project "pyproject.toml") "[project]\nname = \"shared-sdk\"\n")
             (with-redefs-fn {#'python-runtime/embedded-executable (constantly (.getPath python))
                              #'python-runtime/bundled-uv! (constantly "/bundled/uv")
                              #'python-runtime/base-python (fn [] (throw (ex-info "unexpected stable copy" {})))
                              #'runtime/packages-dir (constantly (.getPath packages))
                              #'python-runtime/run-uv! (fn [_ args]
                                                        (swap! calls conj (second args))
                                                        (case (second args)
                                                          "workspace" (.getPath project)
                                                          "export" (do (expect (some #{(.getPath python)} args)) "")))}
               (fn []
                 (expect (= (.getCanonicalFile packages) (python-runtime/ensure-project! project)))
                 (expect (= 1 (count (filter #{"export"} @calls))))
                 (reset! calls [])
                 (expect (= (.getCanonicalFile packages) (python-runtime/ensure-project! project)))
                 (expect (empty? @calls) "a shared decision skips every uv command")
                 (spit (io/file packages "new_package.py") "VALUE = 1\n")
                 (python-runtime/ensure-project! project)
                 (expect (= 1 (count (filter #{"export"} @calls))))
                 (reset! calls [])
                 (spit lock "version = 1\n# changed\n")
                 (python-runtime/ensure-project! project)
                 (expect (= 1 (count (filter #{"export"} @calls))))))
             (finally (#'python-runtime/delete-tree! project))))))

(defdescribe pruned-private-project-test
  (it "removes the SDK and its evaluation tree from a managed environment and keeps SDK runtime packages"
      (let [project (temp-dir "vis-pruned-project")
            python (io/file project "python3")
            calls (atom [])]
        (try (spit python "embedded python")
             (spit (io/file project "pyproject.toml")
                   "[project]\nname = \"fixture\"\ndependencies = [\"vis-agent\", \"direct\"]\n")
             (spit (io/file project "uv.lock")
                   "version = 1\n[[package]]\nname = \"vis-agent\"\n")
             (with-redefs-fn {#'python-runtime/embedded-executable (constantly (.getPath python))
                              #'python-runtime/bundled-uv! (constantly "/bundled/uv")
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/base-python (constantly (.getPath python))}
               (fn []
                 (let [env (io/file project (#'python-runtime/automatic-environment))
                       site (io/file env "lib" "site-packages")
                       syncs #(filterv (fn [args] (= "sync" (second args))) @calls)
                       selection (fn [args]
                                   (->> (partition 2 1 args)
                                        (keep (fn [[flag name]] (when (= flag "--no-install-package") name)))
                                        set))]
                   (.mkdirs site)
                   (spit (io/file env "pyvenv.cfg") (str "home = " (.getPath project) "\n"))
                   (spit (io/file env ".vis-prepared.edn")
                         (pr-str {:inputs (#'python-runtime/prepared-inputs project site)
                                  :packages (.getCanonicalPath site)
                                  :managed-selection? true}))
                   (with-redefs-fn {#'python-runtime/project-packages (constantly (.getCanonicalFile site))
                                    #'python-runtime/run-uv! (fn [_ args]
                                                              (swap! calls conj args)
                                                              (case (second args)
                                                                "workspace" (.getCanonicalPath project)
                                                                "export" (do (spit (second (drop-while #(not= "--output-file" %) args))
                                                                                    (str "direct==1\ncommon==2\n"
                                                                                         (when-not (some #{"vis-agent"} args)
                                                                                           "vis-agent==1\njsonschema==4\n")
                                                                                         (when-not (some #{"--prune"} args)
                                                                                           "harbor==3\n")))
                                                                             "")
                                                                "sync" (when (and (some #{"--check"} args) (= 1 (count (syncs))))
                                                                         (throw (ex-info "environment needs sync" {})))))}
                     (fn []
                       (expect (= (.getCanonicalFile site) (python-runtime/ensure-project! project)))
                       (expect (= [#{"vis-agent" "harbor"} #{"vis-agent" "harbor"}]
                                  (mapv selection (syncs))))
                       (reset! calls [])
                       (python-runtime/ensure-project! project)
                       (expect (empty? @calls)))))))
             (finally (#'python-runtime/delete-tree! project))))))

(defdescribe workspace-preparation-concurrency-test
  (it "serializes members of one workspace without blocking another workspace"
      (let [root (temp-dir "vis-parallel-preparation")
            workspace (io/file root "workspace")
            first-project (io/file workspace "first")
            second-project (io/file workspace "second")
            other-project (io/file root "other")
            entered (promise)
            second-lookup (promise)
            release (promise)
            second-entered (promise)
            jobs (atom [])]
        (try (doseq [project [first-project second-project other-project]]
               (.mkdirs ^java.io.File project)
               (spit (io/file project "pyproject.toml") "[project]\nname = \"fixture\"\n"))
             (with-redefs-fn {#'python-runtime/embedded-executable (constantly "/fixture/python3")
                              #'python-runtime/bundled-uv! (constantly "/fixture/uv")
                              #'runtime/packages-dir (constantly (.getPath root))
                              #'python-runtime/run-uv! (fn [project _]
                                                        (when (= second-project project)
                                                          (deliver second-lookup true))
                                                        (.getCanonicalPath
                                                          ^java.io.File
                                                          (if (= project other-project) other-project workspace)))
                              #'python-runtime/shared-project? (fn [project _]
                                                                (cond (= first-project project) (do (deliver entered true)
                                                                                                   (deref release 10000 nil))
                                                                      (= second-project project) (deliver second-entered true))
                                                                true)}
               (fn []
                 (let [prepare (fn [project]
                                 (let [job (future (python-runtime/ensure-project! project))]
                                   (swap! jobs conj job)
                                   job))]
                   (try (prepare first-project)
                        (expect (deref entered 3000 false))
                        (prepare second-project)
                        (expect (deref second-lookup 3000 false))
                        (expect (= (.getCanonicalFile root) (deref (prepare other-project) 3000 :blocked)))
                        (expect (not (realized? second-entered)))
                        (finally (deliver release true)))
                   (expect (deref second-entered 3000 false)))))
             (finally (doseq [job @jobs] (future-cancel job))
                      (#'python-runtime/delete-tree! root))))))

(defdescribe
  automatic-project-preparation-test
  (it "automatic project preparation"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-auto-project")

            calls
            (atom [])]

        (try (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                         (swap! calls conj args))
                              #'python-runtime/shared-project? (constantly false)
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/project-packages (constantly project)}
               (fn []
                 (dotimes [_ 2]
                   (expect (= project (python-runtime/ensure-project! project))))
                 (expect (= 2 (count @calls)) "uv decides whether the environment needs updating")
                 (doseq [args @calls]
                   (expect (.isAbsolute (io/file (first args))))
                   (expect (= ["sync" "--check" "--offline" "--python"
                               (#'python-runtime/base-python) "--no-python-downloads"]
                              (vec (rest args)))))
                 (expect (= "cached"
                            (:stage (first (filter #(= (.getName project) (:name %))
                                                   (python-runtime/preparation-status))))))))
             (finally (doseq [file (reverse (file-seq project))]
                        (io/delete-file file true)))))))

(defdescribe automatic-project-preparation-falls-back-after-an-offline-miss
             (it "automatic project preparation falls back after an offline miss"
                 (python-runtime/ensure-library!)
                 (let [project
                       (temp-dir "vis-cold-project")

                       calls
                       (atom [])]

                   (try (with-redefs-fn {#'python-runtime/run-uv!
                                         (fn [_ args]
                                           (swap! calls conj (vec (rest args)))
                                           (when (= 1 (count @calls))
                                             (throw (ex-info "Environment needs sync" {}))))
                                         #'python-runtime/shared-project? (constantly false)
                                         #'python-runtime/remove-environment-shell! (constantly nil)
                                         #'python-runtime/runtime-environment? (constantly true)
                                         #'python-runtime/project-packages (constantly project)}
                          (fn []
                            (expect (= project (python-runtime/ensure-project! project)))
                            (expect (= [["sync" "--check" "--offline" "--python"
                                         (#'python-runtime/base-python) "--no-python-downloads"]
                                        ["sync" "--python" (#'python-runtime/base-python)
                                         "--no-python-downloads"]]
                                       @calls))
                            (expect (= "ready"
                                       (:stage (first (filter
                                                        #(= (.getName project) (:name %))
                                                        (python-runtime/preparation-status))))))))
                        (finally (doseq [file (reverse (file-seq project))]
                                   (io/delete-file file true)))))))

;; Issue #407: a verified preparation skips uv until the project, lock or environment changes.
(defdescribe
  automatic-project-preparation-reuses-a-stamped-environment
  (it
    "skips uv while the stamped inputs are unchanged"
    (python-runtime/ensure-library!)
    (let [project
          (temp-dir "vis-stamped-project")

          site
          (io/file project
                   (#'python-runtime/automatic-environment)
                   "lib"
                   "python3.14"
                   "site-packages")

          calls
          (atom [])]

      (try (spit (io/file project "pyproject.toml") "[project]\nname = \"stamped\"\n")
           (spit (io/file project "uv.lock") "version = 1\n")
           (.mkdirs site)
           (spit (io/file project (#'python-runtime/automatic-environment) "pyvenv.cfg")
                 "home = /embedded/bin\n")
           (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                       (if (= "workspace" (second args))
                                                         (.getCanonicalPath project)
                                                         (swap! calls conj (second args))))
                            #'python-runtime/shared-project? (constantly false)
                            #'python-runtime/runtime-environment? (constantly true)
                            #'python-runtime/project-packages (fn [_]
                                                                (.getCanonicalFile site))}
             (fn []
               (let [packages
                     (.getCanonicalFile site)

                     prepare!
                     #(do (reset! calls [])
                          (expect (= packages (python-runtime/ensure-project! project)))
                          @calls)]

                 (expect (= ["sync"] (prepare!)) "the first preparation asks uv")
                 (expect (= [] (prepare!)) "an unchanged project skips uv")
                 (spit (io/file project "uv.lock") "version = 1\n# changed\n")
                 (expect (= ["sync"] (prepare!)) "a changed lock asks uv again")
                 (expect (= [] (prepare!)))
                 (.setLastModified site 1793827326498)
                 (expect (= ["sync"] (prepare!)))
                 ;; tar, cp and image layers keep whole seconds of an mtime.
                 (.setLastModified site 1793827326000)
                 (expect (= [] (prepare!)) "an mtime without its milliseconds keeps the stamp")
                 (.setLastModified site (- (.lastModified site) 60000))
                 (expect (= ["sync"] (prepare!)) "a changed environment asks uv again")
                 (.delete
                   (io/file project (#'python-runtime/automatic-environment) ".vis-prepared.json"))
                 (expect (= []
                            (do (#'python-runtime/stamp-synced-project!
                                 ["sync" (str "--project=" (.getPath project))])
                                (prepare!)))
                         "a successful vis-agent python uv sync stamps the project"))))
           (finally (#'python-runtime/delete-tree! project)))))
  ;; A shared stamp would skip uv after text moved between two input files.
  (it "keeps the inputs of a stamp apart"
      (let [digest #'python-runtime/digest-parts]
        (expect (not= (digest ["ab" "c"]) (digest ["a" "bc"])))
        (expect (not= (digest [["a"] "b"]) (digest ["a" ["b"]])))
        (expect (not= (digest ["1"]) (digest [1])))
        (expect (= "0ae764bffd3a17b6454c8d9ebf712311d9b92efce67a4e4ea4f095fc05ed0122"
                   (digest ["a" 1 nil])))))
  ;; A container image holds a prepared, read-only environment; a failed stamp must not fail it.
  (it "prepares a read-only environment with the uv check alone"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-read-only-project")

            environment
            (io/file project (#'python-runtime/automatic-environment))

            site
            (io/file environment "lib" "python3.14" "site-packages")

            calls
            (atom [])]

        (try (spit (io/file project "pyproject.toml") "[project]\nname = \"read-only\"\n")
             (spit (io/file project "uv.lock") "version = 1\n")
             (.mkdirs site)
             (spit (io/file environment "pyvenv.cfg") "home = /embedded/bin\n")
             (.setWritable environment false false)
             (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                         (if (= "workspace" (second args))
                                                           (.getCanonicalPath project)
                                                           (swap! calls conj (second args))))
                              #'python-runtime/shared-project? (constantly false)
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/project-packages (fn [_]
                                                                  (.getCanonicalFile site))}
               (fn []
                 (expect (= (.getCanonicalFile site) (python-runtime/ensure-project! project)))
                 (expect (= ["sync"] @calls) "only the offline check runs")
                 (expect (not (.exists (io/file environment ".vis-prepared.json"))))))
             (finally (.setWritable environment true false)
                      (#'python-runtime/delete-tree! project)))))
  ;; #498: preparation compiled every site package under the load lock for 30 s. Only an
  ;; explicit `uv sync` compiles, so a worker imports without a compile (#407).
  (it "prepares a new installation without a compile; an explicit sync compiles it"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-compiled-project")

            prefix
            (temp-dir "vis-compiled-prefix")

            site
            (io/file project
                     (#'python-runtime/automatic-environment)
                     "lib"
                     "python3.14"
                     "site-packages")]

        (try (spit (io/file project "pyproject.toml") "[project]\nname = \"compiled\"\n")
             (spit (io/file project "extension.py") "VALUE = 1\n")
             (.mkdirs site)
             (spit (io/file site "dependency.py") "VALUE = 2\n")
             (spit (io/file project (#'python-runtime/automatic-environment) "pyvenv.cfg")
                   "home = /embedded/bin\n")
             ;; #498: another interpreter build's environment. Its compile held the load lock.
             (io/make-parents (io/file project ".venv-000000000000" "sibling.py"))
             (spit (io/file project ".venv-000000000000" "sibling.py") "VALUE = 3\n")
             (java.nio.file.Files/createSymbolicLink (.toPath (io/file project "linked"))
                                                     (.toPath (io/file ".venv-000000000000"))
                                                     (make-array java.nio.file.attribute.FileAttribute
                                                                 0))
             (io/make-parents (io/file project ".src" "hidden_source.py"))
             (spit (io/file project ".src" "hidden_source.py") "VALUE = 4\n")
             (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                         (cond (= "workspace" (second args)) (.getCanonicalPath project)
                                                               (some #{"--check"} args)
                                                           (throw (ex-info "not ready" {}))))
                              #'python-runtime/shared-project? (constantly false)
                              #'python-runtime/runtime-environment? (constantly true)
                              #'python-runtime/remove-environment-shell! (fn [_])
                              #'python-runtime/pycache-prefix (constantly (str prefix))
                              #'python-runtime/project-packages (fn [_]
                                                                  (.getCanonicalFile site))}
               (fn []
                 (python-runtime/ensure-project! project)
                 (expect (.isFile (io/file project
                                           (#'python-runtime/automatic-environment)
                                           ".vis-prepared.json")))
                 (expect (not-any? #(str/ends-with? (.getName ^java.io.File %) ".pyc")
                                   (file-seq prefix)))
                 (#'python-runtime/compile-bytecode! project (.getCanonicalFile site))
                 (let [compiled (->> (file-seq prefix)
                                     (map #(.getName ^java.io.File %))
                                     (filter #(str/ends-with? % ".pyc"))
                                     set)]
                   (expect (some #(str/starts-with? % "extension.") compiled))
                   (expect (some #(str/starts-with? % "dependency.") compiled))
                   (expect (some #(str/starts-with? % "hidden_source.") compiled))
                   (expect (not-any? #(str/starts-with? % "sibling.") compiled)))))
             (finally (#'python-runtime/delete-tree! project)
                      (#'python-runtime/delete-tree! prefix))))))

;; User report 2026-10-30: graphify failed with "No module named graphify". A native run
;; rebuilt the shared `.venv` of an extension under a running JVM gateway.
(defdescribe automatic-environment-per-interpreter-test
             (it "gives the JVM and the native interpreter separate environments"
                 (let [jvm-python
                       "/home/user/.vis/python/runtime/0.5.25/darwin-arm64/python/bin/python3"

                       jvm
                       (#'python-runtime/environment-name jvm-python)

                       native
                       (#'python-runtime/environment-name
                        "/opt/vis/vis-agent-python/python/bin/python3")]

                   (expect (not= jvm native))
                   (expect (= jvm (#'python-runtime/environment-name jvm-python)))
                   ;; Extension scans and snapshots skip these directories by this prefix.
                   (expect (every? #(str/starts-with? % ".venv-") [jvm native]))))
             ;; A declared project keeps its manually synced `.venv` and its editable paths.
             (it "keeps a project .venv of this Python and leaves another Python's .venv alone"
                 (python-runtime/ensure-library!)
                 (let [project
                       (temp-dir "vis-own-venv")

                       config
                       (io/file project ".venv" "pyvenv.cfg")

                       own-home
                       (.getParent (io/file (Interpreter/pythonExecutable)))]

                   (try (io/make-parents config)
                        (spit config (str "home = " own-home "\n"))
                        (expect (= ".venv" (#'python-runtime/own-venv project)))
                        (spit config "home = /other/embedded/python/bin\n")
                        (expect (nil? (#'python-runtime/own-venv project)))
                        (finally (#'python-runtime/delete-tree! project))))))

;; Verifier report on #486: eight first callers in a fresh JVM copied the interpreter at once
;; through one staging path. They got mixed bases, a failed copy and a nested `python/` tree.
(defdescribe
  interpreter-copy-under-parallel-callers-test
  (it "gives every parallel first caller the same complete copy"
      (python-runtime/ensure-library!)
      (let [root
            (temp-dir "vis-interpreter-race")

            store
            (io/file root "interpreters")

            python
            (Interpreter/pythonExecutable)

            home
            (#'python-runtime/interpreter-home (.getCanonicalFile (io/file python)))

            ;; A copy has no SDK packages of a release; its start check writes bytecode files.
            files
            (fn [^java.io.File dir]
              (count (filter #(and (.isFile ^java.io.File %)
                                   (not (str/starts-with? (.getName ^java.io.File %) ".vis-"))
                                   (not (re-find #"vis-sdk-packages|\.pyc$" (str %))))
                             (file-seq dir))))

            start
            (java.util.concurrent.CountDownLatch. 1)]

        (try
          (with-redefs-fn {#'python-runtime/interpreter-store (constantly store)
                           #'python-runtime/base-pythons (atom {})}
            (fn []
              (let [callers
                    (doall (repeatedly 8 #(future (.await start) (#'python-runtime/base-python))))

                    _
                    (.countDown start)

                    bases
                    (set (map deref callers))

                    copy
                    (io/file store (subs (#'python-runtime/interpreter-identity python) 0 12))]

                (expect (= 1 (count bases)) (str "different bases: " bases))
                (expect (str/starts-with? (first bases) (.getPath store))
                        "a caller did not get the stable copy")
                (expect (= (files home) (files copy)) "the copy is not the interpreter tree")
                (expect (= [(.getName copy)] (vec (remove #(str/starts-with? % ".") (.list store))))
                        "staging directories stay in the store"))))
          (finally (#'python-runtime/delete-tree! root))))))

;; Verifier report on #486: a copy with an intact executable and a deleted `os.py` passed the
;; digest check, so environments used an interpreter that could not start.
(defdescribe
  interpreter-copy-with-damaged-library-test
  (it "replaces a copy whose standard library is damaged"
      (python-runtime/ensure-library!)
      (let [root
            (temp-dir "vis-interpreter-damage")

            store
            (io/file root "interpreters")

            python
            (Interpreter/pythonExecutable)]

        (try (with-redefs-fn {#'python-runtime/interpreter-store (constantly store)
                              #'python-runtime/base-pythons (atom {})}
               (fn []
                 (let [base
                       (#'python-runtime/base-python)

                       copy
                       (io/file store (subs (#'python-runtime/interpreter-identity python) 0 12))

                       os-py
                       (first (filter #(and (= "os.py" (.getName ^java.io.File %))
                                            (re-find #"/lib/python3\.\d+/os\.py$"
                                                     (.getPath ^java.io.File %)))
                                      (file-seq copy)))]

                   (expect (some? os-py) "the copy has no standard library os.py")
                   (io/delete-file os-py)
                   (reset! @#'python-runtime/base-pythons {})
                   (expect (= base (#'python-runtime/base-python)))
                   (expect (.isFile ^java.io.File os-py) "the damaged copy was not replaced")
                   (expect (#'python-runtime/interpreter-starts? (io/file base))))))
             (finally (#'python-runtime/delete-tree! root))))))

;; Issue #486: each install of one interpreter build named its own `.venv-<hash>`, so the
;; first session of each new engine copy prepared every installed extension again (41-53 s).
(defdescribe
  automatic-environment-per-interpreter-build-test
  (it
    "shares one environment between installs of one build and runs uv only for the first"
    (let [root
          (temp-dir "vis-interpreter-builds")

          install!
          (fn [dir build]
            (let [bin (io/file root dir "python" "bin")]
              (.mkdirs bin)
              (spit (io/file bin "python3") build)
              (spit (io/file bin "uv") "uv 1")
              (.getPath (io/file bin "python3"))))

          first-install
          (install! "release-a" "build 1")

          second-install
          (install! "release-b" "build 1")

          other-build
          (install! "release-c" "build 2")

          store
          (io/file root "state" "interpreters")

          project
          (io/file root "extension")

          python
          (atom first-install)

          syncs
          (atom [])

          environment
          #(io/file project (#'python-runtime/automatic-environment))

          site
          #(io/file (environment) "lib" "site-packages")]

      (try (expect (= (#'python-runtime/environment-name first-install)
                      (#'python-runtime/environment-name second-install)))
           (expect (not= (#'python-runtime/environment-name first-install)
                         (#'python-runtime/environment-name other-build)))
           (.mkdirs project)
           (spit (io/file project "pyproject.toml") "[project]\nname = \"shared\"\n")
           (with-redefs-fn
             {#'python-runtime/embedded-executable (fn []
                                                     @python)
              #'python-runtime/interpreter-store (constantly store)
              ;; The fake builds are text files, not programs.
              #'python-runtime/interpreter-starts? (constantly true)
              #'python-runtime/shared-project? (constantly false)
              #'python-runtime/compile-bytecode! (fn [_ _])
              #'python-runtime/project-packages (fn [_]
                                                  (.getCanonicalFile ^java.io.File (site)))
              #'python-runtime/run-uv!
              (fn [_ args]
                (let [base (second (drop-while #(not= "--python" %) args))]
                  (cond (some #{"workspace"} args) (.getCanonicalPath project)
                        (some #{"--check"} args) (when-not (.isFile (io/file (environment)
                                                                             "pyvenv.cfg"))
                                                   (throw (ex-info "not ready" {})))
                        :else (do (swap! syncs conj base)
                                  (.mkdirs ^java.io.File (site))
                                  (spit (io/file (environment) "pyvenv.cfg")
                                        (str "home = " (.getParent (io/file base)) "\n"))))))}
             (fn []
               (python-runtime/ensure-project! project)
               (reset! python second-install)
               (python-runtime/ensure-project! project)))
           (expect (= 1 (count @syncs)) (str "uv sync runs: " (pr-str @syncs)))
           (expect (str/starts-with? (first @syncs) (.getPath store))
                   "the environment does not use the stable copy of the interpreter")
           (expect (not (str/includes? (first @syncs) "release-a"))
                   "the environment depends on the first install")
           (finally (#'python-runtime/delete-tree! root))))))

;; 2026-11-22: each macOS release signs the same interpreter build again, and each signature
;; holds its own timestamp. The build identity included the signature, so the first gateway
;; start of each release prepared every extension again: 10 installs in about 40 s.
(defn- mach-o
  "The bytes of a thin 64-bit Mach-O with the content `code` and the code signature
   `signature` at its end."
  ^bytes [^String code ^String signature]
  (let [code
        (.getBytes code "UTF-8")

        signature
        (.getBytes signature "UTF-8")

        offset
        (+ 32 16 (alength code))

        buffer
        (.order (ByteBuffer/allocate (+ offset (alength signature))) ByteOrder/LITTLE_ENDIAN)]

    (.putInt buffer 0 (unchecked-int 0xfeedfacf))
    ;; One load command of 16 bytes: LC_CODE_SIGNATURE with the offset and the size.
    (.putInt buffer 16 1)
    (.putInt buffer 20 16)
    (.putInt buffer 32 0x1d)
    (.putInt buffer 36 16)
    (.putInt buffer 40 offset)
    (.putInt buffer 44 (alength signature))
    (.put buffer 48 code)
    (.put buffer (int offset) signature)
    (.array buffer)))

(defdescribe automatic-environment-follows-the-build-not-its-code-signature
             (it
               "gives one environment to two signatures of one build and another to a changed build"
               (let [root
                     (temp-dir "vis-signed-build")

                     install!
                     (fn [dir code signature]
                       (let [bin (io/file root dir "python" "bin")]
                         (.mkdirs bin)
                         (with-open [out (io/output-stream (io/file bin "python3"))]
                           (.write out (mach-o code signature)))
                         (.getPath (io/file bin "python3"))))

                     first-release
                     (install! "release-a" "build 1" "signed on 21 November")

                     second-release
                     (install! "release-b" "build 1" "signed on 22 November")

                     other-build
                     (install! "release-c" "build 2" "signed on 22 November")]

                 (try (expect (= (#'python-runtime/environment-name first-release)
                                 (#'python-runtime/environment-name second-release)))
                      (expect (not= (#'python-runtime/environment-name first-release)
                                    (#'python-runtime/environment-name other-build)))
                      (finally (#'python-runtime/delete-tree! root))))))

;; kate140, 2026-11-05: each native release has its own interpreter path, so each release
;; prepared a new `.venv-<hash>` in every extension and none was removed: 21 GB of venvs.
(defdescribe
  automatic-project-preparation-removes-environments-of-a-removed-python
  (it
    "removes an automatic environment whose interpreter is gone and keeps the others"
    (python-runtime/ensure-library!)
    (let [project
          (temp-dir "vis-orphan-environments")

          outside
          (temp-dir "vis-orphan-outside")

          live-home
          (temp-dir "vis-live-python")

          gone-home
          (.getPath (io/file project "removed-release" "bin"))

          environment!
          (fn [^java.io.File dir home]
            (.mkdirs (io/file dir "lib"))
            (spit (io/file dir "lib" "module.py") "VALUE = 1\n")
            (spit (io/file dir "pyvenv.cfg") (str "home = " home "\n"))
            dir)

          own
          (environment! (io/file project (#'python-runtime/automatic-environment)) gone-home)

          orphan
          (environment! (io/file project ".venv-0123456789ab") gone-home)

          live
          (environment! (io/file project ".venv-abcdefabcdef") live-home)

          project-venv
          (environment! (io/file project ".venv") gone-home)

          other-name
          (environment! (io/file project ".venv-notes") gone-home)

          target
          (environment! (io/file outside "target") gone-home)

          link
          (io/file project ".venv-fedcba987654")]

      (try (Files/createSymbolicLink (.toPath link) (.toPath target) (make-array FileAttribute 0))
           (spit (io/file project "pyproject.toml") "[project]\nname = \"orphans\"\n")
           (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                       (cond (= "workspace" (second args)) (.getCanonicalPath project)
                                                             (some #{"--check"} args)
                                                         (throw (ex-info "not ready" {}))))
                            #'python-runtime/shared-project? (constantly false)
                            #'python-runtime/runtime-environment? (constantly true)
                            #'python-runtime/remove-environment-shell! (fn [_])
                            #'python-runtime/compile-bytecode! (fn [_ _])
                            #'python-runtime/project-packages (fn [_]
                                                                (.getCanonicalFile project))}
             (fn []
               (python-runtime/ensure-project! project)))
           (expect (not (.exists orphan)) "the environment of a removed Python stays")
           (expect (.isDirectory own) "preparation removed its own environment")
           (expect (.isDirectory live) "preparation removed the environment of a live Python")
           (expect (.isDirectory project-venv) "preparation removed the project .venv")
           (expect (.isDirectory other-name) "preparation removed a directory it does not name")
           (expect (Files/isSymbolicLink (.toPath link)) "preparation removed a linked environment")
           (expect (.isFile (io/file target "lib" "module.py"))
                   "preparation deleted through a link")
           (finally (#'python-runtime/delete-tree! project)
                    (#'python-runtime/delete-tree! outside)
                    (#'python-runtime/delete-tree! live-home))))))

;; 2026-11-23: an update replaces the interpreter at the same install path. The old copies and
;; environments looked live because the recorded path still existed: 8 environments for each
;; extension, about 6 GiB, and a warm start never removed them.
(defdescribe
  automatic-environments-of-a-replaced-build-are-removed
  (it
    "removes the copy and the environments of a build that an update replaced at the same path"
    (let [root
          (temp-dir "vis-replaced-build")

          bin
          (io/file root "release" "python" "bin")

          install
          (.getPath (io/file bin "python3"))

          store
          (io/file root "state" "interpreters")

          project
          (io/file root "extension")

          environment
          #(io/file project (#'python-runtime/automatic-environment))

          site
          #(io/file (environment) "lib" "site-packages")

          new-process!
          #(do (reset! @#'python-runtime/base-pythons {})
               (reset! @#'python-runtime/swept-projects #{}))]

      (try (.mkdirs bin)
           (spit install "build 1")
           (spit (io/file bin "uv") "uv 1")
           (.mkdirs project)
           (spit (io/file project "pyproject.toml") "[project]\nname = \"replaced\"\n")
           (with-redefs-fn
             {#'python-runtime/embedded-executable (constantly install)
              #'python-runtime/interpreter-store (constantly store)
              #'python-runtime/swept-projects (atom #{})
              ;; The process that used the old build has stopped, so no claim holds its copy.
              #'paths/claim-dir! identity
              #'python-runtime/interpreter-starts? (constantly true)
              #'python-runtime/shared-project? (constantly false)
              #'python-runtime/compile-bytecode! (fn [_ _])
              #'python-runtime/project-packages (fn [_]
                                                  (.getCanonicalFile ^java.io.File (site)))
              #'python-runtime/run-uv!
              (fn [_ args]
                (let [base (second (drop-while #(not= "--python" %) args))]
                  (cond (some #{"workspace"} args) (.getCanonicalPath project)
                        (some #{"--check"} args) (when-not (.isFile (io/file (environment) "pyvenv.cfg"))
                                                   (throw (ex-info "not ready" {})))
                        :else (do (.mkdirs ^java.io.File (site))
                                  (spit (io/file (environment) "pyvenv.cfg")
                                        (str "home = " (.getParent (io/file base)) "\n"))))))}
             (fn []
               (python-runtime/ensure-project! project)
               (let [old-environment (environment)
                     old-copy (io/file store (subs (.getName ^java.io.File old-environment) 6))]
                 (expect (.isDirectory old-copy) "preparation made no stable copy")
                 (spit install "build 2, the update")
                 (new-process!)
                 (python-runtime/ensure-project! project)
                 (expect (not= old-environment (environment)) "the update kept the environment name")
                 (expect (not (.exists ^java.io.File old-environment))
                         "the environment of the replaced build stays")
                 (expect (not (.exists old-copy)) "the copy of the replaced build stays")
                 (expect (.isDirectory ^java.io.File (environment)) "preparation removed its own environment")
                 ;; An environment of an older release names the install directly as home.
                 (.mkdirs (io/file old-environment "bin"))
                 (spit (io/file old-environment "pyvenv.cfg") (str "home = " (.getPath bin) "\n"))
                 (Files/createSymbolicLink (.toPath (io/file old-environment "bin" "python"))
                                           (.toPath (io/file install))
                                           (make-array FileAttribute 0))
                 (new-process!)
                 (python-runtime/ensure-project! project)
                 (expect (not (.exists ^java.io.File old-environment))
                         "a warm start keeps the environment of a replaced install")
                 (expect (.isDirectory ^java.io.File (environment)) "the warm start removed its own environment"))))
           (finally (#'python-runtime/delete-tree! root))))))

(defdescribe
  automatic-project-preparation-replaces-an-environment-from-another-python
  (it "automatic project preparation replaces an environment from another python"
      ;; uv's check also passes without .venv or with another interpreter,
      ;; so preparation syncs on the embedded Python without asking it.
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-foreign-project")

            calls
            (atom [])]

        (try (with-redefs-fn {#'python-runtime/run-uv! (fn [_ args]
                                                         (swap! calls conj (vec (rest args))))
                              #'python-runtime/shared-project? (constantly false)
                              #'python-runtime/remove-environment-shell! (constantly nil)
                              #'python-runtime/runtime-environment? (constantly false)
                              #'python-runtime/project-packages (constantly project)}
               (fn []
                 (expect (= project (python-runtime/ensure-project! project)))
                 (expect (= [["sync" "--python" (#'python-runtime/base-python)
                              "--no-python-downloads"]]
                            @calls))
                 (expect (= "ready"
                            (:stage (first (filter #(= (.getName project) (:name %))
                                                   (python-runtime/preparation-status))))))))
             (finally (doseq [file (reverse (file-seq project))]
                        (io/delete-file file true)))))))

;; Regression (#276, and a gateway startup that printed `[vis extensions] 1.5.1: cached`):
;; an installed extension's project directory IS its version, so the bare directory
;; named no package and two extensions on one version shared a single status entry.
(defdescribe
  an-installed-extension-is-staged-under-its-package-and-version
  (it "an installed extension is staged under its package and version"
      (let [root
            (temp-dir "vis-ext-name")

            project
            (io/file root "vis-lang-clojure" "1.5.1")

            sibling
            (io/file root "vis-lang-python" "1.5.1")]

        (.mkdirs project)
        (.mkdirs sibling)
        (expect (= "vis-lang-clojure 1.5.1" (#'python-runtime/project-display-name project)))
        (expect (= "greeter" (#'python-runtime/project-display-name (io/file root "greeter")))
                "a project that is not a version directory keeps its own name")
        (#'python-runtime/preparation-stage! project "cached")
        (#'python-runtime/preparation-stage! sibling "installing")
        (expect (= "cached"
                   (:stage (first (filter #(= "vis-lang-clojure 1.5.1" (:name %))
                                          (python-runtime/preparation-status))))))
        (expect (= "installing"
                   (:stage (first (filter #(= "vis-lang-python 1.5.1" (:name %))
                                          (python-runtime/preparation-status)))))
                "sync names every live stage line, so one version cannot hide another"))))

;; Regression: a gateway start printed `cached` for every package, once per check.
(defdescribe
  preparation-reports-only-failures-to-the-terminal
  (it "preparation reports only failures to the terminal"
      (let [project
            (io/file (System/getProperty "java.io.tmpdir") "vis-quiet-preparation" "quiet-greeter")

            out
            (java.io.ByteArrayOutputStream.)]

        (with-redefs [config/original-stderr (java.io.PrintStream. out true "UTF-8")]
          (doseq [stage ["cached" "installing" "ready"]]
            (#'python-runtime/preparation-stage! project stage))
          (expect (= "" (.toString out "UTF-8")) "a healthy package is not news")
          (expect (= "ready"
                     (:stage (first (filter #(= "quiet-greeter" (:name %))
                                            (python-runtime/preparation-status)))))
                  "status still follows every stage")
          (#'python-runtime/preparation-stage! project "failed")
          (expect (= "[vis extensions] quiet-greeter: failed" (.trim (.toString out "UTF-8"))))))))

(defdescribe version-globals-test
             ;; #312: betas reported VIS_VERSION for an SDK newer than that PyPI release.
             (it "reports the SDK version that the build stamped, apart from VIS_VERSION"
                 (with-redefs [gateway-runtime/release-version
                               (constantly "1.4.9")

                               gateway-runtime/sdk-version
                               (constantly "1.4.10.dev3")]

                   (expect (= {"VIS_VERSION" "1.4.9" "VIS_PYTHON_SDK_VERSION" "1.4.10.dev3"}
                              (select-keys (python-runtime/version-globals)
                                           ["VIS_VERSION" "VIS_PYTHON_SDK_VERSION"]))))))

;; Issue #378: a project that installs with `vis-agent python --shared uv sync` can prepare
;; its extensions the same way, without its own .venv.
(defn- shared-preparation-calls
  "Run `f` with a recording uv. The dry-run answer says whether shared packages match the lock."
  [project packages matches? f]
  (let [calls (atom [])]
    (with-redefs-fn {#'python-runtime/run-uv! (fn [dir args]
                                                (swap! calls conj (vec (rest args)))
                                                (expect (= project dir))
                                                (case (second args)
                                                  "workspace"
                                                  (str (.getCanonicalPath project) "\n")

                                                  "pip"
                                                  (if (and matches? (some #{"--dry-run"} args))
                                                    "Would make no changes"
                                                    "Would install 1 package")

                                                  ""))
                     #'runtime/packages-dir (constantly (str packages))}
      (fn []
        {:result (try (f) (catch clojure.lang.ExceptionInfo e e)) :calls @calls}))))

(defdescribe
  shared-project-preparation-test
  (it
    "uses shared packages when the lock matches them, and installs into them when it does not"
    (python-runtime/ensure-library!)
    (let [project
          (temp-dir "vis-shared-project")

          packages
          (temp-dir "vis-shared-packages")

          stage
          #(:stage (first (filter (fn [row]
                                    (= (.getName project) (:name row)))
                                  (python-runtime/preparation-status))))]

      (try
        (let [{:keys [result calls]} (shared-preparation-calls
                                       project
                                       packages
                                       true
                                       #(python-runtime/ensure-shared-project! project))]
          (expect (= (.getCanonicalFile packages) result))
          (expect (= [["workspace" "dir" "--offline"] ["export" "run" "pip"] ["pip" "install"]]
                     [(first calls) (mapv first (take 3 (rest calls)))
                      (vec (take 2 (nth calls 3)))]))
          (expect (every? (set (second calls))
                          ["pylock.toml" "--locked" "--offline" "--no-emit-package" "vis-agent"]))
          (expect (every? (set (nth calls 2)) ["--no-project" "--offline" "-I" "-c"])
                  "the range check script runs offline on the embedded interpreter")
          (expect (every? (set (nth calls 3)) ["--dry-run" "--offline" "--overrides" "--excludes"]))
          (expect (not-any? #{"--no-deps"} (nth calls 3))
                  "the check resolves the declared ranges, not the exact lock pins (#391)")
          (expect (= (str packages) (second (drop-while #(not= "--target" %) (nth calls 3)))))
          (expect (= "cached" (stage))))
        (let [{:keys [result calls]}
              (shared-preparation-calls project
                                        packages
                                        false
                                        #(python-runtime/ensure-shared-project! project))

              install
              (last calls)]

          (expect (= (.getCanonicalFile packages) result))
          (expect (= ["export" "pip"] [(first (nth calls 4)) (first install)]))
          (expect (not-any? #{"--locked" "--offline"} (nth calls 4)))
          (expect (some #{"vis-agent"} (nth calls 4))
                  "extension preparation never installs the SDK")
          (expect (some #{"--no-deps"} install) "an installation keeps the exact lock pins")
          (expect (not-any? #{"--dry-run" "--offline"} install))
          (expect (= "ready" (stage))))
        (expect (not (.exists (io/file project ".venv"))))
        (expect (empty? (filter #(str/starts-with? (.getName ^java.io.File %) "pylock.vis-")
                                (.listFiles project)))
                "the temporary lock export is removed")
        (finally (#'python-runtime/delete-tree! project)
                 (#'python-runtime/delete-tree! packages))))))

(defdescribe
  prepared-shared-project-test
  (it "checks shared packages without installing and names the shared sync command"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-shared-manual")

            packages
            (temp-dir "vis-shared-manual-packages")]

        (try (let [{:keys [result calls]} (shared-preparation-calls
                                            project
                                            packages
                                            true
                                            #(python-runtime/prepared-shared-project project))]
               (expect (= (.getCanonicalFile packages) result))
               (expect (= ["workspace" "export" "run" "pip"] (mapv first calls))))
             (let [{:keys [result calls]} (shared-preparation-calls
                                            project
                                            packages
                                            false
                                            #(python-runtime/prepared-shared-project project))]
               (expect (= ::python-runtime/project-sync-required (:type (ex-data result))))
               (expect (str/includes? (ex-message result)
                                      (str "Run vis-agent python --shared uv sync --project "
                                           (paths/shell-path (.getCanonicalPath project)))))
               (expect (every? #(some #{"--dry-run"} %) (filter #(= "pip" (first %)) calls))
                       "manual validation never installs"))
             (finally (#'python-runtime/delete-tree! project)
                      (#'python-runtime/delete-tree! packages))))))

;; Issue #422: each /reload ran four uv processes for every shared project, also unchanged ones.
(defdescribe
  shared-project-inputs-test
  (it "skips uv while the project, its lock and shared packages stay the same"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-shared-inputs")

            packages
            (temp-dir "vis-shared-inputs-packages")

            ensure
            #(shared-preparation-calls project
                                       packages
                                       true
                                       (fn []
                                         (python-runtime/ensure-shared-project! project)))]

        (try (spit (io/file project "pyproject.toml") "[project]\nname = \"inputs\"\n")
             (spit (io/file project "uv.lock") "version = 1\n")
             (expect (= ["workspace" "export" "run" "pip"] (mapv first (:calls (ensure)))))
             (let [{:keys [result calls]} (ensure)]
               (expect (= (.getCanonicalFile packages) result))
               (expect (empty? calls) "an unchanged project skips uv"))
             (expect (empty? (:calls (shared-preparation-calls
                                       project
                                       packages
                                       false
                                       #(python-runtime/prepared-shared-project project))))
                     "the check without installation reads the same record")
             (spit (io/file project "uv.lock") "version = 1\nrevision = 2\n")
             (expect (= 4 (count (:calls (ensure)))) "a changed lock runs the check again")
             (.mkdirs (io/file packages "other-1.0.dist-info"))
             (expect (= 4 (count (:calls (ensure))))
                     "a change in shared packages runs the check again")
             (expect (empty? (:calls (ensure))))
             (finally (#'python-runtime/delete-tree! project)
                      (#'python-runtime/delete-tree! packages)))))
  (it "records an installation, so that the next preparation does not install again"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-shared-installed")

            packages
            (temp-dir "vis-shared-installed-packages")

            ensure
            #(shared-preparation-calls project
                                       packages
                                       false
                                       (fn []
                                         (python-runtime/ensure-shared-project! project)))]

        (try (spit (io/file project "uv.lock") "version = 1\n")
             (expect (= "pip" (first (last (:calls (ensure))))))
             (expect (empty? (:calls (ensure))))
             (finally (#'python-runtime/delete-tree! project)
                      (#'python-runtime/delete-tree! packages)))))
  (it "keeps the uv check for a project without uv.lock"
      (python-runtime/ensure-library!)
      (let [project
            (temp-dir "vis-shared-unlocked")

            packages
            (temp-dir "vis-shared-unlocked-packages")]

        (try (dotimes [_ 2]
               (expect (= 4
                          (count (:calls (shared-preparation-calls
                                           project
                                           packages
                                           true
                                           #(python-runtime/ensure-shared-project! project)))))))
             (finally (#'python-runtime/delete-tree! project)
                      (#'python-runtime/delete-tree! packages))))))

;; Issue #391: every extension lock installs into the same shared packages. A check of the exact
;; lock pins failed each project whose versions a later installation replaced.
(defn- wheel!
  "Write a minimal pure-Python wheel of `package` at `version` into `dir`."
  [^java.io.File dir ^String package ^String version]
  (let [module
        (str/replace package "-" "_")

        dist
        (str module "-" version ".dist-info")

        files
        {(str module "/__init__.py") (str "VERSION = '" version "'\n")
         (str dist "/METADATA")
         (str "Metadata-Version: 2.1\nName: " package "\nVersion: " version "\n")
         (str dist "/WHEEL")
         "Wheel-Version: 1.0\nGenerator: vis-test\nRoot-Is-Purelib: true\nTag: py3-none-any\n"}

        files
        (assoc files
          (str dist "/RECORD")
          (str (str/join (map #(str % ",,\n") (keys files))) dist "/RECORD,,\n"))]

    (with-open [zip (java.util.zip.ZipOutputStream.
                      (io/output-stream (io/file dir
                                                 (str module "-" version "-py3-none-any.whl"))))]
      (doseq [[^String path ^String text] files]
        (.putNextEntry zip (java.util.zip.ZipEntry. path))
        (.write zip (.getBytes text "UTF-8"))
        (.closeEntry zip)))))

(defn- locked-project!
  "Create and lock a uv project `project-name` in `root` that needs `dependencies` from `wheels`."
  ^java.io.File [^java.io.File root project-name dependencies ^java.io.File wheels]
  (let [project (io/file root project-name)]
    (.mkdirs project)
    (spit (io/file project "pyproject.toml")
          (str "[project]\nname = \""
               project-name
               "\"\nversion = \"0.1.0\"\n"
               "requires-python = \">=3.12\"\ndependencies = ["
               (str/join ", " (map #(str "\"" % "\"") dependencies))
               "]\n\n[tool.uv]\npackage = false\nno-index = true\nfind-links = [\""
               (.getCanonicalPath wheels)
               "\"]\n"))
    (#'python-runtime/run-uv!
     project
     (into [(#'python-runtime/bundled-uv!) "lock" "--offline"] (#'python-runtime/embedded-python)))
    project))

(defn- installed-versions
  "The versions of distribution `module` in shared `packages`, from the dist-info names."
  [^java.io.File packages module]
  (sort (keep #(second (re-matches (re-pattern (str module "-(.+)\\.dist-info"))
                                   (.getName ^java.io.File %)))
              (.listFiles packages))))

(defdescribe
  shared-project-ranges-test
  (it
    "accepts versions from another extension lock that satisfy the declared ranges"
    (python-runtime/ensure-library!)
    (let [root
          (temp-dir "vis-shared-ranges")

          wheels
          (doto (io/file root "wheels") .mkdirs)

          packages
          (doto (io/file root "packages") .mkdirs)]

      (try
        (wheel! wheels "dep" "1.0")
        (wheel! wheels "vis-agent" "0.0.1")
        (let [older
              (locked-project! root "older" ["dep>=1.0" "vis-agent>=0.0.1"] wheels)

              _
              (wheel! wheels "dep" "1.1")

              newer
              (locked-project! root "newer" ["dep>=1.0"] wheels)

              strict
              (locked-project! root "strict" ["dep<1.1"] wheels)

              failure
              #(try (python-runtime/prepared-shared-project %)
                    nil
                    (catch clojure.lang.ExceptionInfo e e))]

          (with-redefs [runtime/packages-dir (constantly (str packages))]
            (python-runtime/ensure-shared-project! older)
            (expect (= ["1.0"] (installed-versions packages "dep")))
            (expect (empty? (installed-versions packages "vis_agent"))
                    "extension preparation never installs the bundled SDK")
            (#'python-runtime/shared-project-install! newer)
            (expect (= ["1.1"] (installed-versions packages "dep")))
            (expect (= (.getCanonicalFile packages) (python-runtime/prepared-shared-project older))
                    "dep 1.1 satisfies dep>=1.0, although the older lock pins 1.0")
            (expect (= (.getCanonicalFile packages) (python-runtime/prepared-shared-project newer)))
            (let [e (failure strict)]
              (expect (= ::python-runtime/project-sync-required (:type (ex-data e))))
              (expect (str/includes? (ex-message e) "dep==1.0")
                      "a real conflict names the package and the version it needs"))
            (python-runtime/ensure-shared-project! older)
            (expect (= ["1.1"] (installed-versions packages "dep"))
                    "a satisfied project installs nothing")))
        (finally (#'python-runtime/delete-tree! root))))))

(defdescribe
  shared-environment-setting-test
  (it "reads python.environment and rejects unknown values"
      (doseq [[python expected] [[nil false] [{"environment" "project"} false]
                                 [{"environment" "shared"} true]
                                 [{"environment" "venv"} ::invalid]]]
        (with-redefs [config/load-config-raw (constantly (if python {"runtime_settings" {"python" python}} {}))]
          (expect (= expected
                     (try (python-runtime/shared-environment?)
                          (catch clojure.lang.ExceptionInfo e
                            (when (= ::python-runtime/invalid-environment (:type (ex-data e)))
                              ::invalid))))))))
  (it "reads python.dependency_sync and rejects unknown values"
      (doseq [[python expected] [[nil "auto"] [{"dependency_sync" "never"} "never"]
                                 [{"dependency_sync" "sometimes"} ::invalid]]]
        (with-redefs [config/load-config-raw (constantly (if python {"runtime_settings" {"python" python}} {}))]
          (expect (= expected
                     (try (python-runtime/dependency-sync)
                          (catch clojure.lang.ExceptionInfo e
                            (when (= ::python-runtime/invalid-dependency-sync (:type (ex-data e)))
                              ::invalid)))))))))

(defn- compiler-environment
  "The CC and CXX that `c-compiler!` gives a uv process whose PATH holds only `programs`."
  [programs extra]
  (let [bin (temp-dir "vis-cc-path")
        builder (ProcessBuilder. ^java.util.List ["uv"])
        environment (.environment builder)]
    (doseq [program programs]
      (doto (io/file bin program) (spit "#!/bin/sh\n") (.setExecutable true)))
    (.clear environment)
    (.put environment "PATH" (str bin))
    (doseq [[k v] extra] (.put environment k v))
    (#'python-runtime/c-compiler! builder)
    (select-keys (into {} environment) ["CC" "CXX"])))

(defdescribe
  c-compiler-test
  (it "builds C code with cc on a host without clang, as uv-installed Pythons do"
    (expect (= {"CC" "cc" "CXX" "c++"} (compiler-environment ["cc" "c++"] {}))))
  (it "keeps the recorded clang when PATH has it, and keeps an explicit CC"
    (expect (= {} (compiler-environment ["clang" "cc" "c++"] {})))
    (expect (= {"CC" "gcc-14"} (compiler-environment ["cc" "c++"] {"CC" "gcc-14"})))))
