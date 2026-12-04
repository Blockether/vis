(ns com.blockether.vis.internal.python.uv-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis-python-runtime :as runtime]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.blockether.vispython Interpreter Locations]
           [java.lang ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-uv-fixture
  [script f]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-uv-error" (make-array FileAttribute 0)))

        uv
        (io/file dir "uv")]

    (try (spit uv (str "#!/bin/sh\n" script))
         (.setExecutable uv true)
         (f dir (str uv))
         (finally (#'python-runtime/delete-tree! dir)))))

(defn- failure [f] (try (f) nil (catch Exception e e)))

(defdescribe
  installer-diagnostics-test
  (it
    "installer diagnostics"
    ;; #183: preserve the installer verdict, not credentials or a generic replacement.
    (with-uv-fixture
      (str
        "printf '%s\n' 'UV_EXPORT_MARKER: stale lock' "
        "'https://user:fixture-password@gateway.example.com/simple?key=fixture-query#fixture-fragment' "
        "'https://fixture-token@gateway.example.com/simple' "
        "'Authorization: Bearer fixture-bearer' >&2\nexit 23\n")
      (fn [dir uv]
        (let [e
              (failure #(#'python-runtime/run-uv! dir [uv "export"]))

              data
              (ex-data e)

              rendered
              (str e (pr-str data))]

          (expect (= :export (:phase data)))
          (expect (= 23 (:exit data)))
          (expect (false? (:timeout? data)))
          (expect (str/includes? (str (:diagnostics data)) "UV_EXPORT_MARKER"))
          (expect (str/includes? (str (.getMessage e)) "exit 23"))
          (doseq [secret ["fixture-password" "fixture-token" "fixture-query" "fixture-fragment"
                          "fixture-bearer"]]
            (expect (not (str/includes? rendered secret)))))))))

(defdescribe installer-output-is-bounded-test
             (it "installer output is bounded"
                 (with-uv-fixture
                   (str
                     "i=0; while [ \"$i\" -lt 20000 ]; do printf '0123456789'; i=$((i+1)); done\n"
                     "printf '\nUV_TAIL_MARKER\n' >&2\nexit 7\n")
                   (fn [dir uv]
                     (let [e
                           (failure #(#'python-runtime/run-uv! dir [uv "pip" "install"]))

                           diagnostics
                           (:diagnostics (ex-data e))]

                       (expect (= :install (:phase (ex-data e))))
                       (expect (str/includes? (str diagnostics) "UV_TAIL_MARKER"))
                       (expect (<= (count diagnostics) 16384)))))))

(defdescribe
  installer-timeout-keeps-partial-output-test
  (it "installer timeout keeps partial output"
      ;; macOS CI can start a new script after the timeout, so kill only after the marker.
      (with-uv-fixture
        (str "printf 'UV_PARTIAL_MARKER: waiting for registry' >&2\n"
             ": > \"$(dirname \"$0\")/printed\"\n/bin/sleep 30\n")
        (fn [dir uv]
          (let [kill!
                @#'python-runtime/kill-installer!

                printed
                (io/file dir "printed")

                e
                (with-redefs-fn {#'python-runtime/kill-installer!
                                 (fn [process]
                                   (loop [attempts 0]
                                     (when (and (not (.exists printed)) (< attempts 3000))
                                       (Thread/sleep 10)
                                       (recur (inc attempts))))
                                   (kill! process))}
                  #(failure (fn []
                              (#'python-runtime/run-uv! dir [uv "lock"] {:timeout-ms 200}))))

                data
                (ex-data e)]

            (expect (= :lock (:phase data)))
            (expect (true? (:timeout? data)))
            (expect (str/includes? (str (:diagnostics data)) "UV_PARTIAL_MARKER")
                    (pr-str data)))))))

(defn- timeout-after-printed
  "Run uv with a timeout, but kill it only after the script creates `printed`.
   A loaded CI can start the script after the timeout. Then wait `settle-ms` more."
  [dir uv settle-ms]
  (let [kill!
        @#'python-runtime/kill-installer!

        printed
        (io/file dir "printed")]

    (with-redefs-fn {#'python-runtime/kill-installer! (fn [process]
                                                        (loop [attempts 0]
                                                          (when (and (not (.exists printed))
                                                                     (< attempts 3000))
                                                            (Thread/sleep 10)
                                                            (recur (inc attempts))))
                                                        (Thread/sleep (long settle-ms))
                                                        (kill! process))}
      #(ex-data (failure (fn []
                           (#'python-runtime/run-uv! dir [uv "lock"] {:timeout-ms 200})))))))

(defdescribe
  installer-timeout-kills-children-forked-during-kill-test
  (it "leaves no child that the installer forks while it is killed"
      ;; macOS CI: a child forked after the descendant snapshot outlived the kill.
      (let [tag
            (str "40." (System/nanoTime))

            sleepers
            (fn []
              (->> (iterator-seq (.iterator (ProcessHandle/allProcesses)))
                   (filter #(= [tag]
                               (vec (.orElse (.arguments (.info ^ProcessHandle %))
                                             (make-array String 0)))))
                   vec))]

        (with-uv-fixture
          (str ": > \"$(dirname \"$0\")/printed\"\nwhile :; do /bin/sleep " tag " & done\n")
          (fn [dir uv]
            ;; Let the fork loop run, so the kill meets a fork in progress.
            (try (expect (true? (:timeout? (timeout-after-printed dir uv 300))))
                 (Thread/sleep 300)
                 (expect (empty? (sleepers)))
                 (finally (doseq [^ProcessHandle handle (sleepers)]
                            (.destroyForcibly handle)))))))))

(defdescribe installer-timeout-keeps-partial-line-of-detached-child-test
             (it "keeps the partial line when a detached child holds the output pipe"
                 (with-uv-fixture
                   (str "printf 'UV_DETACHED_MARKER: waiting' >&2\n"
                        "( /bin/sleep 20 & echo $! > \"$(dirname \"$0\")/detached\" )\n"
                        ": > \"$(dirname \"$0\")/printed\"\n/bin/sleep 30\n")
                   (fn [dir uv]
                     (try (let [data (timeout-after-printed dir uv 0)]
                            (expect (true? (:timeout? data)))
                            (expect (str/includes? (str (:diagnostics data)) "UV_DETACHED_MARKER")
                                    (pr-str data)))
                          (finally (let [pid (io/file dir "detached")]
                                     (when (.exists pid)
                                       (let [handle (ProcessHandle/of (parse-long (str/trim
                                                                                    (slurp pid))))]
                                         (when (.isPresent handle)
                                           (.destroyForcibly ^ProcessHandle (.get handle))))))))))))

(defdescribe installer-closed-pipe-keeps-partial-line-test
             (it "installer closed pipe keeps partial line"
                 ;; Linux CI closed the pipe on timeout and lost the unterminated marker line.
                 (let [sent
                       (atom false)

                       in
                       (proxy [java.io.InputStream] []
                         (read
                           ([] (throw (java.io.IOException. "Stream closed")))
                           ([^bytes b off len]
                            (when @sent (throw (java.io.IOException. "Stream closed")))
                            (let [marker (.getBytes "UV_PARTIAL_MARKER: waiting")]
                              (System/arraycopy marker 0 b (int off) (alength marker))
                              (reset! sent true)
                              (alength marker)))))

                       tail
                       (atom "")]

                   (expect (instance? java.io.IOException
                                      (failure #(#'python-runtime/capture-diagnostics!
                                                  (java.io.InputStreamReader. in)
                                                  tail))))
                   (expect (str/includes? @tail "UV_PARTIAL_MARKER")))))

(defdescribe
  installer-blocked-pipe-shows-partial-line-test
  (it
    "shows the partial line while a held pipe blocks the read"
    ;; Linux CI: a detached child held the pipe, and close did not end the read.
    (let [release
          (java.util.concurrent.CountDownLatch. 1)

          sent
          (atom false)

          in
          (proxy [java.io.InputStream] []
            (read
              ([] -1)
              ([^bytes b off len]
               (if @sent
                 (do (.await release) -1)
                 (let [marker (.getBytes "UV_BLOCKED_MARKER: waiting")]
                   (System/arraycopy marker 0 b (int off) (alength marker))
                   (reset! sent true)
                   (alength marker))))))

          tail
          (atom "")

          pending
          (atom "")

          reader
          (future
            (#'python-runtime/capture-diagnostics! (java.io.InputStreamReader. in) tail pending))]

      (try
        (loop [attempts 0]
          (when (and (empty? @pending) (< attempts 500)) (Thread/sleep 10) (recur (inc attempts))))
        (expect (= "UV_BLOCKED_MARKER: waiting" @pending))
        (expect (= "" @tail))
        (finally (.countDown release)))
      (expect (= "UV_BLOCKED_MARKER: waiting\n" (deref reader 5000 ::blocked)))
      (expect (= "" @pending)))))

(defdescribe automatic-preparation-preserves-safe-cause-test
             (it "automatic preparation preserves safe cause"
                 (python-runtime/ensure-library!)
                 (with-uv-fixture
                   "exit 0\n"
                   (fn [dir _]
                     (with-redefs-fn {#'python-runtime/run-uv!
                                      (fn [& _]
                                        (throw (ex-info "uv sync failed (exit 23): UV_CAUSE_MARKER"
                                                        {:phase :sync
                                                         :exit 23
                                                         :timeout? false
                                                         :diagnostics "UV_CAUSE_MARKER"})))}
                       (fn []
                         (let [e (failure #(python-runtime/ensure-project! dir))]
                           (expect (= :sync (:phase (ex-data e))))
                           (expect (= 23 (:exit (ex-data e))))
                           (expect (str/includes? (str (.getMessage e)) "UV_CAUSE_MARKER"))
                           (expect (some? (.getCause e))))))))))

(defdescribe
  installer-multiline-credential-redaction-test
  (it
    "installer multiline credential redaction"
    (let
      [e
       (python-runtime/installer-error
         "uv"
         :install
         {:exit 1
          :out
          "BUILD_ERROR_MARKER\n-----BEGIN PRIVATE KEY-----\nfixture-key-body\n-----END PRIVATE KEY-----\nBUILD_DETAIL_MARKER"})

       rendered
       (str e (pr-str (ex-data e)))]

      (expect (not (str/includes? rendered "fixture-key-body")))
      (expect (str/includes? rendered "BUILD_ERROR_MARKER"))
      (expect (str/includes? rendered "BUILD_DETAIL_MARKER")))))

(defdescribe
  automatic-preparation-ignores-caller-project-environment-test
  (it "automatic preparation ignores caller project environment"
      (python-runtime/ensure-library!)
      (with-uv-fixture
        "printf '%s\n' \"${UV_PROJECT_ENVIRONMENT:-unset}\" >> \"$0.environments\"\nexit 0\n"
        (fn [dir uv]
          (let [environment-log
                (io/file (str uv ".environments"))

                configure-index!
                @#'python-runtime/uv-index!]

            (with-redefs-fn {#'python-runtime/uv-index! (fn [^ProcessBuilder builder]
                                                          (configure-index! builder)
                                                          (.put (.environment builder)
                                                                "UV_PROJECT_ENVIRONMENT"
                                                                "/foreign/extension-project"))
                             #'python-runtime/bundled-uv! (constantly uv)
                             #'python-runtime/project-packages (constantly dir)}
              (fn []
                (#'python-runtime/run-uv! dir [uv "sync"])
                (python-runtime/ensure-project! dir)
                (let [[caller & preparation] (str/split-lines (slurp environment-log))]
                  (expect (= "/foreign/extension-project" caller))
                  (expect (seq preparation) "preparation started uv")
                  (expect (every? #{(#'python-runtime/automatic-environment)} preparation))))))))))

(defdescribe
  vis-index-reaches-uv-processes-test
  (it "vis index reaches uv processes"
      ;; #183: a Vis index must reach both explicit uv and automatic project preparation.
      (python-runtime/ensure-library!)
      (with-uv-fixture
        "printf '%s' \"${UV_DEFAULT_INDEX:-}\" > \"$0.index\"\nexit 0\n"
        (fn [dir uv]
          (let [yml
                (io/file dir "vis.yml")

                configure-index!
                @#'python-runtime/uv-index!]

            (with-redefs-fn {#'config/load-config-raw #(@#'config/read-yaml-config-map (str yml))
                             #'python-runtime/uv-index! (fn [^ProcessBuilder builder]
                                                          (doto (.environment builder)
                                                            (.remove "UV_DEFAULT_INDEX")
                                                            (.remove "UV_INDEX_URL"))
                                                          (configure-index! builder))
                             #'python-runtime/bundled-uv! (constantly uv)
                             #'python-runtime/project-packages (constantly dir)}
              (fn []
                (doseq [index ["https://gateway.example.com/simple"
                               "https://gateway.example.com/other/simple" nil]]
                  (spit yml (if index (str "python:\n  index_url: " index "\n") "python: {}\n"))
                  (doseq [invoke [#(python-runtime/uv-command! ["sync"])
                                  #(python-runtime/ensure-project! dir)]]
                    (invoke)
                    (expect (= (or index "") (slurp (io/file (str uv ".index"))))))))))))))

(defdescribe uv-index-environment-precedence-test
             (it "uv index environment precedence"
                 (doseq [[index inherited expected]
                         [[nil {"UNRELATED" "kept"} {"UNRELATED" "kept"}]
                          ["https://gateway.example.com/simple" {}
                           {"UV_DEFAULT_INDEX" "https://gateway.example.com/simple"}]
                          ["https://gateway.example.com/simple"
                           {"UV_DEFAULT_INDEX" "https://gateway.example.com/explicit"}
                           {"UV_DEFAULT_INDEX" "https://gateway.example.com/explicit"}]
                          ["https://gateway.example.com/simple"
                           {"UV_INDEX_URL" "https://gateway.example.com/legacy"}
                           {"UV_INDEX_URL" "https://gateway.example.com/legacy"}]]]
                   (let [builder (ProcessBuilder. ^java.util.List ["uv"])
                         environment (.environment builder)]

                     (.clear environment)
                     (.putAll environment inherited)
                     (with-redefs [config/load-config-raw
                                   (constantly (if index {"runtime_settings" {"python" {"index_url" index}}} {}))]
                       (expect (identical? builder (#'python-runtime/uv-index! builder)))
                       (expect (= expected (into {} environment))))))))

(defdescribe bytecode-cache-environment-precedence-test
             (it "bytecode cache environment precedence"
                 (doseq [[inherited expected] [[{"UNRELATED" "kept"}
                                                {"UNRELATED" "kept"
                                                 "PYTHONPYCACHEPREFIX" (Locations/pycachePrefix)}]
                                               [{"PYTHONPYCACHEPREFIX" "/explicit/pycache"}
                                                {"PYTHONPYCACHEPREFIX" "/explicit/pycache"}]]]
                   (let [builder (ProcessBuilder. ^java.util.List ["uv"])
                         environment (.environment builder)]

                     (.clear environment)
                     (.putAll environment inherited)
                     (expect (identical? builder (#'python-runtime/bytecode-cache! builder)))
                     (expect (= expected (into {} environment)))))))

(defdescribe uv-processes-keep-bytecode-out-of-the-runtime-test
             (it "uv processes keep bytecode out of the runtime"
                 ;; uv's interpreter query and build backends wrote __pycache__ beside the
                 ;; shipped standard library, so the installed runtime no longer matched its archive.
                 (python-runtime/ensure-library!)
                 (with-uv-fixture
                   "printf '%s' \"${PYTHONPYCACHEPREFIX:-unset}\" > \"$0.pycache\"\nexit 0\n"
                   (fn [dir uv]
                     (with-redefs [python-runtime/bundled-uv!
                                   (constantly uv)

                                   python-runtime/project-packages
                                   (constantly dir)]

                       (doseq [invoke [#(python-runtime/uv-command! ["sync"])
                                       #(python-runtime/ensure-project! dir)]]
                         (invoke)
                         (expect (= (or (System/getenv "PYTHONPYCACHEPREFIX")
                                        (Locations/pycachePrefix))
                                    (slurp (io/file (str uv ".pycache")))))))))))

(defdescribe
  project-preparation-writes-no-bytecode-into-the-runtime-test
  (it "project preparation writes no bytecode into the runtime"
      ;; `python -I` ignores PYTHONPYCACHEPREFIX, so the site-packages probe compiled
      ;; json and sysconfig beside the shipped standard library.
      (python-runtime/ensure-library!)
      (let [home
            (-> (io/file (Interpreter/pythonExecutable))
                .getCanonicalFile
                .getParentFile
                .getParentFile)

            caches
            #(set (filter (fn [^java.io.File file]
                            (and (= "__pycache__" (.getName file)) (.isDirectory file)))
                          (file-seq home)))

            before
            (caches)

            project
            (.toFile (Files/createTempDirectory "vis-uv-bytecode" (make-array FileAttribute 0)))]

        (try (spit (io/file project "pyproject.toml")
                   (str "[project]\nname = \"bytecode-probe\"\nversion = \"0.1.0\"\n"
                        "requires-python = \">=3.11\"\ndependencies = []\n"))
             (#'python-runtime/run-uv!
              project
              (into [(#'python-runtime/bundled-uv!) "sync"] (#'python-runtime/embedded-python)))
             (let [^java.io.File packages (#'python-runtime/project-packages project)]
               ;; The probe must run the shipped interpreter, or this check proves nothing.
               (expect (.isDirectory (io/file home "lib" (.getName (.getParentFile packages)))))
               (expect (= before (caches))))
             (finally (#'python-runtime/delete-tree! project))))))

(defdescribe
  project-without-dependencies-uses-shared-packages-test
  (it "uses shared packages without creating a project environment"
      ;; uv's check passed without .venv; the package probe then created an unnecessary environment.
      (python-runtime/ensure-library!)
      (let [project (.toFile (Files/createTempDirectory "vis-uv-no-dependencies"
                                                        (make-array FileAttribute 0)))]
        (try (spit (io/file project "pyproject.toml")
                   (str "[project]\nname = \"no-dependencies\"\nversion = \"0.1.0\"\n"
                        "requires-python = \">=3.11\"\ndependencies = []\n"))
             (doseq [prepare [python-runtime/ensure-project! python-runtime/prepared-project]]
               (expect (= (.getCanonicalFile (io/file (runtime/packages-dir))) (prepare project)))
               (expect (not (.exists (io/file project ".venv")))))
             (let [config (io/file project ".venv/pyvenv.cfg")]
               (io/make-parents config)
               (spit config "home = /foreign/python/bin\n")
               (doseq [prepare [python-runtime/ensure-project! python-runtime/prepared-project]]
                 (expect (= (.getCanonicalFile (io/file (runtime/packages-dir)))
                            (prepare project))))
               (expect (= "home = /foreign/python/bin\n" (slurp config))))
             (finally (#'python-runtime/delete-tree! project))))))

(defdescribe
  source-only-selection-keeps-required-project-environments-test
  (it
    "shares SDK-only sources but keeps dependency groups and editable installations private"
    (python-runtime/ensure-library!)
    (let [project
          (.toFile (Files/createTempDirectory "vis-uv-source-selection"
                                              (make-array FileAttribute 0)))

          sdk
          (doto (io/file project "sdk") .mkdirs)

          helper
          (doto (io/file project "helper") .mkdirs)

          member
          (doto (io/file project "member") .mkdirs)

          manifest
          (str "[project]\nname='source-selection'\nversion='0.1.0'\n"
               "requires-python='>=3.11'\ndependencies=['vis-agent>=0.1.0']\n"
               "[tool.uv.sources]\nvis-agent={path='sdk'}\nhelper={path='helper'}\n")

          build
          "[build-system]\nrequires=[]\nbuild-backend='setuptools.build_meta'\n"]

      (try
        (spit
          (io/file sdk "pyproject.toml")
          "[project]\nname='vis-agent'\nversion='0.1.0'\nrequires-python='>=3.11'\ndependencies=[]\n")
        (spit
          (io/file helper "pyproject.toml")
          (str
            "[project]\nname='helper'\nversion='0.1.0'\nrequires-python='>=3.11'\ndependencies=[]\n"
            build))
        (spit
          (io/file member "pyproject.toml")
          "[project]\nname='member'\nversion='0.1.0'\nrequires-python='>=3.11'\ndependencies=[]\n")
        (doseq [[extra expected selected]
                [["" true project] ["[dependency-groups]\ndev=[]\n" true project]
                 ["[dependency-groups]\ndev=['helper']\n" false project] [build false project]
                 [(str "[dependency-groups]\ndev=['helper']\n"
                       "[tool.uv.workspace]\nmembers=['member']\n") true member]]]
          (spit (io/file project "pyproject.toml") (str manifest extra))
          (expect (= expected (#'python-runtime/shared-project? selected true)) extra)
          (expect (not (.exists (io/file project ".venv")))))
        ;; A workspace member uses its own default groups.
        (spit
          (io/file member "pyproject.toml")
          (str
            "[project]\nname='member'\nversion='0.1.0'\nrequires-python='>=3.11'\ndependencies=[]\n"
            "[dependency-groups]\ndev=['helper']\n"))
        (expect (false? (#'python-runtime/shared-project? member true)))
        (expect (not (.exists (io/file project ".venv"))))
        (finally (#'python-runtime/delete-tree! project))))))

(defdescribe uv-index-invalid-config-does-not-launch-test
             (it "uv index invalid config does not launch"
                 ;; #183: never fall back to a public index when Vis's configured index is invalid.
                 (python-runtime/ensure-library!)
                 (with-uv-fixture
                   "printf launched > \"$0.launched\"\n"
                   (fn [dir uv]
                     (doseq [index [nil "" " " 42 "--no-index"
                                    "https://user:fixture-password@gateway.example.com/simple"
                                    "https://gateway.example.com/simple?token=fixture"]]
                       (with-redefs-fn {#'config/load-config-raw (constantly {"runtime_settings" {"python" {"index_url"
                                                                                        index}}})
                                        #'python-runtime/bundled-uv! (constantly uv)}
                         (fn []
                           (doseq [invoke [#(python-runtime/uv-command! ["sync"])
                                           #(python-runtime/ensure-project! dir)]]
                             (let [e (failure invoke)]
                               (expect (str/includes? (str (some-> e
                                                                   .getMessage))
                                                      "python.index_url"))
                               (expect (not (.exists (io/file (str uv ".launched"))))))))))))))

(defdescribe
  uv-cli-forwards-argv-and-exit-test
  (it "uv cli forwards argv and exit"
      ;; #183: bundling uv must not replace its commands or reinterpret its options.
      (with-uv-fixture
        "printf '%s\n' \"$@\" > \"$0.args\"\nexit 23\n"
        (fn [_ uv]
          (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)}
            (fn []
              (doseq [args [["--version"]
                            ["sync" "--group" "dev" "--python" "chosen-python" "--frozen"]
                            ["run" "--no-sync" "python" "-c" "print('fixture')"]]]
                (let [result (try (python-runtime/uv-command! args) (catch Exception e e))
                      recorded (io/file (str uv ".args"))]

                  (expect (= 23 result))
                  (expect (= args
                             (when (.isFile recorded) (str/split-lines (slurp recorded)))))))))))))

(defdescribe
  shared-sync-options-test
  (it "shared sync options"
      (expect (= {:selection [["--locked"] ["--group" "dev"] ["--all-extras"]
                              ["--no-emit-package" "excluded"]]
                  :common [["--offline"]]
                  :location [["--project" "path with spaces"]]
                  :mode [["--check"]]}
                 (#'python-runtime/shared-sync-args
                  ["--locked" "--group=dev" "--all-extras" "--no-install-package" "excluded"
                   "--offline" "--project=path with spaces" "--check"])))
      (doseq [args [["--group"] ["--group="] ["--group" "--offline"] ["--locked=yes"]
                    ["--target" "/elsewhere"] ["--python" "other"] ["--active"] ["--exact"]
                    ["--check=yes"] ["--script" "tool.py"] ["--output-file" "other"]]]
        (expect (some? (failure #(#'python-runtime/shared-sync-args args))) (pr-str args)))))

(defdescribe
  shared-sync-help-and-invalid-command-do-not-launch-test
  (it "shared sync help and invalid command do not launch"
      (with-redefs-fn {#'python-runtime/bundled-uv!
                       #(throw (ex-info "uv must not launch for help or invalid options" {}))}
        (fn []
          (with-open [bytes
                      (java.io.ByteArrayOutputStream.)

                      stream
                      (java.io.PrintStream. bytes)]

            (with-redefs [config/original-stdout stream]
              (expect (= 0 (python-runtime/uv-command! ["sync" "--help"] {:shared? true})))))
          (expect (str/includes? (.getMessage
                                   (failure #(python-runtime/uv-command! ["venv"] {:shared? true})))
                                 "Use vis-agent python uv for other uv commands"))
          (expect (str/includes? (.getMessage (failure #(python-runtime/uv-command!
                                                          ["run" "--with" "rich" "python"]
                                                          {:shared? true})))
                                 "does not support --with"))))))

(defdescribe
  shared-sync-stages-and-cleanup-test
  (it
    "shared sync stages and cleanup"
    (python-runtime/ensure-library!)
    (doseq [[export-exit install-exit] [[0 0] [23 0] [0 17]]]
      (with-uv-fixture
        (str "printf '%s\n' \"$@\" > \"$0.$1.args\"\n"
             "printf '%s' \"${UV_DEFAULT_INDEX:-}\" > \"$0.$1.index\"\n"
             "case \"$1\" in\n"
             "  workspace) dirname \"$0\";;\n"
             "  export) exit "
             export-exit
             ";;\n"
             "  pip) exit "
             install-exit
             ";;\nesac\n")
        (fn [dir uv]
          (let [packages (str (io/file dir "shared"))
                configure-index! @#'python-runtime/uv-index!]

            (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)
                             #'runtime/packages-dir (constantly packages)
                             #'config/load-config-raw
                             (constantly {"runtime_settings" {"python" {"index_url"
                                                    "https://gateway.example.com/simple"}}})
                             #'python-runtime/uv-index! (fn [^ProcessBuilder builder]
                                                          (doto (.environment builder)
                                                            (.remove "UV_DEFAULT_INDEX")
                                                            (.remove "UV_INDEX_URL"))
                                                          (configure-index! builder))}
              (fn []
                (expect (= (if (zero? export-exit) install-exit export-exit)
                           (python-runtime/uv-command! ["sync" "--locked" "--group" "dev"
                                                        "--offline"]
                                                       {:shared? true})))
                (let [export (str/split-lines (slurp (io/file (str uv ".export.args"))))
                      options (set export)
                      lock-file (io/file (second (drop-while #(not= "--output-file" %) export)))
                      install-file (io/file (str uv ".pip.args"))]

                  (expect (every? options ["--locked" "--group" "dev" "--offline" "pylock.toml"]))
                  (expect (= (.getCanonicalFile dir)
                             (.getCanonicalFile (.getParentFile lock-file))))
                  (expect (not (.exists lock-file)))
                  (expect (= (zero? export-exit) (.exists install-file)))
                  (doseq [phase (if (zero? export-exit)
                                  ["workspace" "export" "pip"]
                                  ["workspace" "export"])]
                    (expect (= "https://gateway.example.com/simple"
                               (slurp (io/file (str uv "." phase ".index")))))))
                (when (zero? export-exit)
                  (let [install (str/split-lines (slurp (io/file (str uv ".pip.args"))))]
                    (expect (= packages (second (drop-while #(not= "--target" %) install))))
                    (expect (not-any? #{"--exact" "sync" "--group" "--locked"} install))))))))))))

(defdescribe
  shared-sync-warns-when-editable-moves-test
  (it
    "names the previous directory when shared sync re-points an editable project"
    ;; #353: a second checkout must not silently replace the editable install of the first.
    (python-runtime/ensure-library!)
    (with-uv-fixture
      (str
        "case \"$1\" in\n"
        "  workspace) dirname \"$0\";;\n"
        "  pip) printf '{\"url\": \"file://%s\", \"dir_info\": {\"editable\": true}}' "
        "\"$(dirname \"$0\")\" > \"$(dirname \"$0\")/shared/einmal-0.1.0.dist-info/direct_url.json\";;\n"
        "esac\n")
      (fn [dir uv]
        (let [packages
              (io/file dir "shared")

              previous
              (doto (io/file dir "original checkout") .mkdirs)

              editable
              (fn [package path]
                (let [info (doto (io/file packages (str package "-0.1.0.dist-info")) .mkdirs)]
                  (spit (io/file info "direct_url.json")
                        (str "{\"url\": \""
                             (.toURI (io/file path))
                             "\", \"dir_info\": {\"editable\": true}}"))))

              stderr
              (java.io.ByteArrayOutputStream.)]

          (editable "einmal" previous)
          (editable "other" previous)
          (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)
                           #'runtime/packages-dir (constantly (str packages))
                           #'config/original-stderr (java.io.PrintStream. stderr true "UTF-8")}
            (fn []
              (expect (= 0 (python-runtime/uv-command! ["sync"] {:shared? true})))
              (let [output (.toString stderr "UTF-8")]
                (expect (str/includes? output "einmal") output)
                (expect (str/includes? output (.getCanonicalPath previous)) output)
                (expect (str/includes? output (.getCanonicalPath dir)) output)
                (expect (str/includes? output
                                       (str "vis-agent python --shared uv sync --project "
                                            (.getCanonicalPath previous)))
                        output)
                (expect (not (str/includes? output "other")) output)))))))))

(defdescribe shared-sync-refuses-empty-workspace-path-test
             (it "shared sync refuses empty workspace path"
                 (python-runtime/ensure-library!)
                 (with-uv-fixture "exit 0\n"
                                  (fn [_ uv]
                                    (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)}
                                      (fn []
                                        (expect (str/includes?
                                                  (.getMessage (failure #(python-runtime/uv-command!
                                                                           ["sync"]
                                                                           {:shared? true})))
                                                  "workspace directory"))))))))

(defdescribe extension-environment-probe-uses-workspace-test
             (it "extension environment probe uses workspace"
                 (with-uv-fixture
                   "exit 0\n"
                   (fn [dir _]
                     (let [member
                           (doto (io/file dir "member") .mkdir)

                           environment
                           (io/file dir ".venv")]

                       (spit (io/file dir "pyproject.toml")
                             "[tool.uv.workspace]\nmembers=['member']\n")
                       (spit (io/file member "pyproject.toml")
                             "[project]\nname='extension-member'\nversion='1.0.0'\n")
                       (expect (false? (python-runtime/project-environment-exists? member)))
                       (.mkdir (io/file member ".venv"))
                       (expect (false? (python-runtime/project-environment-exists? member)))
                       ;; An invalid environment must fail its readiness check, not select shared packages.
                       (spit environment "not an environment")
                       (expect (true? (python-runtime/project-environment-exists? member)))
                       (io/delete-file environment)
                       (.mkdir environment)
                       (expect (true? (python-runtime/project-environment-exists? member)))
                       (expect (not (.exists (io/file dir "uv.lock"))))
                       (expect (not (.exists (io/file member "uv.lock")))))))))

(defdescribe
  extension-environment-must-come-from-the-embedded-python-test
  (it "extension environment must come from the embedded python"
      ;; uv's check accepts a missing environment and another interpreter.
      (with-uv-fixture
        "exit 0\n"
        (fn [dir _]
          (let [member
                (doto (io/file dir "member") .mkdir)

                environment
                (io/file dir ".venv")

                runtime?
                (fn [home]
                  (when home
                    (spit (io/file environment "pyvenv.cfg")
                          (str "home = " home "\nversion_info = 3.14.7\n")))
                  (#'python-runtime/runtime-environment? member))]

            (spit (io/file dir "pyproject.toml") "[tool.uv.workspace]\nmembers=['member']\n")
            (spit (io/file member "pyproject.toml")
                  "[project]\nname='extension-member'\nversion='1.0.0'\n")
            (expect (false? (runtime? nil)))
            (.mkdir environment)
            (expect (false? (runtime? nil)) "an environment without pyvenv.cfg")
            (expect (true? (runtime? (.getParentFile (io/file (Interpreter/pythonExecutable))))))
            ;; An older runtime or a uv-managed Python is another interpreter.
            (expect (false? (runtime? (io/file dir "older-runtime" "bin"))))
            (expect (not (.exists (io/file dir "uv.lock")))))))))

(defdescribe
  extension-environment-probe-keeps-errors-test
  (it "extension environment probe keeps errors"
      (doseq [[script message] [["exit 0\n" "workspace directory"]
                                ["echo WORKSPACE_FAILURE >&2; exit 23\n" "WORKSPACE_FAILURE"]]]
        (with-uv-fixture
          script
          (fn [dir uv]
            (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)}
              (fn []
                (expect (str/includes?
                          (.getMessage (failure #(python-runtime/project-environment-exists? dir)))
                          message)))))))))

(defdescribe
  preparation-replaces-environment-shell-test
  (it
    "removes an empty environment shell before uv sync, and keeps one with files"
    ;; #377: uv rejects an environment with only empty directories and never replaces it.
    (with-uv-fixture
      (str
        "if [ \"$1\" = workspace ]; then pwd; exit 0; fi\n"
        "if [ -e \"$UV_PROJECT_ENVIRONMENT\" ]; then echo present >> \"$0.sync\"; else echo fresh >> \"$0.sync\"; fi\n"
        "exit 0\n")
      (fn [dir uv]
        (let [sync-log
              (io/file (str uv ".sync"))

              site
              (io/file dir
                       (#'python-runtime/automatic-environment)
                       "lib"
                       "python3.14"
                       "site-packages")]

          (with-redefs-fn {#'python-runtime/bundled-uv! (constantly uv)
                           #'python-runtime/shared-project? (constantly false)
                           #'python-runtime/project-packages (constantly dir)}
            (fn []
              (.mkdirs site)
              (python-runtime/ensure-project! dir)
              (expect (= ["fresh"] (str/split-lines (slurp sync-log))))
              (.mkdirs site)
              (spit (io/file site "user.txt") "keep")
              (python-runtime/ensure-project! dir)
              (expect (= ["fresh" "present"] (str/split-lines (slurp sync-log))))
              (expect (.isFile (io/file site "user.txt"))))))))))
