(ns com.blockether.vis.release-bundle-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]]
            [yamlstar.core :as yaml])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- delete-tree!
  [root]
  (doseq [file (reverse (file-seq root))]
    (io/delete-file file true)))

(defn- write-executable! [file body] (spit file body) (.setExecutable ^java.io.File file true) file)

(defn- sha256-hex
  "The lowercase SHA-256 of a file, as `sha256sum` prints it."
  [file]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str
      (map #(format "%02x" %) (.digest digest (Files/readAllBytes (.toPath ^File file)))))))

(defn- run-bash
  "Runs `args` from the repository root with `env-extra` applied; merges stderr."
  [args env-extra]
  (let [pb
        (ProcessBuilder. ^java.util.List (vec args))

        env
        (.environment pb)]

    ;; The launching Vis process can export its own web app path.
    ;; Each fixture selects its installation unless it explicitly supplies an override.
    (.remove env "VIS_WEB_DIR")
    ;; A macOS desktop test must never copy its fake app into the real /Applications.
    (.put env "VIS_APPLICATIONS_DIR" "")
    ;; A signed-in gh on the real PATH must not reach GitHub from a fixture.
    (.put env "VIS_NO_GH" "1")
    (.redirectErrorStream pb true)
    (doseq [[k v] env-extra]
      (.put env (str k) (str v)))
    (let [process
          (.start pb)

          output
          (slurp (.getInputStream process))]

      {:exit (.waitFor process) :output output})))

(defn- git!
  "Run git in `dir`, returning its trimmed output or throwing with the command output."
  [dir & args]
  (let [{:keys [exit output]}
        (run-bash (into ["git" "-C" (.getAbsolutePath ^java.io.File dir)] args) {})]
    (when-not (zero? (long exit))
      (throw (ex-info "Git fixture command failed" {:dir dir :args args :output output})))
    (str/trim output)))

(defn- with-source-update-fixture
  "Run one source update between two fixture commits with fetch failures or damaged packs."
  [{:keys [fetch-failures keep-gateway? pack-index corrupt-pack? installer? dirty?]} f]
  (let [root
        (.toFile (Files/createTempDirectory "vis-source-update-test-" (make-array FileAttribute 0)))

        home
        (doto (io/file root "home") .mkdirs)

        vis-home
        (io/file home ".vis")

        install-dir
        (doto (io/file vis-home "install") .mkdirs)

        managed-src
        (io/file install-dir "src")

        remote
        (doto (io/file root "remote") .mkdirs)

        remote-bin
        (doto (io/file remote "bin") .mkdirs)

        launcher-dir
        (doto (io/file root "installed") .mkdirs)

        launcher
        (io/file launcher-dir "vis-agent")

        path-dir
        (doto (io/file root "path") .mkdirs)

        clojure-calls
        (io/file root "clojure-calls")

        fetch-calls
        (io/file root "fetch-calls")

        failed-fetch
        (io/file root "failed-fetch")

        real-git
        ;; Login startup scripts can print diagnostics before the executable path.
        (str/trim (:output (run-bash ["bash" "-c" "command -v git"] {})))]

    (try
      (spit (io/file remote "deps.edn") "{}\n")
      (spit (io/file remote "update-marker") "old\n")
      (io/copy (io/file "bin/vis-agent") (io/file remote-bin "vis-agent"))
      (.setExecutable ^java.io.File (io/file remote-bin "vis-agent") true)
      (git! remote "init" "--quiet" "--initial-branch=main")
      (git! remote "add" ".")
      (git! remote
            "-c" "user.name=Vis Test"
            "-c" "user.email=vis@example.com"
            "commit" "--quiet"
            "-m" "old source")
      (let [old-commit (git! remote "rev-parse" "HEAD")]
        (spit (io/file remote "update-marker") "new\n")
        (git! remote "add" "update-marker")
        (git! remote
              "-c" "user.name=Vis Test"
              "-c" "user.email=vis@example.com"
              "commit" "--quiet"
              "-m" "new source")
        (let [new-commit (git! remote "rev-parse" "HEAD")]
          (git! root "clone" "--quiet" (.getAbsolutePath remote) (.getAbsolutePath managed-src))
          (git! managed-src "checkout" "--quiet" "--force" "--detach" old-commit)
          (git! managed-src "branch" "-D" "main")
          (git! managed-src "symbolic-ref" "--delete" "refs/remotes/origin/HEAD")
          (git! managed-src "update-ref" "-d" "refs/remotes/origin/main")
          (when pack-index
            (git! managed-src "repack" "-ad")
            (let [indexes (filter #(str/ends-with? (.getName ^java.io.File %) ".idx")
                                  (file-seq (io/file managed-src ".git" "objects" "pack")))]
              (expect (seq indexes))
              (doseq [index indexes]
                (case pack-index
                  :healthy
                  nil

                  :missing
                  (io/delete-file index)

                  :corrupt
                  (do (io/delete-file index) (spit index "invalid pack index\n"))

                  :truncated
                  (do (.setWritable ^java.io.File index true)
                      (with-open [file (java.io.RandomAccessFile. ^java.io.File index "rw")]
                        (.setLength file (- (.length file) 20)))))
                (when corrupt-pack?
                  (let [pack (io/file
                               (str/replace (.getPath ^java.io.File index) #"\.idx$" ".pack"))]
                    (io/delete-file pack)
                    (spit pack "invalid pack\n"))))))
          (when dirty? (spit (io/file managed-src "update-marker") "local work\n"))
          (spit (io/file install-dir "track") "dev\n")
          (spit (io/file install-dir "ref") (str old-commit "\n"))
          ;; Dev must ignore a native binary retained from an earlier installation.
          (write-executable! (io/file launcher-dir "vis-agent-native")
                             "#!/usr/bin/env bash\necho unexpected-native >&2\nexit 77\n")
          (write-executable!
            launcher
            (if installer?
              (str "#!/usr/bin/env bash\n"
                   "echo \"vis-agent: update: 'dev' is not a distribution track\" >&2\n"
                   "exit 1\n")
              (slurp "bin/vis-agent")))
          (when installer?
            (let [{:keys [exit output]}
                  (run-bash ["bash" (.getAbsolutePath launcher) "update" "--track" "dev"] {})]
              (expect (= 1 exit) output)
              (expect (str/includes? output "'dev' is not a distribution track") output))
            (io/copy (io/file "bin/install-vis-agent") (io/file root "install-vis-agent"))
            (write-executable!
              (io/file path-dir "curl")
              (str "#!/usr/bin/env bash\nset -euo pipefail\n"
                   ;; The bootstrap publishes SHA256SUMS beside the command (#332).
                   "if [[ \"$*\" == *'/releases/download/installer/SHA256SUMS'* ]]; then\n"
                   "  while (( $# )); do\n"
                   "    if [[ \"$1\" == --output ]]; then (cd '"
                   (.getAbsolutePath (io/file remote-bin))
                   "' && shasum -a 256 vis-agent) > \"$2\"; fi\n"
                   "    shift\n  done\n  printf 200; exit 0\nfi\n"
                   "[[ \"$*\" == *'/releases/download/installer/vis-agent'* ]] || exit 77\n"
                   "while (( $# )); do\n" "  if [[ \"$1\" == -o ]]; then cp -- "
                   "'" (.getAbsolutePath (io/file remote-bin "vis-agent"))
                   "' \"$2\"; exit 0; fi\n" "  shift\ndone\nexit 77\n")))
          (write-executable!
            (io/file path-dir "clojure")
            (str
              "#!/usr/bin/env bash\n" "set -euo pipefail\n"
              "head=\"$(\"$VIS_TEST_REAL_GIT\" -C \"$VIS_HOME/install/src\" rev-parse HEAD)\"\n"
              "printf '%s %s\\n' \"$head\" \"$*\" >> \"$VIS_TEST_CLOJURE_CALLS\"\n"
              "if [[ \"$head\" != \"$VIS_TEST_OLD\" ]]; then\n"
              "  printf '%s\\n' 'vis-agent: fatal error - Update the gateway - protocol mismatch' >&2\n"
              "  exit 1\n" "fi\n"))
          (when (pos? (long (or fetch-failures 0)))
            ;; The retry waits are 1 s and 2 s; the fixture checks the retries, not the wait.
            (write-executable! (io/file path-dir "sleep") "#!/usr/bin/env bash\nexit 0\n")
            (write-executable!
              (io/file path-dir "git")
              (str
                "#!/usr/bin/env bash\n"
                "set -euo pipefail\n" "is_fetch=0\n"
                "for arg in \"$@\"; do [[ \"$arg\" != fetch ]] || is_fetch=1; done\n"
                "if (( is_fetch )); then\n"
                "  printf '%q ' \"$@\" >> \"$VIS_TEST_FETCH_CALLS\"; printf '\\n' >> \"$VIS_TEST_FETCH_CALLS\"\n"
                "  failures=0\n"
                "  [[ ! -e \"$VIS_TEST_FAILED_FETCH\" ]] || read -r failures < \"$VIS_TEST_FAILED_FETCH\"\n"
                "  if (( failures < VIS_TEST_FETCH_FAILURES )); then\n"
                "    printf '%s\\n' \"$((failures + 1))\" > \"$VIS_TEST_FAILED_FETCH\"\n"
                "    printf '%s\\n' 'fatal: unable to access remote: connection reset by peer' >&2\n"
                "    exit 128\n" "  fi\n"
                "fi\n" "exec \"$VIS_TEST_REAL_GIT\" \"$@\"\n")))
          (let [{:keys [exit output]}
                (run-bash (if installer?
                            ["bash" (.getAbsolutePath (io/file root "install-vis-agent"))
                             "--install-dir" (.getAbsolutePath launcher-dir) "--track" "dev"]
                            (cond-> ["bash" (.getAbsolutePath launcher) "update" "--track" "dev"]
                              keep-gateway?
                              (conj "--keep-gateway")))
                          {"HOME" (.getAbsolutePath home)
                           "VIS_HOME" (.getAbsolutePath vis-home)
                           "VIS_REPO_SLUG" "local/vis"
                           "VIS_REPO_URL" (.getAbsolutePath remote)
                           "VIS_NO_AUTO_INSTALL" "1"
                           "VIS_TEST_REAL_GIT" real-git
                           "VIS_TEST_OLD" old-commit
                           "VIS_TEST_CLOJURE_CALLS" (.getAbsolutePath clojure-calls)
                           "VIS_TEST_FETCH_CALLS" (.getAbsolutePath fetch-calls)
                           "VIS_TEST_FAILED_FETCH" (.getAbsolutePath failed-fetch)
                           "VIS_TEST_FETCH_FAILURES" (or fetch-failures 0)
                           "PATH" (str (.getAbsolutePath path-dir) ":" (System/getenv "PATH"))})]
            (expect (= "dev\n" (slurp (io/file install-dir "track"))))
            (f {:exit exit
                :output output
                :old-commit old-commit
                :new-commit new-commit
                :managed-src managed-src
                :launcher launcher
                :clojure-calls clojure-calls
                :fetch-calls fetch-calls}))))
      (finally (delete-tree! root)))))

(defn- active-native-dir
  "Find the selected release, or the flat directory of an older install."
  [root]
  (let [stamp
        (io/file root "vis-agent-native.build")

        generation
        (when (.isFile stamp)
          (second (re-find #" bundle=(release\.[A-Za-z0-9]+)\s*$" (slurp stamp))))]

    (if generation (io/file root ".vis-native-bundles" generation) root)))

(defn- with-native-install-fixture
  "Exercise installed commands with local release archives; Git/JVM are denied by default."
  [{:keys [installer? installed? missing-worker? missing-tui? missing-tui-library? web? broken-web?
           stale-web? track previous-track prepare! build-commit build-track extra-env target
           desktop desktop-fail? checksums extra-args tui-marker extra-tui-member? tui-archive-path]} f]
  (let [root
        (.toFile (Files/createTempDirectory "vis-native-install-" (make-array FileAttribute 0)))

        home
        (doto (io/file root "home") .mkdirs)

        bin
        (doto (io/file home "bin") .mkdirs)

        tools
        (doto (io/file root "tools") .mkdirs)

        payload
        (doto (io/file root "payload") .mkdirs)

        tui
        (doto (io/file root "tui") .mkdirs)

        launcher
        (io/file bin "vis-agent")

        native
        (io/file bin "vis-agent-native")

        urls
        (io/file root "urls")

        archive
        (io/file root "engine.tar.gz")

        tui-archive
        (io/file root "tui.tar.gz")

        web
        (io/file root "web")

        web-archive
        (io/file root "web.tar.gz")

        desktop-dir
        (io/file home
                 (if (and desktop (str/includes? desktop "-beta."))
                   ".vis/install/desktop/beta/linux-x64"
                   ".vis/install/desktop/linux-x64"))

        beta-commit
        (or build-commit (apply str (repeat 40 "a")))

        env
        {"HOME" (.getAbsolutePath home)
         "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))
         "VIS_INSTALL_DIR" (.getAbsolutePath bin)
         "TMPDIR" (.getAbsolutePath root)
         "PATH" (str (.getAbsolutePath tools) ":" (.getAbsolutePath bin) ":" (System/getenv "PATH"))
         "VIS_TEST_URLS" (.getAbsolutePath urls)
         "VIS_TEST_ARCHIVE" (.getAbsolutePath archive)
         "VIS_TEST_TUI_ARCHIVE" (.getAbsolutePath tui-archive)
         "VIS_TEST_WEB_ARCHIVE" (.getAbsolutePath web-archive)
         "VIS_TEST_DESKTOP_FAIL" (if desktop-fail? "1" "0")
         "VIS_TEST_SUMS" (.getAbsolutePath (io/file root "SHA256SUMS"))}

        env
        (merge env extra-env)]

    (try
      (when previous-track
        (let [track-file (io/file (get env "VIS_HOME") "install" "track")]
          (io/make-parents track-file)
          (spit track-file (str previous-track "\n"))))
      (when desktop
        (let [app (io/file desktop-dir desktop "Vis.AppImage")]
          (io/make-parents app)
          (write-executable! app "#!/usr/bin/env bash\necho installed-desktop\n")
          (spit (io/file desktop-dir "current") (str desktop "\n"))))
      (doseq [file [launcher (io/file payload "vis-agent")]]
        (io/copy (io/file "bin/vis-agent") file)
        (.setExecutable ^java.io.File file true))
      (when installed? (write-executable! native "#!/usr/bin/env bash\necho old-runtime\n"))
      (write-executable! (io/file payload "vis-agent-native")
                         "#!/usr/bin/env bash\necho new-runtime\n")
      (spit (io/file payload "vis-agent-native.build")
            ;; A beta bundle stamps the commit of its tag, as the beta gate builds it.
            (str "9.9.9 "
                 (if (= "beta" (or build-track track)) beta-commit (or build-commit "abc123"))
                 " "
                 (or build-track track "release")
                 " now" (when tui-marker (str " tui=" tui-marker)) "\n"))
      (when-not missing-worker?
        (.mkdirs (io/file payload "vis-agent-python/python"))
        (spit (io/file payload "vis-agent-python/libvispython.so") "runtime"))
      (when-not missing-tui?
        (write-executable! (io/file tui "vis-tui") "#!/usr/bin/env bash\necho native-tui\n"))
      (when (and (not missing-tui-library?) (or (not tui-marker) extra-tui-member?))
        (spit (io/file tui "libjsound.so") "native-audio"))
      (doseq [[dir dest names] [[payload archive ["."]]
                                [tui tui-archive
                                 (if (and tui-marker (not missing-tui?))
                                   (cond-> ["vis-tui"] extra-tui-member? (conj "libjsound.so"))
                                   ["."])]]]
        (let [{:keys [exit output]} (run-bash (into ["tar" "-czf" (.getAbsolutePath ^java.io.File dest)
                                                     "-C" (.getAbsolutePath ^java.io.File dir)] names)
                                              {})]
          (expect (zero? exit) output)))
      (when tui-archive-path
        (io/copy (io/file tui-archive-path) tui-archive))
      (when stale-web?
        (let [app (io/file bin "vis-web/index.html")]
          (io/make-parents app)
          (spit app "stale-web")))
      ;; Staged like bin/stage-web-release: one top-level `vis-web/` directory.
      (when (or web? broken-web?)
        (let [app (io/file web "vis-web" (if broken-web? "app.js" "index.html"))]
          (io/make-parents app)
          (spit app "web-app"))
        (let [{:keys [exit output]} (run-bash ["tar" "-czf" (.getAbsolutePath web-archive) "-C"
                                               (.getAbsolutePath web) "vis-web"]
                                              {})]
          (expect (zero? exit) output)))
      ;; :valid lists every archive; :mismatch changes the engine hash; :missing-entry
      ;; omits the engine. Without the option the release publishes no SHA256SUMS.
      (when checksums
        (spit (io/file root "SHA256SUMS")
              (str/join
                (for [[file asset]
                      [[archive "vis-agent-linux-x64.tar.gz"]
                       [tui-archive "vis-tui-linux-x64.tar.gz"] [web-archive "vis-web.tar.gz"]]

                      :when (.exists ^File file)
                      :when (not (and (= checksums :missing-entry)
                                      (= asset "vis-agent-linux-x64.tar.gz")))]

                  (str (if (and (= checksums :mismatch) (= asset "vis-agent-linux-x64.tar.gz"))
                         (apply str (repeat 64 "0"))
                         (sha256-hex file))
                       "  "
                       asset
                       "\n")))))
      (let [bootstrap (doto (io/file root "bootstrap") .mkdirs)]
        (doseq [name ["vis-agent" "install-vis-agent"]]
          (io/copy (io/file "bin" name) (io/file bootstrap name)))
        (spit (io/file bootstrap "SHA256SUMS")
              (str (sha256-hex (io/file bootstrap "vis-agent")) "  vis-agent\n")))
      (doseq [tool ["git" "java" "clojure"]]
        (write-executable! (io/file tools tool)
                           (str "#!/usr/bin/env bash\necho 'unexpected " tool "' >&2\nexit 77\n")))
      (when prepare! (prepare! env tools))
      (write-executable!
        (io/file tools "uname")
        "#!/usr/bin/env bash\ncase $1 in -s) echo Linux;; -m) echo x86_64;; esac\n")
      (write-executable!
        (io/file tools "curl")
        (str
          "#!/usr/bin/env bash\nset -euo pipefail\nurl=''; dest=''; head=0; format=''\n"
          "while (( $# )); do case $1 in -o|--output) dest=$2; shift;; --head) head=1;;"
          " --write-out) format=$2; shift;; https:*) url=$1;; esac; shift; done\n"
          ;; Release checks send HEAD to github.com: 302 means published, 404 missing.
          ;; The URL log below records downloads only.
          "if (( head )); then\n"
          "  code=302; location=''\n" "  case $url in\n"
          "    */releases/latest) location=https://github.com/example/vis/releases/tag/v9.9.9 ;;\n"
          "    */vis-agent-linux-x64.tar.gz) code=${VIS_TEST_ENGINE_STATUS:-302} ;;\n"
          "    */vis-web.tar.gz) [[ -f $VIS_TEST_WEB_ARCHIVE ]] || code=404 ;;\n"
          "    */SHA256SUMS) [[ -f $VIS_TEST_SUMS ]] || code=404 ;;\n"
          "    */releases/tag/*) code=${VIS_TEST_TAG_STATUS:-302} ;;\n" "  esac\n"
          "  if [[ $format == *redirect_url* ]]; then printf '%s' \"$location\"; else printf '%s' \"$code\"; fi\n"
          "  exit 0\n"
          "fi\n" "printf '%s\\n' \"$url\" >> \"$VIS_TEST_URLS\"\n"
          "case $url in\n"
          (when (= track "beta")
            (str
              "  */releases/download/installer/native-beta) printf '%s\n' 'beta-"
              beta-commit
              "' ;;\n"
              ;; GitHub returned an older published beta first on the real installer path.
              "  *'releases?per_page=100&page=1') printf '%s' '[{\"assets\":[{\"browser_download_url\":\"https://github.com/example/vis/releases/download/beta-"
              (apply str (repeat 40 "b"))
              "/vis-agent-linux-x64.tar.gz\"}]}]' ;;\n"
              "  *'releases?per_page=100&page=2'|*/releases/tags/beta-*) printf '%s' '"
              "{\"assets\":[{\"browser_download_url\":\"https://github.com/example/vis/releases/download/beta-"
              beta-commit
              "/vis-agent-linux-x64.tar.gz\"},"
              "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/beta-"
              beta-commit
              "/vis-companion-9.9.9-linux-x64.AppImage\"},"
              (when web?
                (str
                  "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/beta-"
                  beta-commit
                  "/vis-web.tar.gz\"},"))
              "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/beta-"
              beta-commit
              "/vis-tui-linux-x64.tar.gz\"}]}' ;;\n"))
          "  */releases/latest|*/releases/tags/v9.9.9) printf '%s' '"
          "{\"assets\":[{\"browser_download_url\":\"https://github.com/example/vis/releases/download/v9.9.9/vis-agent-linux-x64.tar.gz\"},"
          "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/v9.9.9/vis-companion-9.9.9-linux-x64.AppImage\"},"
          (when (or web? broken-web?)
            "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/v9.9.9/vis-web.tar.gz\"},")
          "{\"browser_download_url\":\"https://github.com/example/vis/releases/download/v9.9.9/vis-tui-linux-x64.tar.gz\"}]}' ;;\n"
          "  */releases/download/installer/install-vis-agent) cat \"$TMPDIR/bootstrap/install-vis-agent\" ;;\n"
          "  */releases/download/installer/vis-agent) cp \"$TMPDIR/bootstrap/vis-agent\" \"$dest\" ;;\n"
          "  */releases/download/installer/SHA256SUMS) cp \"$TMPDIR/bootstrap/SHA256SUMS\" \"$dest\"; printf 200 ;;\n"
          "  */vis-agent-linux-x64.tar.gz) cp \"$VIS_TEST_ARCHIVE\" \"$dest\" ;;\n"
          "  */SHA256SUMS) cp \"$VIS_TEST_SUMS\" \"$dest\" ;;\n"
          "  */vis-tui-linux-x64.tar.gz) cp \"$VIS_TEST_TUI_ARCHIVE\" \"$dest\" ;;\n"
          ;; GitHub answers 404 (curl exit 22) for an asset the release does not publish.
          "  */vis-web.tar.gz) [[ -f $VIS_TEST_WEB_ARCHIVE ]] || exit 22\n"
          "    cp \"$VIS_TEST_WEB_ARCHIVE\" \"$dest\" ;;\n"
          "  */vis-companion-9.9.9-linux-x64.AppImage)\n"
          "    [[ ${VIS_TEST_DESKTOP_FAIL:-0} != 1 ]] || exit 22\n"
          "    printf '#!/usr/bin/env bash\\necho desktop-app\\n' > \"$dest\" ;;\n"
          "  *) echo 'unexpected release URL' >&2; exit 22 ;;\nesac\n"))
      (let [args
            (if installer?
              ["bash" "bin/install-vis-agent"]
              ["bash" (.getAbsolutePath launcher) "update" "--keep-gateway"])

            result
            (run-bash (cond-> args
                        track
                        (into ["--track" track])

                        target
                        (conj target)

                        extra-args
                        (into extra-args))
                      env)]

        (f (assoc result
             :bin bin
             :native (io/file (active-native-dir bin) "vis-agent-native")
             :launcher launcher
             :env env
             :desktop desktop-dir
             :urls (if (.exists urls) (slurp urls) ""))))
      (finally (delete-tree! root)))))

;; #195: native updates must refresh existing source to the artifact's commit, not main.
(defn- with-native-source-fixture
  [options f]
  (let [remote
        (.toFile (Files/createTempDirectory "vis-native-source-" (make-array FileAttribute 0)))

        commit!
        (fn [message]
          (git! remote "add" ".")
          (git! remote
                "-c" "user.name=Vis Test"
                "-c" "user.email=vis@example.com"
                "commit" "--quiet"
                "-m" message)
          (git! remote "rev-parse" "HEAD"))]

    (try (git! remote "init" "--quiet" "--initial-branch=main")
         (spit (io/file remote "deps.edn") "{}\n")
         (spit (io/file remote "VIS_VERSION") "9.9.8\n")
         (spit (io/file remote ".gitignore") "ignored-cache\n")
         (let [old
               (commit! "old source")

               _
               (spit (io/file remote "VIS_VERSION") "9.9.9\n")

               selected
               (commit! "native source")

               _
               (spit (io/file remote "VIS_VERSION") "10.0.0\n")

               _
               (commit! "newer main")]

           (with-native-install-fixture
             (merge
               {:installed? true
                :previous-track "beta"
                :build-commit selected
                :extra-env {"VIS_REPO_URL" (.getAbsolutePath remote)}
                :prepare!
                (fn [env tools]
                  (io/delete-file (io/file tools "git"))
                  ;; Failed fetches retry after 1 s and 2 s; the cases check the outcome.
                  (write-executable! (io/file tools "sleep") "#!/usr/bin/env bash\nexit 0\n")
                  (let [src (io/file (get env "VIS_HOME") "install" "src")]
                    (git! remote "clone" "--quiet" (.getAbsolutePath remote) (.getAbsolutePath src))
                    (git! src "checkout" "--quiet" "--detach" old)
                    (spit (io/file src ".." "ref") (str old "\n"))
                    (when-let [dirty (:dirty options)]
                      (spit (io/file src "ignored-cache") "cached data\n")
                      (spit (io/file src (if (= dirty :untracked) "local-work" "VIS_VERSION"))
                            "local work\n")
                      (when (= dirty :staged) (git! src "add" "VIS_VERSION")))
                    (when (:fetch-failure? options) (delete-tree! remote))))}
               ;; A plain update follows the recorded beta; these cases update release.
               (when-not (:track options) {:extra-args ["--track" "release"]})
               (dissoc options :dirty :fetch-failure?))
             (fn [result]
               (f (assoc result
                    :old old
                    :selected selected
                    :src (io/file (get-in result [:env "VIS_HOME"]) "install" "src"))))))
         (finally (delete-tree! remote)))))

(defdescribe
  native-source-sync-test
  (it "pins release, explicit older release and beta source without selecting dev"
      (doseq [options [{:track "release"} {:target "v9.9.9"} {:track "beta"}]]
        (with-native-source-fixture
          options
          (fn [{:keys [exit output selected src launcher env]}]
            (expect (zero? exit) output)
            (expect (= selected (git! src "rev-parse" "HEAD")) output)
            (expect (= selected (str/trim (slurp (io/file src ".." "ref")))))
            (expect (= (str (or (:track options) "release") "\n")
                       (slurp (io/file src ".." "track"))))
            (expect (str/includes? output selected) output)
            (expect (str/includes? output "9.9.9") output)
            (expect (str/includes?
                      (:output (run-bash ["bash" (.getAbsolutePath launcher) "--version"] env))
                      "new-runtime"))))))
  ;; #195: local changes require manual attention, not automatic source replacement.
  (it "stops release and beta updates on dirty source with actionable instructions"
      (doseq [track
              ["release" "beta"]

              dirty
              [:tracked :staged :untracked]]

        (with-native-source-fixture
          {:track track :dirty dirty}
          (fn [{:keys [exit output old src native]}]
            (expect (not (zero? exit)) output)
            (expect (= old (git! src "rev-parse" "HEAD")))
            (expect (= (str old "\n") (slurp (io/file src ".." "ref"))))
            (expect (= "beta\n" (slurp (io/file src ".." "track"))))
            (expect (= "local work\n"
                       (slurp (io/file src (if (= dirty :untracked) "local-work" "VIS_VERSION")))))
            (expect (= (if (= dirty :staged) "local work" "9.9.8")
                       (git! src "show" ":VIS_VERSION")))
            (expect (= "cached data\n" (slurp (io/file src "ignored-cache"))))
            (expect (str/includes? (slurp native) "old-runtime"))
            (expect (not (str/includes? output "installed the")) output)
            (expect (empty? (filter #(str/starts-with? (.getName ^java.io.File %) "src-recovery.")
                                    (.listFiles (.getParentFile ^java.io.File src)))))))))
  (it "reports local changes before trying to fetch source even when the remote is unavailable"
      (with-native-source-fixture
        {:dirty :staged :fetch-failure? true}
        (fn [{:keys [exit output old src native]}]
          (expect (not (zero? exit)) output)
          (expect (= old (git! src "rev-parse" "HEAD")))
          (expect (= (str old "\n") (slurp (io/file src ".." "ref"))))
          (expect (= "beta\n" (slurp (io/file src ".." "track"))))
          (expect (= "local work\n" (slurp (io/file src "VIS_VERSION"))))
          (expect (= "local work" (git! src "show" ":VIS_VERSION")))
          (expect (= "cached data\n" (slurp (io/file src "ignored-cache"))))
          (expect (str/includes? (slurp native) "old-runtime"))
          (expect (str/includes? output "local changes") output)
          (expect (not (str/includes? output "fetching")) output)
          (expect (not (str/includes? output "source recovery")) output)
          (expect (not (str/includes? output "installed the release track")) output))))
  (it "reports source fetch failure without claiming synchronization or replacing native"
      (with-native-source-fixture
        {:fetch-failure? true}
        (fn [{:keys [exit output old src native]}]
          (expect (not (zero? exit)) output)
          (expect (= old (git! src "rev-parse" "HEAD")))
          (expect (= (str old "\n") (slurp (io/file src ".." "ref"))))
          (expect (= "beta\n" (slurp (io/file src ".." "track"))))
          (expect (str/includes? (slurp native) "old-runtime"))
          (expect (str/includes? output "source refresh failed") output)
          (expect (not (str/includes? output "installed the release track")) output))))
  (it "never substitutes main when the stamped commit is unavailable"
      (with-native-source-fixture {:build-commit (apply str (repeat 40 "f"))}
                                  (fn [{:keys [exit output old src native]}]
                                    (expect (not (zero? exit)) output)
                                    (expect (= old (git! src "rev-parse" "HEAD")))
                                    (expect (= (str old "\n") (slurp (io/file src ".." "ref"))))
                                    (expect (str/includes? (slurp native) "old-runtime"))
                                    (expect (str/includes? output "source refresh failed")
                                            output))))
  (it "rejects an unresolvable build identity before changing either runtime"
      (with-native-source-fixture {:build-commit "unknown"}
                                  (fn [{:keys [exit output old src native]}]
                                    (expect (not (zero? exit)) output)
                                    (expect (= old (git! src "rev-parse" "HEAD")))
                                    (expect (str/includes? (slurp native) "old-runtime"))
                                    (expect (str/includes? output "build stamp") output)))))

(defdescribe
  native-update-interruption-test
  (it
    "keeps the active runtime and Python on the same release after an interrupted update"
    (doseq [phase ["before" "after"]]
      (with-native-install-fixture
        {:installed? true
         :extra-env {"VIS_TEST_INTERRUPT" phase}
         :prepare!
         (fn [env tools]
           (let [bin (io/file (get env "VIS_INSTALL_DIR"))
                 library (io/file bin "vis-agent-python/libvispython.so")]

             (io/make-parents library)
             (spit library "old-python")
             (spit (io/file bin "vis-agent-native.build") "9.9.8 old release now\n"))
           (write-executable!
             (io/file tools "mv")
             (str
               "#!/usr/bin/env bash\n"
               "dest=${!#}\n" "case ${dest##*/} in\n"
               "  vis-agent-native|vis-agent-native.build)\n"
               "    if [[ $VIS_TEST_INTERRUPT == before ]]; then kill -KILL \"$PPID\"; exit 0; fi\n"
               "    /bin/mv \"$@\" || exit $?\n"
               "    if [[ $VIS_TEST_INTERRUPT == after ]]; then kill -KILL \"$PPID\"; fi ;;\n"
               "  *) exec /bin/mv \"$@\" ;;\n" "esac\n")))}
        (fn [{:keys [exit output bin launcher env]}]
          (expect (not (zero? exit)) output)
          (let [command ["bash" (.getAbsolutePath ^File launcher)]
                active (active-native-dir bin)
                stamp (slurp (io/file active "vis-agent-native.build"))
                python (slurp (io/file active "vis-agent-python/libvispython.so"))
                version (:output (run-bash (conj command "--version") env))]

            (expect (if (= phase "before")
                      (and (str/includes? version "old-runtime")
                           (str/starts-with? stamp "9.9.8 ")
                           (= "old-python" python))
                      (and (str/includes? version "new-runtime")
                           (str/starts-with? stamp "9.9.9 ")
                           (= "runtime" python)))
                    (pr-str [phase version stamp python]))
            (let [{:keys [exit output]} (run-bash (into command ["update" "--keep-gateway"])
                                                  (assoc env "VIS_TEST_INTERRUPT" "off"))]
              (expect (zero? exit) output)
              (expect (str/includes? (:output (run-bash (conj command "--version") env))
                                     "new-runtime")))))))))

(defdescribe native-rollback-test
  (it "swaps the native release and rollback record as one selection"
      (with-native-install-fixture
        {:installed? true}
        (fn [{:keys [exit output bin launcher env]}]
          (expect (zero? exit) output)
          (let [command ["bash" (.getAbsolutePath ^File launcher)]
                first-release (active-native-dir bin)
                update! #(run-bash (into command ["update" "--keep-gateway"]) env)
                rollback! #(run-bash (conj command "rollback") env)]
            (spit (io/file first-release "vis-agent-native.build") "9.9.8 old release now\n")
            (spit (io/file first-release "vis-agent-python/libvispython.so") "old sidecar")
            (let [updated (update!)
                  second-release (active-native-dir bin)]
              (expect (zero? (:exit updated)) (:output updated))
              (expect (not= first-release second-release))
              (let [result (rollback!)]
                (expect (zero? (:exit result)) (:output result)))
              (expect (= first-release (active-native-dir bin)))
              (expect (= "old sidecar" (slurp (io/file (active-native-dir bin) "vis-agent-python/libvispython.so"))))
              (let [result (rollback!)]
                (expect (zero? (:exit result)) (:output result)))
              (expect (= second-release (active-native-dir bin)))))))))

(defn- live-old-launcher!
  [layout env]
  (let [bin (io/file (get env "VIS_INSTALL_DIR"))
        old (git! (io/file ".") "show" "v0.9.2:bin/vis-agent")
        selected (if (= layout :paired)
                   (doto (io/file bin ".vis-native-bundles/release.legacy") .mkdirs)
                   bin)
        stamp "0.9.2 aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa release now"]
    (write-executable! (io/file bin "vis-agent") (str old "\n"))
    (write-executable! (io/file selected "vis-agent") (str old "\n"))
    (write-executable! (io/file selected "vis-agent-native") "#!/bin/bash\necho old-runtime\n")
    (write-executable! (io/file selected "vis-tui") "#!/bin/bash\necho old-tui\n")
    (spit (io/file selected "libjsound.so") "old audio")
    (spit (io/file selected "vis-agent-native.build") (str stamp "\n"))
    (when (= layout :paired)
      (spit (io/file bin "vis-agent-native.build") (str stamp " bundle=release.legacy\n")))))

(defdescribe rust-tui-upgrade-bridge-test
  (it "refreshes actual old flat and paired launchers when they reject the Rust-only archive"
      (doseq [layout [:flat :paired]]
        (with-native-install-fixture
          {:tui-marker "rust" :checksums :valid :build-commit (apply str (repeat 40 "b"))
           :tui-archive-path (System/getenv "VIS_TEST_TUI_RELEASE_ARCHIVE")
           :prepare! (fn [env _] (live-old-launcher! layout env))}
          (fn [{:keys [exit output bin launcher env]}]
            (expect (not (zero? exit)) output)
            (expect (str/includes? output "missing its Java Sound library") output)
            (let [old (active-native-dir bin)
                  old-stamp (slurp (io/file old "vis-agent-native.build"))
                  selection (io/file bin "vis-agent-native.build")
                  invoke (fn [& args] (run-bash (into ["bash" (str launcher)] args) env))
                  refreshed (run-bash ["bash" "-c"
                                        (str "set -o pipefail; curl -fsSL "
                                             "https://github.com/Blockether/vis/releases/download/installer/install-vis-agent "
                                             "| bash")] env)
                  new (active-native-dir bin)]
              (expect (str/starts-with? old-stamp "0.9.2 "))
              (expect (zero? (:exit refreshed)) (:output refreshed))
              (expect (str/includes? (:output refreshed) "verified the vis-agent command"))
              (expect (not= old new))
              (expect (str/includes? (slurp selection) "tui=rust"))
              (expect (= (if (System/getenv "VIS_TEST_TUI_RELEASE_ARCHIVE")
                           (str/trim (slurp "VIS_VERSION"))
                           "native-tui")
                        (str/trim (:output (invoke "tui" "--version")))))
              (expect (not (.exists (io/file new "libjsound.so"))))
              (let [before (slurp selection)
                    no-op (invoke "update" "--keep-gateway")]
                (expect (zero? (:exit no-op)) (:output no-op))
                (expect (str/includes? (:output no-op) "already up to date") (:output no-op))
                (expect (= before (slurp selection))))
              (when (= layout :paired)
                (expect (zero? (:exit (invoke "rollback"))))
                (expect (= old (active-native-dir bin)))
                (expect (= "old-tui" (str/trim (:output (invoke "tui" "--version")))))
                (expect (= "old audio" (slurp (io/file old "libjsound.so"))))
                (expect (zero? (:exit (invoke "rollback"))))
                (expect (= new (active-native-dir bin)))))))))
  (it "preserves the active and rollback selection after invalid Rust assets"
      (doseq [defect [{:tui-marker "unknown"} {:extra-tui-member? true}
                      {:missing-tui? true} {:checksums :mismatch}]]
        (let [record "0.9.2 aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa release now rollback=release.earlier bundle=release.legacy\n"]
          (with-native-install-fixture
            (merge {:tui-marker "rust" :checksums :valid
                    :prepare! (fn [env _]
                                (live-old-launcher! :paired env)
                                (let [bin (io/file (get env "VIS_INSTALL_DIR"))]
                                  (write-executable! (io/file bin "vis-agent") (slurp "bin/vis-agent"))
                                  (spit (io/file bin "vis-agent-native.build") record)))
                    :extra-env {"VIS_LAUNCHER_BOOTSTRAP" "1"}}
                   defect)
            (fn [{:keys [exit output bin]}]
              (expect (not (zero? exit)) output)
              (expect (= record (slurp (io/file bin "vis-agent-native.build"))))
              (expect (= "release.legacy" (.getName ^File (active-native-dir bin))))))))))

(defdescribe runtime-launcher-forwarding-test
  (it "passes the root runtime to the engine and the terminal client"
      (with-native-install-fixture
        {:installed? true}
        (fn [{:keys [exit output bin native launcher env]}]
          (expect (zero? exit) output)
          (let [tui (io/file (active-native-dir bin) "vis-tui")
                call (fn [& args]
                       (run-bash (into ["bash" (.getAbsolutePath launcher)] args) env))]
            (write-executable! native "#!/usr/bin/env bash\nprintf 'engine:%s\\n' \"$@\"\n")
            (write-executable! tui "#!/usr/bin/env bash\nprintf 'tui:%s\\n' \"$@\"\n")
            (let [{:keys [exit output]} (call "--runtime" "fixture" "-p" "task")]
              (expect (zero? exit) output)
              (expect (str/includes? output "engine:--runtime\nengine:fixture\nengine:-p\n")))
            (let [{:keys [exit output]} (call "--runtime=fixture" "tui")]
              (expect (zero? exit) output)
              (expect (str/includes? output "engine:--runtime\nengine:fixture\nengine:gateway\nengine:tui\n")))
            (let [{:keys [exit output]} (call "--runtime" "python" "--gateway" "127.0.0.1" "tui")]
              (expect (zero? exit) output)
              (expect (str/includes? output "tui:--runtime\ntui:python\n"))))))))

(defdescribe
  production-install-test
  (it "installs a stable native engine, Python runtime and matching TUI without Git or Java"
      (with-native-install-fixture
        {:installer? true}
        (fn [{:keys [exit output bin launcher env urls]}]
          (expect (zero? exit) output)
          (expect (not (str/includes? output "unexpected")) output)
          (expect (str/includes? urls "/releases/download/v9.9.9/vis-agent-linux-x64.tar.gz") urls)
          (expect (not (.exists (io/file (get env "VIS_HOME") "install" "src"))))
          (expect (.isDirectory (io/file (active-native-dir bin) "vis-agent-python/python")))
          (expect (.canExecute (io/file (active-native-dir bin) "vis-tui")))
          (expect (= "native-audio" (slurp (io/file (active-native-dir bin) "libjsound.so"))))
          (let [runtime (run-bash ["bash" (.getAbsolutePath launcher) "--version"] env)]
            (expect (str/includes? (:output runtime) "new-runtime") (:output runtime))))))
  (it "acquires native releases when a standalone wrapper has no runtime yet"
      (with-native-install-fixture
        {}
        (fn [{:keys [exit output urls]}]
          (expect (zero? exit) output)
          (expect (str/includes? urls "/releases/download/v9.9.9/vis-agent-linux-x64.tar.gz")
                  urls))))
  ;; Corporate networks can block github.com release downloads that gh still reaches.
  (it
    "downloads through a signed-in gh and falls back to curl when gh cannot"
    (doseq [[mode via-gh?] [["ok" true] ["signed-out" false] ["download-fails" false]]]
      (with-native-install-fixture
        {:checksums :valid
         :extra-env {"VIS_NO_GH" "" "VIS_TEST_GH" mode}
         :prepare!
         (fn [_env tools]
           (write-executable!
             (io/file tools "gh")
             (str
               "#!/usr/bin/env bash\n"
               "printf 'gh %s\\n' \"$*\" >> \"$VIS_TEST_URLS.gh\"\n" "case \"$1 $2\" in\n"
               "  'auth token') [[ $VIS_TEST_GH != signed-out ]] || exit 1; echo token ;;\n"
               "  'release view')\n"
               "    if [[ $* == *tagName* ]]; then echo v9.9.9; else\n"
               "      printf '%s\\n' vis-agent-linux-x64.tar.gz vis-tui-linux-x64.tar.gz SHA256SUMS; fi ;;\n"
               "  'release download')\n" "    [[ $VIS_TEST_GH != download-fails ]] || exit 1\n"
               "    pattern=''; dest=''\n"
               "    while (( $# )); do case $1 in --pattern) pattern=$2; shift;; --output) dest=$2; shift;; esac; shift; done\n"
               "    case $pattern in\n"
               "      vis-agent-linux-x64.tar.gz) cp \"$VIS_TEST_ARCHIVE\" \"$dest\" ;;\n"
               "      vis-tui-linux-x64.tar.gz) cp \"$VIS_TEST_TUI_ARCHIVE\" \"$dest\" ;;\n"
               "      SHA256SUMS) cp \"$VIS_TEST_SUMS\" \"$dest\" ;;\n"
               "      *) exit 1 ;;\n" "    esac ;;\n"
               "  *) echo \"unexpected gh $*\" >&2; exit 1 ;;\n" "esac\n")))}
        (fn [{:keys [exit output launcher env urls]}]
          (let [log (io/file (str (get env "VIS_TEST_URLS") ".gh"))
                gh-calls (if (.exists log) (slurp log) "")]

            (expect (zero? exit) output)
            (expect (str/includes?
                      (:output (run-bash ["bash" (.getAbsolutePath launcher) "--version"] env))
                      "new-runtime"))
            (if via-gh?
              (do (expect (= "" urls) urls)
                  (doseq [asset ["vis-agent-linux-x64.tar.gz" "vis-tui-linux-x64.tar.gz"
                                 "SHA256SUMS"]]
                    (expect
                      (str/includes?
                        gh-calls
                        (str "release download v9.9.9 --repo github.com/Blockether/vis --pattern "
                             asset))
                      gh-calls)))
              (expect (str/includes? urls "/releases/download/v9.9.9/vis-agent-linux-x64.tar.gz")
                      urls))
            (when (= mode "signed-out") (expect (not (str/includes? gh-calls "release ")) gh-calls))
            (when (= mode "download-fails")
              (expect (str/includes? output "retrying with curl") output)))))))
  (it "installs the release web app beside the native runtime and serves it without Node"
      (with-native-install-fixture
        {:installed? true :web? true :stale-web? true}
        (fn [{:keys [exit output bin native launcher env urls]}]
          (expect (zero? exit) output)
          (expect (str/includes? urls "/vis-web.tar.gz") urls)
          (expect (str/includes? output "TUI + web app:") output)
          (expect (= "web-app" (slurp (io/file (active-native-dir bin) "vis-web/index.html"))))
          (write-executable! native
                             "#!/usr/bin/env bash\nprintf 'web=%s\\n' \"${VIS_WEB_DIR:-}\"\n")
          (let [{:keys [output]} (run-bash ["bash" (.getAbsolutePath launcher) "web" "--no-open"]
                                           env)]
            (expect (str/includes?
                      output
                      (str "web=" (.getCanonicalPath (io/file (active-native-dir bin) "vis-web"))))
                    output)))))
  ;; An older launcher updates the runtime without `vis-web/`. The launcher it
  ;; installs fetches the web app published with that runtime on first use.
  (it "downloads the web app published with the installed runtime when it is missing"
      (doseq [[stamp tag]
              [["9.9.9 abc123 release now" "v9.9.9"]
               [(str "9.9.9 " (apply str (repeat 40 "c")) " beta now")
                (str "beta-" (apply str (repeat 40 "c")))]]

              command
              [["web" "--no-open"] ["gateway" "start"]]]

        (with-native-install-fixture
          {:installed? true :web? true}
          (fn [{:keys [exit output bin native launcher env]}]
            (expect (zero? exit) output)
            (delete-tree! (io/file (active-native-dir bin) "vis-web"))
            (spit (io/file (active-native-dir bin) "vis-agent-native.build") (str stamp "\n"))
            (write-executable! native
                               "#!/usr/bin/env bash\nprintf 'web=%s\\n' \"${VIS_WEB_DIR:-}\"\n")
            (let [{:keys [exit output]}
                  (run-bash (into ["bash" (.getAbsolutePath launcher)] command) env)

                  urls
                  (slurp (get env "VIS_TEST_URLS"))]

              (expect (zero? exit) output)
              (expect (str/includes? output (str "downloading the web app for " tag)) output)
              (expect (str/includes? urls (str "/releases/download/" tag "/vis-web.tar.gz")) urls)
              (expect (= "web-app" (slurp (io/file (active-native-dir bin) "vis-web/index.html"))))
              (expect (str/includes? output
                                     (str "web="
                                          (.getCanonicalPath (io/file (active-native-dir bin)
                                                                      "vis-web"))))
                      output))))))
  (it "downloads nothing for help, a remote gateway or a command that serves no web app"
      (with-native-install-fixture
        {:installed? true :web? true}
        (fn [{:keys [exit output bin native launcher env]}]
          (expect (zero? exit) output)
          (delete-tree! (io/file (active-native-dir bin) "vis-web"))
          (write-executable! native "#!/usr/bin/env bash\necho ran\n")
          (let [before (slurp (get env "VIS_TEST_URLS"))]
            (doseq [[args extra-env] [[["web" "--help"] {}] [["--gateway" "10.0.0.5" "web"] {}]
                                      [["web" "--no-open"] {"VIS_GATEWAY_URL" "10.0.0.5"}]
                                      [["gateway" "status"] {}]]]
              (let [{:keys [exit output]} (run-bash (into ["bash" (.getAbsolutePath launcher)] args)
                                                    (merge env extra-env))]
                (expect (zero? exit) output)
                (expect (str/includes? output "ran") output)))
            (expect (= before (slurp (get env "VIS_TEST_URLS"))))
            (expect (not (.exists (io/file (active-native-dir bin) "vis-web"))))))))
  (it "removes an installed web app when the new release publishes none"
      (with-native-install-fixture
        {:installed? true :stale-web? true}
        (fn [{:keys [exit output bin native launcher env urls]}]
          (expect (zero? exit) output)
          (expect (not (str/includes? urls "vis-web")) urls)
          (expect (not (str/includes? output "web app")) output)
          (expect (not (.exists (io/file (active-native-dir bin) "vis-web"))))
          ;; The folder is still named, so a gateway started now serves the web app
          ;; that a later update installs.
          (write-executable! native
                             "#!/usr/bin/env bash\nprintf 'web=%s\\n' \"${VIS_WEB_DIR:-}\"\n")
          (let [{:keys [output]} (run-bash ["bash" (.getAbsolutePath launcher) "web" "--no-open"]
                                           env)]
            (expect (str/includes? output "could not download the web app published for v9.9.9")
                    output)
            (expect (not (.exists (io/file (active-native-dir bin) "vis-web"))))
            (expect (empty? (filter #(str/starts-with? (.getName ^java.io.File %) ".vis-web.")
                                    (.listFiles ^File (active-native-dir bin)))))
            (expect (str/includes?
                      output
                      (str "web=" (.getCanonicalPath (io/file (active-native-dir bin) "vis-web"))))
                    output)))))
  (it "rejects incomplete bundles before replacing any installed component"
      (doseq [missing [:missing-worker? :missing-tui? :missing-tui-library? :broken-web?]]
        (with-native-install-fixture {:installed? true missing true}
                                     (fn [{:keys [exit output native]}]
                                       (expect (not (zero? exit)) output)
                                       (expect (str/includes? (slurp native) "old-runtime")
                                               output)))))
  (it "installs only the command line, the engine and Python with --components none"
      (with-native-install-fixture
        {:installer? true :web? true :extra-args ["--components" "none"]}
        (fn [{:keys [exit output bin launcher env urls]}]
          (expect (zero? exit) output)
          (expect (not (str/includes? urls "vis-tui")) urls)
          (expect (not (str/includes? urls "vis-web")) urls)
          (expect (.isDirectory (io/file (active-native-dir bin) "vis-agent-python/python")))
          (expect (not (.exists (io/file (active-native-dir bin) "vis-tui"))))
          (expect (not (.exists (io/file (active-native-dir bin) "libjsound.so"))))
          (expect (not (.exists (io/file (active-native-dir bin) "vis-web"))))
          (expect (= "none\n" (slurp (io/file (get env "VIS_HOME") "install" "components"))))
          (expect (str/includes? output "Run: vis-agent help\n") output)
          ;; Only the fixture tools, so a terminal client on the host PATH stays out.
          (let [path
                (str (.getParent bin) "/../tools:" bin ":/usr/bin:/bin")

                {:keys [exit output]}
                (run-bash ["bash" (.getAbsolutePath launcher) "tui"] (assoc env "PATH" path))]

            (expect (not (zero? exit)) output)
            (expect (str/includes? output "the terminal client is not a selected component") output)
            (expect (str/includes? output "Add it: vis-agent update --components tui") output)))))
  (it
    "removes a deselected component without a download and keeps the selection"
    (with-native-install-fixture
      {:installed? true :web? true}
      (fn [{:keys [exit output bin launcher env]}]
        (expect (zero? exit) output)
        (expect (.canExecute (io/file (active-native-dir bin) "vis-tui")))
        (let [urls-file
              (io/file (get env "VIS_TEST_URLS"))

              before
              (slurp urls-file)

              {:keys [exit output]}
              (run-bash ["bash" (.getAbsolutePath launcher) "update" "--keep-gateway" "--components"
                         "web"]
                        env)]

          (expect (zero? exit) output)
          (expect (str/includes? output "removed the terminal client") output)
          (expect (not (str/includes? (subs (slurp urls-file) (count before)) "vis-tui")))
          (expect (not (.exists (io/file (active-native-dir bin) "vis-tui"))))
          (expect (not (.exists (io/file (active-native-dir bin) "libjsound.so"))))
          (expect (= "web-app" (slurp (io/file (active-native-dir bin) "vis-web/index.html"))))
          (spit (io/file (active-native-dir bin) "vis-agent-native.build")
                "9.9.8 abc123 release now\n")
          (let [{:keys [exit output]}
                (run-bash ["bash" (.getAbsolutePath launcher) "update" "--keep-gateway"] env)

                urls
                (subs (slurp urls-file) (count before))]

            (expect (zero? exit) output)
            (expect (str/includes? output "components: web") output)
            (expect (str/includes? urls "vis-agent-linux-x64.tar.gz") urls)
            (expect (not (str/includes? urls "vis-tui")) urls)
            (expect (not (.exists (io/file (active-native-dir bin) "vis-tui")))))))))
  (it "downloads the desktop app now when desktop is a selected component"
      (with-native-install-fixture
        {:installed? true :extra-args ["--components" "tui,desktop"]}
        (fn [{:keys [exit output desktop urls]}]
          (expect (zero? exit) output)
          (expect (str/includes? output "installed the desktop app: 9.9.9") output)
          (expect (str/includes? urls "vis-companion-9.9.9-linux-x64.AppImage") urls)
          (expect (= "9.9.9\n" (slurp (io/file desktop "current")))))))
  (it "rejects an unknown component before any download"
      (doseq [installer? [true false]]
        (with-native-install-fixture
          {:installer? installer? :installed? true :extra-args ["--components" "tui,desk"]}
          (fn [{:keys [exit output urls native]}]
            (expect (not (zero? exit)) output)
            (expect (str/includes? output "unknown components 'tui,desk'") output)
            (expect (not (str/includes? urls "tar.gz")) urls)
            (expect (str/includes? (slurp native) "old-runtime") output))))))

;; Regression, session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25: source update
;; replaced the runtime before asking its protocol-2 gateway to stop, then labelled a
;; transient fetch reset as an unadvertised main branch and downloaded all history.
(defdescribe
  source-update-transaction-test
  (it "releases the old gateway with the old runtime and keeps Git's detached pin private"
      (with-source-update-fixture
        {}
        (fn [{:keys [exit output old-commit new-commit managed-src clojure-calls]}]
          (expect (zero? exit) output)
          (expect (= (str old-commit " -M:vis gateway stop --if-idle")
                     (last (str/split-lines (slurp clojure-calls))))
                  output)
          (expect (= new-commit (git! managed-src "rev-parse" "HEAD")) output)
          (expect (not (str/includes? output "Update the gateway")) output)
          (expect (not (str/includes? output "leaving 1 commit behind")) output))))
  ;; Regression: a dev update asked the old gateway to stop with a bare
  ;; `clojure -M:vis` inside a checkout whose `:deps/prep-lib` Git dependency was
  ;; never prepared. tools.deps refused to build that classpath, `|| true` swallowed
  ;; the failure, and every update printed "must be prepared before use" while the
  ;; stale gateway kept running.
  (it "prepares the old source before asking its gateway to stop"
      (with-source-update-fixture
        {}
        (fn [{:keys [exit output old-commit clojure-calls]}]
          (expect (zero? exit) output)
          (expect (= [(str old-commit " -X:deps prep")
                      (str old-commit " -M:vis gateway stop --if-idle")]
                     (str/split-lines (slurp clojure-calls)))
                  output)
          (expect (not (str/includes? output "must be prepared before use")) output))))
  ;; #195: dev must stop for the same local changes as release and beta.
  (it "leaves dirty managed source in place and requires manual attention before updating dev"
      (with-source-update-fixture
        {:dirty? true :keep-gateway? true}
        (fn [{:keys [exit output old-commit managed-src]}]
          (expect (not (zero? exit)) output)
          (expect (= old-commit (git! managed-src "rev-parse" "HEAD")))
          (expect (= old-commit (str/trim (slurp (io/file managed-src ".." "ref")))))
          (expect (= "local work\n" (slurp (io/file managed-src "update-marker"))))
          (doseq [message ["local changes" "~/.vis/install/src" "git -C" "status" "commit or stash"
                           "manually" "detached pin" "same 'vis-agent update' command" "--track"]]
            (expect (str/includes? output message) output))
          (expect (not (str/includes? output "fetching")) output)
          (expect (not (str/includes? output "installed the dev track")) output)
          (expect (empty? (filter #(str/starts-with? (.getName ^java.io.File %) "src-recovery.")
                                  (.listFiles (.getParentFile ^java.io.File managed-src))))))))
  (it "retries the pinned fetch without pretending main is unadvertised"
      (with-source-update-fixture
        {:fetch-failures 1 :keep-gateway? true}
        (fn [{:keys [exit output new-commit managed-src fetch-calls]}]
          (let [calls (str/split-lines (slurp fetch-calls))]
            (expect (zero? exit) output)
            (expect (= new-commit (git! managed-src "rev-parse" "HEAD")) output)
            (expect (= 2 (count calls)) (pr-str calls))
            (expect (every? #(str/includes? % "--depth 1") calls) (pr-str calls))
            (expect (str/includes? output "retrying") output)
            (expect (not (str/includes? output "connection reset by peer")) output)
            (expect (not (str/includes? output "not an advertised branch")) output)))))
  (it "keeps a repeated transport failure bounded and reports the real error"
      (with-source-update-fixture
        {:fetch-failures 3 :keep-gateway? true}
        (fn [{:keys [exit output old-commit managed-src fetch-calls]}]
          (let [calls (str/split-lines (slurp fetch-calls))]
            (expect (not (zero? exit)) output)
            (expect (= old-commit (git! managed-src "rev-parse" "HEAD")) output)
            (expect (= 3 (count calls)) (pr-str calls))
            (expect (every? #(str/includes? % "--depth 1") calls) (pr-str calls))
            (expect (str/includes? output "connection reset by peer") output)
            (expect (not (str/includes? output "not an advertised branch")) output))))))

;; Regression #177: an unreadable pack index made source updates require a second run.
(defdescribe
  source-update-pack-index-test
  (it "updates once with healthy, missing or corrupt pack indexes"
      (doseq [pack-index [:healthy :missing :corrupt :truncated]]
        (with-source-update-fixture
          {:pack-index pack-index}
          (fn [{:keys [exit output old-commit new-commit managed-src clojure-calls]}]
            (expect (zero? exit) output)
            (expect (= (str old-commit " -M:vis gateway stop --if-idle")
                       (last (str/split-lines (slurp clojure-calls))))
                    output)
            (expect (= new-commit (git! managed-src "rev-parse" "HEAD")) output)
            (expect (not (str/includes? output "error:")) output)
            (expect (= (not= :healthy pack-index) (str/includes? output "rebuilding pack index"))
                    output)
            (expect (= new-commit (str/trim (slurp (io/file managed-src ".." "ref")))))
            (expect (= "new\n" (slurp (io/file managed-src "update-marker"))))
            (let [{:keys [exit output]} (run-bash ["git" "-C"
                                                   (.getAbsolutePath ^java.io.File managed-src)
                                                   "fsck" "--no-dangling"]
                                                  {})]
              (expect (zero? exit) output))))))
  ;; Regression #177: damaged pack data needs a fresh fetch, not another index rebuild.
  (it "recovers corrupt packs and preserves the original checkout"
      (doseq [pack-index [:missing :healthy]]
        (with-source-update-fixture
          {:pack-index pack-index :corrupt-pack? true :keep-gateway? true}
          (fn [{:keys [exit output new-commit managed-src]}]
            (expect (zero? exit) output)
            (expect (= new-commit (git! managed-src "rev-parse" "HEAD")))
            (expect (= new-commit (str/trim (slurp (io/file managed-src ".." "ref")))))
            (expect (= "new\n" (slurp (io/file managed-src "update-marker"))))
            (expect (string? (git! managed-src "fsck" "--no-dangling")))
            (let [backups (filter #(.isDirectory ^java.io.File %)
                                  (filter #(str/starts-with? (.getName ^java.io.File %)
                                                             "src-recovery.")
                                          (.listFiles (.getParentFile ^java.io.File managed-src))))]
              (expect (= 1 (count backups)))
              (when-let [backup (first backups)]
                (expect (= "old\n" (slurp (io/file backup "previous" "update-marker"))))))))))
  (it "keeps the original source and pin if recovery cannot fetch"
      (with-source-update-fixture
        {:pack-index :missing :corrupt-pack? true :keep-gateway? true :fetch-failures 3}
        (fn [{:keys [exit output old-commit managed-src]}]
          (expect (not (zero? exit)) output)
          (expect (str/includes? output "vis-agent update") output)
          (expect (not (str/includes? output "source pinned at")) output)
          (expect (= old-commit (git! managed-src "rev-parse" "HEAD")))
          (expect (= old-commit (str/trim (slurp (io/file managed-src ".." "ref")))))
          (expect (= "old\n" (slurp (io/file managed-src "update-marker"))))))))

(defdescribe
  library-git-runtime-closure-test
  (it
    "packages the prepared Git runtime without requiring a Maven runtime artifact"
    ;; Published 0.2.2 resolved and compiled Java, then both SDK recipes failed
    ;; requiring vis-python-runtime. Exercise the real package builder, not an uberjar.
    (let [root
          (.toFile (Files/createTempDirectory "vis-library-closure-test-"
                                              (make-array FileAttribute 0)))

          classes
          (.getAbsolutePath (io/file root "classes"))

          jar
          (.getAbsolutePath (io/file root "vis.jar"))

          program
          `(do (load-file "build.clj")
               (with-redefs-fn {(ns-resolve (symbol "build") (symbol "target-paths"))
                                (fn [~'_]
                                  {:class-dir ~classes :jar-file ~jar})
                                (ns-resolve (symbol "build") (symbol "install-local!")) (fn [~'_])
                                (ns-resolve (symbol "clojure.tools.build.api") (symbol "delete"))
                                (fn [~'_])}
                 (fn []
                   ((ns-resolve (symbol "build") (symbol "build-one!"))
                     {:lib 'com.blockether/vis :dir "."}))))]

      (try
        (let [{:keys [exit output]} (run-bash ["clojure" "-M:build" "-e" (pr-str program)] {})]
          (expect (zero? exit) output)
          (when (zero? exit)
            (with-open [archive (java.util.jar.JarFile. jar)]
              (doseq
                [resource
                 ["blockether/vis/__init__.py" "com/blockether/vis_python_runtime.clj"
                  "com/blockether/vispython/HostFunction.class" "vis-python-runtime/VERSION"
                  "vis-python-runtime/SOURCES" "vis-python/vis_runtime.py"
                  "META-INF/native-image/com.blockether/vis-python-runtime/reachability-metadata.json"]]
                (expect (some? (.getJarEntry archive resource)) resource)
                (when-let [entry (.getJarEntry archive resource)]
                  (with-open [actual (.getInputStream archive entry)
                              expected (io/input-stream (io/resource resource))]

                    (expect (java.util.Arrays/equals (.readAllBytes actual)
                                                     (.readAllBytes expected))
                            resource)))))))
        (finally (delete-tree! root))))))

(defdescribe stage-runtime-packages-test
  (it "builds the pinned commit and can stage it again with no remote"
      (let [root (.toFile (Files/createTempDirectory "vis-runtime-stage-" (make-array FileAttribute 0)))
            remote (doto (io/file root "remote") .mkdir)
            recipe (io/file remote "build-package")
            fixture (io/file root "vis/bin/stage-runtime-packages")
            lock (io/file root "vis/runtimes.lock")
            cache (io/file root "cache")
            online (io/file root "online")
            offline (io/file root "offline")
            stage! (fn [destination opts override]
                     (run-bash (into ["bash" (str fixture)] (concat opts [(str destination)]))
                               {"VIS_RUNTIME_CACHE" (str cache) "VIS_RUNTIME_LOCAL_CHECKOUT" override}))]
        (try
          (io/make-parents fixture)
          (io/copy (io/file "bin/stage-runtime-packages") fixture)
          (git! remote "init" "-q")
          (write-executable! recipe (str "#!/usr/bin/env bash\nset -eu\nmkdir \"$2\"\n"
                                         "cp vis-runtime.json marker \"$2/\"\n"))
          (spit (io/file remote "vis-runtime.json") "{\"id\":\"toy\"}\n")
          (spit (io/file remote "marker") "pinned")
          (git! remote "add" ".")
          (git! remote "-c" "user.name=Vis Test" "-c" "user.email=test@example.test" "-c"
                "commit.gpgsign=false" "commit" "-qm" "Pinned runtime")
          (let [pin (git! remote "rev-parse" "HEAD")]
            (spit lock (str "# Bundled runtimes\n" "file://" (.getRawPath (.toURI ^File remote)) " " pin "\n"))
            (spit (io/file remote "marker") "not pinned")
            (git! remote "-c" "user.name=Vis Test" "-c" "user.email=test@example.test" "-c"
                  "commit.gpgsign=false" "commit" "-qam" "New runtime")
            (let [{:keys [exit output]} (stage! online [] "")]
              (expect (= 0 exit) output)
              (expect (= "pinned" (slurp (io/file online "toy/marker")))))
            (spit (io/file remote "marker") "local edit")
            (let [local (io/file root "local")
                  {:keys [exit output]} (stage! local [] (str pin "=" remote))]
              (expect (= 0 exit) output)
              (expect (= "local edit" (slurp (io/file local "toy/marker")))))
            (let [release (io/file root "release")
                  {:keys [exit output]} (stage! release [] "")]
              (expect (= 0 exit) output)
              (expect (= "pinned" (slurp (io/file release "toy/marker")))))
            (delete-tree! remote)
            (let [{:keys [exit output]} (stage! offline ["--fixtures"] "")]
              (expect (= 0 exit) output)
              (expect (= "pinned" (slurp (io/file offline "toy/source/marker"))))
              (let [result (run-bash ["tar" "-xOzf" (str (io/file offline "toy/package.tar.gz")) "marker"] {})]
                (expect (= {:exit 0 :output "pinned"} result)))))
          (finally (delete-tree! root))))))

(defdescribe
  stage-release-bundle-test
  (it
    "packs the sidecar and refuses a bundle that lost it"
    (let [root
          (.toFile (Files/createTempDirectory "vis-release-bundle-test-"
                                              (make-array FileAttribute 0)))

          from-dir
          (doto (io/file root "from") .mkdirs)

          bundle-dir
          (io/file root "bundle")

          asset
          (io/file root "vis-agent-linux-arm64.tar.gz")

          stamp
          "0.1.28 4c1f2a9dabcdef0123456789abcdef01234567 beta 2026-08-17T10:22:31.123Z\n"

          stage!
          (fn []
            (run-bash ["bash" "bin/stage-release-bundle" "--from-dir" (.getAbsolutePath from-dir)
                       (.getAbsolutePath asset)]
                      {"VIS_BUNDLE_DIR" (.getAbsolutePath bundle-dir)}))]

      (try (doseq [entry ["vis-agent" "vis-agent-native" "install-vis-agent"]]
             (write-executable! (io/file from-dir entry) "#!/usr/bin/env bash\nexit 0\n"))
           ;; A binary without its interpreter is a runtime whose first Python call
           ;; dies with a library-not-found: hard error, never a warning.
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "vis-agent-python") output)
             (expect (not (.isFile asset)) "no asset may survive a rejected bundle"))
           (.mkdirs (io/file from-dir "vis-agent-python/python"))
           (spit (io/file from-dir "vis-agent-python/python/marker") "stdlib\n")
           ;; Regression, issue #148: a bundle carried no record of the commit its
           ;; runtime was built from, so a months-old binary beside fresh source
           ;; passed for current and its long-fixed crash was reported again.
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "vis-agent-native.build") output)
             (expect (not (.isFile asset)) "no asset may survive a rejected bundle"))
           (spit (io/file from-dir "vis-agent-native.build") stamp)
           ;; Vis #183: a Python directory alone does not prove uv was packaged.
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "python/bin/uv") output)
             (expect (not (.isFile asset)) "no asset may survive a rejected bundle"))
           (.mkdirs (io/file from-dir "vis-agent-python/python/bin"))
           (write-executable! (io/file from-dir "vis-agent-python/python/bin/uv")
                              "#!/bin/sh\nexit 0\n")
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "uv-LICENSE") output))
           (doseq [license ["uv-LICENSE-APACHE" "uv-LICENSE-MIT"]]
             (let [file (io/file from-dir "vis-agent-python/licenses" license)]
               (io/make-parents file)
               (spit file "license\n")))
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "vis-engine-sdk") output))
           (doseq [[path contents] [["vis-engine-sdk.sha256" (str (apply str (repeat 64 "a")) "\n")]
                                    ["vis-engine-sdk/blockether/vis/__init__.py" "# SDK payload\n"]
                                    ["vis-engine-sdk/blockether/vis/_data/schema/gateway.json" "{}\n"]]]
             (let [file (io/file from-dir "vis-agent-python" path)]
               (io/make-parents file)
               (spit file contents)))
           ;; v0.5.12 shipped 675 `.pyc` files that `pip` wrote into the sidecar. The
           ;; runtime keeps bytecode under a `pycache_prefix`, so it never read them.
           (let [pyc (io/file from-dir
                              "vis-agent-python/python/lib/re/__pycache__/x.cpython-314.pyc")]
             (io/make-parents pyc)
             (spit pyc "bytecode\n")
             (let [{:keys [exit output]} (stage!)]
               (expect (not= 0 exit) output)
               (expect (str/includes? output "bytecode") output)
               (expect (not (.isFile asset)) "no asset may survive a rejected bundle"))
             (delete-tree! (.getParentFile pyc)))
           (let [descriptor (io/file from-dir "vis-runtime-packages/example/vis-runtime.json")]
             (io/make-parents descriptor)
             (spit descriptor "{\"id\":\"sample\",\"version\":\"1.2.3\"}"))
           (let [{:keys [exit output]} (stage!)]
             (expect (= 0 exit) output)
             (expect (.isFile asset) output)
             (expect (.isFile (io/file bundle-dir "vis-runtime-packages/example/vis-runtime.json")))
             (expect (= "stdlib\n" (slurp (io/file bundle-dir "vis-agent-python/python/marker"))))
             (expect (= (str (str/trim stamp) " tui=rust\n")
                        (slurp (io/file bundle-dir "vis-agent-native.build"))))
             (expect (= "# SDK payload\n"
                        (slurp (io/file bundle-dir "vis-agent-python/vis-engine-sdk/blockether/vis/__init__.py"))))
             (doseq [entry ["vis-agent" "vis-agent-native" "install-vis-agent"]]
               (expect (.canExecute (io/file bundle-dir entry)) entry))
             (expect (.canExecute (io/file bundle-dir "vis-agent-python/python/bin/uv"))))
           (finally (delete-tree! root))))))

(defdescribe
  stage-tui-release-test
  (it
    "packs only the executable and rejects missing or non-executable input"
    (let [root
          (.toFile (Files/createTempDirectory "vis-tui-release-test-" (make-array FileAttribute 0)))

          binary
          (io/file root "vis-tui")

          library-name
          (if (str/starts-with? (System/getProperty "os.name") "Mac")
            "libjsound.dylib"
            "libjsound.so")

          library
          (io/file root library-name)

          bundle-dir
          (io/file root "bundle")

          asset
          (io/file root "vis-tui-linux-arm64.tar.gz")

          stage!
          (fn []
            (run-bash ["bash" "bin/stage-tui-release" (.getAbsolutePath binary)
                       (.getAbsolutePath asset)]
                      {"VIS_TUI_BUNDLE_DIR" (.getAbsolutePath bundle-dir)}))]

      (try (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "missing vis-tui binary") output))
           (spit binary "#!/usr/bin/env bash\nexit 0\n")
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "not executable") output))
           (.setExecutable binary true)
           (spit library "native-audio")
           (let [{:keys [exit output]} (stage!)]
             (expect (= 0 exit) output)
             (expect (.isFile asset) output)
             (expect (.canExecute (io/file bundle-dir "vis-tui")) output)
             (expect (= #{"vis-tui"}
                        (->> (.listFiles bundle-dir)
                             (map #(.getName ^java.io.File %))
                             set)))
             (let [{:keys [exit output]} (run-bash ["tar" "-tzf" (.getAbsolutePath asset)] {})]
               (expect (zero? exit) output)
               (expect (= #{"vis-tui"} (set (str/split-lines output))) output)))
           (finally (delete-tree! root))))))

(defdescribe
  stage-web-release-test
  (it
    "packs the web build under one vis-web directory and rejects a missing build"
    (let [root
          (.toFile (Files/createTempDirectory "vis-web-release-test-" (make-array FileAttribute 0)))

          build
          (io/file root "dist-web")

          bundle-dir
          (io/file root "bundle")

          asset
          (io/file root "vis-web.tar.gz")

          stage!
          (fn []
            (run-bash ["bash" "bin/stage-web-release" (.getAbsolutePath build)
                       (.getAbsolutePath asset)]
                      {"VIS_WEB_BUNDLE_DIR" (.getAbsolutePath bundle-dir)}))]

      (try (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "missing web app build") output))
           (doseq [path ["index.html" "assets/index.js"]]
             (let [file (io/file build path)]
               (io/make-parents file)
               (spit file path)))
           ;; An HTML export copies this page, so a bundle without it cannot export.
           (let [{:keys [exit output]} (stage!)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "missing HTML transcript export page") output))
           (spit (io/file build "transcript-export.html") "transcript-export.html")
           (let [{:keys [exit output]} (stage!)]
             (expect (= 0 exit) output)
             (expect (.isFile asset) output)
             (expect (= #{"vis-web"}
                        (->> (.listFiles bundle-dir)
                             (map #(.getName ^java.io.File %))
                             set))))
           ;; The launcher installs `vis-web/` from the archive as one directory.
           (let [{:keys [exit output]} (run-bash ["tar" "-tzf" (.getAbsolutePath asset)] {})]
             (expect (= 0 exit) output)
             (expect (str/includes? output "vis-web/index.html") output)
             (expect (str/includes? output "vis-web/assets/index.js") output)
             (expect (str/includes? output "vis-web/transcript-export.html") output))
           (finally (delete-tree! root))))))

(defn- fake-tools!
  "A PATH directory whose `uname` claims `os`/`arch`, plus a container engine that
  answers `--version`/`info`/`run` without a VM. Lets the host-target and
  emulation rules be exercised for hosts this machine is not."
  [os arch]
  (let [dir (.toFile (Files/createTempDirectory "vis-release-native-test-"
                                                (make-array FileAttribute 0)))]
    (write-executable! (io/file dir "uname")
                       (str "#!/usr/bin/env bash\n"
                            "case \"${1:-}\" in\n"
                            "  -s) printf '"
                            os
                            "\\n' ;;\n"
                            "  -m) printf '"
                            arch
                            "\\n' ;;\n"
                            "  *)  printf '" os
                            "\\n' ;;\n" "esac\n"))
    (write-executable! (io/file dir "engine")
                       (str "#!/usr/bin/env bash\n" "case \"${1:-}\" in\n"
                            ;; `info` doubles as the RAM probe: 32 GiB, so the
                            ;; memory guard passes and the emulation one decides.
                            "  --version) printf 'podman version 6.0.0\\n' ;;\n"
                            "  info)      printf '34359738368\\n' ;;\n"
                            "  *)         exit 0 ;;\n" "esac\n"))
    dir))

(defdescribe
  platform-asset-name-test
  (it "selects the same unqualified asset name the release workflows publish"
      (let [wrapper
            (slurp "bin/vis-agent")

            platform-function
            (re-find #"(?ms)^vis_platform_asset\(\) \{\n.*?^\}" wrapper)

            stable
            (slurp ".github/workflows/native-release.yml")

            beta
            (slurp ".github/workflows/beta-native.yml")]

        (expect (some? platform-function))
        (doseq [[os arch asset] [["Linux" "x86_64" "vis-agent-linux-x64.tar.gz"]
                                 ["Linux" "aarch64" "vis-agent-linux-arm64.tar.gz"]
                                 ["Darwin" "arm64" "vis-agent-macos-arm64.tar.gz"]]]
          (let [dir (fake-tools! os arch)]
            (try (let [{:keys [exit output]}
                       (run-bash ["bash" "-c" (str platform-function "\nvis_platform_asset")]
                                 {"PATH" (str (.getAbsolutePath dir) ":" (System/getenv "PATH"))})]
                   (expect (= 0 exit) output)
                   (expect (= asset output))
                   (expect (str/includes? stable asset) asset)
                   (expect (str/includes? beta "uses: ./.github/workflows/native-release.yml")))
                 (finally (delete-tree! dir))))))))

(defn- run-release-native
  [^java.io.File dir args env-extra]
  (run-bash (into ["bash" "bin/release-native"] args)
            (merge {"PATH" (str (.getAbsolutePath dir) ":" (System/getenv "PATH"))} env-extra)))

(defdescribe release-native-targets-test
             (it "builds every asset an Apple-silicon host can reach, and refuses the rest"
                 (let [mac
                       (fake-tools! "Darwin" "arm64")

                       linux-arm
                       (fake-tools! "Linux" "aarch64")]

                   (try
                     ;; linux-x64 belongs here now: native-image under Rosetta measured 4.8x
                     ;; native (15.8 s vs 1 m 16 s for a hello-world image), still inside the
                     ;; 86-130 min the free x64 runner takes when it does not OOM.
                     (let [{:keys [exit output]} (run-release-native mac ["--list"] {})]
                       (expect (= 0 exit) output)
                       (doseq [target ["macos-arm64" "linux-arm64" "linux-x64"]]
                         (expect (str/includes? output target) output)))
                     ;; A Linux host cannot produce the macOS asset, whatever is installed.
                     (let [{:keys [exit output]}
                           (run-release-native linux-arm ["--targets" "macos-arm64"] {})]
                       (expect (not= 0 exit) output)
                       (expect (str/includes? output "cannot build") output))
                     (finally (delete-tree! mac) (delete-tree! linux-arm))))))

(defdescribe release-native-emulation-guard-test
             (it "refuses a foreign platform that is not Rosetta-fast, before building anything"
                 (let [mac (fake-tools! "Darwin" "arm64")]
                   (try (let [{:keys [exit output]}
                              ;; A budget no measurement can meet stands in for qemu-user: the guard
                              ;; must fire on the probe, never after an hour of analysis.
                              (run-release-native mac
                                                  ["--targets" "linux-x64"]
                                                  {"VIS_CONTAINER_CLI" (.getAbsolutePath
                                                                         (io/file mac "engine"))
                                                   "VIS_EMULATION_MAX_SECONDS" "-1"})]
                          (expect (not= 0 exit) output)
                          (expect (str/includes? output "qemu-user") output)
                          (expect (str/includes? output "native-release.yml") output)
                          (expect (not (str/includes? output "building linux-x64")) output))
                        (finally (delete-tree! mac))))))

(defdescribe
  release-native-builder-machine-test
  (it "prefers a podman machine big enough for the builder over a small default"
      (let [mac
            (fake-tools! "Darwin" "arm64")

            podman
            (io/file mac "podman")]

        ;; Two machines, as on a real workstation: the everyday default with 2
        ;; GiB (native-image OOMs there) and a dedicated 24 GiB builder.
        (write-executable!
          podman
          (str "#!/usr/bin/env bash\n" "conn=\"\"\n"
               "if [ \"${1:-}\" = \"--connection\" ]; then conn=\"$2\"; shift 2; fi\n"
               "case \"${1:-}\" in\n"
               "  --version) printf 'podman version 6.0.0\\n' ;;\n"
               "  info)      if [ \"$conn\" = vis-builder ]; then printf '25769803776\\n';"
               " else printf '2147483648\\n'; fi ;;\n"
               "  system)    printf 'podman-machine-default\\nvis-builder\\n' ;;\n"
               "  *)         exit 0 ;;\n" "esac\n"))
        (try (let [{:keys [exit output]} (run-release-native mac
                                                             ["--targets" "linux-x64"]
                                                             {"VIS_CONTAINER_CLI" (.getAbsolutePath
                                                                                    podman)
                                                              "VIS_EMULATION_MAX_SECONDS" "-1"})]
               ;; No VIS_CONTAINER_CONNECTION: the builder machine is found and used
               ;; on its own, and the 2 GiB default never decides the run.
               (expect (str/includes? output "vis-builder") output)
               (expect (not (str/includes? output "only has 2 GB")) output)
               ;; Emulation speed still gates the build itself.
               (expect (not= 0 exit) output))
             (finally (delete-tree! mac))))))

(defdescribe
  release-native-podman-export-test
  (it
    "copies the bundle out of a container, because podman-remote rejects --output"
    (let [mac
          (fake-tools! "Darwin" "arm64")

          log
          (io/file mac "engine.log")

          podman
          (io/file mac "podman")]

      ;; `podman build -o type=local,dest=…` is a LOCAL-only flag: a Mac client
      ;; drives its Linux VM in REMOTE mode and refuses it AFTER the whole build
      ;; has run. The export therefore goes through create + cp, and the build
      ;; args this host overrides (heap) must reach the builder.
      (write-executable!
        podman
        (str "#!/usr/bin/env bash\n"
             "printf '%s\\n' \"$*\" >> \"" (.getAbsolutePath log)
             "\"\n" "if [ \"${1:-}\" = \"--connection\" ]; then shift 2; fi\n"
             "case \"${1:-}\" in\n" "  --version) printf 'podman version 6.0.0\\n' ;;\n"
             "  info)      printf '34359738368\\n' ;;\n" "  create)    printf 'ctr123\\n' ;;\n"
             "  *)         exit 0 ;;\n" "esac\n"))
      (try (let [{:keys [exit output]}
                 (run-release-native mac
                                     ["--targets" "linux-arm64"]
                                     {"VIS_CONTAINER_CLI" (.getAbsolutePath podman)
                                      "VIS_NATIVE_EXTRA_ARGS" "-J-Xmx7g"})

                 logged
                 (slurp log)]

             ;; The fake engine copies nothing, so staging rejects the bundle —
             ;; the run must still have driven the export the documented way.
             (expect (not= 0 exit) output)
             (expect (str/includes? logged "--target native-export") logged)
             (expect (not (str/includes? logged "type=local")) logged)
             (expect (str/includes? logged "--build-arg VIS_NATIVE_EXTRA_ARGS=-J-Xmx7g") logged)
             (expect (str/includes? logged "create --platform linux/arm64") logged)
             (doseq [entry ["vis-agent" "vis-agent-native" "install-vis-agent" "vis-agent-python"]]
               (expect (str/includes? logged (str "cp ctr123:/" entry " ")) logged)))
           (finally (delete-tree! mac))))))

;; Regression: container-built assets reported `vis-agent <git-sha>`, then
;; `vis-agent <VIS_VERSION>+<git-sha>`, so a deployed gateway never simply said
;; which VIS_VERSION it was running. VIS_VERSION is the only version there is.
(defdescribe
  version-stamp-test
  (it
    "reports the stamped strings verbatim in a fresh process"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-version" (make-array FileAttribute 0)))

          stamped
          (str/trim (slurp "VIS_VERSION"))

          sdk
          "0.2.31.dev7292"]

      (spit (doto (io/file dir "vis" "VERSION") io/make-parents) (str stamped "\n"))
      ;; #312: the bundled SDK has its own PyPI version beside VIS_VERSION.
      (spit (io/file dir "vis" "SDK_VERSION") (str sdk "\n"))
      ;; Build identity is intentionally cached for a process. Other tests may
      ;; have resolved it before this fixture supplied its version resource.
      (try
        (let
          [{:keys [exit output]}
           (run-bash
             [(str (io/file (System/getProperty "java.home") "bin" "java"))
              "--enable-native-access=ALL-UNNAMED" "-cp"
              (str dir File/pathSeparator (System/getProperty "java.class.path")) "clojure.main"
              "-e"
              "(require '[com.blockether.vis.internal.gateway.runtime :as runtime]) (println (runtime/release-version)) (print (runtime/sdk-version))"]
             {})]
          (expect (= 0 exit) output)
          ;; JAVA_TOOL_OPTIONS can prepend JVM diagnostics to the merged stream.
          (expect (= [stamped sdk] (take-last 2 (str/split-lines (str/trim output))))))
        (finally (delete-tree! dir))))))

(defdescribe
  release-native-engine-fallback-test
  (it "steps over an installed engine whose VM is down instead of ending the run"
      (let [mac (fake-tools! "Darwin" "arm64")]
        ;; Exactly this workstation: Docker Desktop installed but NOT running,
        ;; while the podman builder machine is up. `docker` resolves first on
        ;; PATH, so a run that trusts PATH alone dies with nothing built.
        (write-executable!
          (io/file mac "docker")
          (str "#!/usr/bin/env bash\n"
               "case \"${1:-}\" in\n" "  --version) printf 'Docker version 28.0.0\\n' ;;\n"
               "  *)         printf 'Cannot connect to the Docker daemon\\n' >&2; exit 1 ;;\n"
               "esac\n"))
        (write-executable! (io/file mac "podman")
                           (str "#!/usr/bin/env bash\n" "case \"${1:-}\" in\n"
                                "  --version) printf 'podman version 6.0.0\\n' ;;\n"
                                "  info)      printf '25769803776\\n' ;;\n"
                                "  *)         exit 0 ;;\n" "esac\n"))
        (try (let [{:keys [exit output]} (run-release-native mac
                                                             ["--targets" "linux-x64"]
                                                             {"VIS_EMULATION_MAX_SECONDS" "-1"})]
               (expect (str/includes? output "using podman instead") output)
               ;; It got PAST engine resolution: the run now fails on the
               ;; emulation guard, not on a dead docker daemon.
               (expect (str/includes? output "qemu-user") output)
               (expect (not= 0 exit) output))
             (finally (delete-tree! mac))))))

(defn- rerun-native-update
  [{:keys [launcher env]} args]
  (let [urls (io/file (get env "VIS_TEST_URLS"))]
    (spit urls "")
    (assoc (run-bash (into ["bash" (.getAbsolutePath ^File launcher) "update"] args) env)
      :urls (slurp urls))))

;; Updating an unchanged release must not download or replace its native bundles.
(defdescribe
  native-update-current-test
  (it "leaves the current release and beta installed without downloading or stopping the gateway"
      (doseq [track ["release" "beta"]]
        (with-native-install-fixture
          {:track track :build-commit (apply str (repeat 40 "a")) :web? true}
          (fn [{:keys [exit output env bin] :as fixture}]
            (expect (zero? exit) output)
            (let [target (if (= track "beta") (str "beta-" (apply str (repeat 40 "a"))) "v9.9.9")
                  stamp (io/file (active-native-dir bin) "vis-agent-native.build")
                  installed-stamp (slurp stamp)]

              (doseq [pin [nil target]]
                (let [{:keys [exit output urls]} (rerun-native-update fixture
                                                                      (cond-> ["--track" track]
                                                                        pin
                                                                        (conj pin)))]
                  (expect (zero? exit) output)
                  (expect (str/includes? output "already up to date") output)
                  (expect (str/includes? output (str "on the " track " track in " target)) output)
                  (expect (not (str/includes? urls ".tar.gz")) urls)
                  (expect (not (str/includes? output "downloading")) output)
                  (expect (not (str/includes? output "new-runtime")) output)
                  (expect (= installed-stamp (slurp stamp)))
                  (expect (= (str track "\n")
                             (slurp (io/file (get env "VIS_HOME") "install" "track")))))))))))
  (it "recognizes a current native bundle stored beside a tracked checkout"
      (with-native-install-fixture
        {:build-commit (apply str (repeat 40 "a"))
         :prepare! (fn [env _]
                     (spit (io/file (get env "HOME") "deps.edn") "{}\n"))}
        (fn [{:keys [exit output launcher env bin] :as fixture}]
          (expect (zero? exit) output)
          (let [wrapper
                (slurp launcher)

                native-dir
                (io/file (get env "VIS_HOME") "install")

                {:keys [exit output urls]}
                (rerun-native-update fixture [])]

            (expect (zero? exit) output)
            (expect (str/includes? output "already up to date") output)
            (expect (not (str/includes? urls ".tar.gz")) urls)
            (expect (not (str/includes? output "new-runtime")) output)
            (expect (.exists (io/file native-dir "vis-agent-native.build")))
            (expect (not (.exists (io/file bin "vis-agent-native"))))
            (expect (= wrapper (slurp launcher)))))))
  (it "repairs missing native components even when the selected release is unchanged"
      (with-native-install-fixture
        {:build-commit (apply str (repeat 40 "a")) :web? true}
        (fn [{:keys [exit output bin] :as fixture}]
          (expect (zero? exit) output)
          (doseq [component ["vis-agent-native" "vis-agent-native.build" "vis-tui" "libjsound.so"
                             "vis-agent-python/python" "vis-agent-python/libvispython.so"
                             "vis-web/index.html"]]
            (delete-tree! (io/file (active-native-dir bin) component))
            (let [{:keys [exit output urls]} (rerun-native-update fixture ["--keep-gateway"])]
              (expect (zero? exit) (str component ": " output))
              (expect (str/includes? urls ".tar.gz") urls)
              (expect (not (str/includes? output "already up to date")) output)
              (expect (.exists (io/file (active-native-dir bin) component)) component))))))
  (it "installs a changed release version, beta commit or build track"
      (doseq [[track stamp] [["release" (str "9.9.8 " (apply str (repeat 40 "a")) " release now\n")]
                             ["beta" (str "9.9.9 " (apply str (repeat 40 "b")) " beta now\n")]
                             ["release" (str "9.9.9 " (apply str (repeat 40 "a")) " beta now\n")]]]
        (with-native-install-fixture
          {:track track :build-commit (apply str (repeat 40 "a"))}
          (fn [{:keys [exit output bin] :as fixture}]
            (expect (zero? exit) output)
            (let [build (io/file (active-native-dir bin) "vis-agent-native.build")
                  expected (slurp build)]

              (spit build stamp)
              (let [{:keys [exit output urls]}
                    (rerun-native-update fixture ["--track" track "--keep-gateway"])]
                (expect (zero? exit) output)
                (expect (str/includes? urls ".tar.gz") urls)
                (expect (not (str/includes? output "already up to date")) output)
                (expect (= expected
                           (slurp (io/file (active-native-dir bin)
                                           "vis-agent-native.build"))))))))))
  (it "does not treat malformed build stamps as current"
      (doseq [stamp ["" "9.9.9 abc123 release now\n"
                     (str "9.9.9 " (apply str (repeat 40 "a")) " release\n")]]
        (with-native-install-fixture
          {:build-commit (apply str (repeat 40 "a"))}
          (fn [{:keys [exit output bin] :as fixture}]
            (expect (zero? exit) output)
            (spit (io/file (active-native-dir bin) "vis-agent-native.build") stamp)
            (let [{:keys [exit output urls]} (rerun-native-update fixture ["--keep-gateway"])]
              (expect (zero? exit) output)
              (expect (str/includes? urls ".tar.gz") urls)
              (expect (not (str/includes? output "already up to date")) output))))))
  (it "leaves matching managed source in place without fetching it again"
      (doseq [track ["release" "beta"]]
        (with-native-source-fixture
          {:track track}
          (fn [{:keys [exit output src selected] :as fixture}]
            (expect (zero? exit) output)
            (let [{:keys [exit output urls]}
                  (rerun-native-update fixture ["--track" track "--keep-gateway"])]
              (expect (zero? exit) output)
              (expect (str/includes? output "already up to date") output)
              (expect (not (str/includes? urls ".tar.gz")) urls)
              (expect (not (str/includes? output "fetching")) output)
              (expect (= selected (git! src "rev-parse" "HEAD"))))))))
  (it "does not bypass managed source synchronization or local change protection"
      ;; #195: matching native does not permit source to drift or discard local work.
      (doseq [change [:pin :commit :dirty]]
        (with-native-source-fixture
          {}
          (fn [{:keys [exit output env src old selected] :as fixture}]
            (expect (zero? exit) output)
            (case change
              :pin
              (spit (io/file (get env "VIS_HOME") "install" "ref") (str old "\n"))

              :commit
              (git! src "checkout" "--quiet" "--detach" old)

              :dirty
              (spit (io/file src "VIS_VERSION") "local work\n"))
            (let [{:keys [exit output]} (rerun-native-update fixture ["--keep-gateway"])]
              (expect (not (str/includes? output "already up to date")) output)
              (if (= change :dirty)
                (do (expect (not (zero? exit)) output)
                    (expect (str/includes? output "local changes") output)
                    (expect (= "local work\n" (slurp (io/file src "VIS_VERSION")))))
                (do (expect (zero? exit) output)
                    (expect (= selected (git! src "rev-parse" "HEAD")))
                    (expect (= (str selected "\n")
                               (slurp (io/file (get env "VIS_HOME") "install" "ref")))))))))))
  (it "still refreshes an older desktop app when the native runtime is already current"
      (with-native-install-fixture
        {:build-commit (apply str (repeat 40 "a")) :desktop "9.8.0"}
        (fn [{:keys [exit output desktop] :as fixture}]
          (expect (zero? exit) output)
          (spit (io/file desktop "current") "9.8.0\n")
          (let [{:keys [exit output urls]} (rerun-native-update fixture [])]
            (expect (zero? exit) output)
            (expect (str/includes? output "already up to date") output)
            (expect (not (str/includes? urls ".tar.gz")) urls)
            (expect (str/includes? output "updated the desktop app: 9.8.0 → 9.9.9") output)
            (expect (= "9.9.9\n" (slurp (io/file desktop "current")))))))))

(defdescribe
  native-update-without-github-api-test
  ;; #309: an exhausted GitHub REST API quota must not look like a missing runtime.
  (it "installs release, named and beta builds from release downloads, not the REST API"
      (doseq [options [{} {:target "v9.9.9"} {:track "beta"}]]
        (with-native-install-fixture options
                                     (fn [{:keys [exit output urls]}]
                                       (expect (zero? exit) output)
                                       (expect (not (str/includes? urls "api.github.com")) urls)))))
  (it "installs the stable tag that the latest release redirect names"
      (with-native-install-fixture
        {}
        (fn [{:keys [exit output urls]}]
          (expect (zero? exit) output)
          (expect (str/includes? urls "/releases/download/v9.9.9/vis-agent-linux-x64.tar.gz")
                  urls)))))

(defn- run-installer-download
  "Run a copied installer, so it downloads the command, against a fake GitHub.
   The fake command records its arguments instead of installing a runtime."
  [args {:keys [tag-status sums beta-sums]} extra-env]
  (let [root
        (.toFile (Files/createTempDirectory "vis-installer-" (make-array FileAttribute 0)))

        tools
        (doto (io/file root "tools") .mkdirs)

        command
        (io/file root "published-vis-agent")

        sums-file
        (io/file root "SHA256SUMS")

        beta-sums-file
        (io/file root "beta-SHA256SUMS")

        calls
        (io/file root "calls")

        bin
        (io/file root "bin")]

    (try
      (io/copy (io/file "bin/install-vis-agent") (io/file root "install-vis-agent"))
      (write-executable! command "#!/usr/bin/env bash\nprintf '%s\\n' \"$*\" >> \"$TEST_CALLS\"\n")
      (case sums
        :valid
        (spit sums-file (str (sha256-hex command) "  vis-agent\n"))

        :mismatch
        (spit sums-file (str (apply str (repeat 64 "0")) "  vis-agent\n"))

        :missing-entry
        (spit sums-file (str (apply str (repeat 64 "0")) "  vis-tui.tar.gz\n"))

        nil)
      ;; A beta published before #434 lists its bundles, but no vis-agent command.
      (when (= :without-command beta-sums)
        (spit beta-sums-file (str (apply str (repeat 64 "0")) "  vis-tui.tar.gz\n")))
      (write-executable!
        (io/file tools "curl")
        (str
          "#!/usr/bin/env bash\nset -euo pipefail\nurl=''; dest=''; head=0; format=''\n"
          "while (( $# )); do case $1 in -o|--output) dest=$2; shift;; --head) head=1;;"
          " --write-out) format=$2; shift;; https:*) url=$1;; esac; shift; done\n"
          "printf 'curl %s\\n' \"$url\" >> \"$TEST_CALLS\"\n"
          "if (( head )); then printf '%s' \"${TEST_TAG_STATUS:-302}\"; exit 0; fi\n"
          "case $url in\n"
          "  */vis-agent) cp \"$TEST_COMMAND\" \"$dest\" ;;\n"
          "  */beta-*/SHA256SUMS) src=$TEST_SUMS; [[ ! -f $TEST_BETA_SUMS ]] || src=$TEST_BETA_SUMS;"
          " if [[ -f $src ]]; then cp \"$src\" \"$dest\"; printf 200; else printf 404; fi ;;\n"
          "  */SHA256SUMS) if [[ -f $TEST_SUMS ]]; then cp \"$TEST_SUMS\" \"$dest\"; printf 200;"
          " else printf 404; fi ;;\n" "  *) exit 22 ;;\nesac\n"))
      (let [result (run-bash
                     (into ["bash" (.getAbsolutePath (io/file root "install-vis-agent"))] args)
                     (merge {"HOME" (.getAbsolutePath root)
                             "SHELL" "/bin/bash"
                             "VIS_INSTALL_DIR" (.getAbsolutePath bin)
                             "VIS_HOME" (.getAbsolutePath (io/file root "state"))
                             "TMPDIR" (.getAbsolutePath root)
                             "PATH" (str (.getAbsolutePath tools) ":" (System/getenv "PATH"))
                             "TEST_CALLS" (.getAbsolutePath calls)
                             "TEST_COMMAND" (.getAbsolutePath command)
                             "TEST_SUMS" (.getAbsolutePath sums-file)
                             "TEST_BETA_SUMS" (.getAbsolutePath beta-sums-file)
                             "TEST_TAG_STATUS" (or tag-status "302")}
                            extra-env))]
        (assoc result
          :calls (if (.exists calls) (slurp calls) "")
          :installed? (.exists (io/file bin "vis-agent"))
          :sha256 (sha256-hex command)))
      (finally (delete-tree! root)))))

;; #332: CI pins an exact release and trusts only verified downloads.
(defdescribe
  pinned-verified-install-test
  (it "verifies every archive against the release SHA256SUMS before unpacking it"
      (with-native-install-fixture
        {:checksums :valid :web? true}
        (fn [{:keys [exit output urls]}]
          (expect (zero? exit) output)
          (expect (str/includes? urls "/releases/download/v9.9.9/SHA256SUMS") urls)
          (doseq [asset ["vis-agent-linux-x64.tar.gz" "vis-tui-linux-x64.tar.gz" "vis-web.tar.gz"]]
            (expect (str/includes? output (str "verified " asset " against SHA256SUMS")) output))
          (expect (not (str/includes? output "cannot be verified")) output))))
  (it "stops on a mismatch or a missing entry and keeps the installation"
      (doseq [[checksums message] [[:mismatch "checksum mismatch for vis-agent-linux-x64.tar.gz"]
                                   [:missing-entry
                                    "SHA256SUMS has no entry for vis-agent-linux-x64.tar.gz"]]]
        (with-native-install-fixture
          {:installed? true :checksums checksums}
          (fn [{:keys [exit output native]}]
            (expect (= 1 exit) output)
            (expect (str/includes? output message) output)
            (expect (str/includes? output "Installation unchanged.") output)
            (expect (not (str/includes? output "selected native")) output)
            (expect (str/includes? (slurp native) "old-runtime"))))))
  (it "names a missing release tag instead of a missing asset and downloads nothing"
      (with-native-install-fixture
        {:installed? true :target "v9.9.8" :extra-env {"VIS_TEST_TAG_STATUS" "404"}}
        (fn [{:keys [exit output urls native]}]
          (expect (= 1 exit) output)
          (expect (str/includes? output "has no published release v9.9.8") output)
          (expect (not (str/includes? output "no native runtime published")) output)
          (expect (str/blank? urls) urls)
          (expect (str/includes? (slurp native) "old-runtime")))))
  (it "passes an installer version pin to the update as its release tag"
      (doseq [pin ["--version=9.9.9" "--version=v9.9.9"]]
        (with-native-install-fixture
          {:installer? true :target pin}
          (fn [{:keys [exit output]}]
            (expect (zero? exit) output)
            (expect (str/includes?
                      output
                      "resolving vis-agent-linux-x64.tar.gz on the release track in v9.9.9")
                    output)
            (expect (not (str/includes? output "releases/latest")) output)
            (expect (str/includes? output "Vis Agent v9.9.9 installed") output)))))
  (it "downloads the pinned command from its own release and verifies it before it runs"
      (doseq [[args env] [[["--version" "1.2.3"] {}] [[] {"VIS_AGENT_VERSION" "v1.2.3"}]]]
        (let [{:keys [exit output calls installed?]}
              (run-installer-download args {:sums :valid} env)]
          (expect (zero? exit) output)
          (expect installed? output)
          (expect (str/includes? calls "curl https://github.com/Blockether/vis/releases/tag/v1.2.3")
                  calls)
          (expect (str/includes? calls "/releases/download/v1.2.3/vis-agent") calls)
          (expect (str/includes? output "verified the vis-agent command against SHA256SUMS") output)
          (expect (str/includes? calls "update --track release v1.2.3") calls))))
  (it "refuses a missing release, a bad checksum or a wrong pinned hash before it runs anything"
      (doseq [[args options message]
              [[["--version" "1.2.3"] {:tag-status "404" :sums :valid}
                "Blockether/vis has no published release v1.2.3"]
               [["--version" "1.2.3"] {:sums :mismatch} "does not match SHA256SUMS of v1.2.3"]
               [[] {:sums :missing-entry} "SHA256SUMS of installer has no entry for vis-agent"]
               [["--sha256" (apply str (repeat 64 "a"))] {:sums :valid} "does not match --sha256"]]]
        (let [{:keys [exit output calls installed?]} (run-installer-download args options {})]
          (expect (= 1 exit) output)
          (expect (str/includes? output message) output)
          (expect (str/includes? output "nothing was installed") output)
          (expect (not installed?) output)
          (expect (not (str/includes? calls "update --track")) calls))))
  (it "accepts a matching pinned hash in either case and warns for a release without sums"
      (let [{:keys [sha256]} (run-installer-download ["--help"] {} {})]
        (doseq [[args env] [[["--sha256" (str/upper-case sha256)] {}]
                            [[] {"VIS_AGENT_SHA256" sha256}]]]
          (let [{:keys [exit output calls]} (run-installer-download args {} env)]
            (expect (zero? exit) output)
            (expect (str/includes? output "installer publishes no SHA256SUMS") output)
            (expect (str/includes? output "the vis-agent command matches --sha256") output)
            (expect (str/includes? calls "update --track release\n") calls))))))

;; #409: a pinned beta installs exactly that build, or nothing.
(def ^:private pinned-beta (str "beta-" (apply str (repeat 40 "a"))))

(defdescribe
  pinned-beta-install-test
  (it "installs a named beta through update or the installer, only from that beta"
      (doseq [[installer? target] [[false pinned-beta] [true (str "--version=" pinned-beta)]]]
        (with-native-install-fixture
          {:installer? installer?
           :target target
           :build-track "beta"
           :checksums :valid
           :web? true
           :previous-track "release"}
          (fn [{:keys [exit output urls env]}]
            (expect (zero? exit) output)
            (expect (str/includes? output
                                   (str "resolving vis-agent-linux-x64.tar.gz on the beta track in "
                                        pinned-beta))
                    output)
            (expect (not (str/includes? urls "installer/native-beta")) urls)
            (expect (not (str/includes? urls "releases/latest")) urls)
            (doseq [asset ["SHA256SUMS" "vis-agent-linux-x64.tar.gz" "vis-tui-linux-x64.tar.gz"
                           "vis-web.tar.gz"]]
              (expect (str/includes? urls (str "/releases/download/" pinned-beta "/" asset)) urls))
            (expect (= "beta\n" (slurp (io/file (get env "VIS_HOME") "install" "track"))))
            (when installer?
              (expect (str/includes? output (str "Vis Agent " pinned-beta " installed"))
                      output))))))
  (it "stops on an unknown, incomplete, unverified or different beta and keeps the installation"
      (doseq [[options message]
              [[{:extra-env {"VIS_TEST_TAG_STATUS" "404"}}
                (str "has no published release " pinned-beta)]
               [{:web? true} (str pinned-beta " publishes no SHA256SUMS")]
               [{:checksums :valid} (str "incomplete beta " pinned-beta ": missing vis-web.tar.gz")]
               [{:checksums :valid :web? true :build-commit (apply str (repeat 40 "b"))}
                (str "contains the beta build " (apply str (repeat 40 "b")) ", not that beta")]]]
        (with-native-install-fixture
          (merge
            {:installed? true :target pinned-beta :build-track "beta" :previous-track "release"}
            options)
          (fn [{:keys [exit output urls env native]}]
            (expect (= 1 exit) output)
            (expect (str/includes? output message) output)
            (expect (not (str/includes? urls "installer/native-beta")) urls)
            (expect (not (str/includes? output "selected native")) output)
            (expect (str/includes? (slurp native) "old-runtime"))
            (expect (= "release\n" (slurp (io/file (get env "VIS_HOME") "install" "track"))))))))
  (it "refuses a malformed beta tag or another track before any download"
      (doseq [[options message]
              [[{:target "beta-main"} "'beta-main' is not a beta tag"]
               [{:target (str "beta-" (apply str (repeat 39 "a")))} "is not a beta tag"]
               [{:track "release" :target pinned-beta} "is a beta build, not a release"]
               [{:installer? true :target "--version=beta-main"}
                "is not a release version (X.Y.Z or vX.Y.Z) or a beta tag (beta-<commit>)"]
               [{:installer? true :track "release" :target (str "--version=" pinned-beta)}
                "selects a beta build; it cannot be used with --track release"]]]
        (with-native-install-fixture (assoc options :installed? true)
                                     (fn [{:keys [exit output urls native]}]
                                       (expect (pos? exit) output)
                                       (expect (str/includes? output message) output)
                                       (expect (str/blank? urls) urls)
                                       (expect (str/includes? (slurp native) "old-runtime"))))))
  ;; #434: a beta pin covers the launcher, so it comes from that beta, not a rolling release.
  (it "downloads a pinned beta's command from that beta and verifies it before it runs"
      (let [{:keys [exit output calls installed?]}
            (run-installer-download ["--version" pinned-beta] {:sums :valid} {})]
        (expect (zero? exit) output)
        (expect installed? output)
        (expect (str/includes? calls
                               (str "curl https://github.com/Blockether/vis/releases/tag/"
                                    pinned-beta))
                calls)
        (expect (str/includes? calls (str "/releases/download/" pinned-beta "/vis-agent")) calls)
        (expect (not (str/includes? calls "/releases/download/installer/")) calls)
        (expect (str/includes? output "verified the vis-agent command against SHA256SUMS") output)
        (expect (str/includes? calls (str "update --track beta " pinned-beta)) calls)))
  (it "bootstraps a beta published without a command with the verified installer command"
      (let [{:keys [exit output calls installed?]} (run-installer-download
                                                     ["--version" pinned-beta]
                                                     {:sums :valid :beta-sums :without-command}
                                                     {})]
        (expect (zero? exit) output)
        (expect installed? output)
        (expect (str/includes? output (str pinned-beta " publishes no vis-agent command")) output)
        (expect (str/includes? calls "/releases/download/installer/vis-agent") calls)
        (expect (not (str/includes? calls (str "/releases/download/" pinned-beta "/vis-agent")))
                calls)
        (expect (str/includes? output "verified the vis-agent command against SHA256SUMS") output)
        (expect (str/includes? calls (str "update --track beta " pinned-beta)) calls)))
  (it "refuses a missing beta or a beta without SHA256SUMS before it runs anything"
      (doseq [[options message] [[{:tag-status "404" :sums :valid}
                                  (str "has no published release " pinned-beta)]
                                 [{} (str pinned-beta " publishes no SHA256SUMS")]]]
        (let [{:keys [exit output calls installed?]}
              (run-installer-download ["--version" pinned-beta] options {})]
          (expect (= 1 exit) output)
          (expect (str/includes? output message) output)
          (expect (str/includes? output "nothing was installed") output)
          (expect (not installed?) output)
          (expect (not (str/includes? calls "update --track")) calls)))))

(defdescribe
  distribution-track-test
  (it "replaces an old dev-rejecting launcher through the published bootstrap"
      (with-source-update-fixture {:installer? true}
                                  (fn [{:keys [exit output new-commit managed-src launcher]}]
                                    (expect (zero? exit) output)
                                    (expect (= new-commit (git! managed-src "rev-parse" "HEAD")))
                                    (expect (= (slurp (io/file managed-src "bin/vis-agent"))
                                               (slurp launcher))))))
  (it "installs a complete immutable beta through either entry point without Git or JVM"
      (doseq [installer? [false true]]
        (with-native-install-fixture
          {:track "beta" :previous-track "dev" :installer? installer?}
          (fn [{:keys [exit output launcher env urls bin]}]
            (expect (zero? exit) output)
            (expect (str/includes? urls "/releases/download/installer/native-beta") urls)
            (expect (not (str/includes? urls "releases?per_page=")) urls)
            (expect (str/includes? urls
                                   (str "/releases/download/beta-"
                                        (apply str (repeat 40 "a"))
                                        "/vis-agent-linux-x64.tar.gz"))
                    urls)
            (expect (= "beta\n" (slurp (io/file (get env "VIS_HOME") "install" "track"))))
            (let [engine (run-bash ["bash" (.getAbsolutePath launcher) "--version"] env)
                  tui (run-bash ["bash" (.getAbsolutePath launcher) "tui" "--version"] env)]

              (expect (zero? (:exit engine)) (:output engine))
              (expect (str/includes? (:output engine) "new-runtime") (:output engine))
              (expect (str/includes? (:output tui) "native-tui") (:output tui)))
            (expect (.isDirectory (io/file (active-native-dir bin) "vis-agent-python/python")))))))
  (it "keeps a plain update on the recorded track until --track names another"
      (with-native-install-fixture
        {:track "beta"}
        (fn [{:keys [exit output env] :as fixture}]
          (expect (zero? exit) output)
          (let [track-file (io/file (get env "VIS_HOME") "install" "track")]
            (let [{:keys [exit output urls]} (rerun-native-update fixture ["--keep-gateway"])]
              (expect (zero? exit) output)
              (expect (not (str/includes? (str output urls) "/releases/latest")) output)
              (expect (= "beta\n" (slurp track-file)) output))
            (let [{:keys [exit output]}
                  (rerun-native-update fixture ["--track" "release" "--keep-gateway"])]
              (expect (zero? exit) output)
              (expect (= "release\n" (slurp track-file)) output))))))
  (it "rejects retired selectors and version pins outside release without changing selection"
      (with-native-install-fixture
        {}
        (fn [{:keys [launcher env]}]
          (let [track-file (io/file (get env "VIS_HOME") "install" "track")]
            (doseq [args [["--track" "stable"] ["--track" "nightly"] ["--track" "dry-run"]
                          ["--track="] ["--track"] ["--rebuild"] ["--jvm"]
                          ["--track" "beta" "v1.2.3"] ["--track" "dev" "v1.2.3"]]]
              (let [{:keys [exit output]} (run-bash (into ["bash" (.getAbsolutePath launcher)
                                                           "update" "--keep-gateway"]
                                                          args)
                                                    env)]
                (expect (not (zero? exit)) output)
                (expect (= "release\n" (slurp track-file)) output)))))))
  (it "does not change the installed selection after an unavailable beta"
      (with-native-install-fixture {}
                                   (fn [{:keys [launcher env]}]
                                     (let [track-file
                                           (io/file (get env "VIS_HOME") "install" "track")

                                           {:keys [exit output]}
                                           (run-bash ["bash" (.getAbsolutePath launcher) "update"
                                                      "--track" "beta" "--keep-gateway"]
                                                     env)]

                                       (expect (not (zero? exit)) output)
                                       (expect (= "release\n" (slurp track-file)) output)))))
  (it "always launches dev on JVM and never falls back from a native track to source"
      (let [body (re-find #"(?ms)^runtime_effective\(\) \{.*?^\}\n" (slurp "bin/vis-agent"))]
        (doseq [[track expected] [["dev" "jvm"] ["beta" "native"] ["release" "native"]]
                native-status [0 1]]

          (let [{:keys [exit output]} (run-bash
                                        ["bash" "-c"
                                         (str "read_state() { printf '%s' \"$TEST_TRACK\"; }; "
                                              "find_native() { return "
                                              native-status
                                              "; }; find_jvm_source() { return 0; }; "
                                              "launcher_is_git_owned=0; vis_track_file=unused; "
                                              body
                                              "runtime_effective")]
                                        {"TEST_TRACK" track})]
            (expect (zero? exit) output)
            (expect (= expected (str/trim output)) output))))))

(defdescribe
  native-pickup-behavior-test
  (it
    "retries transient job-list failures, warns about a late pickup and fails at the deadline"
    ;; Release 35079085070 failed on HTTP 502 while its macOS job later ran, and release
    ;; 35135873213 failed the guard at 25 min while the one busy mac took the job at 32.
    (let [workflow
          (slurp ".github/workflows/native-release.yml")

          script
          (-> workflow
              (str/split #"      - name: Report when no macOS builder takes the job" 2)
              second
              (str/split #"        run: \|\n" 2)
              second
              (str/replace #"(?m)^          " ""))

          dir
          (.toFile (Files/createTempDirectory "vis-pickup-" (make-array FileAttribute 0)))

          calls
          (io/file dir "calls")]

      (try
        (write-executable!
          (io/file dir "gh")
          (str
            "#!/usr/bin/env bash\necho call >> \"$TEST_CALLS\"\n"
            "if [[ $TEST_MODE == transient && $(wc -l < \"$TEST_CALLS\") -eq 1 ]]; then exit 1; fi\n"
            "if [[ $TEST_MODE == unavailable ]]; then exit 1; fi\n"
            "if [[ $TEST_MODE == late && $(wc -l < \"$TEST_CALLS\") -eq 1 ]]; then echo queued; exit 0; fi\n"
            "if [[ $TEST_MODE == queued ]]; then echo queued; else echo in_progress; fi\n"))
        (write-executable! (io/file dir "sleep") "#!/usr/bin/env bash\nexit 0\n")
        ;; A builder that is merely busy takes the job late: that warns once and still succeeds.
        (doseq [[mode deadline expected report]
                [["transient" "1" 0 nil]
                 ["unavailable" "0" 1 "::error::GitHub job status remained unavailable"]
                 ["queued" "0" 1 "::error::No runner labelled"] ["running" "0" 0 nil]
                 ["late" "90" 0 "::warning::No runner labelled"]]]
          (spit calls "")
          (let [{:keys [exit output]}
                (run-bash ["bash" "-c" script]
                          {"PATH" (str (.getAbsolutePath dir) ":" (System/getenv "PATH"))
                           "GITHUB_REPOSITORY" "example/vis"
                           "GITHUB_RUN_ID" "123"
                           "MACOS_RUNNER" "fixture-mac"
                           "TARGET_REF" "v1.2.3"
                           "POLL_SECONDS" "0"
                           "WARN_MINUTES" "0"
                           "DEADLINE_MINUTES" deadline
                           "TEST_CALLS" (.getAbsolutePath calls)
                           "TEST_MODE" mode})]
            (expect (= expected exit) (str mode ": " output))
            (when report (expect (str/includes? output report) (str mode ": " output)))
            (when (= mode "transient") (expect (= 2 (count (str/split-lines (slurp calls))))))))
        (finally (delete-tree! dir))))))

(defdescribe
  native-asset-upload-test
  (it
    "uploads native and web assets to a verified draft without rewriting release metadata"
    ;; Native beta jobs passed their checks but GitHub rejected the release metadata PATCH.
    (let [workflow
          (slurp ".github/workflows/native-release.yml")

          uploads
          (re-seq #"(?ms)^      - name: Verify draft before attaching\n(.*?)(?=^  \S|\z)" workflow)]

      ;; Linux and macOS attach engine and TUI; one job attaches the platform-independent web app.
      (expect (= {false 2 true 1}
                 (frequencies (map #(str/includes? (second %) "vis-web.tar.gz") uploads))))
      (doseq [[_ steps] uploads]
        (doseq [contract ["uses: ./.github/actions/require-draft-release"
                          "tag: ${{ inputs.tag || github.ref_name }}"
                          "GH_TOKEN: ${{ github.token }}"
                          "RELEASE_TAG: ${{ inputs.tag || github.ref_name }}" "set -euo pipefail"
                          (if (str/includes? steps "vis-web.tar.gz")
                            "gh release upload \"$RELEASE_TAG\" vis-web.tar.gz"
                            "gh release upload \"$RELEASE_TAG\" \"$VIS_ASSET\" \"$VIS_TUI_ASSET\"")
                          "--repo \"$GITHUB_REPOSITORY\" --clobber"]]
          (expect (str/includes? steps contract) contract))
        (expect (< (.indexOf ^String steps "require-draft-release")
                   (.indexOf ^String steps "gh release upload")))
        (let [script (-> steps
                         (str/split #"        run: \|\n" 2)
                         second
                         (str/replace #"(?m)^          " ""))
              dir (.toFile (Files/createTempDirectory "vis-native-upload-"
                                                      (make-array FileAttribute 0)))
              calls (io/file dir "calls")]

          (try
            (write-executable!
              (io/file dir "gh")
              "#!/usr/bin/env bash\nprintf '%s\\n' \"$@\" > \"$TEST_CALLS\"\nexit \"$TEST_UPLOAD_EXIT\"\n")
            (doseq [status [0 23]]
              (let [{:keys [exit output]}
                    (run-bash ["bash" "-c" script]
                              {"PATH" (str (.getAbsolutePath dir) ":" (System/getenv "PATH"))
                               "RELEASE_TAG" "beta-fixture"
                               "VIS_ASSET" "engine archive.tar.gz"
                               "VIS_TUI_ASSET" "tui archive.tar.gz"
                               "GITHUB_REPOSITORY" "example/vis"
                               "TEST_CALLS" (.getAbsolutePath calls)
                               "TEST_UPLOAD_EXIT" (str status)})]
                (expect (= status exit) output)
                (expect (= (concat ["release" "upload" "beta-fixture"]
                                   (if (str/includes? steps "vis-web.tar.gz")
                                     ["vis-web.tar.gz"]
                                     ["engine archive.tar.gz" "tui archive.tar.gz"])
                                   ["--repo" "example/vis" "--clobber"])
                           (str/split-lines (slurp calls))))))
            (finally (delete-tree! dir))))))))

(defdescribe
  native-build-logs-test
  (it
    "streams both channels and preserves a failing compiler exit through tee"
    (let
      [workflow
       (slurp ".github/workflows/native-release.yml")

       scripts
       (re-seq
         #"(?s)        run: \|\n(          set -euo pipefail\n          log_dir=.*?tee \"\$log_dir/(?:engine|tui)\.log\")"
         workflow)]

      (expect (= 4 (count scripts)))
      (doseq [[_ body]
              scripts

              status
              [0 23]]

        (let [dir
              (.toFile (Files/createTempDirectory "vis-build-logs-" (make-array FileAttribute 0)))

              script
              (str "clojure() { echo compiler-out; echo compiler-err >&2; "
                   "if [ \"$1\" = -X:deps ]; then return 0; fi; return " status
                   "; };\nexport -f clojure; cargo() { clojure \"$@\"; }; export -f cargo;\n"
                   (str/replace body #"(?m)^          " ""))]

          (try (let [{:keys [exit output]}
                     (run-bash ["bash" "-c" script]
                               {"RUNNER_TEMP" (.getAbsolutePath dir)
                                "GITHUB_RUN_ID" "123"
                                "GITHUB_RUN_ATTEMPT" "1"
                                "VIS_TUI_TARGET" "x86_64-unknown-linux-gnu"})

                     log
                     (io/file dir
                              "vis-native-123-1"
                              (if (str/includes? body "/engine.log") "engine.log" "tui.log"))]

                 (expect (= status exit) output)
                 (doseq [channel ["compiler-out" "compiler-err"]]
                   (expect (str/includes? output channel) output)
                   (expect (and (.isFile log) (str/includes? (slurp log) channel)))))
               (finally (delete-tree! dir))))))))

(defdescribe
  native-gateway-smoke-test
  ;; Release 35065052347 passed this gate despite an occupied default gateway port.
  (it
    "requires a healthy job-owned gateway and cleans up only its own process"
    (let
      [scripts
       (re-seq
         #"(?s)- name: Smoke-test the gateway\n        shell: bash\n        run: \|\n(.*?)(?=\n      [^ ])"
         (slurp ".github/workflows/native-release.yml"))]
      (expect (= 2 (count scripts)))
      (doseq [[_ body] scripts
              mode ["occupied" "healthy" "crashed" "unhealthy" "wrong-pid" "status-error"]]

        (let [dir (.toFile (Files/createTempDirectory "vis-gateway-smoke-"
                                                      (make-array FileAttribute 0)))
              binary (io/file dir "vis-agent")
              calls (io/file dir "calls")
              cleaned (io/file dir "cleaned")]

          (try
            (write-executable!
              binary
              (str
                "#!/bin/bash\n" "printf '%s\\n' \"$*\" >> \"$FIXTURE/calls\"\n"
                "case \"$1 $2\" in\n"
                "  'providers status') echo 'Error: gateway port 127.0.0.1:7890 is occupied'; exit 0;;\n"
                "  'gateway start')\n" "    echo $$ > \"$FIXTURE/pid\"\n"
                "    shift 2; while (( $# )); do if [[ $1 == --port ]]; then echo \"$2\" > \"$FIXTURE/port\"; fi; shift; done\n"
                "    case \"$MODE\" in occupied) echo 'gateway port is occupied'; exit 0;; crashed) echo 'startup failed'; exit 17;; esac\n"
                "    trap 'touch \"$FIXTURE/cleaned\"; exit 0' TERM\n"
                ;; Exit with the smoke script, so a killed test run leaves no loop behind.
                "    while kill -0 \"$PPID\" 2>/dev/null; do sleep 0.02; done;;\n"
                "  'gateway status')\n"
                "    test -z \"${VIS_GATEWAY_URL:-}${VIS_GATEWAY_TOKEN:-}\" || exit 18\n"
                "    test -f \"$FIXTURE/pid\" || exit 0\n" "    pid=$(cat \"$FIXTURE/pid\")\n"
                "    case \"$MODE\" in occupied|crashed|unhealthy) echo 'gateway stopped'; exit 0;; wrong-pid) pid=999999999;; esac\n"
                "    echo \"gateway running pid=$pid url=http://127.0.0.1:$(cat \"$FIXTURE/port\") db=fixture\"\n"
                "    test \"$MODE\" != status-error;;\n" "esac\n"))
            (let [script (str "sleep() { command sleep 0.02; };\n"
                              (-> body
                                  (str/replace #"(?m)^          " "")
                                  ;; A failing mode would poll all 60 times.
                                  (str/replace "for _ in {1..60}; do" "for _ in {1..3}; do")
                                  (str/replace "target/release-bundle/vis-agent"
                                               (.getAbsolutePath binary))))
                  {:keys [exit output]} (run-bash ["bash" "-c" script]
                                                  {"RUNNER_TEMP" (.getAbsolutePath dir)
                                                   "FIXTURE" (.getAbsolutePath dir)
                                                   "MODE" mode
                                                   "VIS_GATEWAY_URL" "http://127.0.0.1:1"
                                                   "VIS_GATEWAY_TOKEN" "fixture-only"})
                  invocations (slurp calls)]

              (expect (= (= mode "healthy") (zero? (long exit))) (str mode ": " output))
              (expect (re-find #"gateway start --host 127\.0\.0\.1 --port [1-9][0-9]* --db "
                               invocations)
                      invocations)
              (expect (str/includes? invocations (str (.getAbsolutePath dir) "/vis-gateway-smoke."))
                      invocations)
              (expect (not (str/includes? invocations "gateway stop")) invocations)
              (when (contains? #{"healthy" "unhealthy" "wrong-pid" "status-error"} mode)
                (expect (.isFile cleaned) (str mode ": owned process must be stopped"))))
            (finally (delete-tree! dir))))))))

(defn- workflow-step-script
  "Read the inline shell of the step with `id` in one workflow job."
  [workflow job id]
  (some #(when (= id (get % "id")) (get % "run"))
        (get-in (yaml/load (slurp workflow)) ["jobs" job "steps"])))

(defn- workflow-job-script
  "Read the first production inline shell of one workflow job for isolated execution."
  [workflow job]
  (->> (str/split-lines (slurp workflow))
       (drop-while #(not= % (str "  " job ":")))
       (drop-while #(not= % "        run: |"))
       rest
       (take-while #(or (str/blank? %) (str/starts-with? % "          ")))
       (map #(if (str/blank? %) "" (subs % 10)))
       (str/join "\n")))

;; Beta Native 36531710443: the filtered CI run list named an older green commit and
;; kept the newest beta a draft.
(def ^:private stale-green-main
  {"TEST_GREEN_MAIN" (apply str (repeat 40 "b")) "TEST_ORDER" "behind"})

(defdescribe
  installer-bootstrap-gate-test
  ;; The public bootstrap still rejected dev after main already supported it.
  (it
    "selects only the latest green main commit without waiting for a stable release"
    (let [script
          (workflow-job-script ".github/workflows/installer-assets.yml" "publish")

          sha
          (apply str (repeat 40 "a"))]

      (expect (not (str/blank? script)))
      (doseq [[overrides expected-exit publish?]
              [[{} 0 true] [{"EVENT_SHA" ""} 0 true] [{"TEST_GREEN_MAIN" ""} 0 false]
               [{"TEST_GREEN_MAIN" (apply str (repeat 40 "b"))} 0 false] [stale-green-main 0 true]
               [{"EVENT_SHA" "main"} 1 false] [{"TEST_GREEN_MAIN" "main" "EVENT_SHA" ""} 1 false]
               [{"TEST_API_EXIT" "22"} 22 false]]]
        (let [dir (.toFile (Files/createTempDirectory "vis-installer-gate-"
                                                      (make-array FileAttribute 0)))
              outputs (io/file dir "outputs")]

          (try
            (spit outputs "")
            (let
              [{:keys [exit output]}
               (run-bash
                 ["bash" "-c"
                  (str
                    "gh() {\ncase \"$*\" in\n"
                    " *'/actions/workflows/ci.yml/runs?branch=main&event=push&status=success&per_page=1'*)\n"
                    "  [[ \"$TEST_API_EXIT\" = 0 ]] || return \"$TEST_API_EXIT\"\n"
                    "  printf '%s' \"$TEST_GREEN_MAIN\" ;;\n"
                    " *\"/compare/$EVENT_SHA...$TEST_GREEN_MAIN\"*) printf '%s' \"$TEST_ORDER\" ;;\n"
                    " *) echo 'unexpected GitHub request' >&2; return 77 ;;\nesac\n}\n" script)]
                 (merge {"GITHUB_REPOSITORY" "example/vis"
                         "EVENT_SHA" sha
                         "TEST_GREEN_MAIN" sha
                         "TEST_API_EXIT" "0"
                         "TEST_ORDER" "ahead"
                         "GITHUB_OUTPUT" (.getAbsolutePath outputs)}
                        overrides))]
              (expect (= expected-exit exit) output)
              (expect (= (if publish? (str "sha=" sha "\n") "") (slurp outputs)) output))
            (finally (delete-tree! dir))))))))

(defn- run-beta-job
  "Execute a workflow job against a fake GitHub CLI; no live requests or publication."
  [job overrides metadata]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-beta-gate-" (make-array FileAttribute 0)))

        outputs
        (io/file dir "outputs")

        calls
        (io/file dir "calls")

        data
        (io/file dir "release.json")

        sha
        (apply str (repeat 40 "a"))

        script
        (workflow-job-script ".github/workflows/beta-native.yml" job)]

    (try
      (expect (not (str/blank? script)))
      (spit outputs "")
      (spit calls "")
      (spit data (wire/json-str metadata))
      (let
        [run-script
         (fn [script]
           (run-bash
             ["bash" "-c"
              (str
                "gh() {\ncase \"$*\" in\n" " *'/commits/main'*) printf '%s' \"$TEST_MAIN\" ;;\n"
                " *'/actions/workflows/ci.yml/runs?branch=main&event=push&status=success&per_page=1'*) printf '%s' \"$TEST_GREEN_MAIN\" ;;\n"
                " *\"/compare/$SHA...$TEST_GREEN_MAIN\"*) printf '%s' \"$TEST_ORDER\" ;;\n"
                " *'/actions/workflows/ci.yml/runs?head_sha='*) printf '%s' \"$TEST_GREEN\" ;;\n"
                " *'/releases?per_page=100'*) printf '%s' \"$TEST_DRAFT\" ;;\n"
                " *'/releases/tags/beta-'*) printf '%s' \"$TEST_PUBLISHED\" ;;\n"
                " *'/git/ref/tags/beta-'*) [ \"$TEST_TAG_EXISTS\" = 1 ] || [ -f \"$TEST_TAG_CREATED\" ] ;;\n"
                " 'api --method POST '*'/git/refs '*) printf '%s\\n' \"$*\" >> \"$TEST_CALLS\"; : > \"$TEST_TAG_CREATED\" ;;\n"
                " *'/commits/beta-'*) [ \"$TEST_TAG_EXISTS\" = 1 ] || [ -f \"$TEST_TAG_CREATED\" ] || return 1; printf '%s' \"$TEST_TAG_SHA\" ;;\n"
                " 'release create '*|'release edit '*) printf '%s\\n' \"$*\" >> \"$TEST_CALLS\" ;;\n"
                " 'workflow run '*) printf '%s\\n' \"$*\" >> \"$TEST_CALLS\" ;;\n"
                " 'release upload installer '*) printf '%s\\n' \"$*\" >> \"$TEST_CALLS\"; cat \"$RUNNER_TEMP/native-beta\" >> \"$TEST_CALLS\" ;;\n"
                " 'release upload beta-'*) printf '%s\\n' \"$*\" >> \"$TEST_CALLS\"; cat \"$RUNNER_TEMP/SHA256SUMS\" >> \"$TEST_CALLS\" ;;\n"
                " *) echo 'unexpected GitHub request' >&2; return 77 ;;\nesac\n}\n" script)]
             (merge {"REPO" "example/vis"
                     "EVENT_SHA" sha
                     "SHA" sha
                     "TAG" (str "beta-" sha)
                     "TEST_MAIN" sha
                     "TEST_GREEN_MAIN" sha
                     "TEST_ORDER" "ahead"
                     "TEST_TAG_SHA" sha
                     "TEST_TAG_EXISTS" "1"
                     "TEST_TAG_CREATED" (.getAbsolutePath (io/file dir "created-tag"))
                     "TEST_GREEN" "1"
                     "TEST_DRAFT" ""
                     "TEST_PUBLISHED" "true"
                     "GITHUB_OUTPUT" (.getAbsolutePath outputs)
                     "TEST_CALLS" (.getAbsolutePath calls)
                     "METADATA" (.getAbsolutePath data)
                     "RUNNER_TEMP" (.getAbsolutePath dir)}
                    overrides)))

         first-result
         (run-script script)

         ;; The publish step runs only after the attested `current=true` (#435).
         result
         (if (and (zero? (long (:exit first-result)))
                  (str/includes? (slurp outputs) "current=true"))
           (update (run-script
                     (workflow-step-script ".github/workflows/beta-native.yml" job "publish"))
                   :output
                   #(str (:output first-result) %))
           first-result)]

        (assoc result
          :outputs (slurp outputs)
          :calls (slurp calls)))
      (finally (delete-tree! dir)))))

(defdescribe
  automatic-beta-gate-test
  (it "uses the latest green main commit even when main advances before its CI passes"
      (doseq [[overrides build? create?]
              [[{} true true] [{"EVENT_SHA" ""} true true] [{"TEST_GREEN" "0"} false false]
               [{"TEST_MAIN" (apply str (repeat 40 "b"))} true true]
               [{"TEST_GREEN_MAIN" (apply str (repeat 40 "b"))} false false]
               [stale-green-main true true] [{"TEST_GREEN_MAIN" ""} false false]
               [{"TEST_DRAFT" "false"} false false] [{"TEST_DRAFT" "true"} true false]]]
        (let [{:keys [exit output outputs calls]} (run-beta-job "pick" overrides {})]
          (expect (zero? exit) output)
          (expect (str/includes? outputs (str "build=" build?)) outputs)
          (expect (= create? (str/includes? calls "release create")) calls)
          (expect (not (str/includes? calls "release edit")) calls))))
  (it "creates a missing git tag before a draft is used for native checkout"
      ;; A draft release alone does not provide a checkoutable Git ref.
      (doseq [draft ["" "true"]]
        (let [{:keys [exit output outputs calls]}
              (run-beta-job "pick" {"TEST_TAG_EXISTS" "0" "TEST_DRAFT" draft} {})]
          (expect (zero? exit) output)
          (expect (str/includes? outputs "build=true") outputs)
          (expect (str/includes? calls "/git/refs -f ref=refs/tags/beta-") calls))))
  (it "refuses invalid commit identities and a tag pointing at different source"
      (doseq [overrides [{"EVENT_SHA" "main"}
                         {"TEST_DRAFT" "true" "TEST_TAG_SHA" (apply str (repeat 40 "b"))}]]
        (let [{:keys [exit output calls]} (run-beta-job "pick" overrides {})]
          (expect (not (zero? exit)) output)
          (expect (empty? calls) calls))))
  (it
    "publishes a complete immutable draft until a newer green main commit supersedes it"
    (let [sha
          (apply str (repeat 40 "a"))

          version
          (first (str/split (str/trim (slurp "VIS_VERSION")) #"-"))

          digest
          (str "sha256:" (apply str (repeat 64 "c")))

          installers
          (for [installer ["macos-universal.dmg" "windows-x64.msi" "linux-x64.deb"
                           "linux-x64.AppImage" "linux-arm64.deb" "linux-arm64.AppImage"]]
            {:name (str "vis-companion-" version "-" installer)
             :size 123
             :state "uploaded"
             :digest digest})

          assets
          (-> (vec (for [name
                         ["vis-agent" "vis-tui"]

                         platform
                         ["linux-x64" "linux-arm64" "macos-arm64"]]

                     {:name (str name "-" platform ".tar.gz")
                      :size 123
                      :state "uploaded"
                      :digest digest}))
              (conj {:name "vis-web.tar.gz" :size 123 :state "uploaded" :digest digest})
              (into installers)
              (into (for [name ["install-vis-agent" "vis-agent"]]
                      {:name name :size 123 :state "uploaded" :digest digest})))

          metadata
          {:tag_name (str "beta-" sha) :draft true :prerelease true :assets assets}]

      (doseq [[overrides changes exit-ok? publish?]
              [[{} {} true true] [{"TEST_MAIN" (apply str (repeat 40 "b"))} {} true true]
               [{"TEST_GREEN_MAIN" (apply str (repeat 40 "b"))} {} true false]
               [stale-green-main {} true true] [{} {:assets (pop assets)} false false]
               [{} {:assets (assoc-in assets [0 :size] 0)} false false]
               [{} {:assets (assoc-in assets [0 :state] "new")} false false]
               [{} {:assets (assoc assets 0 (last assets))} false false]
               [{} {:assets (filterv #(str/ends-with? (:name %) ".tar.gz") assets)} false false]
               [{} {:assets (mapv #(update % :name str/replace version "0") assets)} false false]
               ;; #434: a beta without its own launcher cannot pin or verify that launcher.
               [{} {:assets (filterv #(not= "vis-agent" (:name %)) assets)} false false]
               [{} {:draft false} false false] [{} {:prerelease false} false false]
               [{} {:tag_name "v9.9.9"} false false]
               ;; A rerun finds the SHA256SUMS of an earlier attempt and replaces it (#332).
               [{}
                {:assets (conj assets
                               {:name "SHA256SUMS" :size 9 :state "uploaded" :digest digest})} true
                true]
               ;; An asset without a digest cannot be listed, so nothing is published.
               [{} {:assets (update assets 0 dissoc :digest)} false false]]]
        (let [{:keys [exit output outputs calls]}
              (run-beta-job "publish" overrides (merge metadata changes))]
          (expect (= exit-ok? (zero? exit)) output)
          (expect (= publish? (str/includes? calls "--draft=false --prerelease --latest=false"))
                  calls)
          ;; Installers verify downloads against SHA256SUMS, uploaded before publication.
          (when publish?
            (expect (str/includes? calls (str (subs digest 7) "  vis-web.tar.gz")) calls)
            (expect (str/includes? calls (str (subs digest 7) "  vis-agent\n")) calls)
            (expect (not (str/includes? calls "  SHA256SUMS")) calls)
            (expect (< (str/index-of calls "SHA256SUMS --repo")
                       (str/index-of calls "--draft=false"))
                    calls))
          ;; The index job acts on this answer alone.
          (expect (= publish? (str/includes? outputs "published=true")) outputs))))))

;; Regression, session 5979a1f6-c53f-4e9a-a9a4-e3f92fa730d6: the desktop workflow
;; published only to release tags, so no beta ever carried a desktop app.
(defdescribe
  desktop-release-target-test
  (it "attaches installers to a release or an immutable beta and only packages other refs"
      (doseq [[ref expected] [["v1.2.3" "publish=true\n"]
                              [(str "beta-" (apply str (repeat 40 "a"))) "publish=true\n"]
                              ["main" "publish=false\n"] ["beta-main" nil]
                              [(str "beta-" (apply str (repeat 39 "a"))) nil]]]
        (let [dir (.toFile (Files/createTempDirectory "vis-desktop-target-"
                                                      (make-array FileAttribute 0)))
              outputs (io/file dir "outputs")
              script (str/replace (workflow-job-script ".github/workflows/desktop-companion.yml"
                                                       "package")
                                  "${{ inputs.tag || github.ref_name }}"
                                  ref)]

          (try (expect (str/includes? script "case \"$ref\" in") script)
               (spit outputs "")
               (let [{:keys [exit output]} (run-bash ["bash" "-c" script]
                                                     {"GITHUB_OUTPUT" (.getAbsolutePath outputs)})]
                 (expect (= (some? expected) (zero? exit)) output)
                 (expect (= (or expected "") (slurp outputs)) ref))
               (finally (delete-tree! dir)))))))

(defdescribe
  beta-index-test
  (it "updates the installer selection only for a published beta"
      ;; What the CI API reports now no longer overrides the publish job's decision.
      (doseq [[overrides pass? update?]
              [[{} true true] [{"TEST_GREEN_MAIN" (apply str (repeat 40 "b"))} true true]
               [{"TEST_PUBLISHED" "false"} false false] [{"SHA" "main"} false false]
               [{"TAG" "v9.9.9"} false false]]]
        (let [{:keys [exit output calls]} (run-beta-job "index" overrides {})]
          (expect (= pass? (zero? exit)) output)
          (expect (= update? (str/includes? calls "release upload installer")) calls)
          (when update?
            (expect (str/includes? calls (str "beta-" (apply str (repeat 40 "a")))) calls)))))
  (it
    "rejects missing or malformed installer beta selections"
    (let [launcher
          (slurp "bin/vis-agent")

          body
          (apply str
            (for [fn-name ["vis_gh_ready" "vis_gh_release_ref" "vis_github_get" "vis_beta_tag"]]
              (re-find (re-pattern (str "(?ms)^" fn-name "\\(\\) \\{.*?^\\}\\n")) launcher)))]

      (doseq [[value curl-exit valid?] [[(str "beta-" (apply str (repeat 40 "a"))) "0" true]
                                        ["" "0" false] ["v1.2.3" "0" false]
                                        [(str "beta-" (apply str (repeat 39 "a"))) "0" false]
                                        [(str "beta-" (apply str (repeat 40 "a")) "\nbeta-other")
                                         "0" false] ["" "22" false]]]
        (let
          [{:keys [exit output]}
           (run-bash
             ["bash" "-c"
              (str
                "die() { echo \"$*\" >&2; exit 1; }\n"
                "curl() { case $* in */releases/download/installer/native-beta) printf '%s' \"$TEST_BETA_TAG\"; return \"$TEST_CURL_EXIT\" ;; *) echo '[]' ;; esac; }\n"
                body
                "vis_beta_tag")]
             {"TEST_BETA_TAG" value "TEST_CURL_EXIT" curl-exit})]
          (expect (= valid? (zero? exit)) output)
          (when valid? (expect (= value (str/trim output)))))))))

;; `switch` names the build that runs; `update` only follows a track forward.
;; Both install through the same bundle installer, so the launcher's own
;; mapping - identifier to track and target - is what has to hold.
(defn- launcher-function
  "The text of one shell function in bin/vis-agent, for running it in isolation."
  [launcher fn-name]
  (or (re-find (re-pattern (str "(?ms)^" fn-name "\\(\\) \\{.*?^\\}\\n")) launcher)
      (throw (ex-info (str "bin/vis-agent defines " fn-name) {:function fn-name}))))

(def ^:private switch-prelude
  (str
    "set -u\n"
    "say() { printf 'vis-agent: %s\\n' \"$*\"; }\n"
    "die() { printf '%s\\n' \"$1\" >&2; shift; for line in \"$@\"; do printf '  %s\\n' \"$line\" >&2; done; exit 1; }\n"
    "read_state() { [ -f \"$1\" ] || return 0; head -n1 \"$1\" | tr -d '[:space:]'; }\n"
    "vis_repo_slug=Blockether/vis\n"
    "vis_install_dir=\"$TEST_DIR\"\n" "state_bundle=\"$TEST_DIR\"\n"
    "bundled_native=\"$TEST_DIR/vis-agent-native\"\n" "vis_track_file=\"$TEST_DIR/track\"\n"
    "managed_ref_file=\"$TEST_DIR/ref\"\n" "curl() { case \"$*\" in\n"
    "  *installer/native-beta) printf '%s' \"$TEST_BETA\" ;;\n"
    "  *per_page*) cat \"$TEST_DIR/releases.json\" ;;\n"
    "  *) printf '[]' ;;\n" "esac; }\n"))

(defdescribe
  switch-command-test
  (it
    "lists the installed build, the tracks and every published version"
    (let [launcher
          (slurp "bin/vis-agent")

          commit
          (apply str (repeat 40 "a"))

          beta
          (str "beta-" commit)

          dir
          (.toFile (Files/createTempDirectory "vis-switch" (make-array FileAttribute 0)))]

      (try (spit (io/file dir "vis-agent-native.build") (str "0.2.10 " commit " dev\n"))
           (spit (io/file dir "track") "release\n")
           (spit (io/file dir "releases.json")
                 (str "[{\"tag_name\": \"v0.2.10\"},{\"tag_name\": \""
                      beta
                      "\"},{\"tag_name\": \"v0.2.8\"}]"))
           (spit (io/file dir "list.sh")
                 (str switch-prelude
                      (launcher-function launcher "vis_installed_build")
                      (launcher-function launcher "vis_gh_ready")
                      (launcher-function launcher "vis_gh_release_ref")
                      (launcher-function launcher "vis_github_get")
                      (launcher-function launcher "vis_github_api")
                      (launcher-function launcher "vis_release_tags")
                      (launcher-function launcher "vis_switch_list")
                      (launcher-function launcher "vis_switch_mark")
                      "vis_switch_list\n"))
           (let [{:keys [exit output]} (run-bash ["bash" (.getPath (io/file dir "list.sh"))]
                                                 {"TEST_DIR" (.getPath dir) "TEST_BETA" beta})]
             (expect (zero? exit) output)
             (expect (str/includes? output "installed native 0.2.10") output)
             (expect (str/includes? output "track release") output)
             (doseq [row ["TRACKS" "release" "beta" "dev" "RELEASES" "v0.2.10" "v0.2.8" "BETAS" beta
                          (str "beta is " beta " today")]]
               (expect (str/includes? output row) (str row "\n" output)))
             ;; The version the installed stamp came from is marked, and only that one.
             (expect (str/includes? output "v0.2.10  (installed)") output)
             (expect (not (str/includes? output "v0.2.8  (installed)")) output))
           (finally (delete-tree! dir)))))
  (it
    "installs exactly the identifier it was given, and refuses anything else"
    (let [launcher
          (slurp "bin/vis-agent")

          beta
          (str "beta-" (apply str (repeat 40 "b")))

          dir
          (.toFile (Files/createTempDirectory "vis-switch" (make-array FileAttribute 0)))

          script
          (str switch-prelude
               "vis_do_update() { printf 'update %s\\n' \"$*\"; }\n"
               "vis_switch_list() { printf 'listed\\n'; }\n"
               "vis_switch_usage() { printf 'usage\\n' >&2; }\n"
               (launcher-function launcher "vis_do_switch")
               "vis_do_switch \"$@\"\n")]

      (try (spit (io/file dir "switch.sh") script)
           (doseq [[args expected] [[["list"] "listed"] [["release"] "update --track release"]
                                    [["beta"] "update --track beta"] [["dev"] "update --track dev"]
                                    [["v0.2.9"] "update --track release v0.2.9"]
                                    [[beta] (str "update --track beta " beta)]
                                    [["v0.2.9" "--keep-gateway"]
                                     "update --track release v0.2.9 --keep-gateway"]]]
             (let [{:keys [exit output]} (run-bash
                                           (into ["bash" (.getPath (io/file dir "switch.sh"))] args)
                                           {"TEST_DIR" (.getPath dir) "TEST_BETA" beta})]
               (expect (zero? exit) output)
               (expect (= expected (str/trim output)) (str args "\n" output))))
           (doseq [args [["0.2.9"] ["main"] ["--track"] ["v0.2.9" "v0.2.8"] []]]
             (let [{:keys [exit output]} (run-bash
                                           (into ["bash" (.getPath (io/file dir "switch.sh"))] args)
                                           {"TEST_DIR" (.getPath dir) "TEST_BETA" beta})]
               (expect (not (zero? exit)) (str args "\n" output))
               (expect (not (str/includes? output "update --track")) (str args "\n" output))))
           (finally (delete-tree! dir)))))
  (it
    "installs the published beta of a commit, and refuses an unknown or ambiguous commit"
    (let [launcher
          (slurp "bin/vis-agent")

          commit
          (str "abc1234" (apply str (repeat 33 "d")))

          beta
          (str "beta-" commit)

          ref
          (fn [tag] (str "{\"ref\":\"refs/tags/" tag "\",\"object\":{}}"))

          dir
          (.toFile (Files/createTempDirectory "vis-switch" (make-array FileAttribute 0)))

          script
          (str switch-prelude
               "vis_repo_slug=example/vis\n"
               "vis_do_update() { printf 'update %s\\n' \"$*\"; }\n"
               "vis_switch_list() { printf 'listed\\n'; }\n"
               "vis_switch_usage() { printf 'usage\\n' >&2; }\n"
               "vis_github_api() { printf '%s\\n' \"$1\" >> \"$TEST_DIR/api\"; cat \"$TEST_DIR/refs\"; }\n"
               (launcher-function launcher "vis_switch_commit_tag")
               (launcher-function launcher "vis_do_switch")
               "vis_do_switch \"$@\"\n")

          run!
          (fn [refs id]
            (io/delete-file (io/file dir "api") true)
            (if refs (spit (io/file dir "refs") refs) (io/delete-file (io/file dir "refs") true))
            (let [result (run-bash ["bash" (.getPath (io/file dir "switch.sh")) id]
                                   {"TEST_DIR" (.getPath dir) "TEST_BETA" beta})
                  api (io/file dir "api")]
              (assoc result :api (if (.exists api) (slurp api) ""))))]

      (try (spit (io/file dir "switch.sh") script)
           ;; A prefix asks GitHub for the matching beta tags; a full commit needs no lookup.
           (let [{:keys [exit output api]} (run! (str "[" (ref beta) "]") "abc1234")]
             (expect (zero? exit) output)
             (expect (= (str "update --track beta " beta) (str/trim output)) output)
             (expect (= "repos/example/vis/git/matching-refs/tags/beta-abc1234\n" api) api))
           (let [{:keys [exit output]} (run! (str "[" (ref beta) "]") "ABC1234")]
             (expect (zero? exit) output)
             (expect (= (str "update --track beta " beta) (str/trim output)) output))
           (let [{:keys [exit output api]} (run! nil commit)]
             (expect (zero? exit) output)
             (expect (= (str "update --track beta " beta) (str/trim output)) output)
             (expect (= "" api) api))
           (doseq [[refs id] [["[]" "1234567"]
                              [(str "[" (ref beta) "," (ref (str "beta-abc1234" (apply str (repeat 33 "e")))) "]")
                               "abc1234"]
                              [nil "abc1234"]]]
             (let [{:keys [exit output]} (run! refs id)]
               (expect (not (zero? exit)) (str id "\n" output))
               (expect (not (str/includes? output "update --track")) (str id "\n" output))))
           (finally (delete-tree! dir)))))
  (it
    "updates the recorded track without --track, and a named track or version wins"
    (let [launcher
          (slurp "bin/vis-agent")

          beta
          (str "beta-" (apply str (repeat 40 "b")))

          dir
          (.toFile (Files/createTempDirectory "vis-update" (make-array FileAttribute 0)))

          script
          (str switch-prelude
               "vis_components_file=\"$TEST_DIR/components\"\n"
               "managed_src=\"$TEST_DIR/src\"\n"
               "vis_components_selected() { printf 'tui,web\\n'; }\n"
               "vis_components_normalize() { printf '%s\\n' \"$1\"; }\n"
               "release_stale_gateway() { :; }\n" "sync_wrapper_from_source() { :; }\n"
               "vis_update_desktop() { :; }\n" "vis_update_usage() { :; }\n"
               "update_source() { printf 'source dev\\n'; }\n"
               "update_native() { printf 'native %s %s\\n' \"$1\" \"$2\"; }\n"
               (launcher-function launcher "vis_do_update")
               "vis_do_update \"$@\"\n")]

      (try (spit (io/file dir "update.sh") script)
           (doseq [[recorded args expected]
                   [[nil [] "native latest release"] ["beta" [] "native latest beta"]
                    ["dev" [] "source dev"] ["garbage" [] "native latest release"]
                    ["beta" ["--track" "release"] "native latest release"]
                    ["dev" ["v0.8.8"] "native v0.8.8 release"]
                    ["release" [beta] (str "native " beta " beta")]]]
             (let [track (io/file dir "track")
                   _ (if recorded (spit track (str recorded "\n")) (.delete track))
                   {:keys [exit output]} (run-bash (into ["bash" (.getPath (io/file dir "update.sh"))]
                                                         args)
                                                   {"TEST_DIR" (.getPath dir) "TEST_BETA" beta})]
               (expect (zero? exit) (str recorded args "\n" output))
               (expect (= expected (first (str/split-lines output))) (str recorded args "\n" output))))
           (finally (delete-tree! dir)))))
  (it "sends `update` and `upgrade` to the same updater"
      ;; `upgrade` was in no launcher's command table, so it fell through to the
      ;; engine, matched nothing and ran as a PROMPT — a model turn instead of an
      ;; update. They are aliases; the wrapper must own both.
      (let [launcher
            (slurp "bin/vis-agent")

            block
            (or (re-find #"(?ms)^# .. Wrapper-owned commands.*?^esac\n" launcher)
                (throw (ex-info "bin/vis-agent declares wrapper-owned commands" {})))

            dir
            (.toFile (Files/createTempDirectory "vis-upgrade" (make-array FileAttribute 0)))

            script
            (str "set -u\n"
                 "die() { printf '%s\\n' \"$1\" >&2; exit 1; }\n" "jvm_requested=0\n"
                 "runtime_effective() { printf 'release\\n'; }\n"
                 "configure_system_trust() { :; }\n"
                 "vis_do_desktop() { printf 'desktop %s\\n' \"$*\"; }\n"
                 "vis_do_switch() { printf 'switch %s\\n' \"$*\"; }\n"
                 "vis_do_update() { printf 'update %s\\n' \"$*\"; }\n" block)]

        (try (spit (io/file dir "wrapper.sh") script)
             (doseq [[args expected] [[["update"] "update"] [["upgrade"] "upgrade"]
                                      [["update" "--track" "beta"] "update --track beta"]
                                      [["upgrade" "--track" "beta"] "upgrade --track beta"]]]
               (let [{:keys [exit output]}
                     (run-bash (into ["bash" (.getPath (io/file dir "wrapper.sh"))] args) {})
                     expected-line (str "update " (str/join " " (rest args)))]

                 (expect (zero? exit) (str args "\n" output))
                 ;; both spellings reach vis_do_update with the SAME arguments
                 (expect (= (str/trim expected-line) (str/trim output)) (str args "\n" output))
                 (expect (not (str/includes? output "unknown")) (str expected "\n" output))))
             (finally (delete-tree! dir))))))

(defdescribe source-jail-prep-test
  (it "prepares a standalone jail without depending on the old lock name"
      (let [root (.toFile (Files/createTempDirectory "vis-source-jail-" (make-array FileAttribute 0)))
            checkout (doto (io/file root "checkout") .mkdirs)
            launcher (slurp "bin/vis-agent")
            fn-body (re-find #"(?s)ensure_source_jail\(\) \{.*?\n\}\n" launcher)
            jail-source (io/file checkout "src/java/com/blockether/vis/jail/Jail.java")
            jail-class (io/file checkout "target/vis-jail/com/blockether/vis/jail/Jail.class")
            lock (io/file checkout "resources/vis-jail/release.json")
            marker (io/file checkout "target/vis-jail/.source-prepared")
            run! #(run-bash ["bash" "-c" (str fn-body "ensure_source_jail \"$1\"")
                            "source-jail-test" (str checkout)]
                           {"PATH" (str root ":" (System/getenv "PATH"))})]
        (try
          (write-executable! (io/file root "clojure")
                             "#!/usr/bin/env bash\nprintf '%s\n' \"$*\"\n")
          (expect (= {:exit 0 :output ""} (run!)))
          (io/make-parents jail-source)
          (spit jail-source "")
          (io/make-parents jail-class)
          (expect (= {:exit 0 :output "-T:build jail-prebuild :reuse true\n"} (run!)))
          (spit jail-class "")
          (expect (= {:exit 0 :output "-T:build jail-prebuild :reuse true\n"} (run!)))
          (io/delete-file marker)
          (io/make-parents lock)
          (spit lock "{}")
          (expect (= {:exit 0 :output "-T:build jail-prebuild :reuse true\n"} (run!)))
          (expect (= {:exit 0 :output ""} (run!)))
          (let [runtime-source (io/file checkout "src/java/com/blockether/vis/runtime/FrameReader.java")]
            (io/make-parents runtime-source)
            (spit runtime-source "")
            (.setLastModified runtime-source (+ 2000 (.lastModified marker)))
            (expect (= {:exit 0 :output "-T:build jail-prebuild :reuse true\n"} (run!))
                    "a new engine Java source outside jail/ prepares the classes again"))
          (finally (delete-tree! root))))))

;; Regression: a source run from any directory other than the checkout
;; died with "Could not locate com/blockether/vis/core". tools.deps caches the
;; project roots RELATIVELY and the JVM resolves them against `user.dir`, which
;; the launcher points at the invocation directory on purpose.
(defdescribe
  source-runtime-classpath-test
  (it "anchors every relative classpath root to the source checkout before -Scp"
      (let [launcher
            (slurp "bin/vis-agent")

            fn-body
            (re-find #"(?s)absolute_project_classpath\(\) \{.*?\n\}\n" launcher)

            dir
            (.toFile (Files/createTempDirectory "vis-classpath" (make-array FileAttribute 0)))]

        (expect (some? fn-body) "launcher defines absolute_project_classpath")
        (try (write-executable!
               (io/file dir "clojure")
               "#!/usr/bin/env bash\nprintf '%s' 'src:resources:/opt/m2/lib.jar'\n")
             (let [{:keys [exit output]}
                   (run-bash ["bash" "-c"
                              (str fn-body "absolute_project_classpath /checkout -Spath -M:vis")]
                             {"PATH" (str (.getPath dir) ":" (System/getenv "PATH"))})]
               (expect (zero? exit) output)
               (expect (= "/checkout/src:/checkout/resources:/opt/m2/lib.jar" output) output))
             (finally (delete-tree! dir))))))

(defdescribe
  source-runtime-python-extensions-only-test
  (it
    "never injects old user JVM libraries into the engine classpath"
    (let [dir
          (fake-tools! "Linux" "x86_64")

          home
          (doto (io/file dir "home") .mkdirs)

          vis-home
          (io/file home ".vis")

          retired-deps
          (io/file vis-home "vis-extensions/retired/deps.edn")]

      (try
        (io/make-parents retired-deps)
        (spit retired-deps "{:deps {example/retired {:mvn/version \"0.0.0\"}}}")
        (write-executable!
          (io/file dir "clojure")
          (str
            "#!/usr/bin/env bash\n"
            "for arg in \"$@\"; do\n"
            "  [[ \"$arg\" != -Sdeps ]] || { echo 'unexpected user JVM dependencies'; exit 7; }\n"
            "  if [[ \"$arg\" == -Spath ]]; then printf src:resources; exit 0; fi\n"
            "done\nprintf '<%s>' \"$@\"\n"))
        (let [{:keys [exit output]}
              (run-bash ["bash" "bin/vis-agent" "python" "-c" "pass"]
                        {"HOME" (.getAbsolutePath home)
                         "VIS_HOME" (.getAbsolutePath vis-home)
                         "VIS_NO_AUTO_INSTALL" "1"
                         "PATH" (str (.getAbsolutePath dir) ":" (System/getenv "PATH"))})]
          (expect (zero? exit) output)
          (expect (str/includes? output "<-M:vis><python><-c><pass>") output))
        (finally (delete-tree! dir))))))

(defn- with-desktop-fixture
  [os arch f]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-desktop-test-" (make-array FileAttribute 0)))

        bin
        (doto (io/file dir "bin") .mkdirs)

        home
        (doto (io/file dir "home with spaces") .mkdirs)

        launcher
        (io/file bin "vis-agent")

        calls
        (io/file dir "calls")

        release
        (io/file dir "release.json")

        beta
        (io/file dir "native-beta")

        beta-release
        (io/file dir "beta.json")

        payload
        (io/file dir "payload")

        platform
        (if (= os "Darwin") "macos-universal" (str "linux-" (if (= arch "aarch64") "arm64" "x64")))

        suffix
        (if (= os "Darwin") "dmg" "AppImage")

        desktop
        (io/file home ".vis/install/desktop" platform)

        source
        (io/file home ".vis/install/src")

        companion
        (io/file source "apps/vis-companion")

        track
        (io/file home ".vis/install/track")

        dev-platform
        (str (if (= os "Darwin") "macos-" "linux-") (if (#{"aarch64" "arm64"} arch) "arm64" "x64"))

        env
        {"HOME" (.getAbsolutePath home)
         "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))
         "VIS_REPO_SLUG" "example/project"
         "VIS_NO_AUTO_INSTALL" "1"
         "VIS_GATEWAY_URL" ""
         "JAVA_CMD" "java"
         "PATH" (str (.getAbsolutePath bin) ":" (System/getenv "PATH"))
         "DESKTOP_CALLS" (.getAbsolutePath calls)
         "DESKTOP_RELEASE" (.getAbsolutePath release)
         "DESKTOP_BETA" (.getAbsolutePath beta)
         "DESKTOP_BETA_RELEASE" (.getAbsolutePath beta-release)
         "DESKTOP_PAYLOAD" (.getAbsolutePath payload)
         "DESKTOP_DEV_PLATFORM" dev-platform
         "DESKTOP_DEV_SUFFIX" suffix}

        publish!
        (fn [version]
          (let [url (str "https://github.com/example/project/releases/download/v" version
                         "/vis-companion-" version
                         "-" platform
                         "." suffix)]
            ;; GitHub's release JSON leaves URL slashes unescaped.
            (spit release
                  (str/replace (wire/json-str {"assets" [{"browser_download_url" (str url
                                                                                      ".sha256")}
                                                         {"browser_download_url" url}]})
                               "\\/"
                               "/"))))

        publish-beta!
        (fn [version commit desktop?]
          (let [url
                #(str "https://github.com/example/project/releases/download/beta-" commit "/" %)

                assets
                (cond-> [{"browser_download_url" (url "vis-agent-linux-x64.tar.gz")}]
                  desktop?
                  (conj {"browser_download_url"
                         (url (str "vis-companion-" version "-" platform "." suffix))}))]

            (spit beta (str "beta-" commit "\n"))
            (spit beta-release (str/replace (wire/json-str {"assets" assets}) "\\/" "/"))))]

    (try
      (io/copy (io/file "bin/vis-agent") launcher)
      (spit calls "")
      (publish! "9.8.7")
      (.mkdirs companion)
      (spit (io/file source "deps.edn") "{}")
      (spit (io/file source "VIS_VERSION") "9.8.6-dev\n")
      (spit (io/file companion "package.json") "{}")
      (spit (io/file companion "marker") "one")
      (write-executable!
        payload
        "#!/usr/bin/env bash\nprintf 'desktop-app extract=%s\\n' \"${APPIMAGE_EXTRACT_AND_RUN:-}\"\n")
      (write-executable!
        (io/file bin "uname")
        (str "#!/usr/bin/env bash\ncase $1 in -s) echo " os ";; -m) echo " arch ";; esac\n"))
      (write-executable!
        (io/file bin "java")
        (str
          "#!/usr/bin/env bash\n"
          "[[ \"$*\" == '-XshowSettings:properties -version' ]] || { echo unexpected-engine; exit 95; }\n"
          "echo '    java.specification.version = 25'\n"))
      ;; Both engines may only open the app through `gateway desktop`; the JVM one
      ;; also answers the launcher's dependency preparation and classpath queries.
      (doseq [command ["vis-agent-native" "clojure"]]
        (write-executable!
          (io/file bin command)
          (str
            "#!/usr/bin/env bash\n"
            "case \"$*\" in '-X:deps prep') exit 0 ;; *-Spath*) printf src:resources; exit 0 ;; esac\n"
            "while (( $# )) && [[ $1 != gateway ]]; do printf 'desktop-engine<%s>\\n' \"$1\"; shift; done\n"
            "[[ \"$*\" == 'gateway desktop -- '* ]] || { echo unexpected-engine; exit 95; }\n"
            "shift 3\nprintf 'desktop-gateway<%s>\\n' \"$@\"\nexec \"$@\"\n")))
      (doseq [command ["node" "cargo" "rustc"]]
        (write-executable! (io/file bin command) "#!/usr/bin/env bash\nexit 0\n"))
      (write-executable!
        (io/file bin "npm")
        (str
          "#!/usr/bin/env bash\nset -e\necho \"npm $* cwd=$PWD\" >> \"$DESKTOP_CALLS\"\n"
          "case $* in\n"
          "  ci) [[ ${DESKTOP_FAIL:-} != ci ]];;\n"
          "  'run build') [[ ${DESKTOP_FAIL:-} != build ]];;\n"
          "  'run package:desktop -- --dev')\n" "    [[ ${DESKTOP_FAIL:-} != package ]] || exit 1\n"
          "    [[ ${DESKTOP_FAIL:-} != artifact ]] || exit 0\n" "    mkdir -p build/desktop-dev\n"
          "    printf '#!/usr/bin/env bash\\necho dev-source-%s\\n' \"$(cat marker)\" > \"build/desktop-dev/vis-companion-9.8.6-$DESKTOP_DEV_PLATFORM.$DESKTOP_DEV_SUFFIX\";;\n"
          "  *) echo unexpected-npm; exit 96;;\nesac\n"))
      (write-executable!
        (io/file bin "curl")
        (str
          "#!/usr/bin/env bash\necho \"curl $*\" >> \"$DESKTOP_CALLS\"\n"
          ;; GitHub answers 404 (curl exit 22) while no beta pointer is uploaded.
          "case $* in\n"
          "  */releases/download/installer/native-beta)\n"
          "    [[ ${DESKTOP_FAIL:-} != selection && -f $DESKTOP_BETA ]] || exit 22\n"
          "    exec cat \"$DESKTOP_BETA\" ;;\n" "  *api.github.com*/releases/tags/beta-*)\n"
          "    [[ ${DESKTOP_FAIL:-} != api ]] || exit 22\n"
          "    exec cat \"$DESKTOP_BETA_RELEASE\" ;;\nesac\n"
          "if [[ $* == *api.github.com* ]]; then\n" "  [[ ${DESKTOP_FAIL:-} != api ]] || exit 22\n"
          "  cat \"$DESKTOP_RELEASE\"; exit 0\nfi\n"
          "while (($#)); do if [[ $1 == -o ]]; then output=$2; shift; fi; shift; done\n"
          "[[ ${DESKTOP_FAIL:-} != download ]] || { echo partial > \"$output\"; exit 18; }\n"
          "if [[ ${DESKTOP_FAIL:-} == empty ]]; then : > \"$output\"; else cp \"$DESKTOP_PAYLOAD\" \"$output\"; fi\n"))
      (write-executable!
        (io/file bin "hdiutil")
        (str
          "#!/usr/bin/env bash\necho \"hdiutil $*\" >> \"$DESKTOP_CALLS\"\n"
          "if [[ ${DESKTOP_FAIL:-} == busy && $1 == detach && $* != *-force* ]]; then exit 1; fi\n"
          "[[ ${DESKTOP_FAIL:-} != $1 ]] || exit 1\n" "[[ $1 == attach ]] || exit 0\n"
          "image=$2\n"
          "while (($#)); do if [[ $1 == -mountpoint ]]; then mount=$2; shift; fi; shift; done\n"
          "[[ ${DESKTOP_FAIL:-} != bundle ]] || exit 0\n"
          "mkdir -p \"$mount/Vis.app/Contents/MacOS\"\n"
          ;; The released Pake bundle names its executable pake-vis, not Vis.
          "cp \"$image\" \"$mount/Vis.app/Contents/MacOS/pake-vis\"\nchmod +x \"$mount/Vis.app/Contents/MacOS/pake-vis\"\n"
          "printf 'com.blockether.viscompanion.desktop\\n' > \"$mount/Vis.app/Contents/Info.plist\"\n"))
      (write-executable!
        (io/file bin "ditto")
        "#!/usr/bin/env bash\n[[ ${DESKTOP_FAIL:-} != copy ]] || exit 1\ncp -R \"$1\" \"$2\"\n")
      ;; Test bundles keep only the bundle identifier in Info.plist.
      (write-executable! (io/file bin "plutil") "#!/usr/bin/env bash\nexec cat \"${@: -1}\"\n")
      (write-executable!
        (io/file bin "open")
        "#!/usr/bin/env bash\necho \"open $*\" >> \"$DESKTOP_CALLS\"\nprintf 'desktop-open<%s>\\n' \"$@\"\nexit ${DESKTOP_OPEN_EXIT:-0}\n")
      (f {:desktop desktop
          :applications (io/file dir "Applications")
          :payload payload
          :calls calls
          :release release
          :publish! publish!
          :publish-beta! publish-beta!
          :beta-desktop (io/file home ".vis/install/desktop/beta" platform)
          :source source
          :track track
          :checkout dir
          :bin bin
          :dev-desktop (io/file home ".vis/install/desktop/dev" dev-platform)
          :launch! (fn [args extra-env]
                     (run-bash (into ["bash" (.getAbsolutePath launcher)] args)
                               (merge env extra-env)))
          :run! (fn [args extra-env]
                  (run-bash (into ["bash" (.getAbsolutePath launcher) "desktop"] args)
                            (merge env extra-env)))})
      (finally (delete-tree! dir)))))

(defdescribe
  desktop-launcher-test
  ;; Issue #307: the launcher opens the app through the engine, which starts the
  ;; local gateway in the background and keeps it up while the app runs.
  (it
    "downloads the platform release, opens it with the local gateway, and reuses it without network"
    ;; Darwin x86_64 selects the same universal release as arm64.
    (doseq [[os arch] [["Darwin" "arm64"] ["Linux" "x86_64"] ["Linux" "aarch64"]]]
      (with-desktop-fixture
        os
        arch
        (fn [{:keys [desktop calls run!]}]
          (let [{:keys [exit output]} (run! [] {})
                downloaded (slurp calls)]

            (expect (zero? exit) output)
            (expect (str/includes? output
                                   (if (= os "Darwin") "desktop-open" "desktop-app extract=1"))
                    output)
            (expect (not (str/includes? output "unexpected-engine")) output)
            (expect (str/includes? output
                                   (if (= os "Darwin")
                                     "desktop-gateway<-W>"
                                     "desktop-gateway<APPIMAGE_EXTRACT_AND_RUN=1>"))
                    output)
            (expect (= "9.8.7\n"
                       (when (.exists (io/file desktop "current"))
                         (slurp (io/file desktop "current")))))
            (expect (= 2 (count (re-seq #"(?m)^curl " downloaded))) downloaded)
            (expect (not (str/includes? downloaded ".sha256")) downloaded)
            (let [{:keys [exit output]} (run! [] {"DESKTOP_FAIL" "api"})]
              (expect (zero? exit) output)
              (expect (= 2 (count (re-seq #"(?m)^curl " (slurp calls))))))
            (when (= os "Darwin")
              (expect (str/includes? downloaded "hdiutil detach") downloaded)
              (expect (str/includes? output "desktop-open<-n>") output)
              (expect (str/includes? output "desktop-open<-W>") output)
              (expect (str/includes? output (.getAbsolutePath (io/file desktop "9.8.7/Vis.app")))
                      output)))))))
  (it
    "opens the app alone for --no-gateway, --gateway, VIS_GATEWAY_URL or no installed engine"
    (doseq [[os arch] [["Darwin" "arm64"] ["Linux" "x86_64"]]]
      (with-desktop-fixture
        os
        arch
        (fn [{:keys [bin launch! run!]}]
          (let [opened (if (= os "Darwin") "desktop-open<-n>" "desktop-app extract=1")
                {:keys [exit output]} (run! ["--help"] {})]

            (expect (zero? exit) output)
            (expect (str/includes? output "--no-gateway") output)
            (expect (str/includes? output "--gateway HOST") output)
            (let [{:keys [exit output]} (run! ["--gateway"] {})]
              (expect (not (zero? exit)) output)
              (expect (str/includes? output "desktop: --gateway needs a value") output))
            (doseq [[args extra-env] [[["--no-gateway"] {}]
                                      [["--gateway" "10.0.0.5" "--gateway-token" "token"] {}]
                                      [["--gateway=gateway.example.com"] {}]
                                      [[] {"VIS_GATEWAY_URL" "http://gateway.example.com:7890"}]]]
              (let [{:keys [exit output]} (run! args extra-env)]
                (expect (zero? exit) output)
                (expect (str/includes? output opened) output)
                (expect (not (str/includes? output "desktop-gateway<")) output)
                (expect (not (str/includes? output "desktop-open<-W>")) output)))
            ;; Root gateway flags before `desktop` work the same way.
            (doseq [args [["--gateway" "10.0.0.5" "desktop"]
                          ["--gateway-token" "token" "--gateway=10.0.0.5" "desktop"]]]
              (let [{:keys [exit output]} (launch! args {})]
                (expect (zero? exit) output)
                (expect (str/includes? output opened) output)
                (expect (not (str/includes? output "desktop-gateway<")) output)
                (expect (not (str/includes? output "desktop-open<-W>")) output)))
            (io/delete-file (io/file bin "vis-agent-native"))
            (let [{:keys [exit output]} (run! [] {})]
              (expect (zero? exit) output)
              (expect (str/includes? output opened) output)
              (expect (str/includes? output "no gateway started") output)
              (expect (not (str/includes? output "desktop-gateway<")) output)))))))
  (it "gives a debug flag before or after desktop to the engine that opens the app"
      (with-desktop-fixture
        "Linux"
        "x86_64"
        (fn [{:keys [launch! run!]}]
          (doseq [[start! args flag] [[run! ["--debug"] "--debug"] [launch! ["-v" "desktop"] "-v"]]]
            (let [{:keys [exit output]} (start! args {})]
              (expect (zero? exit) output)
              (expect (str/includes? output (str "desktop-engine<" flag ">")) output)
              (expect (str/includes? output "desktop-gateway<APPIMAGE_EXTRACT_AND_RUN=1>")
                      output))))))
  (it
    "checks updates without redownloading the same release, and preserves the previous cache on failure"
    (with-desktop-fixture "Linux"
                          "x86_64"
                          (fn [{:keys [desktop calls publish! run!]}]
                            (expect (zero? (:exit (run! [] {}))))
                            (expect (zero? (:exit (run! ["--update"] {}))))
                            (expect (= 3 (count (re-seq #"(?m)^curl " (slurp calls)))))
                            (publish! "9.8.8")
                            (doseq [failure ["api" "download" "empty"]]
                              (let [{:keys [exit output]} (run! ["--update"]
                                                                {"DESKTOP_FAIL" failure})]
                                (expect (not (zero? exit)) output)
                                (expect (= "9.8.7\n" (slurp (io/file desktop "current"))))
                                (expect (not (.exists (io/file desktop "9.8.8"))))))
                            (expect (zero? (:exit (run! [] {"DESKTOP_FAIL" "api"}))))
                            (expect (zero? (:exit (run! ["--update"] {}))))
                            (expect (= "9.8.8\n" (slurp (io/file desktop "current"))))
                            (expect (not (.exists (io/file desktop "9.8.7"))))
                            (io/delete-file (io/file desktop "9.8.8/Vis.AppImage"))
                            (expect (zero? (:exit (run! [] {}))))
                            (expect (.canExecute (io/file desktop "9.8.8/Vis.AppImage"))))))
  (it "reports missing release assets and retries failed macOS installs with mount cleanup"
      (with-desktop-fixture "Darwin"
                            "arm64"
                            (fn [{:keys [desktop calls release publish! run!]}]
                              (spit release "{}")
                              (let [{:keys [exit output]} (run! [] {})]
                                (expect (not (zero? exit)) output)
                                (expect (str/includes? output "no desktop release") output))
                              (publish! "9.8.7")
                              (doseq [failure ["attach" "copy" "bundle" "detach"]]
                                (let [{:keys [exit output]} (run! [] {"DESKTOP_FAIL" failure})]
                                  (expect (not (zero? exit)) output)
                                  (expect (not (.exists (io/file desktop "current"))))))
                              (expect (str/includes? (slurp calls) "hdiutil detach"))
                              (expect (zero? (:exit (run! [] {}))))
                              (expect (= 6 (:exit (run! [] {"DESKTOP_OPEN_EXIT" "6"})))))))
  (it "handles a busy private macOS mount before selecting and opening the app"
      (with-desktop-fixture "Darwin"
                            "arm64"
                            (fn [{:keys [calls run!]}]
                              (let [{:keys [exit output]} (run! [] {"DESKTOP_FAIL" "busy"})]
                                (expect (zero? exit) output)
                                (expect (str/includes? output "desktop-open") output)
                                (expect (str/includes? (slurp calls) "-force"))))))
  (it
    "closes a desktop left running from another version and keeps the selected one"
    (doseq [[os arch] [["Darwin" "arm64"] ["Linux" "x86_64"]]]
      (with-desktop-fixture
        os
        arch
        (fn [{:keys [checkout desktop run!]}]
          (expect (zero? (:exit (run! [] {}))))
          (let [start!
                (fn [version]
                  (let [app (io/file
                              desktop
                              version
                              (if (= os "Darwin") "Vis.app/Contents/MacOS/pake-vis" "Vis.AppImage"))
                        started (io/file checkout (str "started-" version))]

                    (.mkdirs (.getParentFile app))
                    (write-executable! app "#!/usr/bin/env bash\ntouch \"$1\"\nsleep 120\n")
                    (let [^Process process (.start (ProcessBuilder. ^java.util.List
                                                                    [(.getAbsolutePath app)
                                                                     (.getAbsolutePath started)]))]
                      (loop [attempt 0]
                        (when (and (not (.exists started)) (< attempt 400))
                          (Thread/sleep 25)
                          (recur (inc attempt))))
                      process)))
                ^Process stale (start! "9.8.6")
                ;; Every macOS copy answers to one bundle id per track, so the
                ;; app that is already the selected version has to survive.
                ^Process selected (when (= os "Darwin") (start! "9.8.7"))
                ;; An `open -W` waiter ends with its app, so it is not another app to close.
                waiter (io/file checkout "waiter/open")
                ^Process waiting (do (.mkdirs (.getParentFile waiter))
                                     (write-executable! waiter "#!/usr/bin/env bash\nsleep 120\n")
                                     (.start (ProcessBuilder.
                                               ^java.util.List
                                               [(.getAbsolutePath waiter) "-W" "-n" "-a"
                                                (.getAbsolutePath (io/file desktop
                                                                           "9.8.6/Vis.app"))])))]

            (try (let [{:keys [exit output]} (run! [] {})]
                   (expect (zero? exit) output)
                   (expect (= 1 (count (re-seq #"closed the desktop app still running \(" output)))
                           output)
                   (expect (str/includes? output "9.8.6") output)
                   (expect (.waitFor stale 10 java.util.concurrent.TimeUnit/SECONDS) output)
                   (expect (or (nil? selected) (.isAlive selected)) output)
                   (expect (.isAlive waiting) output))
                 (finally (.destroyForcibly stale)
                          (.destroyForcibly waiting)
                          (when selected (.destroyForcibly selected)))))))))
  ;; The Dock, Launchpad and Spotlight open the copy in /Applications, so each
  ;; install or build of a track also refreshes that copy.
  (it
    "copies each macOS track to Applications and keeps another app with that name"
    (with-desktop-fixture
      "Darwin"
      "arm64"
      (fn [{:keys [applications desktop payload track publish! publish-beta! run!]}]
        (.mkdirs ^java.io.File applications)
        (let [env
              {"VIS_APPLICATIONS_DIR" (.getAbsolutePath ^java.io.File applications)}

              copy
              #(io/file applications % "Contents/MacOS/pake-vis")

              {:keys [exit output]}
              (run! [] env)]

          (expect (zero? exit) output)
          (expect (str/includes? output "copied the release desktop app to") output)
          (expect (= (slurp (io/file desktop "9.8.7/Vis.app/Contents/MacOS/pake-vis"))
                     (slurp (copy "Vis.app"))))
          (expect (= "com.blockether.viscompanion.desktop\n"
                     (slurp (io/file applications "Vis.app/Contents/Info.plist"))))
          (let [{:keys [exit output]} (run! [] env)]
            (expect (zero? exit) output)
            (expect (not (str/includes? output "copied")) output))
          (spit payload "#!/usr/bin/env bash\necho release-two\n")
          (publish! "9.8.8")
          (let [{:keys [exit output]} (run! ["--update"] env)]
            (expect (zero? exit) output)
            (expect (str/includes? output "copied the release desktop app") output)
            (expect (str/includes? (slurp (copy "Vis.app")) "release-two")))
          (spit track "dev\n")
          (let [{:keys [exit output]} (run! [] env)]
            (expect (zero? exit) output)
            (expect (str/includes? output "copied the dev desktop app") output)
            (expect (str/includes? (slurp (copy "Vis Dev.app")) "dev-source-one"))
            (expect (str/includes? (slurp (copy "Vis.app")) "release-two")))
          (let [other (io/file applications "Vis Beta.app/Contents/Info.plist")]
            (.mkdirs (.getParentFile other))
            (spit other "org.example.other\n")
            (publish-beta! "9.8.9" (apply str (repeat 40 "a")) true)
            (let [{:keys [exit output]} (run! ["--track" "beta"] env)]
              (expect (zero? exit) output)
              (expect (str/includes? output "is another app, so it was not replaced") output)
              (expect (= "org.example.other\n" (slurp other)))
              (expect (not (.exists ^java.io.File (copy "Vis Beta.app"))))))))))
  (it "copies nothing without a writable Applications folder, with an empty setting or on Linux"
      (doseq [os ["Darwin" "Linux"]]
        (with-desktop-fixture os
                              "x86_64"
                              (fn [{:keys [applications run!]}]
                                (.mkdirs ^java.io.File applications)
                                (let [path (.getAbsolutePath ^java.io.File applications)]
                                  (doseq [[env writable?] [[{"VIS_APPLICATIONS_DIR" path}
                                                            (= os "Linux")] [{} true]]]
                                    (.setWritable ^java.io.File applications writable?)
                                    (let [{:keys [exit output]} (run! [] env)]
                                      (expect (zero? exit) output)
                                      (expect (not (str/includes? output "copied")) output)
                                      (expect (empty? (.list ^java.io.File applications)) output))))
                                (.setWritable ^java.io.File applications true)))))
  (it
    "closes a copy that runs from Applications before it opens the selected app"
    (with-desktop-fixture
      "Darwin"
      "arm64"
      (fn [{:keys [applications checkout run!]}]
        (let [bundle
              (io/file applications "Vis.app")

              app
              (io/file bundle "Contents/MacOS/pake-vis")

              started
              (io/file checkout "started-applications")]

          (.mkdirs (.getParentFile app))
          (spit (io/file bundle "Contents/Info.plist") "com.blockether.viscompanion.desktop\n")
          (write-executable! app "#!/usr/bin/env bash\ntouch \"$1\"\nsleep 120\n")
          (let [^Process process (.start (ProcessBuilder. ^java.util.List
                                                          [(.getAbsolutePath app)
                                                           (.getAbsolutePath started)]))]
            (loop [attempt 0]
              (when (and (not (.exists started)) (< attempt 400))
                (Thread/sleep 25)
                (recur (inc attempt))))
            (try (let [{:keys [exit output]} (run! []
                                                   {"VIS_APPLICATIONS_DIR"
                                                    (.getAbsolutePath ^java.io.File applications)})]
                   (expect (zero? exit) output)
                   (expect (str/includes? output
                                          (str "closed the desktop app still running ("
                                               (.getAbsolutePath bundle)
                                               ")"))
                           output)
                   (expect (.waitFor process 10 java.util.concurrent.TimeUnit/SECONDS) output)
                   (expect (str/includes? output "copied the release desktop app") output)
                   (expect (str/includes? (slurp app) "desktop-app extract") output))
                 (finally (.destroyForcibly process))))))))
  (it
    "removes the versions a launch supersedes and leaves the other track alone"
    (with-desktop-fixture
      "Linux"
      "x86_64"
      (fn [{:keys [desktop dev-desktop track publish! run!]}]
        (expect (zero? (:exit (run! [] {}))))
        (let [staging
              (io/file desktop ".download.ABCDEF")

              unrelated
              (io/file desktop "notes.txt")]

          (.mkdirs staging)
          (spit unrelated "keep me")
          (publish! "9.8.8")
          (let [{:keys [exit output]} (run! ["--update"] {})]
            (expect (zero? exit) output)
            (expect (str/includes? output "removed the superseded desktop 9.8.7") output))
          (expect (not (.exists (io/file desktop "9.8.7"))))
          (expect (.canExecute (io/file desktop "9.8.8/Vis.AppImage")))
          (expect (= "9.8.8\n" (slurp (io/file desktop "current"))))
          ;; An install in flight and files nobody installed stay where they are.
          (expect (.isDirectory staging))
          (expect (= "keep me" (slurp unrelated))))
        ;; Every dev launch builds a new directory; only the newest one survives.
        (spit track "dev\n")
        (expect (zero? (:exit (run! [] {}))))
        (expect (zero? (:exit (run! [] {}))))
        (let [builds (->> (.listFiles (io/file dev-desktop))
                          (filter #(.isDirectory ^java.io.File %))
                          (map #(.getName ^java.io.File %))
                          set)]
          (expect (= #{(str/trim (slurp (io/file dev-desktop "current")))} builds) (pr-str builds)))
        (expect (.canExecute (io/file desktop "9.8.8/Vis.AppImage"))))))
  (it "shows help and rejects unsupported platforms or options without network access"
      (with-desktop-fixture "FreeBSD"
                            "riscv64"
                            (fn [{:keys [calls run!]}]
                              (let [{:keys [exit output]} (run! ["--help"] {})]
                                (expect (zero? exit) output)
                                (expect (str/includes? output "Usage: vis-agent desktop") output))
                              (doseq [args [[] ["--unknown"] ["--jvm"] ["update"]]]
                                (let [{:keys [exit output]} (run! args {})]
                                  (expect (not (zero? exit)) output)
                                  (expect (not (str/includes? output "unexpected-engine")) output)))
                              (expect (= "" (slurp calls)))))))

(defdescribe
  desktop-track-test
  ;; Regression, session 5979a1f6-c53f-4e9a-a9a4-e3f92fa730d6: betas published no
  ;; desktop app, so the beta track had nothing to download.
  (it "honors the selected track and a one-launch override without changing that selection"
      (with-desktop-fixture
        "Linux"
        "x86_64"
        (fn [{:keys [desktop beta-desktop track calls publish-beta! run!]}]
          (spit track "beta\n")
          (publish-beta! "9.8.7" (apply str (repeat 40 "a")) true)
          (let [{:keys [exit output]} (run! [] {})]
            (expect (zero? exit) output)
            (expect (str/includes? output "opening beta desktop 9.8.7-beta.aaaaaaaaaaaa") output)
            (expect (str/includes? output "desktop-app extract=1") output)
            (expect (str/includes? (slurp calls) "/releases/tags/beta-aaaaaaaa") (slurp calls)))
          (expect (= "9.8.7-beta.aaaaaaaaaaaa\n" (slurp (io/file beta-desktop "current"))))
          (expect (not (.exists ^java.io.File desktop)))
          (let [{:keys [exit output]} (run! ["--track" "release"] {})]
            (expect (zero? exit) output)
            (expect (str/includes? output "opening release desktop 9.8.7") output))
          ;; Opening one track never removes the other's copy.
          (expect (.canExecute (io/file beta-desktop "9.8.7-beta.aaaaaaaaaaaa/Vis.AppImage")))
          (expect (= "9.8.7\n" (slurp (io/file desktop "current"))))
          (expect (= "beta\n" (slurp track)))
          (spit calls "")
          (doseq [args [["--track" "unknown"] ["--track"]]]
            (expect (not (zero? (:exit (run! args {}))))))
          (expect (= "" (slurp calls))))))
  (it "opens a cached beta offline and keeps it when a newer beta cannot be installed"
      (with-desktop-fixture
        "Linux"
        "x86_64"
        (fn [{:keys [beta-desktop calls publish-beta! run!]}]
          (publish-beta! "9.8.7" (apply str (repeat 40 "a")) true)
          (expect (zero? (:exit (run! ["--track" "beta"] {}))))
          (spit calls "")
          (let [{:keys [exit output]} (run! ["--track" "beta"] {"DESKTOP_FAIL" "selection"})]
            (expect (zero? exit) output)
            (expect (str/includes? output "opening beta desktop 9.8.7-beta.aaaaaaaaaaaa") output)
            (expect (= "" (slurp calls))))
          (publish-beta! "9.8.8" (apply str (repeat 40 "b")) false)
          (doseq [[extra-env message]
                  [[{"DESKTOP_FAIL" "selection"}
                    "desktop: could not read the published native beta selection"]
                   [{"DESKTOP_FAIL" "api"} "desktop: could not check beta-bbbbbbbbbbbb"]
                   [{} "has no desktop app for linux-x64"]]]
            (let [{:keys [exit output]} (run! ["--track" "beta" "--update"] extra-env)]
              (expect (not (zero? exit)) output)
              (expect (str/includes? output message) output)
              (expect (= "9.8.7-beta.aaaaaaaaaaaa\n" (slurp (io/file beta-desktop "current")))))))))
  (it "replaces an older beta with the newest one and removes its copy"
      (doseq [[os arch] [["Linux" "x86_64"] ["Darwin" "arm64"]]]
        (with-desktop-fixture
          os
          arch
          (fn [{:keys [desktop beta-desktop publish-beta! run!]}]
            (publish-beta! "9.8.7" (apply str (repeat 40 "a")) true)
            (expect (zero? (:exit (run! ["--track" "beta"] {}))))
            (publish-beta! "9.8.7" (apply str (repeat 40 "b")) true)
            (let [{:keys [exit output]} (run! ["--track" "beta" "--update"] {})]
              (expect (zero? exit) output)
              (expect (str/includes? output
                                     "removed the superseded desktop 9.8.7-beta.aaaaaaaaaaaa")
                      output)
              (expect (str/includes? output "opening beta desktop 9.8.7-beta.bbbbbbbbbbbb") output))
            (expect (= "9.8.7-beta.bbbbbbbbbbbb\n" (slurp (io/file beta-desktop "current"))))
            (expect (not (.exists (io/file beta-desktop "9.8.7-beta.aaaaaaaaaaaa"))))
            (expect (not (.exists ^java.io.File desktop)))))))
  (it "builds dev from the selected source every time and keeps the release cache separate"
      ;; Linux aarch64 builds like x86_64; the release case covers its platform name.
      (doseq [[os arch] [["Darwin" "arm64"] ["Darwin" "x86_64"] ["Linux" "x86_64"]]]
        (with-desktop-fixture
          os
          arch
          (fn [{:keys [desktop dev-desktop source track calls run!]}]
            (expect (zero? (:exit (run! ["--track" "release"] {}))))
            (spit calls "")
            (spit track "dev\n")
            (let [{:keys [exit output]} (run! [] {})
                  current (io/file dev-desktop "current")
                  first-build (when (.exists current) (str/trim (slurp current)))]

              (expect (zero? exit) output)
              (expect (some? first-build))
              (expect (str/includes? (slurp calls) "npm ci cwd="))
              (expect (str/includes? (slurp calls) "npm run build cwd="))
              (expect (str/includes? (slurp calls) "npm run package:desktop -- --dev cwd="))
              (expect (str/includes? (slurp calls)
                                     (.getAbsolutePath (io/file source "apps/vis-companion"))))
              (expect (not (str/includes? (slurp calls) "curl ")))
              (expect (= "9.8.7\n" (slurp (io/file desktop "current"))))
              (spit (io/file source "apps/vis-companion/marker") "two")
              (let [{:keys [exit output]} (run! ["--update"] {})]
                (expect (zero? exit) output)
                (expect (= 2 (count (re-seq #"(?m)^npm ci " (slurp calls)))))
                (when (.exists current) (expect (not= first-build (str/trim (slurp current)))))
                (when (= os "Linux") (expect (str/includes? output "dev-source-two") output)))
              (expect (= "dev\n" (slurp track))))))))
  (it "does not fall back to a release or an older dev app after a build failure"
      (with-desktop-fixture
        "Linux"
        "x86_64"
        (fn [{:keys [dev-desktop source track calls run!]}]
          (spit track "dev\n")
          (expect (zero? (:exit (run! [] {}))))
          (let [current
                (io/file dev-desktop "current")

                previous
                (when (.exists current) (slurp current))]

            (doseq [failure ["ci" "build" "package" "artifact"]]
              (spit (io/file
                      source
                      "apps/vis-companion/build/desktop-dev/vis-companion-9.8.6-linux-x64.AppImage")
                    "stale")
              (spit calls "")
              (let [{:keys [exit output]} (run! [] {"DESKTOP_FAIL" failure})]
                (expect (not (zero? exit)) output)
                (expect (not (str/includes? output "dev-source-")) output)
                (expect (not (str/includes? (slurp calls) "curl ")))
                (when (.exists current) (expect (= previous (slurp current))))))
            (delete-tree! source)
            (spit calls "")
            (let [{:keys [exit output]} (run! [] {})]
              (expect (not (zero? exit)) output)
              (expect (str/includes? output "vis-agent update --track dev") output)
              (expect (= "" (slurp calls))))))))
  (it "defaults a source-only checkout to dev without persisting a track"
      (with-desktop-fixture "Linux"
                            "x86_64"
                            (fn [{:keys [source checkout bin track calls run!]}]
                              (io/delete-file (io/file bin "vis-agent-native"))
                              (spit (io/file checkout "deps.edn") "{}")
                              (io/copy (io/file source "VIS_VERSION")
                                       (io/file checkout "VIS_VERSION"))
                              (expect (.renameTo (io/file source "apps") (io/file checkout "apps")))
                              (delete-tree! source)
                              (let [{:keys [exit output]} (run! [] {})]
                                (expect (zero? exit) output)
                                (expect (str/includes? output "dev-source-one") output)
                                (expect (not (str/includes? (slurp calls) "curl ")))
                                (expect (not (.exists track))))))))

;; Regression, session bb18c9e4-c74e-4bea-a8ba-e710652ae36a: a native update
;; installed a new engine while `vis-agent desktop` kept opening the app first
;; downloaded, because only the desktop command ever refreshed it.
(defdescribe desktop-engine-update-test
             (it "refreshes an installed desktop app with the engine and keeps the previous one"
                 (with-native-install-fixture
                   {:installed? true :desktop "9.8.0"}
                   (fn [{:keys [exit output desktop urls]}]
                     (expect (zero? exit) output)
                     (expect (str/includes? output "updated the desktop app: 9.8.0 → 9.9.9") output)
                     (expect (str/includes? urls "vis-companion-9.9.9-linux-x64.AppImage") urls)
                     (expect (= "9.9.9\n" (slurp (io/file desktop "current"))))
                     (expect (.canExecute (io/file desktop "9.9.9/Vis.AppImage")))
                     ;; A running app keeps its files.
                     (expect (.exists (io/file desktop "9.8.0/Vis.AppImage"))))))
             (it "downloads nothing when the installed desktop app is already current"
                 (with-native-install-fixture
                   {:installed? true :desktop "9.9.9"}
                   (fn [{:keys [exit output desktop urls]}]
                     (expect (zero? exit) output)
                     (expect (str/includes? output "desktop app is current: 9.9.9") output)
                     (expect (not (str/includes? urls "vis-companion")) urls)
                     (expect (= "9.9.9\n" (slurp (io/file desktop "current")))))))
             (it "installs no desktop app for an installation that never had one"
                 (with-native-install-fixture
                   {:installed? true}
                   (fn [{:keys [exit output desktop urls]}]
                     (expect (zero? exit) output)
                     (expect (not (str/includes? output "desktop")) output)
                     (expect (not (str/includes? urls "vis-companion")) urls)
                     (expect (not (.exists ^java.io.File desktop))))))
             (it "keeps the installed app and the engine update when the desktop refresh fails"
                 (with-native-install-fixture
                   {:installed? true :desktop "9.8.0" :desktop-fail? true}
                   (fn [{:keys [exit output desktop]}]
                     (expect (zero? exit) output)
                     (expect (str/includes? output "installed the release track") output)
                     (expect (str/includes? output "kept the installed app 9.8.0") output)
                     (expect (= "9.8.0\n" (slurp (io/file desktop "current"))))
                     (expect (not (.exists (io/file desktop "9.9.9")))))))
             (it "refreshes the installed beta desktop app with a beta engine update"
                 (with-native-install-fixture
                   {:installed? true :track "beta" :desktop "9.8.0-beta.bbbbbbbbbbbb"}
                   (fn [{:keys [exit output desktop urls]}]
                     (expect (zero? exit) output)
                     (expect (str/includes? output
                                            (str "updated the desktop app: 9.8.0-beta.bbbbbbbbbbbb"
                                                 " → 9.9.9-beta.aaaaaaaaaaaa"))
                             output)
                     (expect (str/includes? urls
                                            (str "/releases/download/beta-"
                                                 (apply str (repeat 40 "a"))
                                                 "/vis-companion-9.9.9-linux-x64.AppImage"))
                             urls)
                     (expect (.canExecute (io/file desktop "9.9.9-beta.aaaaaaaaaaaa/Vis.AppImage")))
                     (expect (= "9.9.9-beta.aaaaaaaaaaaa\n" (slurp (io/file desktop "current")))))))
             (it "leaves the stable desktop app alone on a beta engine update"
                 (with-native-install-fixture
                   {:installed? true :track "beta" :desktop "9.8.0"}
                   (fn [{:keys [exit output desktop urls]}]
                     (expect (zero? exit) output)
                     (expect (str/includes? output "installed the beta track") output)
                     (expect (not (str/includes? urls "vis-companion")) urls)
                     (expect (= "9.8.0\n" (slurp (io/file desktop "current"))))))))

(defn- stub-dev-tui!
  [bin cargo-log]
  (write-executable!
    (io/file bin "cargo")
    (str "#!/bin/bash\nset -eu\n"
         "printf '%s\\n' \"$PWD\" \"$@\" >> '" cargo-log "'\n"
         "mkdir -p \"$CARGO_TARGET_DIR/release\"\n"
         "printf '%s\\n' '#!/bin/bash' 'printf \"tui<%s>\" \"$@\"' > \"$CARGO_TARGET_DIR/release/vis-tui\"\n"
         "chmod +x \"$CARGO_TARGET_DIR/release/vis-tui\"\n")))

;; Regression: the public `vis-agent tui` command fell through to the one-shot
;; prompt shortcut, so asking for the terminal client sent "tui" to a model.
(defdescribe
  tui-launcher-dispatch-test
  (it "builds the owning Rust checkout, runs help without Java and sends local launches through the engine"
      (let [root (.toFile (Files/createTempDirectory "vis-tui-launcher-test-"
                                                    (make-array FileAttribute 0)))
            home (doto (io/file root "home") .mkdirs)
            bin (doto (io/file root "bin") .mkdirs)
            source (doto (io/file home ".vis/install/src/apps/vis-tui-rs") .mkdirs)
            launcher (str (.getCanonicalPath (io/file "bin/vis-agent")))
            cargo-log (io/file root "cargo.log")
            env {"HOME" (str home) "VIS_HOME" (str (io/file home ".vis"))
                 "VIS_NO_AUTO_INSTALL" "1" "VIS_GATEWAY_URL" ""
                 "PATH" (str bin ":" (System/getenv "PATH"))}
            invoke (fn [& args]
                     (run-bash (into ["bash" "-c" "cd \"$1\"; shift; exec bash \"$@\"" "bash" (str root) launcher]
                                     args) env))]
        (try
          (spit (io/file home ".vis/install/src/deps.edn") "{}")
          (spit (io/file source "Cargo.toml") "")
          (stub-dev-tui! bin cargo-log)
          (write-executable! (io/file bin "clojure") "#!/bin/bash\necho unexpected-clojure; exit 1\n")
          (let [{:keys [exit output]} (invoke "tui" "--help")]
            (expect (zero? exit) output)
            (expect (= "tui<--help>" output))
            (expect (= [(.getPath source) "build" "--locked" "--release" "-p" "vis-tui"]
                       (str/split-lines (slurp cargo-log)))))
          (write-executable! (io/file bin "clojure")
                             (str "#!/bin/bash\n"
                                  "for arg in \"$@\"; do if [[ \"$arg\" == -Spath ]]; then printf src:resources; exit 0; fi; done\n"
                                  "printf '<%s>' \"$@\"\n"))
          (doseq [flag ["--debug" "--verbose" "-v"]]
            (let [{:keys [exit output]} (invoke flag "tui" "--continue")]
              (expect (zero? exit) output)
              (expect (str/includes? output
                                     (str "<-M:vis><gateway><tui><--><" (.getPath source)
                                          "/target/release/vis-tui><" flag "><--continue>")) output)
              (expect (str/includes? output (str "<-J-Duser.dir=" (.getPath root) ">")) output)
              ;; #479: the engine starts Vis again through this wrapper.
              (expect (str/includes? output (str "<-J-Dvis.agent.launcher=" launcher ">")) output)))
          (finally (delete-tree! root)))))
  (it
    "launches the native terminal through the matching engine gateway lease"
    (let [root
          (.toFile (Files/createTempDirectory "vis-native-tui-launcher-test-"
                                              (make-array FileAttribute 0)))

          bin
          (doto (io/file root "bin") .mkdirs)

          home
          (doto (io/file root "home") .mkdirs)

          launcher
          (io/file bin "vis-agent")]

      (try (io/copy (io/file "bin/vis-agent") launcher)
           (.setExecutable ^java.io.File launcher true)
           (write-executable! (io/file bin "vis-agent-native")
                              "#!/usr/bin/env bash\nprintf 'engine<%s>' \"$@\"\n")
           (write-executable! (io/file bin "vis-tui") "#!/usr/bin/env bash\nprintf '<%s>' \"$@\"\n")
           (let [{:keys [exit output]} (run-bash
                                         ["bash" (.getAbsolutePath launcher) "tui" "--continue"]
                                         {"HOME" (.getAbsolutePath home)
                                          "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))})]
             (expect (zero? exit) output)
             (expect (str/includes? output "engine<gateway>engine<tui>") output)
             (expect (str/includes? output
                                    (str "engine<" (.getCanonicalPath (io/file bin "vis-tui")) ">"))
                     output)
             (expect (str/includes? output "engine<--continue>") output))
           (doseq [[args extra-env] [[["--help"] {}] [["--version"] {}] [["--check-audio"] {}]
                                     [["--gateway" "gateway.example.com" "--continue"] {}]
                                     [["--continue"]
                                      {"VIS_GATEWAY_URL" "http://gateway.example.com:7890"}]]]
             (let [{:keys [exit output]}
                   (run-bash (into ["bash" (.getAbsolutePath launcher) "tui"] args)
                             (merge {"HOME" (.getAbsolutePath home)
                                     "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))}
                                    extra-env))]
               (expect (zero? exit) output)
               (expect (not (str/includes? output "engine<")) output)
               (expect (str/includes? output (str "<" (last args) ">")) output)))
           ;; Root gateway flags before `tui` reach the terminal client the same way.
           (let [{:keys [exit output]} (run-bash ["bash" (.getAbsolutePath launcher) "--gateway"
                                                  "gateway.example.com" "tui" "--continue"]
                                                 {"HOME" (.getAbsolutePath home)
                                                  "VIS_HOME" (.getAbsolutePath (io/file home
                                                                                        ".vis"))})]
             (expect (zero? exit) output)
             (expect (not (str/includes? output "engine<")) output)
             (expect (str/includes? output "<--gateway><gateway.example.com><--continue>") output))
           (finally (delete-tree! root))))))

(defdescribe
  jvm-launcher-override-test
  ;; Regression: `vis-agent tui --jvm` reached the terminal as an unknown flag.
  (it
    "selects JVM for one launch without changing the installed track or child arguments"
    (let [root
          (.toFile (Files/createTempDirectory "vis-jvm-override-" (make-array FileAttribute 0)))

          home
          (doto (io/file root "home") .mkdirs)

          bin
          (doto (io/file root "bin") .mkdirs)

          install
          (doto (io/file home ".vis/install") .mkdirs)

          source
          (doto (io/file install "src/apps/vis-tui-rs") .mkdirs)

          track-file
          (io/file install "track")

          launcher
          (io/file bin "vis-agent")

          env
          {"HOME" (.getAbsolutePath home)
           "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))
           "VIS_GATEWAY_URL" ""
           "VIS_NO_AUTO_INSTALL" "1"
           "PATH" (str (.getAbsolutePath bin) ":" (System/getenv "PATH"))}]

      (try
        (io/copy (io/file "bin/vis-agent") launcher)
        (spit (io/file install "src/deps.edn") "{}")
        (spit (io/file source "Cargo.toml") "")
        (stub-dev-tui! bin (io/file root "cargo.log"))
        (write-executable! (io/file bin "vis-agent-native")
                           "#!/usr/bin/env bash\nprintf 'native<%s>' \"$@\"\n")
        (write-executable! (io/file bin "vis-tui")
                           "#!/usr/bin/env bash\nprintf 'native-tui<%s>' \"$@\"\n")
        (write-executable!
          (io/file bin "clojure")
          (str
            "#!/usr/bin/env bash\n"
            "for arg in \"$@\"; do if [[ \"$arg\" == -Spath ]]; then printf src:resources; exit 0; fi; done\n"
            "printf '<%s>' \"$@\"\n"))
        (doseq [track
                ["release" "beta" "dev"]

                [args expected]
                [[["tui" "--jvm" "--continue"] "<-M:vis><gateway><tui><-->"]
                 [["--jvm" "tui" "--continue"] "<-M:vis><gateway><tui><-->"]
                 [["tui" "--jvm" "--gateway" "gateway.example.com" "--continue"]
                  "<--gateway><gateway.example.com><--continue>"]
                 [["--gateway" "gateway.example.com" "tui" "--jvm" "--continue"]
                  "<--gateway><gateway.example.com><--continue>"]
                 [["tui" "--jvm" "--help"] "<--help>"]
                 [["--jvm" "--version"] "<-M:vis><--version>"]
                 [["gateway" "start" "--jvm" "--port" "8080"]
                  "<-M:vis><gateway><start><--port><8080>"]
                 [["gateway" "--jvm" "start" "--host" "127.0.0.1"]
                  "<-M:vis><gateway><start><--host><127.0.0.1>"]
                 [["--jvm" "gateway" "start"] "<-M:vis><gateway><start>"]
                 [["gateway" "--jvm" "--help"] "<-M:vis><gateway><--help>"]
                 [["gateway" "start" "--jvm" "--help"] "<-M:vis><gateway><start><--help>"]
                 [["gateway" "status" "--jvm" "--db" "custom db"]
                  "<-M:vis><gateway><status><--db><custom db>"]]]

          (spit track-file (str track "\n"))
          (let [{:keys [exit output]} (run-bash (into ["bash" (.getAbsolutePath launcher)] args)
                                                env)]
            (expect (zero? exit) output)
            (expect (str/includes? (str/replace output #"(?:native-)?tui<" "<")
                                   (str/replace expected "tui<" "<")) output)
            (expect (not (str/includes? output "<--jvm>")) output)
            (expect (not (str/includes? output "native<")) output)
            (expect (= (str track "\n") (slurp track-file)))))
        (spit track-file "release\n")
        (doseq [args [["--" "--jvm"] ["python" "uv" "run" "python" "--jvm"]]]
          (let [{:keys [exit output]} (run-bash (into ["bash" (.getAbsolutePath launcher)] args)
                                                env)]
            (expect (zero? exit) output)
            (expect (str/includes? output "native<--jvm>") output)))
        (delete-tree! (io/file install "src"))
        (doseq [args [["tui" "--jvm"] ["gateway" "start" "--jvm"]]]
          (let [{:keys [exit output]} (run-bash (into ["bash" (.getAbsolutePath launcher)] args)
                                                env)]
            (expect (not (zero? exit)) output)
            (expect (str/includes? output "vis-agent update --track dev") output)
            (expect (= "release\n" (slurp track-file)))))
        (finally (delete-tree! root))))))

;; `vis-agent web` serves the Companion's static build. Releases ship it; a source
;; checkout builds it only when it is missing or older than its sources.
(defdescribe
  source-web-app-test
  (it
    "builds the source web app only when missing or stale and points the engine at it"
    (let [root
          (.toFile (Files/createTempDirectory "vis-source-web-" (make-array FileAttribute 0)))

          home
          (doto (io/file root "home") .mkdirs)

          bin
          (doto (io/file root "bin") .mkdirs)

          source
          (doto (io/file home ".vis/install/src") .mkdirs)

          companion
          (io/file source "apps/vis-companion")

          index
          (io/file companion "dist-web/index.html")

          npm-log
          (io/file root "npm-calls")

          launcher
          (io/file bin "vis-agent")

          env
          {"HOME" (.getAbsolutePath home)
           "VIS_HOME" (.getAbsolutePath (io/file home ".vis"))
           "VIS_GATEWAY_URL" ""
           "VIS_NO_AUTO_INSTALL" "1"
           "VIS_TEST_NPM_CALLS" (.getAbsolutePath npm-log)
           "PATH" (str (.getAbsolutePath bin) ":" (System/getenv "PATH"))}

          launch!
          (fn [args extra-env]
            (run-bash (into ["bash" (.getAbsolutePath launcher)] args) (merge env extra-env)))

          served
          (fn [output]
            (some->> (re-find #"web=(\S+)" output)
                     second
                     io/file
                     .getCanonicalPath))

          npm-calls
          (fn []
            (if (.exists npm-log) (str/split-lines (slurp npm-log)) []))

          now
          (System/currentTimeMillis)]

      (try
        (io/copy (io/file "bin/vis-agent") launcher)
        (spit (io/file source "deps.edn") "{}")
        (io/make-parents (io/file companion "src/main.ts"))
        (doseq [path ["package.json" "package-lock.json" "src/main.ts"]]
          (spit (io/file companion path) "{}"))
        (doseq [path ["package.json" "package-lock.json" "src/main.ts" "src"]]
          (.setLastModified (io/file companion path) (- now 60000)))
        (write-executable!
          (io/file bin "clojure")
          (str
            "#!/usr/bin/env bash\n"
            "for arg in \"$@\"; do if [[ \"$arg\" == -Spath ]]; then printf src:resources; exit 0; fi; done\n"
            "printf '<%s>' \"$@\"\nprintf ' web=%s\\n' \"${VIS_WEB_DIR:-}\"\n"))
        (write-executable! (io/file bin "node") "#!/usr/bin/env bash\nexit 0\n")
        (write-executable!
          (io/file bin "npm")
          (str
            "#!/usr/bin/env bash\nprintf '%s\\n' \"$*\" >> \"$VIS_TEST_NPM_CALLS\"\n"
            "printf 'npm warn noise audit=%s fund=%s notifier=%s level=%s\\n' \"${NPM_CONFIG_AUDIT:-}\" "
            "\"${NPM_CONFIG_FUND:-}\" \"${NPM_CONFIG_UPDATE_NOTIFIER:-}\" \"${NPM_CONFIG_LOGLEVEL:-}\"\n"
            "case \"$*\" in\n"
            "  ci) mkdir -p node_modules && : > node_modules/.package-lock.json ;;\n"
            "  'run build:web') [[ ${VIS_TEST_NPM_FAIL:-0} != 1 ]] || { echo 'npm error the build broke' >&2; exit 1; }\n"
            "    mkdir -p dist-web && printf built > dist-web/index.html ;;\nesac\n"))
        ;; Before the first build every other command still names the build folder,
        ;; so a gateway it starts serves the build once `vis-agent web` makes it.
        (let [{:keys [exit output]} (launch! ["--version" "--jvm"] {})]
          (expect (zero? exit) output)
          (expect (not (.exists index)) output)
          (expect (= (.getCanonicalPath (.getParentFile index)) (served output)) output)
          (expect (= [] (npm-calls)) output))
        ;; Missing: install dependencies, build, then hand the build to the engine.
        (let [{:keys [exit output]} (launch! ["web" "--no-open" "--jvm"] {})]
          (expect (zero? exit) output)
          (expect (str/includes? output "<-M:vis><web><--no-open>") output)
          (expect (= (.getCanonicalPath (.getParentFile index)) (served output)) output)
          (expect (= ["ci" "run build:web"] (npm-calls)))
          ;; Regression for #386: npm writes only to the build log, without audit,
          ;; funding or update notices.
          (expect (not (str/includes? output "npm warn")) output)
          (expect (str/includes?
                    (slurp (io/file home ".vis/logs/web-build.log"))
                    "npm warn noise audit=false fund=false notifier=false level=error")))
        ;; Current: serve the existing build without running npm.
        (.setLastModified index (+ now 60000))
        (let [{:keys [exit output]} (launch! ["web" "--jvm"] {})]
          (expect (zero? exit) output)
          (expect (= (.getCanonicalPath (.getParentFile index)) (served output)) output)
          (expect (= ["ci" "run build:web"] (npm-calls))))
        ;; Stale: rebuild with the dependencies already installed.
        (.setLastModified (io/file companion "src/main.ts") (+ now 120000))
        (let [{:keys [exit output]} (launch! ["web" "--jvm"] {})]
          (expect (zero? exit) output)
          (expect (= ["ci" "run build:web" "run build:web"] (npm-calls))))
        ;; Help, other commands, another gateway and an explicit directory never build.
        (doseq [[args extra-env expected]
                [[["web" "--help" "--jvm"] {} "<-M:vis><web><--help>"]
                 [["--version" "--jvm"] {} "<-M:vis><--version>"]
                 [["web" "--gateway" "gateway.example.com" "--jvm"] {}
                  "<-M:vis><web><--gateway><gateway.example.com>"]
                 [["web" "--jvm"] {"VIS_GATEWAY_URL" "http://gateway.example.com:7890"}
                  "<-M:vis><web> web="]
                 [["web" "--jvm"] {"VIS_WEB_DIR" "/srv/vis-web"} "<-M:vis><web> web=/srv/vis-web"]]]
          (let [{:keys [exit output]} (launch! args extra-env)]
            (expect (zero? exit) output)
            (expect (str/includes? output expected) output)
            (expect (= 3 (count (npm-calls))) output)))
        (let [{:keys [output]} (launch! ["--version" "--jvm"] {})]
          (expect (= (.getCanonicalPath (.getParentFile index)) (served output)) output))
        ;; A failed build opens nothing.
        (let [{:keys [exit output]} (launch! ["web" "--jvm"] {"VIS_TEST_NPM_FAIL" "1"})]
          (expect (not (zero? exit)) output)
          (expect (str/includes? output "the web app build failed") output)
          ;; Only a failure shows the end of the build log and where the full log is.
          (expect (str/includes? output "npm error the build broke") output)
          (expect (str/includes? output "Full log: ~/.vis/logs/web-build.log") output)
          (expect (not (str/includes? output "<-M:vis>")) output))
        (finally (delete-tree! root))))))

;; Regression: source launches accepted old Java and coupled users to the native-build pin.
(defdescribe
  java-runtime-selection-test
  (it
    "validates the selected Java version without a vendor restriction or installer"
    (let [dir
          (.toFile (Files/createTempDirectory "vis-java-test-" (make-array FileAttribute 0)))

          java
          (io/file dir "java")

          body
          (re-find #"(?ms)^ensure_java_runtime\(\) \{.*?^\}\n" (slurp "bin/vis-agent"))]

      (try
        (doseq [[version status]
                [["24" 1] ["25" 0] ["26" 0] ["unknown" 1]]

                vendor
                ["Temurin" "GraalVM CE 25.3.4.1"]

                selector
                [:command :home :path :missing-command :missing-home]]

          (write-executable! java
                             (str "#!/bin/sh\nprintf '    java.specification.version = "
                                  version
                                  "\n    java.vendor.version = "
                                  vendor
                                  "\n' >&2\n"))
          (let [selected
                (case selector
                  :command
                  {"JAVA_CMD" (.getPath java) "JAVA_HOME" "/missing-jdk"}

                  :home
                  {"JAVA_HOME" (.getPath dir)}

                  :missing-command
                  {"JAVA_CMD" "/missing-java"}

                  :missing-home
                  {"JAVA_HOME" "/missing-jdk"}

                  {})

                ;; JAVA_HOME points to a JDK root, not its bin directory.
                _
                (do (.mkdirs (io/file dir "bin"))
                    (io/copy java (io/file dir "bin/java"))
                    (.setExecutable (io/file dir "bin/java") true))

                expected
                (if (#{:missing-command :missing-home} selector) 1 status)

                {:keys [exit output]}
                (run-bash
                  ["bash" "-c"
                   (str "warn() { :; }; "
                        body
                        "ensure_java_runtime; status=$?; printf '%s' \"$JAVA_CMD\"; exit $status")]
                  (merge {"JAVA_CMD" ""
                          "JAVA_HOME" ""
                          "SDKMAN_CANDIDATES_DIR" "/missing-sdkman"
                          "PATH" (str (.getPath dir) ":" (System/getenv "PATH"))}
                         selected))]

            (expect (= expected exit) (str selector " " version " " vendor " " output))
            (when (zero? expected)
              (expect (= (.getPath (if (= :home selector) (io/file dir "bin/java") java))
                         output)))))
        (finally (delete-tree! dir)))))
  (it "finds the SDKMAN JDK when the PATH java is the macOS stub"
      (let [dir
            (.toFile (Files/createTempDirectory "vis-java-test-" (make-array FileAttribute 0)))

            sdk-java
            (io/file dir "sdkman/java/current/bin/java")

            body
            (re-find #"(?ms)^ensure_java_runtime\(\) \{.*?^\}\n" (slurp "bin/vis-agent"))]

        (try (write-executable! (io/file dir "java")
                                "#!/bin/sh\necho 'Unable to locate a Java Runtime.' >&2\nexit 1\n")
             (.mkdirs (.getParentFile sdk-java))
             (write-executable! sdk-java
                                "#!/bin/sh\nprintf '    java.specification.version = 25\\n' >&2\n")
             (let [{:keys [exit output]}
                   (run-bash
                     ["bash" "-c"
                      (str
                        "warn() { :; }; "
                        body
                        "ensure_java_runtime; status=$?; printf '%s' \"$JAVA_CMD\"; exit $status")]
                     {"JAVA_CMD" ""
                      "JAVA_HOME" ""
                      "SDKMAN_CANDIDATES_DIR" (.getPath (io/file dir "sdkman"))
                      "PATH" (str (.getPath dir) ":" (System/getenv "PATH"))})]
               (expect (= 0 exit) output)
               (expect (= (.getPath sdk-java) output)))
             (finally (delete-tree! dir))))))

;; Regression: launcher overwrote the operator's pip certificate configuration.
(defdescribe pip-certificate-selection-test
             (it "leaves pip's explicit CA selection to pip and the runtime"
                 (let [body
                       (re-find #"(?ms)^export_system_ca_bundle\(\) \{.*?^\}\n"
                                (slurp "bin/vis-agent"))

                       {:keys [exit output]}
                       (run-bash ["bash" "-c"
                                  (str body
                                       "\nexport PIP_CERT=/custom.pem\n"
                                       "export_system_ca_bundle /host.pem\n"
                                       "printf '%s' \"$PIP_CERT\"\n")]
                                 {})]

                   (expect (= 0 exit))
                   (expect (= "/custom.pem" output)))))

(defdescribe
  native-tui-terminal-query-test
  (it
    "preserves partial cursor queries across PTY resize boundaries"
    (let
      [{:keys [exit output]}
       (run-bash
         ["python3" "-c"
          (str/join
            "\n"
            ["import runpy, tempfile" "from contextlib import ExitStack"
             "from unittest.mock import patch"
             "m = runpy.run_path('test-native/com/blockether/vis/fixtures/tui_resize.py')"
             "esc = bytes([27]); move = esc + b'[999;999H'" "class Finished(Exception): pass"
             "for split in range(len(move)):" "    replies = []" "    def capture(fd, data):"
             "        replies.append(data)" "        raise Finished()"
             "    chunks = [esc + b'[24;80H' + move[:split], move[split:] + esc + b'[6n']"
             "    with tempfile.TemporaryDirectory() as home, ExitStack() as stack:"
             "        mocks = {'pty.fork': {'return_value': (123, 9)}, 'fcntl.ioctl': {}, 'select.select': {'return_value': ([9], [], [])}, 'os.read': {'side_effect': chunks}, 'os.write': {'side_effect': capture}, 'os.close': {}, 'os.kill': {}, 'os.waitpid': {}}"
             "        for target, options in mocks.items(): stack.enter_context(patch(target, **options))"
             "        try: m['check_resize']('unused', home, 'unused')"
             "        except Finished: pass"
             "        else: raise AssertionError('fixture did not answer the cursor query')"
             "    assert replies == [esc + b'[45;120R'], (split, replies)"
             "print('Cursor reports preserve all fragmented resize boundaries')"])]
         {})]
      (expect (zero? exit) output))))

(defdescribe
  npm-cache-cleanup-test
  (it
    "deletes only oversized or week-old npm caches and tolerates concurrent eviction"
    (let
      [workflow
       (slurp ".github/workflows/npm-cache-cleanup.yml")

       script
       (-> workflow
           (str/split #"          script: \|\n" 2)
           second
           (str/replace #"(?m)^            " ""))

       fixture
       "const assert = require('node:assert/strict');\nconst now = Date.now();\nconst recent = new Date(now).toISOString();\nconst old = new Date(now - 8 * 86400000).toISOString();\nconst cache = (id, key, created_at, size_in_bytes) => ({id, key, created_at, size_in_bytes});\nconst npm = 'node-cache-macOS-arm64-npm-lock';\nconst rows = [cache(1, npm, recent, 2 ** 31), cache(2, npm, old, 100),\n  cache(3, npm, recent, 100), cache(4, 'deps-macOS-lock', old, 2 ** 31),\n  cache(5, 'node-cache-Linux-x64-yarn-lock', old, 2 ** 31),\n  cache(6, npm, recent, 2 ** 30), cache(7, npm, 'unknown', 100),\n  cache(8, npm, old, 100)];\nconst deleted = [];\nconst context = {repo: {owner: 'example', repo: 'project'}};\nconst core = {info: () => {}};\nconst github = {\n  paginate: async (method, params) => {\n    assert.equal(method, 'list-caches');\n    assert.deepEqual(params, {...context.repo, per_page: 100});\n    return rows;\n  },\n  rest: {actions: {getActionsCacheList: 'list-caches', deleteActionsCacheById: async params => {\n    assert.deepEqual(params, {...context.repo, cache_id: params.cache_id});\n    deleted.push(params.cache_id);\n    if (params.cache_id === 8) throw Object.assign(new Error('removed concurrently'), {status: 404});\n  }}}\n};\n"

       {:keys [exit output]}
       (run-bash ["node" "-e"
                  (str fixture
                       "(async () => {\n"
                       script
                       "\n})().then(() => assert.deepEqual(deleted, [1, 2, 8]));")]
                 ;; The launching shell can set NODE_OPTIONS to a missing preload.
                 {"NODE_OPTIONS" ""})]

      (expect (zero? exit) output))))

(defdescribe
  ci-ubuntu-package-sources-test
  (it
    "uses only Ubuntu package sources and stops before installation if their refresh fails"
    ;; Main CI was blocked by a hash mismatch in an unrelated Chrome repository.
    (let
      [workflow
       (slurp ".github/workflows/ci.yml")

       script
       (-> (second (re-find
                     #"(?s)- name: Install bubblewrap.*?        run: \|\n((?:          [^\n]*\n)+)"
                     workflow))
           (str/replace #"(?m)^          " ""))

       options
       "-o Dir::Etc::sourcelist=/etc/apt/sources.list.d/ubuntu.sources -o Dir::Etc::sourceparts=-"

       mocks
       (str
         "sudo() {\n"
         "  printf 'sudo %s\\n' \"$*\"\n" "  if [[ \"$1\" == apt-get ]]; then\n"
         "    [[ \" $* \" == *' Dir::Etc::sourcelist=/etc/apt/sources.list.d/ubuntu.sources '* && \" $* \" == *' Dir::Etc::sourceparts=- '* ]] || return 101\n"
         "    if [[ \"${FAIL_UBUNTU_UPDATE}\" == 1 && \"$*\" == *' update' ]]; then return 42; fi\n"
         "  fi\n  return 0\n}\n" "bwrap() { printf 'bwrap %s\\n' \"$*\"; }\n")]

      (doseq [fail-update ["0" "1"]]
        (let [{:keys [exit output]} (run-bash ["bash" "-e" "-c" (str mocks script)]
                                              {"FAIL_UBUNTU_UPDATE" fail-update})
              expected (cond-> [(str "sudo apt-get " options " update")]
                         (= "0" fail-update)
                         (into [(str "sudo apt-get " options " install -y bubblewrap passt")
                                "sudo sysctl -w kernel.apparmor_restrict_unprivileged_userns=0"
                                "sudo sysctl -w kernel.unprivileged_userns_clone=1"
                                "bwrap --unshare-all --ro-bind / / /bin/true"]))]

          (expect (= (if (= "0" fail-update) 0 42) exit) output)
          (expect (= expected (str/split-lines output)) output))))))

(defn- run-draft-release-action
  [release-json view-exit]
  (let [dir
        (.toFile (Files/createTempDirectory "vis-draft-release-" (make-array FileAttribute 0)))

        output-file
        (io/file dir "outputs")

        script
        (-> (slurp ".github/actions/require-draft-release/action.yml")
            (str/split #"      run: \|\n" 2)
            second
            (str/replace #"(?m)^        " ""))]

    (try
      (write-executable!
        (io/file dir "gh")
        (str
          "#!/usr/bin/env python3\n"
          "import os, sys\n" "args = sys.argv[1:]\n"
          "url = 'https://api.github.com/repos/example/project/releases/42'\n"
          "if args == ['release', 'view', 'v9.8.7', '--repo', 'example/project', '--json', 'apiUrl', '--template', '{{.apiUrl}}']:\n"
          "    if os.environ['FIXTURE_VIEW_EXIT'] != '0': sys.exit(1)\n" "    print(url)\n"
          "elif args == ['api', url]:\n" "    print(os.environ['FIXTURE_RELEASE'])\n"
          "else:\n"
          "    sys.exit('Draft releases require lookup by ID, not the published-tag endpoint')\n"))
      (let [result
            (run-bash ["bash" "-c" script]
                      {"PATH" (str (.getPath dir) ":" (System/getenv "PATH"))
                       "GITHUB_REPOSITORY" "example/project"
                       "RELEASE_TAG" "v9.8.7"
                       "RUNNER_TEMP" (.getPath dir)
                       "GITHUB_OUTPUT" (.getPath output-file)
                       "FIXTURE_VIEW_EXIT" view-exit
                       "FIXTURE_RELEASE" release-json})

            metadata-path
            (when (.exists output-file)
              (second (re-find #"(?m)^metadata=(.+)$" (slurp output-file))))]

        (assoc result :metadata (when metadata-path (str/trim (slurp metadata-path)))))
      (finally (delete-tree! dir)))))

(defdescribe
  draft-release-lookup-test
  ;; The complete release stopped because GitHub's published-tag endpoint hides drafts.
  (it "resolves draft metadata by release ID and exposes it to the complete-asset gate"
      (let [metadata
            "{\"tag_name\":\"v9.8.7\",\"draft\":true,\"assets\":[]}"

            result
            (run-draft-release-action metadata 0)]

        (expect (zero? (:exit result)) (:output result))
        (expect (= metadata (:metadata result)))))
  (it "refuses published, mismatched, malformed or unavailable releases without output metadata"
      (doseq [[metadata view-exit] [["{\"tag_name\":\"v9.8.7\",\"draft\":false}" 0]
                                    ["{\"tag_name\":\"v9.8.6\",\"draft\":true}" 0]
                                    ["{\"tag_name\":\"v9.8.7\",\"draft\":\"true\"}" 0]
                                    ["invalid JSON" 0]
                                    ["{\"tag_name\":\"v9.8.7\",\"draft\":true}" 1]]]
        (let [result (run-draft-release-action metadata view-exit)]
          (expect (pos? (:exit result)) metadata)
          (expect (nil? (:metadata result)))))))

(defn- sdk-checkout!
  "A three-commit checkout with VIS_VERSION 1.4.9, SDK sources and this repository's
   `bin/sdk-version`, which numbers the SDK of the checkout that holds it."
  []
  (let [dir (.toFile (Files/createTempDirectory "vis-sdk-version-" (make-array FileAttribute 0)))]
    (write-executable! (doto (io/file dir "bin" "sdk-version") io/make-parents)
                       (slurp "bin/sdk-version"))
    (spit (io/file dir "VIS_VERSION") "1.4.9\n")
    (spit (io/file dir "deps.edn") "{:deps {}}\n")
    (spit (doto (io/file dir "packages" "vis-contract" "resources" "vis-contract" "gateway.json")
            io/make-parents)
          "{}\n")
    (git! dir "init" "--quiet" "--initial-branch=main")
    (doseq [n (range 3)]
      (spit (io/file dir "notes.txt") (str n "\n"))
      (git! dir "add" ".")
      (git! dir
            "-c" "user.name=Vis Test"
            "-c" "user.email=vis@example.com"
            "commit" "--quiet"
            "-m" (str "change " n)))
    dir))

(defn- run-sdk-version
  "Run the `bin/sdk-version` of `dir` with `args`; stderr is merged into :output."
  [dir & args]
  (run-bash (into ["bash" (.getAbsolutePath (io/file dir "bin" "sdk-version"))] args) {}))

;; #312: betas reported VIS_VERSION for their bundled SDK, while PyPI had an older SDK
;; under that version. Every published build now bundles an SDK version that PyPI has.
(defdescribe
  sdk-version-test
  (it "names VIS_VERSION for a release and the commit's dev release for other builds"
      (let [dir (sdk-checkout!)]
        (try (expect (= {:exit 0 :output "1.4.9\n"} (run-sdk-version dir "release")))
             (doseq [track [[] ["beta"] ["dev"] ["dry-run"]]]
               (expect (= {:exit 0 :output "1.4.10.dev3\n"} (apply run-sdk-version dir track))
                       (pr-str track)))
             (expect (= 2 (:exit (run-sdk-version dir "nightly"))))
             (finally (delete-tree! dir)))))
  (it "marks uncommitted SDK sources and ignores other changes"
      (let [dir (sdk-checkout!)]
        (try (spit (io/file dir "notes.txt") "edited\n")
             (spit (io/file dir "scratch.txt") "untracked\n")
             (expect (= "1.4.10.dev3\n" (:output (run-sdk-version dir "beta"))))
             (spit (io/file dir "packages" "vis-contract" "resources" "vis-contract" "added.json")
                   "{}\n")
             (expect (= "1.4.10.dev3+dirty\n" (:output (run-sdk-version dir "beta"))))
             (expect (= "1.4.9+dirty\n" (:output (run-sdk-version dir "release"))))
             (finally (delete-tree! dir)))))
  (it
    "refuses a beta without full history and reports dev for other builds"
    (let [dir
          (sdk-checkout!)

          clones
          (.toFile (Files/createTempDirectory "vis-sdk-shallow-" (make-array FileAttribute 0)))

          shallow
          (io/file clones "checkout")

          ;; A tree copied into another repository must not number itself by that history.
          copied
          (io/file dir "vendor" "vis")]

      (try (git! clones
                 "clone"
                 "--quiet"
                 "--depth"
                 "1"
                 (str "file://" (.getAbsolutePath dir))
                 "checkout")
           (let [{:keys [exit output]} (run-sdk-version shallow "beta")]
             (expect (= 1 exit) output)
             (expect (str/includes? output "full git history") output))
           (expect (= "dev\n" (:output (run-sdk-version shallow "dev"))))
           (expect (= "1.4.9\n" (:output (run-sdk-version shallow "release"))))
           (write-executable! (doto (io/file copied "bin" "sdk-version") io/make-parents)
                              (slurp "bin/sdk-version"))
           (spit (io/file copied "VIS_VERSION") "1.4.9\n")
           (expect (= {:exit 0 :output "dev\n"} (run-sdk-version copied "dev")))
           (expect (= 1 (:exit (run-sdk-version copied "beta"))))
           (expect (= "1.4.9\n" (:output (run-sdk-version copied "release"))))
           (spit (io/file copied "VIS_VERSION") "1.4\n")
           (expect (= 1 (:exit (run-sdk-version copied "release"))))
           (finally (delete-tree! dir) (delete-tree! clones)))))
  (it
    "publishes exactly the SDK version that the tagged source bundles"
    (let [dir
          (sdk-checkout!)

          outputs
          (io/file dir "outputs")

          script
          (workflow-job-script ".github/workflows/python-publish.yml" "source")

          beta
          (str "beta-" (apply str (repeat 40 "a")))

          derive!
          (fn [env]
            (spit outputs "")
            (let [{:keys [exit output]} (run-bash ["bash" "-c" (str "cd \"$CHECKOUT\"\n" script)]
                                                  (merge {"CHECKOUT" (.getAbsolutePath dir)
                                                          "GITHUB_OUTPUT" (.getAbsolutePath outputs)
                                                          "RELEASE_TAG" ""
                                                          "EXPECTED_VERSION" ""}
                                                         env))]
              {:exit exit :output output :outputs (slurp outputs)}))]

      (try (let [head
                 (git! dir "rev-parse" "HEAD")

                 published
                 (fn [version]
                   (str "ref=" head "\nversion=" version "\n"))]

             (expect (not (str/blank? script)))
             (expect (= (published "1.4.10.dev3") (:outputs (derive! {"RELEASE_TAG" beta}))))
             (expect (= (published "1.4.9") (:outputs (derive! {}))))
             (expect (= (published "1.4.9")
                        (:outputs (derive! {"RELEASE_TAG" "v1.4.9" "EXPECTED_VERSION" "1.4.9"}))))
             ;; A manual gate for another version, or a malformed beta tag, stops the run.
             (expect (= {:exit 1 :outputs ""}
                        (select-keys (derive! {"RELEASE_TAG" beta "EXPECTED_VERSION" "1.4.9"})
                                     [:exit :outputs])))
             (expect (= 1 (:exit (derive! {"RELEASE_TAG" "beta-main"}))))
             ;; PyPI refuses local labels, so uncommitted SDK sources never publish.
             (spit (io/file dir "deps.edn") "changed\n")
             (expect (= {:exit 1 :outputs ""}
                        (select-keys (derive! {"RELEASE_TAG" beta}) [:exit :outputs]))))
           (finally (delete-tree! dir)))))
  (it "builds a beta under its dev release and a push build under VIS_VERSION"
      (let [step
            (->> (get-in (yaml/load (slurp ".github/workflows/python-packages.yml"))
                         ["jobs" "distribution" "steps"])
                 (filter #(= "Set the package version" (get % "name")))
                 first)

            dir
            (.toFile (Files/createTempDirectory "vis-sdk-pyproject-" (make-array FileAttribute 0)))

            pyproject
            (io/file dir "sdk" "pyproject.toml")

            python
            (io/file dir "bin" "python")]

        (try (io/make-parents pyproject)
             (spit pyproject (slurp (io/resource "vis-sdk/project.toml")))
             (write-executable! (doto (io/file dir "bin/sdk-source") io/make-parents)
                                "#!/bin/sh\nprintf '%s\\n' \"$PWD/sdk\"\n")
             ;; The step runs under the `python` of setup-python.
             (write-executable! (doto python io/make-parents) "#!/bin/sh\nexec python3 \"$@\"\n")
             ;; The step runs in every build: a push build has no input version.
             (expect (nil? (get step "if")))
             (spit (io/file dir "VIS_VERSION") "0.2.30\n")
             (doseq [[input expected] [["0.2.31.dev7292" "0.2.31.dev7292"] ["" "0.2.30"]]]
               (let [{:keys [exit output]}
                     (run-bash ["bash" "-c" (str "cd \"$CHECKOUT\"\n" (get step "run"))]
                               {"CHECKOUT" (.getAbsolutePath dir)
                                "SDK_VERSION" input
                                "PATH"
                                (str (.getParent python) File/pathSeparator (System/getenv "PATH"))})]
                 (expect (= 0 exit) output))
               (expect (= [(str "version = \"" expected "\"")]
                          (filter #(str/starts-with? % "version = ")
                                  (str/split-lines (slurp pyproject))))))
             (finally (delete-tree! dir)))))
  (it "dispatches the trusted publisher for each published beta, apart from its installers"
      (let [jobs
            (get (yaml/load (slurp ".github/workflows/beta-native.yml")) "jobs")

            {:keys [exit output calls]}
            (run-beta-job "sdk" {} {})]

        (expect (= 0 exit) output)
        (expect
          (= (str
               "workflow run python-publish.yml --repo example/vis --ref main -f release_tag=beta-"
               (apply str (repeat 40 "a"))
               "\n")
             calls))
        (expect (= ["pick" "publish"] (get-in jobs ["sdk" "needs"])))
        (expect (= "needs.publish.outputs.published == 'true'" (get-in jobs ["sdk" "if"])))
        (expect (= {"actions" "write"} (get-in jobs ["sdk" "permissions"])))
        ;; A failed dispatch never keeps installers from the published beta.
        (expect (not-any? #{"sdk"} (get-in jobs ["index" "needs"]))))))

(defdescribe
  python-interpreter-selection-test
  ;; Hosted macOS legs were most of the Python SDK runner time, and every main push ran
  ;; them even when no SDK input had changed since they last passed.
  (it
    "hashes only the paths that the Python SDK build and its installed tests read"
    (let [script
          (some #(when (= "inputs" (get % "id")) (get % "run"))
                (get-in (yaml/load (slurp ".github/workflows/python-packages.yml"))
                        ["jobs" "interpreters" "steps"]))

          root
          (.toFile (Files/createTempDirectory "vis-python-inputs-" (make-array FileAttribute 0)))

          repo
          (io/file root "repo")

          outputs
          (io/file root "outputs")

          inputs
          ["bin/sdk-source" "resources/vis-docs/index.md"
           "test/resources/mcp/fake_mcp_server.py" "bin/stage-release-bundle" "README.md"
           "VIS_VERSION" ".github/workflows/python-packages.yml" "src/com/blockether/vis/core.clj"
           "deps.edn" ".graalvm-version"]

          unrelated
          ["apps/vis-companion/src/App.tsx" "test/com/blockether/vis/core_test.clj"
           ".github/workflows/ci.yml"]

          commit!
          (fn [paths]
            (doseq [path paths]
              (io/make-parents (io/file repo path))
              (spit (io/file repo path) (str path " " (System/nanoTime) "\n")))
            (git! repo "add" "--all")
            (git! repo
                  "-c" "user.name=Vis Test"
                  "-c" "user.email=vis@example.com"
                  "commit" "--quiet"
                  "-m" "change"))

          tree
          (fn []
            (spit outputs "")
            (let [{:keys [exit output]}
                  (run-bash ["bash" "-c" (str "cd \"$TEST_REPO\"\n" script)]
                            {"TEST_REPO" (.getAbsolutePath ^File repo)
                             "GITHUB_OUTPUT" (.getAbsolutePath ^File outputs)})

                  key
                  (str/trim (slurp outputs))]

              (expect (zero? (long exit)) output)
              (expect (re-matches #"key=python-sdk-verified-\d{4}-\d{2}-\d{2}-[0-9a-f]{40,64}" key)
                      key)
              ;; The UTC day renews the key daily; the last part identifies the inputs.
              (last (str/split key #"-"))))]

      (try (.mkdirs repo)
           (git! repo "init" "--quiet" "--initial-branch=main")
           (commit! (concat inputs unrelated))
           (let [initial (tree)]
             (doseq [path unrelated]
               (commit! [path])
               (expect (= initial (tree)) path))
             (reduce (fn [previous path]
                       (commit! [path])
                       (let [current (tree)]
                         (expect (not= previous current) path)
                         current))
                     initial
                     inputs))
           (finally (delete-tree! root)))))
  (it
    "keeps one leg only for main pushes whose inputs already passed every interpreter"
    (let [workflow
          (yaml/load (slurp ".github/workflows/python-packages.yml"))

          script
          (some #(when (= "select" (get % "id")) (get % "run"))
                (get-in workflow ["jobs" "interpreters" "steps"]))

          matrix
          (get-in workflow ["jobs" "distribution" "strategy" "matrix"])

          legs
          (fn [exclude]
            (for [os
                  (get matrix "os")

                  python
                  (get matrix "python")

                  :let [leg
                        {"os" os "python" python}]
                  :when (not-any? #(= % (select-keys leg (keys %))) exclude)]

              leg))

          sha
          (apply str (repeat 40 "a"))]

      (expect (= 6 (count (legs []))))
      (doseq [[overrides reduced? record?]
              [[{} true false] [{"VERIFIED" "false"} false true]
               ;; The cache service returned no answer.
               [{"VERIFIED" ""} false true] [{"REF" "refs/tags/v1.2.3"} false false]
               [{"REF" "refs/tags/v1.2.3" "VERIFIED" "false"} false false]
               [{"EVENT" "workflow_run" "INPUT_REF" sha} false false]
               [{"EVENT" "workflow_run" "INPUT_REF" sha "VERIFIED" "false"} false true]
               [{"EVENT" "workflow_dispatch"} false false] [{"INPUT_REF" sha} false false]
               [{"EVENT" "pull_request" "REF" "refs/pull/1/merge"} false false]
               ;; A fork's code never runs on the local Mac.
               [{"EVENT" "pull_request" "REF" "refs/pull/1/merge" "FORK" "true"} false false]]]
        (let [dir (.toFile (Files/createTempDirectory "vis-python-select-"
                                                      (make-array FileAttribute 0)))
              outputs (io/file dir "outputs")]

          (try (spit outputs "")
               (let [{:keys [exit output]} (run-bash ["bash" "-c" script]
                                                     (merge {"EVENT" "push"
                                                             "REF" "refs/heads/main"
                                                             "INPUT_REF" ""
                                                             "VERIFIED" "true"
                                                             "GITHUB_OUTPUT" (.getAbsolutePath
                                                                               outputs)}
                                                            overrides))
                     selected
                     (into {} (map #(vec (str/split % #"=" 2))) (str/split-lines (slurp outputs)))]

                 (expect (zero? (long exit)) output)
                 (expect (= (if reduced? [{"os" "ubuntu-latest" "python" "3.12"}] (legs []))
                            (legs (yaml/load (get selected "exclude"))))
                         (pr-str overrides))
                 (expect (= (str record?) (get selected "record")) (pr-str overrides))
                 (expect (= (if (= "true" (get overrides "FORK"))
                              "macos-26"
                              ["self-hosted" "macOS" "ARM64" "vis-macos-arm64"])
                            (yaml/load (get selected "mac")))
                         (pr-str overrides)))
               (finally (delete-tree! dir))))))))

(defdescribe
  python-existing-publication-test
  (it
    "only accepts an identical complete PyPI release or a confirmed missing version"
    (let [publisher
          (slurp ".github/workflows/python-publish.yml")

          source
          (some->> (re-find #"(?s)python - <<'PY'\n(.*?)          PY" publisher)
                   second
                   str/split-lines
                   (map #(str/replace-first % #"^          " ""))
                   (str/join "\n"))]

      (expect (some? source) "the workflow must check existing distribution hashes")
      (when source
        (doseq [scenario ["missing" "matching" "different" "partial" "extra" "duplicate"
                          "wrong-version" "bad-json" "wrong-shape" "unavailable" "offline"
                          "extra-local"]]
          (let
            [{:keys [exit output]}
             (run-bash
               ["python3" "-c"
                (str/join
                  "\n"
                  ["import hashlib, io, json, os, tempfile" "from pathlib import Path"
                   "from unittest.mock import patch" "from urllib.error import HTTPError, URLError"
                   "" "case = os.environ['FIXTURE_CASE']" "check = os.environ['PUBLICATION_CHECK']"
                   "with tempfile.TemporaryDirectory() as directory:" "    os.chdir(directory)"
                   "    Path('dist').mkdir()"
                   "    for name in ('vis_agent-9.8.7-py3-none-any.whl', 'vis_agent-9.8.7.tar.gz'):"
                   "        Path('dist', name).write_bytes(name.encode())"
                   "    files = [{'filename': path.name, 'digests': {'sha256': hashlib.sha256(path.read_bytes()).hexdigest()}}"
                   "             for path in sorted(Path('dist').iterdir())]"
                   "    metadata = {'info': {'version': '9.8.7'}, 'urls': files}"
                   "    if case == 'different':" "        files[0]['digests']['sha256'] = '0' * 64"
                   "    elif case == 'partial':" "        files.pop()" "    elif case == 'extra':"
                   "        files.append({'filename': 'unexpected.whl', 'digests': {'sha256': '0' * 64}})"
                   "    elif case == 'duplicate':" "        files.append(files[0])"
                   "    elif case == 'wrong-version':"
                   "        metadata['info']['version'] = '9.8.6'" "    elif case == 'wrong-shape':"
                   "        metadata = []" "    elif case == 'extra-local':"
                   "        Path('dist/unexpected.whl').write_bytes(b'extra')"
                   "    payload = 'invalid JSON' if case == 'bad-json' else json.dumps(metadata)"
                   "    error = None" "    if case in ('missing', 'unavailable'):"
                   "        error = HTTPError('https://pypi.org', 404 if case == 'missing' else 500, 'fixture', {}, None)"
                   "    elif case == 'offline':"
                   "        error = URLError('fixture network unavailable')"
                   "    output = Path('outputs')" "    os.environ['GITHUB_OUTPUT'] = str(output)"
                   "    failure = None"
                   "    with patch('urllib.request.urlopen', return_value=io.StringIO(payload), side_effect=error) as request:"
                   "        try:"
                   "            exec(compile(check, 'python-publish.yml', 'exec'), {})"
                   "        except (Exception, SystemExit) as caught:"
                   "            failure = caught" "        if case == 'extra-local':"
                   "            request.assert_not_called()" "        else:"
                   "            request.assert_called_once_with('https://pypi.org/pypi/vis-agent/9.8.7/json', timeout=30)"
                   "    if case in ('missing', 'matching'):"
                   "        assert failure is None, repr(failure)"
                   "        expected = 'true' if case == 'matching' else 'false'"
                   "        assert output.read_text() == f'published={expected}\\n', output.read_text()"
                   "    else:"
                   "        assert failure is not None, f'{case}: unsafe publication was accepted'"
                   "        assert not output.exists(), f'{case}: failure produced a publication decision'"])]
               {"PUBLICATION_CHECK" source "FIXTURE_CASE" scenario})]
            (expect (zero? exit) (str scenario ": " output))))))))

(defdescribe
  complete-release-gate-test
  (it
    "requires every uploaded platform artifact and rejects published or mismatched releases"
    (let
      [{:keys [exit output]}
       (run-bash
         ["python3" "-c"
          (str
            "import runpy\n" "m = runpy.run_path('bin/verify-release-assets.py')\n"
            "tag = 'v9.8.7'\n" "names = m['required_assets'](tag)\n"
            "assert len(names) == 17, names\n" "assert 'vis-web.tar.gz' in names, names\n"
            "windows = 'vis-companion-9.8.7-windows-x64.msi'\n" "assert windows in names, names\n"
            "release = {'tag_name': tag, 'draft': True, 'prerelease': False, 'assets': "
            "[{'name': n, 'size': 42, 'state': 'uploaded'} for n in names]}\n"
            "assert m['verify_release'](release, tag) == names\n"
            "without_windows = dict(release, assets=[a for a in release['assets'] if a['name'] != windows])\n"
            "try: m['verify_release'](without_windows, tag)\n"
            "except ValueError as error: assert windows in str(error)\n"
            "else: raise AssertionError('accepted release without Windows installer')\n"
            "m['verify_release'](dict(release, draft=False), tag, draft=False)\n"
            "bad = [dict(release, assets=release['assets'][:i] + release['assets'][i+1:]) for i in range(len(names))]\n"
            "bad += [dict(release, draft=False), dict(release, prerelease=True), dict(release, tag_name='v9.8.6')]\n"
            "bad += [dict(release, assets=[dict(a, size=0) for a in release['assets']]), "
            "dict(release, assets=[dict(a, state='starter') for a in release['assets']])]\n"
            "for candidate in bad:\n" "    try: m['verify_release'](candidate, tag)\n"
            "    except ValueError: pass\n"
            "    else: raise AssertionError('accepted incomplete or immutable release')\n")]
         {})]
      (expect (zero? exit) output))))

(defdescribe
  release-recovery-test
  (it
    "refuses failed, partial, foreign and different-source recovery evidence"
    (let
      [{:keys [exit output]}
       (run-bash
         ["python3" "-c"
          (str/join
            "\n"
            ["import copy, json, re, runpy" "from unittest.mock import patch"
             "m = runpy.run_path('bin/verify-release-assets.py')"
             "repo, tag, sha = 'example/project', 'v9.8.7', 'a' * 40"
             "names = m['required_recovery_checks']()"
             "legacy = 'Verify release source / classpath / apps/vis-tui'"
             "assert legacy not in names"
             "assert m['required_recovery_checks'](legacy_tui_classpath=True) == names | {legacy}"
             ;; A test job that the recovery does not know passes with no evidence.
             "matrix = open('.github/workflows/ci.yml').read().split(chr(10) + '  tests:' + chr(10))[1].split(chr(10) + '    steps:' + chr(10))[0]"
             "jobs = {'Verify release source / tests / ' + name.strip() for name in re.findall('- (?:[{] )?name: ([^,' + chr(10) + ']+)', matrix)}"
             "assert jobs and jobs == {name for name in names if ' / tests / ' in name}, (jobs, names)"
             "windows = 'desktop / Package Windows x64'" "assert windows in names, names"
             "replaced = {f'native / native / vis-agent-linux-{arch}.tar.gz' for arch in ('x64', 'arm64')}"
             "publisher = 'Verify complete assets, deploy libraries and publish stable'"
             "base = {'repository': {'full_name': repo}, 'head_repository': {'full_name': repo}, 'status': 'completed'}"
             "source = dict(base, path='.github/workflows/release.yml', event='push', head_branch=tag, head_sha=sha, conclusion='failure', jobs=[])"
             "for name in names:"
             "    source['jobs'].append({'name': name, 'status': 'completed', 'conclusion': 'failure' if name in replaced else 'skipped' if name == publisher else 'success'})"
             "steps = [{'name': name, 'conclusion': 'success'} for name in ('Test the native binaries', 'Run ./.github/actions/test-native-python-sdk')]"
             "native = dict(base, path='.github/workflows/native-release.yml', event='workflow_dispatch', conclusion='success', jobs=[{'id': i, 'name': f'native / vis-agent-linux-{arch}.tar.gz', 'status': 'completed', 'conclusion': 'success', 'steps': steps, 'checkout_shas': [sha]} for i, arch in enumerate(('x64', 'arm64'), 1)])"
             "def check(s=source, n=native, t=tag, commit=sha):"
             "    m['verify_recovery'](repo, t, commit, s, n)" "check()" "cases = []"
             "for outcome in ('failure', 'skipped'):" "    changed = copy.deepcopy(source)"
             "    next(job for job in changed['jobs'] if job['name'] == windows)['conclusion'] = outcome"
             "    cases.append((changed, native))"
             "inactive = {'name': 'Verify original product gates and repaired Linux checks', 'status': 'completed', 'conclusion': 'skipped'}"
             "changed = copy.deepcopy(source)" "changed['jobs'].append(inactive)" "check(changed)"
             "inactive['conclusion'] = 'success'" "cases.append((changed, native))"
             "for name in names:" "    changed = copy.deepcopy(source)"
             "    changed['jobs'] = [job for job in changed['jobs'] if job['name'] != name]"
             "    cases.append((changed, native))" "for name in names - replaced - {publisher}:"
             "    changed = copy.deepcopy(source)"
             "    next(job for job in changed['jobs'] if job['name'] == name)['conclusion'] = 'failure'"
             "    cases.append((changed, native))"
             "for target, key, value in [('source', 'head_sha', 'b' * 40), ('source', 'head_branch', 'main'), ('source', 'event', 'pull_request'), ('source', 'conclusion', 'cancelled'), ('native', 'conclusion', 'failure'), ('native', 'event', 'push')]:"
             "    s, n = copy.deepcopy(source), copy.deepcopy(native)"
             "    (s if target == 'source' else n)[key] = value" "    cases.append((s, n))"
             "for target in ('source', 'native'):"
             "    for key, value in [('repository', {'full_name': 'other/project'}), ('head_repository', {'full_name': 'other/project'}), ('path', '.github/workflows/other.yml'), ('status', 'in_progress')]:"
             "        s, n = copy.deepcopy(source), copy.deepcopy(native)"
             "        (s if target == 'source' else n)[key] = value" "        cases.append((s, n))"
             "    s, n = copy.deepcopy(source), copy.deepcopy(native)"
             "    changed = s if target == 'source' else n"
             "    changed['jobs'].append(copy.deepcopy(changed['jobs'][0]))"
             "    cases.append((s, n))" "for index in range(2):"
             "    for key, value in [('checkout_shas', []), ('checkout_shas', ['b' * 40]), ('checkout_shas', [sha, 'b' * 40]), ('conclusion', 'skipped'), ('steps', []), ('steps', [dict(step, conclusion='skipped') for step in steps])]:"
             "        changed = copy.deepcopy(native)" "        changed['jobs'][index][key] = value"
             "        cases.append((source, changed))" "    changed = copy.deepcopy(native)"
             "    del changed['jobs'][index]" "    cases.append((source, changed))"
             "for s, n in cases:" "    try: check(s, n)" "    except ValueError: pass"
             "    else: raise AssertionError('accepted unverified or mismatched recovery')"
             "for t, commit in [('main', sha), (tag, 'bad')]:" "    try: check(t=t, commit=commit)"
             "    except ValueError: pass"
             "    else: raise AssertionError('accepted invalid release identity')"
             "log = chr(27) + '[32m2026-01-01T00:00:00Z [command]/usr/bin/git log -1 --format=%H' + chr(10) + '2026-01-01T00:00:00Z ' + sha + chr(27) + '[0m' + chr(10)"
             "run = {key: value for key, value in native.items() if key != 'jobs'}"
             "pages = [{'jobs': [dict(job)]} for job in native['jobs']]" "for page in pages:"
             "    page['jobs'][0].pop('checkout_shas')"
             "with patch('subprocess.check_output', side_effect=[json.dumps(run), json.dumps(pages), log, log]) as request:"
             "    loaded = m['load_recovery_run'](repo, 42, native=True)" "    check(n=loaded)"
             "    assert request.call_count == 4"
             "    assert '--paginate' in request.call_args_list[1].args[0]"
             "    assert '--slurp' in request.call_args_list[1].args[0]"
             "    assert all('--allow-escape-sequences' in call.args[0] for call in request.call_args_list[2:])"
             "print(f'{len(cases) + 2} unsafe recovery cases refused; matching source and repaired native checks accepted')"])]
         {})]
      (expect (zero? exit) output))))

(defdescribe
  release-recovery-options-test
  (it
    "rejects zero, empty and partial recovery options before reading remote evidence"
    (let
      [{:keys [exit output]}
       (run-bash
         ["python3" "-c"
          (str/join
            "\n"
            ["import contextlib, io, json, runpy" "from unittest.mock import patch"
             "m = runpy.run_path('bin/verify-release-assets.py')" "tag = 'v9.8.7'"
             "release = {'tag_name': tag, 'draft': True, 'prerelease': False, 'assets': [{'name': name, 'size': 42, 'state': 'uploaded'} for name in m['required_assets'](tag)]}"
             "cases = [['--source-run', '0'], ['--native-run', '0'], ['--sha', ''], ['--source-run', '-1', '--native-run', '2', '--sha', 'a' * 40], ['--source-run', '1', '--native-run', '2', '--sha', 'a' * 40, '--published']]"
             "for flags in cases:"
             "    with patch('sys.argv', ['verify-release-assets.py', 'fixture.json', tag, *flags]), patch('pathlib.Path.open', return_value=io.StringIO(json.dumps(release))), patch('subprocess.check_output') as request, contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):"
             "        try: m['main']()" "        except SystemExit as error: assert error.code != 0"
             "        else: raise AssertionError(f'ignored explicit recovery options: {flags}')"
             "        request.assert_not_called()"])]
         {})]
      (expect (zero? exit) output))))

(defn- mach-o!
  "Write a little-endian 64-bit Mach-O header of `filetype`: 2 executable, 6
   dylib, 1 one of the object files the vendored interpreter also ships."
  [^File file filetype]
  (io/make-parents file)
  (with-open [out (io/output-stream file)]
    (.write out
            ^bytes
            (byte-array (map unchecked-byte
                             (concat [0xcf 0xfa 0xed 0xfe 0x0c 0x00 0x00 0x01 0x00 0x00 0x00 0x00
                                      filetype 0x00 0x00 0x00]
                                     (repeat 64 0))))))
  (.setExecutable file true)
  file)

(defn- apple-tool-stubs!
  "PATH stubs for the Apple tools that record every invocation in `log`. The
   signing contract is a release contract, so it has to be exercised on the
   Linux test runners as well as on the macOS builder."
  [^File dir ^File log]
  (let [record (str "printf '%s\\n' \"$(basename \"$0\") $*\" >> " (.getAbsolutePath log) "\n")]
    (write-executable! (io/file dir "uname")
                       (str "#!/usr/bin/env bash\n" "case \"${1:-}\" in\n"
                            "  -s) printf 'Darwin\\n' ;;\n" "  -m) printf 'arm64\\n' ;;\n"
                            "  *)  printf 'Darwin\\n' ;;\n" "esac\n"))
    (write-executable! (io/file dir "codesign")
                       (str "#!/usr/bin/env bash\n"
                            record
                            "case \" $* \" in *' --check-notarization '*)\n"
                            ;; `VIS_TEST_NOTARY_PENDING` checks see no ticket yet, as right after acceptance.
                            "  checks=$(grep -c -- '--check-notarization' "
                            (.getAbsolutePath log)
                            ")\n"
                            "  if (( checks <= ${VIS_TEST_NOTARY_PENDING:-0} )); then exit 1; fi\n"
                            "  exit \"${VIS_TEST_NOTARY_EXIT:-0}\" ;;\n"
                            "esac\n" "exit 0\n"))
    (write-executable!
      (io/file dir "spctl")
      (str "#!/usr/bin/env bash\n" record
           "printf 'rejected (the code is valid but does not seem to be an app)\\n' >&2\n"
           "exit 3\n"))
    (write-executable! (io/file dir "sleep") "#!/usr/bin/env bash\nexit 0\n")
    ;; The script reports the size of the archive it is about to submit, and the
    ;; log lists each submitted file as `submitted <path>`.
    (write-executable!
      (io/file dir "ditto")
      (str "#!/usr/bin/env bash\n"
           record
           "source=\"\"\narchive=\"\"\n"
           "for argument in \"$@\"; do source=\"$archive\"; archive=\"$argument\"; done\n"
           "(cd \"$source\" && find . -type f) | sed 's|^\\./|submitted |' >> "
           (.getAbsolutePath log)
           "\n"
           "printf 'zip' > \"$archive\"\n"
           "exit 0\n"))
    (write-executable! (io/file dir "xcrun")
                       (str "#!/usr/bin/env bash\n"
                            record
                            "printf '  id: 11111111-2222-3333-4444-555555555555\\n'\n"
                            "printf '  status: %s\\n' \"${VIS_TEST_NOTARY_STATUS:-Accepted}\"\n"
                            "exit 0\n"))
    dir))

(defdescribe
  macos-release-signing-test
  ;; Vis #277: the released runtime was ad-hoc signed, so the macOS Application
  ;; Firewall resolved `vis-agent-native` to "Block incoming connections" and
  ;; Desktop could not reach its own gateway over the machine's LAN address,
  ;; while a Developer ID signed JVM on the same Mac was allowed.
  (it
    "signs every Mach-O, notarizes once and verifies the bare executable ticket"
    (let [root
          (.toFile (Files/createTempDirectory "vis-macos-signing-test-"
                                              (make-array FileAttribute 0)))

          stubs
          (doto (io/file root "stubs") .mkdirs)

          log
          (io/file root "apple-tools.log")

          payload
          (doto (io/file root "payload") .mkdirs)

          runtime
          (mach-o! (io/file payload "vis") 2)

          sidecar
          (io/file payload "vis-agent-python")

          uv
          (mach-o! (io/file sidecar "python/bin/uv") 2)

          libpython
          (mach-o! (io/file sidecar "python/lib/libpython3.13.dylib") 6)

          extension
          (mach-o! (io/file sidecar "python/lib/python3.13/lib-dynload/_ssl.cpython-313-darwin.so")
                   6)

          object
          (mach-o! (io/file sidecar "python/lib/config-3.13-darwin/python.o") 1)

          stray
          (mach-o! (io/file sidecar "python/lib/stray-object") 1)

          stdlib-data
          (io/file sidecar "python/lib/stdlib.json")

          notary-key
          "notary-private-key-material"

          sign!
          (fn [env-extra & flags]
            (run-bash (into ["bash" "bin/sign-macos-release" "--entitlements"
                             "bin/vis-agent-macos.entitlements"]
                            (concat flags [(.getAbsolutePath runtime) (.getAbsolutePath sidecar)]))
                      (merge {"PATH" (str (.getAbsolutePath stubs) ":" (System/getenv "PATH"))
                              "VIS_ASC_KEY_ID" "KEYID"
                              "VIS_ASC_ISSUER_ID" "ISSUER"
                              "VIS_ASC_KEY" notary-key}
                             env-extra)))]

      (try
        (io/make-parents stdlib-data)
        (spit stdlib-data "{}\n")
        (apple-tool-stubs! stubs log)
        ;; A release built without the notary key would hand every user the
        ;; ad-hoc firewall identity again, so it must not produce an asset.
        (let [{:keys [exit output]} (sign! {"VIS_ASC_KEY" ""})]
          (expect (not= 0 exit) output)
          (expect (str/includes? output "VIS_ASC_KEY") output)
          (expect (not (.isFile log)) "credentials are checked before anything is signed"))
        (let [{:keys [exit output]}
              (sign! {})

              calls
              (slurp log)

              signed
              (fn [^File file]
                (->> (str/split-lines calls)
                     (filter #(and (str/includes? % "--force")
                                   (str/includes? % (.getAbsolutePath file))))
                     first))]

          (expect (= 0 exit) output)
          (expect (not (str/includes? output notary-key)) "the notary key is never printed")
          ;; One identity for the runtime, uv, libpython and every extension
          ;; module: the sidecar is loaded by the process the firewall judges.
          (doseq [file [runtime uv libpython extension]]
            (let [call (signed file)]
              (expect (some? call) (str "left unsigned: " file "\n" calls))
              (expect (str/includes? call "--options runtime") call)
              (expect (str/includes? call "--timestamp") call)
              (expect (str/includes? call
                                     "Developer ID Application: BLOCKETHER SP. Z O.O. (JSZTFUBUBB)")
                      call)))
          ;; Entitlements are honored on executables only, and codesign
          ;; refuses a whole run over one object file or static archive.
          (expect (str/includes? (signed runtime) "--entitlements") (signed runtime))
          (expect (not (str/includes? (signed libpython) "--entitlements")) (signed libpython))
          (doseq [file [object stray stdlib-data]]
            (expect (nil? (signed file)) (str "signed what codesign cannot sign: " file)))
          (expect (str/includes? calls "--verify --strict") calls)
          (expect (str/includes? calls "leaf[subject.OU] = \"JSZTFUBUBB\"") calls)
          ;; Nothing is stapled to a bare executable: one submission covers
          ;; every cdhash and Gatekeeper resolves the ticket online.
          (expect
            (= 1 (count (filter #(str/includes? % "notarytool submit") (str/split-lines calls))))
            calls)
          (expect (str/includes? calls "--wait") calls)
          ;; Only Mach-O files travel, so a smoke test that writes `.pyc` files
          ;; into the interpreter tree cannot break a background copy.
          (doseq [path
                  ["vis" "vis-agent-python/python/bin/uv"
                   "vis-agent-python/python/lib/libpython3.13.dylib"
                   "vis-agent-python/python/lib/python3.13/lib-dynload/_ssl.cpython-313-darwin.so"]]
            (expect (str/includes? calls (str "submitted " path "\n")) calls))
          (expect (not (str/includes? calls "submitted vis-agent-python/python/lib/stdlib.json"))
                  calls)
          (expect (not (str/includes? calls "python.o")) calls)
          ;; Vis #277: spctl assesses app bundles, not the bare CLI we ship.
          (expect (not (str/includes? calls "spctl ")) calls)
          (expect (some #(and (str/includes? % "--verify --strict --check-notarization")
                              (str/includes? % "and notarized")
                              (str/includes? % (.getAbsolutePath runtime)))
                        (str/split-lines calls))
                  calls))
        (let [{:keys [exit output]} (sign! {"VIS_TEST_NOTARY_EXIT" "1"})]
          (expect (not= 0 exit) output)
          (expect (str/includes? output "notarization ticket") output))
        (let [{:keys [exit output]} (sign! {"VIS_TEST_NOTARY_STATUS" "Invalid"})]
          (expect (not= 0 exit) output)
          (expect (str/includes? output "did not accept") output))
        ;; CI signs in the foreground and waits for the notary in a background
        ;; step, so the slow wait overlaps the smoke tests.
        (.delete log)
        (let [{:keys [exit output]}
              (sign! {"VIS_ASC_KEY_ID" "" "VIS_ASC_ISSUER_ID" "" "VIS_ASC_KEY" ""} "--sign-only")

              calls
              (slurp log)]

          (expect (= 0 exit) output)
          (expect (str/includes? calls "--force") calls)
          (expect (str/includes? calls "leaf[subject.OU] = \"JSZTFUBUBB\"") calls)
          (expect (not (str/includes? calls "notarytool")) calls))
        (.delete log)
        ;; A fast acceptance can come minutes before the ticket is online, and
        ;; a background step can wait for it at no cost to the job.
        (let [{:keys [exit output]}
              (sign! {"VIS_TEST_NOTARY_PENDING" "6"} "--notarize-only")

              calls
              (slurp log)]

          (expect (= 0 exit) output)
          (expect (not (str/includes? calls "--force")) "notarization signs nothing again")
          (expect (str/includes? calls "--verify --strict") calls)
          (expect
            (= 1 (count (filter #(str/includes? % "notarytool submit") (str/split-lines calls))))
            calls)
          (expect (str/includes? output "no notarization ticket online yet") output)
          (expect (str/includes? calls "--check-notarization") calls))
        (let [{:keys [exit output]} (sign! {} "--sign-only" "--notarize-only")]
          (expect (not= 0 exit) output)
          (expect (str/includes? output "use one of") output))
        (finally (delete-tree! root)))))
  (it "refuses a payload with nothing signable instead of shipping it unsigned"
      (let [root
            (.toFile (Files/createTempDirectory "vis-macos-signing-empty-"
                                                (make-array FileAttribute 0)))

            stubs
            (doto (io/file root "stubs") .mkdirs)

            sidecar
            (doto (io/file root "payload/vis-agent-python") .mkdirs)]

        (try (spit (io/file sidecar "stdlib.json") "{}\n")
             (apple-tool-stubs! stubs (io/file root "apple-tools.log"))
             (let [{:keys [exit output]}
                   (run-bash ["bash" "bin/sign-macos-release" (.getAbsolutePath sidecar)]
                             {"PATH" (str (.getAbsolutePath stubs) ":" (System/getenv "PATH"))
                              "VIS_ASC_KEY_ID" "KEYID"
                              "VIS_ASC_ISSUER_ID" "ISSUER"
                              "VIS_ASC_KEY" "key"})]
               (expect (not= 0 exit) output)
               (expect (str/includes? output "no Mach-O") output))
             (finally (delete-tree! root)))))
  (it
    "keeps the runner keychain home for signing while native smoke tests stay isolated"
    (let [root
          (.toFile (Files/createTempDirectory "vis-signing-home-test-"
                                              (make-array FileAttribute 0)))

          home
          (doto (io/file root "runner-home") .mkdirs)

          env-file
          (io/file root "github-env")

          steps
          (get-in (yaml/load (slurp ".github/workflows/native-release.yml"))
                  ["jobs" "macos" "steps"])

          isolate
          (first (filter #(= "Create isolated build home" (get % "name")) steps))

          signing?
          #(str/includes? (str (get % "run")) "bin/sign-macos-release")

          signing-steps
          (filter signing? steps)]

      (try
        ;; Vis #277: codesign cannot resolve even an explicitly named keychain
        ;; under the synthetic HOME used to keep native smoke tests isolated.
        (let [{:keys [exit output]}
              (run-bash ["bash" "-c" (get isolate "run")]
                        {"HOME" (.getAbsolutePath home)
                         "RUNNER_TEMP" (.getAbsolutePath root)
                         "GITHUB_ENV" (.getAbsolutePath env-file)})

              exported
              (into {} (map #(str/split % #"=" 2) (str/split-lines (slurp env-file))))

              isolated-home
              (.getAbsolutePath (io/file root "vis-native-home"))]

          (expect (= 0 exit) output)
          (expect (= isolated-home (get exported "HOME")))
          (expect (= (str "-Duser.home=" isolated-home) (get exported "JAVA_TOOL_OPTIONS")))
          (expect (= (.getAbsolutePath home) (get exported "VIS_MACOS_SIGNING_HOME")))
          (expect (= 4 (count signing-steps)))
          (doseq [step signing-steps]
            (expect (str/includes? (get step "run")
                                   "HOME=\"$VIS_MACOS_SIGNING_HOME\" bin/sign-macos-release")
                    (get step "name")))
          (doseq [step steps]
            (expect (nil? (get-in step ["env" "HOME"])) (get step "name"))))
        (finally (delete-tree! root))))))

(defn- gateway-route-stub!
  "A staged wrapper that only pretends to be the gateway: it records how it was
   started and, when `serve?`, answers `/healthz` the way a live daemon does. It
   listens on loopback alone — which address is PROBED is the script's decision,
   and that is what these tests are about."
  [^File dir ^File log serve?]
  (let [health (io/file dir "health.py")]
    (spit health
          (str "import http.server, socketserver, sys\n\n"
               "class Health(http.server.BaseHTTPRequestHandler):\n" "    def do_GET(self):\n"
               "        body = b'{\"status\": \"ok\", \"id\": \"stub\"}'\n"
               "        self.send_response(200)\n"
               "        self.send_header('Content-Length', str(len(body)))\n"
               "        self.end_headers()\n"
               "        self.wfile.write(body)\n\n" "    def log_message(self, *args):\n"
               "        pass\n\n" "socketserver.TCPServer.allow_reuse_address = True\n"
               "with socketserver.TCPServer(('127.0.0.1', int(sys.argv[1])), Health) as server:\n"
               "    print('vis-agent gateway listening on http://0.0.0.0:' + str(server.server_address[1]), flush=True)\n"
               "    server.serve_forever()\n"))
    (write-executable!
      (io/file dir "vis-agent")
      (str "#!/usr/bin/env bash\n"
           "printf '%s\\n' \"$*\" >> " (.getAbsolutePath log)
           "\n" (if serve?
                  (str "port=\"\"\n"
                       "previous=\"\"\n"
                       "for argument in \"$@\"; do\n"
                       "  if [ \"$previous\" = \"--port\" ]; then port=\"$argument\"; fi\n"
                       "  previous=\"$argument\"\n"
                       "done\n"
                       "exec python3 "
                       (.getAbsolutePath health)
                       " \"$port\"\n")
                  "echo 'gateway refused to bind' >&2\nexit 1\n")))
    dir))

(defn- with-gateway-route-bundle
  "Run `f` with a staged bundle directory holding the stub and its argument log."
  [serve? f]
  (let [root
        (.toFile (Files/createTempDirectory "vis-gateway-routes-test-"
                                            (make-array FileAttribute 0)))

        log
        (io/file root "gateway-args.log")

        bundle
        (doto (io/file root "bundle") .mkdirs)]

    (try (gateway-route-stub! bundle log serve?) (f bundle log) (finally (delete-tree! root)))))

(defdescribe gateway-route-smoke-test
             ;; Vis #277: Desktop running on the same Mac as the gateway could not reach it
             ;; over that Mac's LAN address — the Application Firewall blocked the release
             ;; binary — while loopback answered throughout. Every release check until now
             ;; watched the daemon boot, which a blocked binary does perfectly well.
             (it "passes when both routes a client dials answer"
                 (with-gateway-route-bundle
                   true
                   (fn [bundle log]
                     (let [{:keys [exit output]}
                           (run-bash ["bin/smoke-gateway-routes" (.getAbsolutePath ^File bundle)]
                                     {"VIS_SMOKE_LAN_HOST" "127.0.0.1" "VIS_SMOKE_TIMEOUT_S" "15"})]
                       (expect (zero? (long exit)) output)
                       (expect (str/includes? output "ok: loopback") output)
                       (expect (str/includes? output "ok: the LAN address") output)
                       ;; One wildcard bind is what serves a client on this machine and a
                       ;; phone at the same time; a loopback bind would pass the first probe
                       ;; and strand every other client.
                       (expect (str/includes? (slurp log) "--host 0.0.0.0") (slurp log))))))
             (it "fails when only loopback answers"
                 (with-gateway-route-bundle
                   true
                   (fn [bundle _log]
                     ;; 192.0.2.0/24 (TEST-NET-1) answers nowhere, which is exactly what a
                     ;; firewall-blocked binary looks like from another device. Loopback gets
                     ;; the full budget: a loaded CI runner can start the stub after 2 s.
                     (let [{:keys [exit output]} (run-bash ["bin/smoke-gateway-routes"
                                                            (.getAbsolutePath ^File bundle)]
                                                           {"VIS_SMOKE_LAN_HOST" "192.0.2.1"
                                                            "VIS_SMOKE_TIMEOUT_S" "15"
                                                            "VIS_SMOKE_LAN_TIMEOUT_S" "1"})]
                       (expect (not= 0 exit) output)
                       (expect (str/includes? output "ok: loopback") output)
                       (expect (str/includes? output "the LAN address never answered") output)))))
             (it "fails when the gateway never starts"
                 (with-gateway-route-bundle
                   false
                   (fn [bundle _log]
                     (let [{:keys [exit output]} (run-bash ["bin/smoke-gateway-routes"
                                                            (.getAbsolutePath ^File bundle)]
                                                           {"VIS_SMOKE_TIMEOUT_S" "1"})]
                       (expect (not= 0 exit) output)
                       (expect (str/includes? output "loopback never answered") output))))))

(defdescribe
  sdk-pinned-launcher-test
  (it
    "runs the native engine beside a pinned launcher even when the selected track is dev"
    (let [root
          (.toFile (Files/createTempDirectory "vis-pinned-launcher-" (make-array FileAttribute 0)))

          bundle
          (io/file root "sdk" "v9.9.9")

          vis-home
          (io/file root "vis")

          launcher
          (io/file bundle "vis-agent")

          run!
          (fn []
            (run-bash ["bash" (.getAbsolutePath launcher) "stdio"]
                      {"HOME" (.getAbsolutePath root)
                       "VIS_HOME" (.getAbsolutePath vis-home)
                       "VIS_NO_AUTO_INSTALL" "1"
                       "VIS_GATEWAY_URL" ""}))]

      (try (.mkdirs bundle)
           (.mkdirs (io/file vis-home "install"))
           (spit (io/file vis-home "install" "track") "dev\n")
           (write-executable! launcher (slurp "bin/vis-agent"))
           (write-executable! (io/file bundle "vis-agent-native")
                              "#!/usr/bin/env bash\necho \"pinned-native $*\"\n")
           (let [{:keys [exit output]} (run!)]
             ;; Without the pin, the dev track selects source, which is not installed.
             (expect (not (zero? exit)) output)
             (expect (not (str/includes? output "pinned-native")) output))
           (spit (io/file bundle "vis-agent.pinned") "v9.9.9\n")
           (let [{:keys [exit output]} (run!)]
             (expect (zero? exit) output)
             (expect (str/includes? output "pinned-native") output)
             (expect (str/includes? output "stdio") output))
           (finally (delete-tree! root))))))

;; `vis-agent uninstall` removes what the installer, `update` and `desktop` put on
;; the computer, and nothing that belongs to another program.
(defn- with-uninstall-fixture
  "Run `vis-agent uninstall ARGS` from an installed copy in a temporary home and call
   `f` with the run result and the fixture paths. `other-tool?` puts an unrelated
   command beside vis-agent."
  [{:keys [args other-tool?]} f]
  (let [root
        (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-uninstall"
                                                               (make-array FileAttribute 0))))

        home
        (io/file root "home")

        bin
        (io/file home ".local/bin")

        tools
        (io/file root "tools")

        apps
        (io/file root "Applications")

        calls
        (io/file root "native-calls")

        support
        (io/file home "Library/Application Support/com.blockether.viscompanion.desktop")

        profile
        (io/file home ".zshrc")]

    (try (doseq [dir [(io/file bin "vis-agent-python/lib") (io/file bin "vis-web") tools
                      (io/file home ".vis/install") (io/file home ".vis/sessions") support
                      (io/file apps "Vis.app/Contents") (io/file apps "Vis Beta.app/Contents")]]
           (.mkdirs ^File dir))
         (write-executable! (io/file bin "vis-agent") (slurp "bin/vis-agent"))
         (write-executable!
           (io/file bin "vis-agent-native")
           (str "#!/bin/bash\nprintf '%s\\n' \"$*\" >> '" calls "'\necho 'gateway stopped'\n"))
         (doseq [name ["vis-agent-native.build" "vis-tui" "libjsound.so"]]
           (spit (io/file bin name) "x"))
         (when other-tool? (spit (io/file bin "other-tool") "x"))
         (spit (io/file home ".vis/sessions/db") "data")
         (spit profile
               (str "alias ll=\"ls -l\"\n\n# Vis Agent command\n"
                    "export PATH=\"$HOME/.local/bin:$PATH\"\nexport EDITOR=vi\n"))
         (spit (io/file apps "Vis.app/Contents/Info.plist") "com.blockether.viscompanion.desktop")
         (spit (io/file apps "Vis Beta.app/Contents/Info.plist") "com.example.other")
         ;; The fake plutil prints the plist file, which holds only the identifier.
         (write-executable! (io/file tools "plutil") "#!/bin/bash\ncat \"${@: -1}\"\n")
         (f (run-bash (into [(str (io/file bin "vis-agent")) "uninstall"] args)
                      {"HOME" (str home)
                       "VIS_HOME" (str (io/file home ".vis"))
                       "ZDOTDIR" (str home)
                       "XDG_DATA_HOME" (str (io/file home ".local/share"))
                       "XDG_CONFIG_HOME" (str (io/file home ".config"))
                       "XDG_CACHE_HOME" (str (io/file home ".cache"))
                       "VIS_APPLICATIONS_DIR" (str apps)
                       "PATH" (str tools ":/usr/bin:/bin")})
            {:home home
             :bin bin
             :apps apps
             :support support
             :profile profile
             :calls (when (.exists calls) (slurp calls))})
         (finally (delete-tree! root)))))

(defdescribe
  uninstall-test
  (it "removes the command, its runtime, Vis state, desktop data and the PATH line"
      (with-uninstall-fixture
        {:args ["--yes"]}
        (fn [{:keys [exit output]} {:keys [home bin apps support profile calls]}]
          (expect (zero? exit) output)
          (expect (= "-Duser.home=" (subs (str calls) 0 12)) (str calls))
          (expect (str/includes? (str calls) "gateway stop") (str calls))
          (expect (empty? (.list ^File bin)) (vec (.list ^File bin)))
          (expect (not (.exists (io/file home ".vis"))))
          (expect (not (.exists ^File support)))
          (expect (not (.exists (io/file apps "Vis.app"))))
          ;; Another app with the same name is not ours to remove.
          (expect (.exists (io/file apps "Vis Beta.app")))
          (expect (= "alias ll=\"ls -l\"\nexport EDITOR=vi\n" (slurp profile))))))
  (it "changes nothing without --yes when no terminal can confirm"
      (with-uninstall-fixture {:args []}
                              (fn [{:keys [exit output]} {:keys [home bin profile]}]
                                (expect (= 1 exit) output)
                                (expect (str/includes? output "give --yes") output)
                                (expect (.exists (io/file bin "vis-agent-native")))
                                (expect (.exists (io/file home ".vis/sessions/db")))
                                (expect (str/includes? (slurp profile) "# Vis Agent command")))))
  (it "changes nothing on a dry run"
      (with-uninstall-fixture {:args ["--dry-run"]}
                              (fn [{:keys [exit output]} {:keys [home bin calls]}]
                                (expect (zero? exit) output)
                                (expect (str/includes? output "~/.vis\n") output)
                                (expect (nil? calls) (str calls))
                                (expect (.exists (io/file bin "vis-agent")))
                                (expect (.exists (io/file home ".vis/sessions/db"))))))
  (it "keeps sessions and desktop data with --keep-data"
      (with-uninstall-fixture {:args ["--yes" "--keep-data"]}
                              (fn [{:keys [exit output]} {:keys [home bin support]}]
                                (expect (zero? exit) output)
                                (expect (not (.exists (io/file bin "vis-agent-native"))))
                                (expect (not (.exists (io/file home ".vis/install"))))
                                (expect (= "data" (slurp (io/file home ".vis/sessions/db"))))
                                (expect (.exists ^File support)))))
  (it "keeps the PATH line and other commands that share the folder"
      (with-uninstall-fixture {:args ["--yes"] :other-tool? true}
                              (fn [{:keys [exit output]} {:keys [bin profile]}]
                                (expect (zero? exit) output)
                                (expect (= ["other-tool"] (vec (.list ^File bin))))
                                (expect (str/includes? (slurp profile)
                                                       "export PATH=\"$HOME/.local/bin:$PATH\"")
                                        (slurp profile))))))

(defdescribe
  bundled-runtime-store-test
  (it
    "installs a bundled runtime by its descriptor, not by its bundle directory name"
    (let [root
          (.toFile (Files/createTempDirectory "vis-runtime-copy-" (make-array FileAttribute 0)))

          bundle
          (io/file root "bundle")

          launcher
          (io/file bundle "vis-agent")

          home
          (io/file root "home")

          package
          (io/file bundle "vis-runtime-packages/different-name")

          installed
          (io/file home "runtimes/sample/1.2.3")

          env
          {"HOME" root "VIS_HOME" home}

          run
          #(run-bash ["bash" (.getAbsolutePath launcher) "--version"] env)]

      (try (.mkdirs package)
           (io/copy (io/file "bin/vis-agent") launcher)
           (write-executable! (io/file bundle "vis-agent-native") "#!/bin/sh\nprintf 'engine\\n'\n")
           (spit (io/file package "vis-runtime.json")
                 "{\"id\":\"sample\",\"version\":\"1.2.3\",\"cli\":{\"grants\":{\"stdin\":true}}}")
           (write-executable! (io/file package "run") "#!/bin/sh\nexit 0\n")
           (let [{:keys [exit output]} (run)]
             (expect (= 0 exit) output)
             (expect (str/includes? output "Runtime sample 1.2.3 requests CLI grants:") output)
             (expect (str/includes? output "vis-agent runtime --review sample") output)
             (expect (.canExecute (io/file installed "run")))
             (expect (= (slurp (io/file package "vis-runtime.json"))
                        (slurp (io/file installed "vis-runtime.json")))))
           (spit (io/file installed "marker") "keep")
           (let [{:keys [exit output]} (run)]
             (expect (= 0 exit) output)
             (expect (= "keep" (slurp (io/file installed "marker")))))
           (spit (io/file package "vis-runtime.json")
                 "{\"id\":\"sample\",\"version\":\"../../oops\"}")
           (let [{:keys [exit output]} (run)]
             (expect (not= 0 exit) output)
             (expect (str/includes? output "invalid runtime package identity") output))
           (finally (delete-tree! root))))))

(defdescribe runtime-selection-option
  (it "documents bundled packages and refuses invalid or unsupported selections"
      (let [dir (.toFile (Files/createTempDirectory "vis-runtime-selection-" (make-array FileAttribute 0)))
            run #(run-bash (into ["bash" "bin/vis-agent" "update"] %)
                           {"HOME" dir "VIS_HOME" (io/file dir ".vis")})]
        (try
          (let [{:keys [exit output]} (run ["--help"])]
            (expect (zero? exit) output)
            (expect (str/includes? output "all bundled runtime packages (default)")))
          (doseq [[args message] [[["--runtimes=foo,../invalid"] "invalid runtime list"]
                                  [["--runtimes" "fixture" "--track" "dev"]
                                   "runtime packages require a native release"]]]
            (let [{:keys [exit output]} (run args)]
              (expect (not (zero? exit)) output)
              (expect (str/includes? output message) output)))
          (finally (delete-tree! dir))))))
