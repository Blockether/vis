(ns com.blockether.vis.internal.runtime.bundled-runtime-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [com.blockether.vis.compat.standalone-cli :as standalone-cli]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.cli :as cli]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.runtime-fixture :as fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream PrintStream)
           (java.nio.charset StandardCharsets)))

(set! *warn-on-reflection* true)

(defn- install!
  [root archive]
  (let [bundle
        (io/file root "bundle")

        package
        (io/file bundle "vis-runtime-packages/staged")

        launcher
        (io/file bundle "vis-agent")

        engine
        (io/file bundle "vis-agent-native")

        home
        (io/file root "home")]

    (.mkdirs package)
    (let [{:keys [exit err]} (shell/sh "tar" "-xzf" (str archive) "-C" (str package))]
      (when-not (zero? (long exit))
        (throw (ex-info "Cannot unpack the staged runtime." {:error err}))))
    (io/copy (io/file "bin/vis-agent") launcher)
    ;; Only installation uses the release launcher. The real engine is this JVM.
    (spit engine "#!/bin/sh\nexit 0\n")
    (.setExecutable engine true)
    (let [{:keys [exit err]}
          (shell/sh "bash"
                    (str launcher)
                    "--version"
                    :env
                    {"HOME" (str root) "VIS_HOME" (str home) "PATH" (System/getenv "PATH")})]
      (when-not (zero? (long exit))
        (throw (ex-info "Cannot install the staged runtime." {:error err}))))
    (io/file home "runtimes")))

(defn- run-block!
  [descriptor]
  (let [adapter
        (process/make-adapter descriptor)

        environment
        {:runtime-id (get descriptor "id")
         :session-id (random-uuid)
         :runtime/retired? (atom false)
         :runtime/guest (atom nil)
         :runtime/guest-factory #(runtime/start! adapter {})}]

    (try (runtime/eval-block! adapter environment "print(6 * 7)" {:timeout-ms 10000})
         (finally (runtime/close! adapter environment)))))

(defn- check-cli-aliases!
  [root id]
  (doseq [[command alias]
          (get (config/distribution-config) "runtime_cli_aliases")

          :when (= id (get alias "id"))
          selector
          (get-in alias ["legacy" "package_selectors"])]

    (let [out
          (ByteArrayOutputStream.)

          err
          (ByteArrayOutputStream.)]

      (with-redefs [paths/vis-home
                    (constantly (str (io/file root "home")))

                    standalone-cli/entries
                    {}

                    config/original-stdout
                    (PrintStream. out)

                    config/original-stderr
                    (PrintStream. err)]

        (expect (= 0 (cli/run! [command selector])))
        (expect (pos? (.size out)))
        (expect (zero? (.size err)))))))

(defn- check-cli!
  [root descriptor]
  (when (get descriptor "cli")
    (let [run
          (fn [args options]
            (let [out
                  (ByteArrayOutputStream.)

                  err
                  (ByteArrayOutputStream.)

                  status
                  (packages/cli! descriptor args out err options)]

              [status (.toString out StandardCharsets/UTF_8)
               (.toString err StandardCharsets/UTF_8)]))

          [status out err]
          (run ["--version"] {})]

      (expect (= 0 status))
      (expect (not-empty out))
      (expect (empty? err))
      (when (= {"stdin" true "cwd" "read_write"} (get-in descriptor ["cli" "grants"]))
        (let [cwd
              (fs/create-dirs (fs/path root "work"))

              command
              ["-c"
               (str "import pathlib, sys; "
                    "pathlib.Path('marker').write_text(sys.stdin.readline()); "
                    "print(sys.argv[1]); print('warning', file=sys.stderr); sys.exit(17)") "a b"]

              options
              #(hash-map :stdin (ByteArrayInputStream. (.getBytes "text\n" StandardCharsets/UTF_8))
                         :cwd cwd)]

          (expect (= [17 "a b\n" "warning\n"] (run command (options))))
          (expect (not (fs/exists? (fs/path cwd "marker"))))
          (packages/approve-cli-grants! descriptor (:digest descriptor))
          (with-redefs [paths/vis-home (constantly (str (io/file root "home")))]
            (expect (= [17 "a b\n" "warning\n"] (run command (options)))))
          (expect (= "text\n" (slurp (fs/file cwd "marker")))))))))

(defn- check-installed!
  [root id archive]
  (with-bindings {#'packages/*registry* (atom {})}
    (let [store (install! root archive)]
      (packages/discover! store)
      (let [{:strs [version] :as descriptor} (packages/descriptor id)]
        (expect (= (fs/real-path (io/file store id version)) (:runtime-dir descriptor)))
        (expect (some #{"session"} (get descriptor "roles")))
        (expect (= {:stdout "42\n" :settled true}
                   (select-keys (run-block! descriptor) [:stdout :settled :error])))
        (check-cli! root descriptor))
      (check-cli-aliases! root id))))

(defdescribe bundled-runtime-test
             (when-not (fs/windows?)
               (let [id
                     (get (config/distribution-config) "runtime")

                     archive
                     (fixture/archive id)]

                 (when (or archive (= "true" (System/getenv "CI")))
                   (it "installs the staged default package and runs a block in its worker"
                       (expect (some? archive)
                               "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures.")
                       (when archive
                         (fs/with-temp-dir [root {:prefix "vis-bundled-"}]
                                           (check-installed! (fs/file root) id archive))))))))
