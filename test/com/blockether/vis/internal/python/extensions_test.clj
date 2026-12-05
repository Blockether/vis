(ns com.blockether.vis.internal.python.extensions-test
  "Python extension host — load fixture `.py` files into trusted CPython
   contexts and assert on the registry + adapter contracts. Boots real
   Python sessions (on the shared engine), no model in the loop."
  (:require
    [babashka.http-client :as http]
    [charred.api :as json]
    [com.blockether.svar.core :as svar]
    [clojure.java.io :as io]
    [clojure.string :as str]
    [taoensso.telemere :as tel]
    [com.blockether.vis.internal.channel.events :as channel-events]
    [com.blockether.vis.contract.activity :as activity-contract]
    [com.blockether.vis.contract.document :as document]
    [com.blockether.vis.internal.activity.core :as activity]
    [com.blockether.vis.internal.activity.event :as activity-event]
    [com.blockether.vis.internal.bus :as bus]
    [com.blockether.vis.internal.gateway.wiring :as wiring]
    [com.blockether.vis.internal.sandbox.egress-proxy :as egress]
    [com.blockether.vis.internal.python.env :as ep]
    [com.blockether.vis.internal.extension.callbacks :as callbacks]
    [com.blockether.vis.internal.extension.core :as extension]
    [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
    [com.blockether.vis.internal.context.agents :as agents]
    [com.blockether.vis.internal.context.prompt :as prompt-context]
    [com.blockether.vis.internal.foundation.harness.discovery :as discovery]
    [com.blockether.vis.internal.foundation.harness.core :as harness]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.config.scoped :as scoped]
    [com.blockether.vis.internal.config.runtime-settings :as rt]
    [com.blockether.vis.internal.gateway.server :as gateway-server]
    [com.blockether.vis.internal.gateway.state :as gateway-state]
    [com.blockether.vis.internal.session.cancellation :as cancellation]
    [com.blockether.vis.internal.session.agents :as session-agents]
    [com.blockether.vis.internal.task :as task]
    [com.blockether.vis.internal.view.core :as human-input]
    [com.blockether.vis.internal.persistance.core :as ps]
    [com.blockether.vis.internal.persistance.sqlite.test-helpers :as db-test]
    [com.blockether.vis.internal.context.prompt-templates :as prompt-templates]
    [com.blockether.vis.internal.provider.auth :as pauth]
    [com.blockether.vis.internal.provider.limits :as provider-limits]
    [com.blockether.vis.internal.provider.service :as providers]
    [com.blockether.vis.internal.provider.limits-format :as limits-format]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.foundation.core :as foundation]
    [com.blockether.vis.internal.foundation.shell :as shell]
    [com.blockether.vis.internal.extension.services :as services]
    [com.blockether.vis.internal.python.extensions :as pyx]
    [com.blockether.vis.internal.extension.readiness :as readiness]
    [com.blockether.vis.internal.python.host :as python-host]
    [com.blockether.vis.internal.util :as util]
    [com.blockether.vis.internal.python.runtime :as python-runtime]
    [com.blockether.vis.internal.python.worker :as worker]
    [com.blockether.vis.internal.python.worker-peer :as worker-peer]
    [com.blockether.vis-python-runtime :as runtime]
    [com.blockether.vis.internal.loop.environment :as loop-env]
    [com.blockether.vis.test-direct-execution :as direct-exec]
    [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
    [com.blockether.vis.internal.loop :as lp]
    [com.blockether.vis.internal.loop.turn :as turn]
    [com.blockether.vis.internal.context.loop :as ctx-loop]
    [com.blockether.vis.internal.loop.router :as loop-router]
    [com.blockether.vis.internal.extension.registry :as registry]
    [com.blockether.vis.compat.extension-tests :as runner]
    [com.blockether.vis.internal.config.sources :as sources]
    [com.blockether.vis.internal.workspace.core :as workspace]
    [com.blockether.vis.contract.gateway :as gateway-contract]
    [com.blockether.vis.internal.paths :as paths]
    [com.blockether.vis.internal.storage-codec :as storage-codec]
    [babashka.fs :as fs]
    [lazytest.core :refer [around around-each defdescribe expect it set-ns-context!]])
  (:import [com.sun.net.httpserver HttpServer HttpHandler HttpExchange]
           [java.io ByteArrayOutputStream]
           [java.net InetSocketAddress]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.util.concurrent ExecutionException]
           [java.nio.charset StandardCharsets]
           [java.util.zip ZipEntry ZipOutputStream]
           [java.lang ProcessHandle]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(wiring/install!)

;; Harness

(defn- json-text
  "JSON for embedding in generated Python source; charred escapes `/` by default."
  [value]
  (json/write-json-str value :escape-slash false))

(defonce ^:private exit-dirs
  ;; Directories that no single test owns, removed when this JVM exits.
  (let [dirs (atom [])]
    (.addShutdownHook (Runtime/getRuntime)
                      (Thread. ^Runnable
                               (fn []
                                 (doseq [dir @dirs]
                                   (fs/delete-tree dir)))))
    dirs))

(def ^:private ^:dynamic *test-dirs*
  "The directories that the running test made. The test deletes them when it ends."
  nil)

(set-ns-context! [(around [f]
                          ;; Preparation copies the interpreter to a stable store. Keep it
                          ;; out of `~/.vis` (#486).
                          (let [store (.toFile (Files/createTempDirectory "vis-interpreter-store"
                                                                          (make-array FileAttribute
                                                                                      0)))]
                            (try (with-redefs-fn {#'python-runtime/interpreter-store
                                                  (constantly (io/file store "interpreters"))
                                                  #'python-runtime/base-pythons (atom {})}
                                   f)
                                 (finally (fs/delete-tree store)))))
                  (around-each [f]
                               (binding [*test-dirs* (atom [])]
                                 (try (f)
                                      (finally (doseq [dir @*test-dirs*]
                                                 (fs/delete-tree dir))))))])

(defn- new-temp-dir
  "A new directory INSIDE the working directory, which is what the sandbox
   confines the interpreter to.

   The embedded interpreter's filesystem policy is PROCESS state, not session
   state: once any session is confined, the system temp folder is outside every
   later session's roots too, so an extension written there is one the loader
   genuinely may not read."
  ^java.io.File []
  (let [target (doto (java.io.File. "target") .mkdirs)]
    (.getAbsoluteFile (.toFile (Files/createTempDirectory (.toPath target)
                                                          "vis-pyext-test"
                                                          (make-array FileAttribute 0))))))

(defn- temp-dir
  "A throwaway extension directory. The running test deletes it when it ends,
   so a killed run leaves at most the directories of one test in `target/`."
  ^java.io.File []
  (let [dir (new-temp-dir)]
    (swap! (or *test-dirs* exit-dirs) conj dir)
    dir))

(defn- write-ext!
  [^java.io.File dir fname source]
  (let [f (io/file dir fname)]
    (io/make-parents f)
    (spit f source)
    f))

(defonce ^:private live-load
  ;; The one extension set currently loaded in this JVM: {:sources :ext-dir
  ;; :result :fingerprint}. nil when nothing is loaded.
  (atom nil))

(defonce ^:private live-dir
  ;; The directory of the last load. It stays until the next load replaces it.
  (atom nil))

(defn- load-sources!
  "Write `sources` to a fresh temp dir and load them, replacing whatever was
   loaded before. Returns the new `live-load` value."
  [sources]
  (let [ext-dir (new-temp-dir)]
    (doseq [[fname src] sources]
      (write-ext! ext-dir fname src))
    (let [result (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})]
      ;; The cached load outlives its test, so the next load deletes it.
      (some-> (reset-vals! live-dir ext-dir)
              first
              fs/delete-tree)
      (swap! exit-dirs conj ext-dir)
      (reset! live-load
        {:sources sources :ext-dir ext-dir :result result :fingerprint @@#'pyx/last-fingerprint}))))

(defn- with-sdk-gateway
  "Serve SDK requests with the test store."
  [store f]
  (let [previous @@#'services/host-exchange]
    (wiring/install!)
    (services/install-host-exchange! (#'gateway-server/host-exchange (#'gateway-server/app nil [])))
    (try (with-redefs [lp/db-info (constantly store)]
           (f))
         (finally (services/install-host-exchange! previous)))))

(defn- with-loaded
  "Load `.py` sources (map of filename -> source) from a temp dir with
   `vis.state` confined to a throwaway in-memory DB, and run `f` with the load
   result.

   An extension is its own Python sandbox and re-executing the 28 KB
   `extension_bootstrap.py` into a fresh one costs ~100ms, so the SAME sources
   are not loaded twice in a row: the load survives between tests and only the
   store is thrown away. That is all the isolation these tests need, because
   `vis.state` resolves the store through `*current-environment*` at CALL time
   — a fresh in-memory DB is a fresh state map even in a reused module.

   A body that loads, reloads or edits extensions itself moves the loader's own
   fingerprint; that invalidates the cache, so the next test reloads."
  [sources f]
  (let [{:keys [ext-dir result fingerprint]}
        (let [cached @live-load]
          (if (and (= sources (:sources cached)) (= (:fingerprint cached) @@#'pyx/last-fingerprint))
            cached
            (load-sources! sources)))

        store
        (ps/db-create-connection! :memory)]

    (binding [extension/*current-environment* {:db-info store}]
      (try (if (some sources ["counter.py" "state_mapping.py" "ctxer.py" "toast.py" "deploy.py" "moods.py"
                              "asker.py" "refresh_once.py" "shell_provider.py" "forms.py" "jail.py" "fsdoor.py"])
             (with-sdk-gateway store #(f result {:ext-dir ext-dir :store store}))
             (f result {:ext-dir ext-dir :store store}))
           (catch Throwable t
             (reset! live-load nil)
             (pyx/reload-python-extensions! {:dirs []})
             (throw t))
           (finally (when-not (= fingerprint @@#'pyx/last-fingerprint) (reset! live-load nil))
                    (ps/db-dispose-connection! store))))))

(defn- with-fresh-loaded
  "`with-loaded` for a test that OWNS the load: nothing before it is reused and
   nothing after it may reuse this one, and the teardown scan (the one that
   deregisters the extension) really runs. For a body that damages the sandbox
   on purpose — closing its `Context` — or that asserts on the unload itself."
  [sources f]
  (reset! live-load nil)
  (let [{:keys [ext-dir result]}
        (load-sources! sources)

        root
        (.getCanonicalPath ^java.io.File ext-dir)

        store
        (ps/db-create-connection! :memory)]

    ;; A callback context inherits this environment, so it must name the same root.
    (binding [extension/*current-environment*
              {:db-info store :workspace/root root}

              workspace/*workspace-root*
              root]

      (try (if (some sources ["execution_hook.py" "gh.py" "editable_sdk.py" "asker.py" "reload_helper_192/__init__.py"])
             (with-sdk-gateway store #(f result {:ext-dir ext-dir :store store}))
             (f result {:ext-dir ext-dir :store store}))
           (finally (reset! live-load nil)
                    (pyx/reload-python-extensions! {:dirs []})
                    (ps/db-dispose-connection! store))))))

(defn- with-shared-packages
  "Give both test workers one isolated package directory, never the user's installation."
  [f]
  (let [home
        (temp-dir)

        packages
        (.getCanonicalFile (io/file home ".vis/python/packages"))]

    (.mkdirs packages)
    (worker/stop-worker! worker/shared-key)
    (try (with-redefs [runtime/packages-dir (constantly (str packages))]
           (f packages))
         (finally (worker/stop-worker! worker/shared-key)
                  (doseq [file (reverse (file-seq home))]
                    (io/delete-file file true))))))

(defn- registered
  [ext-name]
  (some #(when (= ext-name (:ext/name %)) %) (extension/registered-extensions)))

(defn- symbol-fn
  [ext sym]
  (some #(when (= sym (:ext.symbol/symbol %)) (:ext.symbol/fn %))
        (get-in ext [:ext/engine :ext.engine/symbols])))

(defdescribe
  project-extension-isolation-test
  (it
    "loads each project's tools independently in one gateway"
    (let [a
          (temp-dir)

          b
          (temp-dir)

          roots
          (mapv #(.getCanonicalPath ^java.io.File %) [a b])

          source
          (fn [value]
            (str
              "from blockether import vis\n"
              "def project_value():\n    \"Read the project value.\"\n    return " (pr-str value)
              "\n" "ext = vis.Extension(name='project-fixture', description='Project fixture', alias='fixture')\next.tool(project_value, activity=vis.activity.Activity(label='Read project value', show_start=False))\n"))]

      (doseq [[dir value] [[a "A"] [b "B"]]]
        (write-ext! dir ".vis/extensions/project.py" (source value)))
      (try (doseq [[root value] (map vector roots ["A" "B"])]
             (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (expect (= [] (filterv #(= root (:project-root %)) (pyx/load-failures root))))
               (expect (= value
                          (:result ((symbol-fn (registered "project-fixture") 'project_value)))))))
           (binding [workspace/*workspace-root* (first roots)]
             (expect (= "A" (:result ((symbol-fn (registered "project-fixture") 'project_value))))))
           (finally (doseq [root roots]
                      (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))))

(defdescribe declared-project-problems-test
             ;; #306: a declared project without uv.lock failed with one generic sentence that named
             ;; neither the missing file nor the directory, and gave no next step.
             (it
               "names the missing project file, the resolved directory and the next step"
               (let [entry (fn [project]
                             (str "# /// script\n# [tool.vis]\n# project = '" project
                                  "'\n# ///\n" "from blockether import vis\n"))]
                 (with-fresh-loaded
                   {"absent.py" (entry "nowhere")
                    "unpacked.py" (entry "bare")
                    "bare/uv.lock" "version = 1\n"
                    "unlocked.py" (entry "nolock")
                    "nolock/pyproject.toml" "[project]\nname='nolock'\nversion='1.0.0'\n"}
                   (fn [result {:keys [ext-dir]}]
                     (let [errors (into {}
                                        (map (juxt #(.getName (io/file (:file %))) :error))
                                        (pyx/load-failures))
                           canonical #(.getCanonicalPath (io/file ext-dir %))
                           shown #(paths/abbreviate-home (canonical %))]

                       (expect (= 3 (:failed result)) (pr-str errors))
                       (expect (= (str "tool.vis.project "
                                       (shown "nowhere")
                                       " does not exist.\n"
                                       "Check project = \"nowhere\" in absent.py.\n"
                                       "The path is relative to "
                                       (shown ".")
                                       ".")
                                  (get errors "absent.py")))
                       (expect (= (str "tool.vis.project "
                                       (shown "bare")
                                       " has no pyproject.toml.\n"
                                       "Check project = \"bare\" in unpacked.py.\n"
                                       "The path is relative to "
                                       (shown ".")
                                       ".")
                                  (get errors "unpacked.py")))
                       (expect (= (str "tool.vis.project "
                                       (shown "nolock")
                                       " has no uv.lock.\n"
                                       "Run: vis-agent python uv lock --project "
                                       (paths/shell-path (canonical "nolock"))
                                       "\n" "Then run /reload.")
                                  (get errors "unlocked.py")))))))))

(defdescribe
  project-problem-test
  ;; #306: diagnostics name home as `~`, and the lock command stays one shell word.
  (it "shortens home and quotes the lock command"
      (let [home
            (.getCanonicalFile (temp-dir))

            base
            (doto (io/file home "clone/.vis/extensions") .mkdirs)

            entry
            (io/file base "repro.py")

            project
            (doto (io/file home "my project") .mkdirs)

            prior-home
            (System/getProperty "user.home")]

        (spit entry "from blockether import vis\n")
        (spit (io/file project "pyproject.toml") "[project]\nname='repro'\n")
        (try (System/setProperty "user.home" (.getPath home))
             (expect (= (str "tool.vis.project ~/my project has no uv.lock.\n"
                             "Run: vis-agent python uv lock --project ~/'my project'\n"
                             "Then run /reload.")
                        (#'pyx/project-problem entry "../../../my project" base project)))
             (spit (io/file project "uv.lock") "version = 1\n")
             (expect (nil? (#'pyx/project-problem entry "../../../my project" base project)))
             (finally (System/setProperty "user.home" prior-home))))))

(defdescribe
  project-extension-settings-test
  ;; #302: a project extension's settings reached no settings catalog.
  (it
    "lists a project extension's settings in that project and nowhere else"
    (let [dir
          (temp-dir)

          root
          (.getCanonicalPath ^java.io.File dir)

          listed?
          (fn [target]
            (boolean (some #(= "project_setting_fixture" (:id %)) (scoped/settings nil target))))]

      (write-ext! dir
                  ".vis/extensions/settings.py"
                  (str "from blockether import vis\n"
                       "ext = vis.Extension(name='project-settings', description='Project settings fixture', alias='project_settings')\nenabled = ext.setting('project_setting_fixture', label='Feature', "
                       "default=False, scopes=['global', 'project', 'session'])\n"
                       "def read_feature() -> bool:\n    \"Read this response's setting.\"\n"
                       "    return enabled.get()\n"
                       "ext.tool(read_feature, activity=vis.activity.Activity(label='Read feature', show_start=False))\n"))
      (try (binding [workspace/*workspace-root* root]
             (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                    :project-root root})
             (expect (= [] (pyx/load-failures)))
             (expect (= {:owner "project-settings" :scopes ["project" "session"]}
                        (select-keys (toggles/target-toggle-spec root "project_setting_fixture")
                                     [:owner :scopes])))
             (expect (nil? (toggles/toggle-spec "project_setting_fixture")))
             (expect (listed? {:scope "project" :root root}))
             (expect (not (listed? {:scope "global"}))))
           (finally (binding [workspace/*workspace-root* root]
                      (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "loads a project extension with a secret setting, but keeps the setting out of Settings"
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)]

        (write-ext! dir
                    ".vis/extensions/secret.py"
                    (str "from blockether import vis\n"
                         "ext = vis.Extension(name='project-secret', description='Project secret fixture', alias='project_secret')\ntoken = ext.setting('project_secret_fixture', label='Token', "
                         "type='string', default='', is_secret=True)\n"
                         "def read_token() -> str:\n    \"Read the token.\"\n"
                         "    return token.get()\n"
                         "ext.tool(read_token, activity=vis.activity.Activity(label='Read token', show_start=False))\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (expect (= [] (pyx/load-failures)))
               (expect (nil? (toggles/target-toggle-spec root "project_secret_fixture")))
               (expect (not-any? #(= "project_secret_fixture" (:id %))
                                 (scoped/settings nil {:scope "project" :root root})))
               (let [read-token (symbol-fn (registered "project-secret") 'read_token)]
                 (expect (= ""
                            (binding [extension/*current-environment* {:workspace/root root}]
                              (:result (read-token)))))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it
    "reads and writes a setting in the tool file of each project, without a Vis value"
    ;; #477: Vis kept its own value next to the value that another tool saves.
    (let [dir
          (temp-dir)

          root
          (.getCanonicalPath ^java.io.File dir)

          other
          (.getCanonicalPath ^java.io.File (temp-dir))

          target
          {:scope "project" :root root}

          value-at
          (fn [target]
            (:value (first (filter #(= "external_preference" (:id %))
                                   (scoped/settings nil target)))))]

      (write-ext! dir
                  ".vis/extensions/external.py"
                  (str "from pathlib import Path\nfrom blockether import vis\n"
                       "def read(root):\n    file = Path(root) / 'preference.txt'\n"
                       "    return file.read_text() if file.exists() else None\n"
                       "def write(root, value):\n    file = Path(root) / 'preference.txt'\n"
                       "    if value is None:\n        file.unlink(missing_ok=True)\n"
                       "    else:\n        file.write_text('true' if value else 'false')\n"
                       "ext = vis.Extension(name='external-preference', description='External preference fixture', alias='external_preference')\npreference = ext.setting('external_preference', label='Preference', "
                       "default=False, scopes=['project'], read=read, write=write)\n"
                       "plain = ext.setting('external_plain', label='Plain', default=True, "
                       "scopes=['project'])\n"
                       "def read_both() -> list:\n    \"Read both settings.\"\n"
                       "    return [preference.get(), plain.get()]\n"
                       "def wake() -> str:\n    \"Send a host request.\"\n"
                       "    try:\n        vis.Council().wake('ping')\n"
                       "    except ValueError:\n        pass\n" "    return 'returned'\n"
                       "ext.tool(read_both, activity=vis.activity.Activity(label='Read both', show_start=False))\next.tool(wake, activity=vis.activity.Activity(label='Wake', show_start=False))\n"))
      (try
        (binding [workspace/*workspace-root* root]
          (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                 :project-root root})
          (expect (= [] (pyx/load-failures)))
          (expect (false? (value-at target)))
          ;; The tool saves its own choice.
          (spit (io/file root "preference.txt") "true")
          (expect (true? (value-at target)))
          ;; A callback reads the same storage, with the type that Settings shows. Vis
          ;; cannot call `read` while the extension runs, so a host read of another
          ;; setting must not wait for it.
          (let [read-both (symbol-fn (registered "external-preference") 'read_both)
                read-in #(binding [extension/*current-environment* {:workspace/root root}]
                           (:result (read-both)))]

            (expect (= [true true] (read-in)))
            (expect (= [false true]
                       (binding [toggles/*invocation-overrides* {"external_preference" false}]
                         (read-in)))))
          ;; A host request of a callback reads the settings, as a new turn does. The
          ;; extension waits for that request, so the request must not wait for `read`.
          (let [store (ps/db-create-connection! :memory)
                env {:workspace/root root
                     :session-id (db-test/store-session! store {:channel :api})
                     :db-info store}
                door (atom nil)
                previous @@#'services/host-exchange
                wake (symbol-fn (registered "external-preference") 'wake)
                worker (:python-context (ep/create-python-context {} nil {:worker? true} nil))]

            (services/install-host-exchange! (fn [_ _]
                                          (reset! door (Thread/currentThread))
                                          (value-at target)
                                          {:status 200
                                           :headers {"content-type" "application/json"}
                                           :content (.encodeToString
                                                      (java.util.Base64/getEncoder)
                                                      (.getBytes "{}" StandardCharsets/UTF_8))}))
            ;; The callback runs in the extension's own context, then in a session worker.
            (try (doseq [env [env (assoc env :python-context worker)]]
                   (reset! door nil)
                   (let [answer (deref (future (binding [extension/*current-environment* env]
                                                 (:result (wake))))
                                       20000
                                       ::waiting)]
                     (some-> ^Thread @door
                             .interrupt)
                     (expect (some? @door))
                     (expect (= "returned" answer))))
                 (finally (services/install-host-exchange! previous)
                          (ep/dispose-python-context! worker))))
          (scoped/set-setting! nil target "external_preference" "value" false)
          (expect (= "false" (slurp (io/file root "preference.txt"))))
          (expect (not (.exists (io/file other "preference.txt"))))
          (scoped/set-setting! nil target "external_preference" "inherit" nil)
          (expect (not (.exists (io/file root "preference.txt"))))
          (expect (not (.exists (io/file dir ".vis/config.yml")))))
        (finally (binding [workspace/*workspace-root* root]
                   (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "calls a Python on_change hook and reports its error"
      ;; #369: a setting had no change hook, so an extension had to poll for a change.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)

            changes
            (io/file dir "changes.txt")

            target
            {:scope "project" :root root}]

        (write-ext! dir
                    ".vis/extensions/hooks.py"
                    (str "from blockether import vis\n"
                         "def record(old, new, scope):\n"
                         "    if new == 'broken':\n"
                         "        raise ValueError('cannot apply broken')\n"
                         "    with open("
                         (pr-str (.getPath changes))
                         ", 'a') as f:\n"
                         "        f.write(f'{old} {new} {scope}\\n')\n"
                         "ext = vis.Extension(name='change-hooks', description='Change hook fixture')\next.setting('change_hook_mode', label='Mode', type='enum', choices=['vibe', 'control', 'broken'], default='vibe', scopes=['global', 'project'], on_change=record)\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (expect (= [] (pyx/load-failures)))
               (scoped/set-setting! nil target "change_hook_mode" "value" "control")
               (scoped/set-setting! nil target "change_hook_mode" "value" "control")
               (expect (= "vibe control project\n" (slurp changes)))
               (let [row (scoped/set-setting! nil target "change_hook_mode" "value" "broken")]
                 (expect (= "broken" (:value row)))
                 (expect (str/includes? (str (:change-error row)) "cannot apply broken")
                         (:change-error row))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reports which setting field broke which rule at load and in doctor"
      ;; #322 and #323: 300 characters load; 301 name the setting, field, rule and limit.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)

            catalog
            {:dirs [(str root "/.vis/extensions")] :project-root root}

            source
            (fn [length]
              (str "from blockether import vis\n"
                   "ext = vis.Extension(name='steering', description='Steering fixture')\next.setting('steering_mode', label='Steering mode', type='enum', "
                   "choices=['vibe', 'control'], default='vibe', description='"
                   (apply str (repeat length "x"))
                   "')\n"))]

        (write-ext! dir ".vis/extensions/steering.py" (source 300))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! catalog)
               (expect (= [] (pyx/load-failures)))
               (write-ext! dir ".vis/extensions/steering.py" (source 301))
               (pyx/reload-python-extensions! catalog)
               (let [expected (str "Invalid setting steering_mode: description is 301 characters; "
                                   "maximum is 300 (maxLength). Shorten the description.")
                     [failure] (pyx/load-failures)
                     checks (#'pyx/doctor-fn {:workspace/root root})]

                 (expect (str/includes? (:error failure) expected) (:error failure))
                 (expect (some #(and (= :error (:level %)) (str/includes? (:message %) expected))
                               checks))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "names the broken rule of a setting with external storage"
      ;; #477: the load failed with only "Invalid extension", and doctor printed the declaration.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)]

        (write-ext! dir
                    ".vis/extensions/shared.py"
                    (str
                      "from blockether import vis\n"
                      "ext = vis.Extension(name='shared-storage', description='Shared storage fixture')\next.setting('shared_storage', label='Shared', default=False, scopes=['global', 'project'], read=lambda root: None, write=lambda root, value: None)\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (let [[failure] (pyx/load-failures root)]
                 (expect (= "shared-storage" (:extension failure)))
                 (expect (str/includes? (str (:error failure))
                                        (str "Invalid setting shared_storage: external storage "
                                             "needs scopes [\"project\"]."))
                         (:error failure))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "refuses a setting with non-text choices or one storage callback"
      (let [dir (temp-dir)
            root (.getCanonicalPath ^java.io.File dir)
            catalog {:dirs [(str root "/.vis/extensions")] :project-root root}]
        (try (binding [workspace/*workspace-root* root]
               (doseq [[args reason]
                       [["type='enum', choices=['fast', 1], default='fast'" "/choices/1"]
                        ["default=False, scopes=['project'], read=lambda root: None" "dependentRequired"]
                        ["default=False, scopes=['project'], write=lambda root, value: None" "dependentRequired"]]]
                 (write-ext! dir ".vis/extensions/setting.py"
                             (str "from blockether import vis\n"
                                  "ext = vis.Extension(name='setting', description='Setting fixture')\n"
                                  "ext.setting('invalid_storage', label='Storage', " args ")\n"))
                 (pyx/reload-python-extensions! catalog)
                 (let [[failure] (pyx/load-failures root)]
                   (expect (str/includes? (str (:error failure)) reason) (:error failure)))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reads the session value of a project extension's setting"
      ;; #326: `Setting.value()` returned the declared default for every setting of a
      ;; project extension, because the host looked only in the global registry.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)

            target
            {:scope "project" :root root}]

        (write-ext!
          dir
          ".vis/extensions/sounds.py"
          (str "from blockether import vis\n"
               "ext = vis.Extension(name='project-sounds', description='Project sounds fixture', alias='project_sounds')\nenabled = ext.setting('project_sound_enabled', label='Sounds', default=True)\n"
               "sound = ext.setting('project_sound_complete', label='Complete sound', "
               "type='enum', choices=['default', 'ding.wav'], default='default')\n"
               "def read_sounds() -> list:\n    \"Read the sound settings.\"\n"
               "    return [enabled.get(), sound.get()]\n"
               "ext.tool(read_sounds, activity=vis.activity.Activity(label='Read sounds', show_start=False))\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (expect (= [] (pyx/load-failures)))
               (let [read-sounds (symbol-fn (registered "project-sounds") 'read_sounds)
                     ;; A session call carries its root and admitted settings, as a turn does.
                     read-in-session (fn [values]
                                       (binding [extension/*current-environment*
                                                 {:workspace/root root
                                                  :config/toggles (atom values)}]
                                         (:result (read-sounds))))]

                 (expect (= [true "default"] (read-in-session {})))
                 (expect (= [false "ding.wav"]
                            (read-in-session {"project_sound_enabled" false
                                              "project_sound_complete" "ding.wav"})))
                 (scoped/set-setting! nil target "project_sound_complete" "value" "ding.wav")
                 (expect (= [true "ding.wav"]
                            (read-in-session
                              (into {} (map (juxt :id :value)) (scoped/settings nil target)))))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reads a project extension's setting from vis.yml without a session snapshot"
      ;; #380: outside a turn snapshot, `Setting.value()` ignored `toggles:` in the
      ;; project's vis.yml and returned the declared default.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)]

        (spit (io/file dir "vis.yml")
              "toggles:\n  yaml_steering_mode: control\n  yaml_steering_on: false\n")
        (write-ext!
          dir
          ".vis/extensions/yaml_steering.py"
          (str "from blockether import vis\n"
               "ext = vis.Extension(name='yaml-steering', description='YAML steering fixture', alias='yaml_steering')\nmode = ext.setting('yaml_steering_mode', label='Steering mode', type='enum', "
               "choices=['vibe', 'control'], default='vibe')\n"
               "on = ext.setting('yaml_steering_on', label='Steering', default=True)\n"
               "def read_mode() -> list:\n    \"Read the steering settings.\"\n"
               "    return [mode.get(), on.get()]\n"
               "ext.tool(read_mode, activity=vis.activity.Activity(label='Read mode', show_start=False))\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! {:dirs [(str root "/.vis/extensions")]
                                                      :project-root root})
               (expect (= [] (pyx/load-failures)))
               (let [read-mode (symbol-fn (registered "yaml-steering") 'read_mode)
                     read-in (fn [env]
                               (binding [extension/*current-environment* env]
                                 (:result (read-mode))))]

                 ;; A callback without a session snapshot, such as a background thread.
                 (expect (= ["control" false] (read-in {:workspace/root root})))
                 ;; A session snapshot still decides when it holds the setting.
                 (expect (= ["vibe" true]
                            (read-in {:workspace/root root
                                      :config/toggles (atom {"yaml_steering_mode" "vibe"
                                                             "yaml_steering_on" true})})))
                 ;; A host call on a thread without bindings uses the extension's project.
                 (let [setting (get (pyx/host-doors nil "yaml-steering" {:workspace/root root})
                                    "__vis_host_setting__")
                       answer (promise)]

                   (.start (Thread. ^Runnable
                                    #(deliver answer (setting "yaml_steering_mode" "vibe"))))
                   (expect (= "control" (deref answer 10000 ::timeout))))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "keeps a stored value while its extension fails, leaves and returns"
      ;; #302: a reload reports failures and keeps stored overrides.
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)

            target
            {:scope "project" :root root}

            catalog
            {:dirs [(str root "/.vis/extensions")] :project-root root}

            source
            (str "from blockether import vis\n"
                 "ext = vis.Extension(name='reload-settings', description='Reload settings fixture')\next.setting('reload_setting_fixture', label='Feature', default=False, scopes=['project'])\next.setting('reload_setting_detail', label='Detail', default=False, scopes=['project'], parent='reload_setting_fixture')\n")

            row
            (fn []
              (some #(when (= "reload_setting_fixture" (:id %)) (select-keys % [:value :source]))
                    (scoped/settings nil target)))]

        (write-ext! dir ".vis/extensions/reload.py" source)
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! catalog)
               (scoped/set-setting! nil target "reload_setting_fixture" "value" true)
               (expect (= {:value true :source "project"} (row)))
               (expect (= "reload_setting_fixture"
                          (some #(when (= "reload_setting_detail" (:id %)) (:parent %))
                                (toggles/target-toggles root))))
               (write-ext! dir ".vis/extensions/reload.py" "this is not Python\n")
               (pyx/reload-python-extensions! catalog)
               (expect (= [["reload-settings" true]]
                          (mapv (juxt :extension :stale?) (pyx/load-failures root))))
               (expect (= {:value true :source "project"} (row)))
               (io/delete-file (io/file dir ".vis/extensions/reload.py"))
               (pyx/reload-python-extensions! catalog)
               (expect (= [] (pyx/load-failures root)))
               (expect (nil? (row)))
               (write-ext! dir ".vis/extensions/reload.py" source)
               (pyx/reload-python-extensions! catalog)
               (expect (= {:value true :source "project"} (row))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root})))))))

(defdescribe
  package-preparation-isolation-test
  (it
    "loads healthy entries, reports package errors and recovers on reload"
    (let [home
          (temp-dir)

          global-dir
          (io/file home "extensions")

          fail?
          (atom true)

          source
          (fn [name]
            (str "from blockether import vis\n"
                 "ext = vis.Extension(name='"
                 name
                 "', description='Package isolation fixture')\n"))]

      (write-ext! global-dir "healthy.py" (source "healthy-package-fixture"))
      (write-ext! global-dir "broken/current/extension.py" (source "broken-package-fixture"))
      (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                       #'pyx/prepared-scopes (atom #{})
                       #'pyx/failures (atom [])
                       #'pyx/default-extension-dirs (fn []
                                                      [global-dir global-dir])
                       #'pyx/sync-packages!
                       (fn [_]
                         (if @fail?
                           [{"name" "broken"
                             "status" "failed"
                             "error"
                             "Existing extension was changed externally; no files replaced"}]
                           []))}
        (fn []
          (try (let [result (pyx/ensure-python-extensions-loaded! {:global-only? true})]
                 (expect (= {:loaded 1 :failed 1} (select-keys result [:loaded :failed])))
                 (expect (= ["broken"] (mapv :extension (pyx/load-failures nil))))
                 (expect (str/includes? (:error (first (pyx/load-failures nil)))
                                        "changed externally"))
                 (expect (false? (:stale? (first (pyx/load-failures nil))))))
               (reset! fail? false)
               (let [result (pyx/reload-python-extensions! {:global-only? true})]
                 (expect (= {:loaded 2 :failed 0} (select-keys result [:loaded :failed])))
                 ;; Issue #348: the report names the scope, its directory and what loaded.
                 (expect (= [{:scope :global
                              :dirs [(.getAbsolutePath ^java.io.File global-dir)]
                              :loaded 2
                              :failed 0
                              :reloaded 1
                              :extensions ["broken-package-fixture" "healthy-package-fixture"]}]
                            (:scopes result))))
               (expect (= [] (pyx/load-failures nil)))
               (reset! fail? true)
               (expect (= {:loaded 2 :failed 1}
                          (select-keys (pyx/reload-python-extensions! {:global-only? true})
                                       [:loaded :failed])))
               (expect (:stale? (first (pyx/load-failures nil))))
               (finally (pyx/reload-python-extensions! {:dirs []}))))))))

(defdescribe independent-package-preparation-test
  (it "starts the second environment while the first environment waits"
      (let [directory (temp-dir)
            first-started (promise)
            second-started (promise)
            release (promise)]
        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/loaded (atom {})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (constantly [directory directory])
                         #'config/extension-package-scopes
                         (constantly [{:scope "global" :directory directory :packages {"a" {} "b" {}}}])
                         #'pyx/package-operation
                         (fn [_ _]
                           (mapv (fn [name]
                                   {"status" "cached" "name" name "path" (str (io/file directory name))})
                                 ["a" "b"]))
                         #'python-runtime/ensure-project!
                         (fn [file]
                           (if (= "a" (.getName ^java.io.File file))
                             (do (deliver first-started true) @release)
                             (deliver second-started true))
                           (runtime/packages-dir))}
          (fn []
            (let [loader (future (pyx/ensure-python-extensions-loaded! {:global-only? true}))]
              (try (expect (= true (deref first-started 2000 ::timeout)))
                   (expect (= true (deref second-started 1000 ::timeout)))
                   (finally (deliver release true) (deref loader 5000 ::timeout)))))))))

;; Regression (#504): a load that kept an installed package after its changed pin failed
;; did not prepare its environment, so the kept extension could not import its packages.
(defdescribe kept-package-preparation-test
  (it "prepares the environment of a package that a load kept"
      (let [directory (temp-dir)
            prepared (atom [])]
        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/loaded (atom {})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (constantly [directory directory])
                         #'config/extension-package-scopes
                         (constantly [{:scope "global" :directory directory :packages {"a" {}}}])
                         #'pyx/package-operation
                         (fn [_ _]
                           [{"status" "kept"
                             "name" "a"
                             "path" (str (io/file directory "a"))
                             "error" "Requested version is not approved in Extension Center"}])
                         #'python-runtime/ensure-project!
                         (fn [file]
                           (swap! prepared conj (.getName ^java.io.File file))
                           (runtime/packages-dir))}
          (fn []
            (pyx/ensure-python-extensions-loaded! {:global-only? true})
            (expect (= ["a"] @prepared))))))
  (it "names a kept package to the agent until its declared version loads"
      (let [directory (temp-dir)
            status (atom "kept")]
        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/loaded (atom {})
                         #'pyx/failures (atom [])
                         #'pyx/kept-packages (atom {})
                         #'pyx/default-extension-dirs (constantly [directory directory])
                         #'config/extension-package-scopes
                         (constantly [{:scope "global" :directory directory :packages {"a" {}}}])
                         #'pyx/package-operation
                         (fn [_ _]
                           [{"status" @status
                             "name" "a"
                             "version" "1.0.0"
                             "path" (str (io/file directory "a"))
                             "error" "Requested version is not approved in Extension Center"}])
                         #'python-runtime/ensure-project! (fn [_] (runtime/packages-dir))}
          (fn []
            (let [kept (fn []
                         (pyx/ensure-python-extensions-loaded! {:global-only? true})
                         (some-> ((:ext/prompt-fn (registered "python-extensions")) {})
                                 str/split-lines))]
              (expect (= [(str "Extension package 'a' in " (paths/abbreviate-home directory)
                               " runs its installed version 1.0.0; "
                               "its declared version failed: "
                               "Requested version is not approved in Extension Center")]
                         (kept)))
              ;; Another project does not see the packages that this project kept.
              (swap! @#'pyx/kept-packages update-vals #(assoc % :project-root "/other/project"))
              (expect (nil? ((:ext/prompt-fn (registered "python-extensions")) {})))
              (reset! status "updated")
              (reset! @#'pyx/prepared-scopes #{})
              (reset! @#'pyx/last-fingerprint {})
              (expect (nil? (kept)))))))))

(defdescribe moved-package-preparation-failure-test
  (it "retains the live extension when preparation of its new snapshot fails"
      (let [directory (temp-dir)
            current (.toPath (io/file directory "fixture" "current"))
            failure (atom [])
            source (fn [description]
                     (str "from blockether import vis\n"
                          "ext = vis.Extension(name='fixture', description='"
                          description "')\n"))]
        (write-ext! directory "fixture/1.0/extension.py" (source "Old fixture"))
        (write-ext! directory "fixture/2.0/extension.py" (source "New fixture"))
        (Files/createSymbolicLink current (.toPath (io/file "1.0")) (make-array FileAttribute 0))
        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (constantly [directory directory])
                         #'pyx/sync-packages! (fn [_] @failure)}
          (fn []
            (try (pyx/ensure-python-extensions-loaded! {:global-only? true})
                 (expect (= "Old fixture" (:ext/description (registered "fixture"))))
                 (Files/delete current)
                 (Files/createSymbolicLink current (.toPath (io/file "2.0"))
                                           (make-array FileAttribute 0))
                 (reset! failure [{"name" "fixture"
                                   "status" "failed"
                                   "error" "Cannot install new fixture dependencies"}])
                 (expect (= 1 (:loaded (pyx/reload-python-extensions! {:global-only? true}))))
                 (expect (= "Old fixture" (:ext/description (registered "fixture"))))
                 (expect (true? (:stale? (first (pyx/load-failures nil)))))
                 (finally (pyx/reload-python-extensions! {:dirs []}))))))))

(defdescribe foreground-project-priority-test
             ;; Issue #407: a session's project must not wait behind the background preparation of
             ;; other known projects. A background load lets each waiting foreground load go first.
             (it
               "prepares a foreground project before the next background project"
               (let [[a b d :as roots]
                     (vec (repeatedly 3 #(.getCanonicalPath ^java.io.File (temp-dir))))

                     home
                     (temp-dir)

                     order
                     (atom [])

                     a-started
                     (promise)

                     release-a
                     (promise)]

                 (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                                  #'pyx/prepared-scopes (atom #{})
                                  #'pyx/failures (atom [])
                                  #'pyx/default-extension-dirs (fn []
                                                                 [(io/file home "extensions")
                                                                  (io/file (workspace/cwd-root)
                                                                           ".vis/extensions")])
                                  #'pyx/sync-packages! (fn [opts]
                                                         (when (:project opts)
                                                           (let [root (workspace/cwd-root)]
                                                             (swap! order conj root)
                                                             (when (= a root)
                                                               (deliver a-started true)
                                                               (deref release-a 10000 nil))))
                                                         [])}
                   (fn []
                     (try (pyx/ensure-python-extensions-loaded! {:global-only? true})
                          (let [background (future (doseq [root [a b]]
                                                     (pyx/prepare-project-in-background! root)))]
                            (deref a-started 10000 nil)
                            (let [foreground (future (pyx/prepare-project! d))]
                              ;; The foreground project can finish while background preparation waits.
                              (expect (map? (deref foreground 1500 ::blocked)))
                              (deliver release-a true)
                              (deref foreground 10000 nil)
                              (deref background 10000 nil)
                              (expect (= [a d b] @order))))
                          (finally (deliver release-a true)
                                   (doseq [root roots]
                                     (pyx/reload-python-extensions! {:dirs [] :project-root root}))
                                   (pyx/reload-python-extensions! {:dirs []}))))))))

(defdescribe
  cancelled-load-wait-test
  (it
    "stops a cancelled turn before another extension load releases the lock (#498)"
    (let [^java.util.concurrent.locks.ReentrantLock lock
          @#'pyx/ensure-load-lock

          ^java.util.concurrent.atomic.AtomicLong waiting
          @#'pyx/foreground-loads

          token
          (cancellation/cancellation-token)

          started
          (promise)

          outcome
          (promise)]

      (.lock lock)
      (try (with-redefs [loop-env/open-env!
                        (fn [_ _]
                          (#'pyx/with-load-lock
                           #(throw (ex-info "Turn entered the extension load" {}))))]
             (let [worker (cancellation/worker-future
                            "cancelled-load-wait-test"
                            (fn []
                              (deliver started (Thread/currentThread))
                              (try (lp/send! (random-uuid) "hello" {:cancel-token token})
                                   (catch Throwable t (deliver outcome t)))))
                   thread (deref started 5000 nil)]

               (cancellation/cancellation-set-future! token worker)
               (expect (some? thread))
               (when thread
                 (loop [n 500]
                   (when (and (pos? n) (not (.hasQueuedThread lock thread)))
                     (Thread/sleep 10)
                     (recur (dec n))))
                 (expect (.hasQueuedThread lock thread))
                 (cancellation/cancel! token :client-cancel-turn)
                 (expect (instance? InterruptedException (deref outcome 1500 nil)))
                 (expect (zero? (.get waiting)))
                 (expect (.isHeldByCurrentThread lock)))))
           (finally (.unlock lock) (deref outcome 5000 nil))))))

(defdescribe
  background-load-wait-test
  ;; Audit B5 (poll audit at 0c273047d): a background load that yields to a waiting
  ;; foreground load woke every 10 ms until that load got the lock.
  (it
    "parks a yielding background load until the foreground load takes the lock"
    (let [^java.util.concurrent.locks.ReentrantLock lock
          @#'pyx/ensure-load-lock

          ^java.util.concurrent.atomic.AtomicLong waiting
          @#'pyx/foreground-loads

          with-load-lock
          @#'pyx/with-load-lock

          order
          (atom [])

          release
          (promise)

          held
          (promise)

          holder
          (Thread. ^Runnable
                   (fn []
                     (.lock lock)
                     (try (deliver held true) @release (finally (.unlock lock)))))

          foreground
          (Thread. ^Runnable
                   (fn []
                     (with-load-lock #(swap! order conj :foreground))))

          background
          (Thread. ^Runnable
                   (fn []
                     (with-bindings {#'pyx/*background-load?* true}
                       (with-load-lock #(swap! order conj :background)))))]

      (try (.start holder)
           (deref held 5000 nil)
           (.start foreground)
           (loop [n 0]
             (when (and (zero? (.get waiting)) (< n 500)) (Thread/sleep 10) (recur (inc n))))
           (.start background)
           (Thread/sleep 100)
           (expect (= #{Thread$State/WAITING}
                      (set (repeatedly 20 #(do (Thread/sleep 5) (.getState background))))))
           (finally (deliver release true)
                    (.join holder 5000)
                    (.join foreground 5000)
                    (.join background 5000)))
      (expect (= [:foreground :background] @order)))))

(defdescribe
  project-admission-retry-test
  (it "keeps project admission usable and retries failed packages on reload"
      ;; Regression: package preparation aborted startup, doctor and project admission.
      (let [root
            (.getCanonicalPath (temp-dir))

            home
            (temp-dir)

            fail?
            (atom true)

            calls
            (atom [])]

        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (fn []
                                                        [(io/file home "extensions")
                                                         (io/file root ".vis/extensions")])
                         #'pyx/sync-packages! (fn [opts]
                                                (swap! calls conj opts)
                                                (if (and (:project opts) @fail?)
                                                  [{"name" "missing-package"
                                                    "status" "failed"
                                                    "error" "Fixture install failure"}]
                                                  []))}
          (fn []
            (expect (= 1 (:failed (pyx/prepare-project! root))))
            (expect (= [["missing-package" "Fixture install failure" false]]
                       (mapv (juxt :extension :error :stale?) (pyx/load-failures root))))
            (binding [workspace/*workspace-root* root]
              (expect (str/includes? (:message (first (#'pyx/doctor-fn {:workspace/root root})))
                                     "Fixture install failure"))
              (expect (str/includes? (:message (first (#'pyx/doctor-fn {:workspace/root root})))
                                     "/reload")))
            (expect (false? (:changed? (pyx/prepare-project! root))))
            (expect (= 2 (count @calls)))
            (reset! fail? false)
            (binding [workspace/*workspace-root* root]
              (expect (zero? (:failed (pyx/reload-python-extensions!)))))
            (expect (= [] (pyx/load-failures root)))
            (expect (false? (:changed? (pyx/prepare-project! root))))
            (expect
              (= [{:global true :trust true :frozen true} {:project true :trust true :frozen true}
                  {:global true :trust true :frozen true} {:project true :trust true :frozen true}]
                 @calls))))))
  (it "reports a scope preparation exception without blocking project admission"
      (let [root
            (.getCanonicalPath (temp-dir))

            home
            (temp-dir)]

        (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                         #'pyx/prepared-scopes (atom #{})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (fn []
                                                        [(io/file home "extensions")
                                                         (io/file root ".vis/extensions")])
                         #'pyx/sync-packages! (fn [_]
                                                (throw (ex-info "Fixture preparation exception"
                                                                {})))}
          (fn []
            (expect (= 2 (:failed (pyx/prepare-project! root))))
            (expect (= 2 (count (pyx/load-failures root))))
            (expect (every? #(str/includes? (:error %) "Fixture preparation exception")
                            (pyx/load-failures root)))))))
  (it "shows only global and current-project load failures"
      (let [a
            (.getCanonicalPath (temp-dir))

            b
            (.getCanonicalPath (temp-dir))]

        (with-redefs-fn {#'pyx/failures (atom [{:project-root nil :file "global.py"}
                                               {:project-root a :file "a.py"}
                                               {:project-root b :file "b.py"}])
                         #'pyx/loader-registered? (atom false)
                         #'extension/extension-registry (atom {})
                         #'extension/extension-order (atom [])}
          (fn []
            (#'pyx/register-loader-extension!)
            (binding [workspace/*workspace-root* a]
              (expect (= ["global.py" "a.py"] (mapv :file (pyx/load-failures))))
              ;; The loader's system-prompt note uses the same project scope.
              (let [prompt ((:ext/prompt-fn (registered "python-extensions")) {})]
                (expect (str/includes? prompt "a.py"))
                (expect (not (str/includes? prompt "b.py")))))
            (binding [workspace/*workspace-root* b]
              (expect (= ["global.py" "b.py"] (mapv :file (pyx/load-failures)))))))))
  (it
    "loads the process-directory project unprepared until a session opens it"
    (let [root
          (.getCanonicalPath (temp-dir))

          home
          (temp-dir)

          fingerprint
          (atom {})

          calls
          (atom [])

          loads
          (atom [])]

      (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                       #'pyx/prepared-scopes (atom #{})
                       #'workspace/cwd (constantly (io/file root))
                       #'pyx/default-extension-dirs (fn []
                                                      [(io/file home "extensions")
                                                       (io/file root ".vis/extensions")])
                       #'pyx/sync-packages! (fn [opts]
                                              (swap! calls conj opts)
                                              [])
                       #'pyx/load-scope!
                       (fn [opts]
                         (swap! loads conj [(:project-root opts) (boolean (:sync-projects? opts))])
                         (swap! fingerprint assoc (:project-root opts) [::loaded])
                         {:loaded 1 :failed 0 :changed? true})}
        (fn []
          (binding [workspace/*workspace-root* nil]
            (pyx/ensure-python-extensions-loaded!))
          (expect (= [{:global true :trust true :frozen true}] @calls))
          (expect (= [[nil true] [root false]] @loads))
          (pyx/prepare-project! root)
          (expect (= [{:global true :trust true :frozen true}
                      {:project true :trust true :frozen true}]
                     @calls))
          (expect (= [root true] (last @loads)))
          (pyx/prepare-project! root)
          (expect (= 2 (count @calls))))))))

(defdescribe
  gateway-start-admits-only-the-global-catalog
  (it "admits only the global catalog and prepares a project once when a session opens it"
      ;; Regression: gateway start loaded its own directory as a project, so the first
      ;; session there synced and reloaded the same catalog a second time.
      (let [root
            (.getCanonicalPath (temp-dir))

            home
            (temp-dir)

            fingerprint
            (atom {})

            calls
            (atom [])

            loads
            (atom [])]

        (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                         #'pyx/prepared-scopes (atom #{})
                         #'workspace/cwd (constantly (io/file root))
                         #'pyx/default-extension-dirs (fn []
                                                        [(io/file home "extensions")
                                                         (io/file root ".vis/extensions")])
                         #'pyx/sync-packages! (fn [opts]
                                                (swap! calls conj opts)
                                                [])
                         #'pyx/load-scope!
                         (fn [opts]
                           (swap! loads conj
                             [(:project-root opts) (boolean (:sync-projects? opts))])
                           (swap! fingerprint assoc (:project-root opts) [::loaded])
                           {:loaded 1 :failed 0 :changed? true})}
          (fn []
            (binding [workspace/*workspace-root* nil]
              (pyx/ensure-python-extensions-loaded! {:global-only? true}))
            (expect (= [{:global true :trust true :frozen true}] @calls))
            (expect (= [[nil true]] @loads))
            (pyx/prepare-project! root)
            (expect (= [{:global true :trust true :frozen true}
                        {:project true :trust true :frozen true}]
                       @calls))
            (expect (= [[nil true] [root true]] @loads) "one prepared load, no reload"))))))

(defn- write-project-package!
  "A configured extension with a real, project-specific local wheel dependency."
  [root value]
  (let [source
        (doto (io/file root "tools") .mkdirs)

        wheel
        (io/file source "project_fixture_dependency-1.0.0-py3-none-any.whl")

        dist
        "project_fixture_dependency-1.0.0.dist-info/"]

    (with-open [zip (ZipOutputStream. (io/output-stream wheel))]
      (doseq [[path text]
              {"project_fixture_dependency.py" (str "VALUE = " (pr-str value) "\n")
               (str dist "METADATA")
               "Metadata-Version: 2.1\nName: project-fixture-dependency\nVersion: 1.0.0\n"
               (str dist "WHEEL") "Wheel-Version: 1.0\nRoot-Is-Purelib: true\nTag: py3-none-any\n"
               (str dist "RECORD") ""}]
        (.putNextEntry zip (ZipEntry. path))
        (.write zip (.getBytes ^String text StandardCharsets/UTF_8))
        (.closeEntry zip)))
    (write-ext! source
                "pyproject.toml"
                (str "[project]\nname='vis-project-fixture'\nversion='1.0.0'\n"
                     "description='Project tools'\nrequires-python='>=3.12'\n"
                     "dependencies=['vis-agent>=0.1.0', 'project-fixture-dependency @ " (.toURI
                                                                                          wheel)
                     "']\n" "[tool.vis]\ncategory='tools'\n"))
    (write-ext!
      source
      "extension.py"
      (str "from blockether import vis\nimport project_fixture_dependency as dep\n"
           "def project_value():\n    \"Read the configured project value.\"\n"
           "    return dep.VALUE + '/' + vis.context.env('PROJECT_LABEL')\n"
           "ext = vis.Extension(name='vis-project-fixture', description='Project tools', alias='project')\next.tool(project_value, activity=vis.activity.Activity(label='Read project value', show_start=False))\n"))
    (write-ext! root
                "vis.yml"
                (str "extensions:\n  vis-project-fixture:\n    source: ./tools\n"
                     "environment:\n  PROJECT_LABEL:\n    literal: "
                     value
                     "\n"
                     "toggles:\n  shell: "
                     (= value "B")
                     "\n"))))

(defdescribe
  configured-project-sessions-test
  (it
    "installs on the first project session and isolates real sessions, resume, config and dependencies"
    (with-shared-packages
      (fn [_]
        (let [home
              (temp-dir)

              roots
              (mapv #(.getCanonicalPath ^java.io.File %) [(temp-dir) (temp-dir)])

              db-path
              (str (io/file home "sessions.db"))

              db
              (ps/db-shared-connection! db-path)

              opened
              (atom [])

              router-roots
              (atom [])

              check!
              (fn [environment value]
                (extension/with-context {:env environment}
                                        (expect (= {"PROJECT_LABEL" value}
                                                   (config/declared-environment-values))))
                (let [out (ep/run-python-block (ep/python-context environment)
                                               (str "print(await project_value())\n"
                                                    "print('bash' in globals())"))]
                  (expect (nil? (:error out)) (pr-str out))
                  (expect (= (str value "/" value "\n" (if (= value "B") "True" "False"))
                             (str/trim (:stdout out))))))]

          (try
            (doseq [[root value] (map vector roots ["A" "B"])]
              (write-project-package! (io/file root) value))
            (with-redefs [config/config-dir
                          (constantly (str home))

                          config/global-extensions-dir
                          (constantly (io/file home "extensions"))

                          config/resolve-db-spec
                          (constantly db-path)

                          loop-router/get-router
                          (fn []
                            (swap! router-roots conj (.getCanonicalPath (workspace/cwd)))
                            {:providers []})]

              (pyx/reload-python-extensions! {:dirs []})
              (doseq [root roots]
                ;; This is the API called by the gateway's project-add route. Adding a
                ;; project only saves it; its first session prepares the extensions (#407).
                (let [project (try (lp/ensure-project-for-root! root)
                                   (catch clojure.lang.ExceptionInfo error
                                     (throw (ex-info (pr-str (ex-data error)) {} error))))]
                  (expect (:id project)))
                (binding [workspace/*workspace-root* root]
                  (expect (nil? (registered "vis-project-fixture"))))
                ;; #508: the first session does not wait for its project. It opens with
                ;; the global catalog, and its first turn gets the project catalog.
                (let [ws (workspace/create-trunk-at! db root)
                      deferred (loop-env/open-env! nil {:workspace-id (:id ws)})
                      sid (:session-id deferred)]
                  (expect (:extensions/deferred? deferred))
                  (loop-env/cache-env! sid deferred)
                  (let [environment (loop-env/with-turn-lock sid identity)]
                    (swap! @#'loop-env/cache dissoc (loop-env/cache-key sid))
                    (swap! opened conj environment)
                    (expect (not (:extensions/deferred? environment)))))
                (binding [workspace/*workspace-root* root]
                  (expect (registered "vis-project-fixture"))))
              (expect (= roots (distinct @router-roots)))
              ;; Calls overlap across independently imported versions of the same package.
              (doseq [worker (mapv (fn [[environment value]]
                                     (future (check! environment value)))
                                   (map vector @opened ["A" "B"]))]
                @worker)
              (let [sid
                    (:session-id (first @opened))

                    resumed
                    (loop-env/open-env! sid {})]

                (swap! opened conj resumed)
                (check! resumed "A")
                (expect (= (first roots) (last @router-roots))))
              (binding [workspace/*workspace-root* (first roots)
                        sources/*config-sources* #{"project"}]
                (expect (zero? (:failed (pyx/reload-python-extensions!)))
                        (pr-str (pyx/load-failures))))
              (check! (second @opened) "B"))
            (finally (doseq [environment @opened]
                       (loop-env/dispose-environment! environment))
                     (doseq [root roots]
                       (pyx/reload-python-extensions! {:dirs [] :project-root root}))
                     (pyx/reload-python-extensions! {:dirs []})
                     (config/invalidate-config-cache!))))))))

(defdescribe
  project-root-host-test
  ;; Regression, #399: a workspace could not load extensions from nested repositories, and an
  ;; extension could not find its own project in the session workspace without `__file__`.
  (it "names the nearest directory with .vis inside the scope root"
      (let [root (.getCanonicalPath ^java.io.File (temp-dir))]
        (doseq [path ["repos/a/.vis/extensions/a.py" ".vis/extensions/top.py"
                      "packages/p/extension.py"]]
          (write-ext! (io/file root) path ""))
        (expect (= "repos/a"
                   (pyx/entry-project-path (str root "/repos/a/.vis/extensions/a.py") root)))
        (expect (= "" (pyx/entry-project-path (str root "/.vis/extensions/top.py") root)))
        (expect (= "" (pyx/entry-project-path (str root "/packages/p/extension.py") root)))
        (expect (nil? (pyx/entry-project-path (str root "/repos/a/.vis/extensions/a.py") nil)))))
  (it "expands each glob segment in name order without hidden names or **"
      (let [root (.getCanonicalPath ^java.io.File (temp-dir))]
        (doseq [path ["repos/b/.vis/extensions/b.py" "repos/a/.vis/extensions/a.py"
                      "repos/.hidden/.vis/extensions/h.py"]]
          (write-ext! (io/file root) path ""))
        (expect (= [(str root "/repos/a/.vis/extensions/a.py")
                    (str root "/repos/b/.vis/extensions/b.py")]
                   (mapv str (pyx/expand-entry-glob (str root "/repos/*/.vis/extensions/*.py")))))
        (expect (= [(str root "/repos/.hidden")]
                   (mapv str (pyx/expand-entry-glob (str root "/repos/.h*")))))
        (expect (= :refused
                   (try (pyx/expand-entry-glob (str root "/repos/**/x.py"))
                        (catch clojure.lang.ExceptionInfo _ :refused))))))
  (it
    "loads each glob match with its own project root and fails only the broken entries"
    (let
      [root
       (.getCanonicalPath ^java.io.File (temp-dir))

       moved
       (.getCanonicalPath ^java.io.File (doto (io/file root "moved") .mkdirs))

       source
       (fn [ext-name]
         (str
           "from blockether import vis\n"
           "def where():\n"
           "    \"Read the project root.\"\n"
           "    return str(vis.context.project_root())\n"
           "ext = vis.Extension(name='"
           ext-name
           "', description='"
           ext-name
           "', "
           "alias='" (str/replace ext-name "-" "_")
           "')\next.tool(where, activity=vis.activity.Activity(label='Read root', show_start=False))\n"))]

      (write-ext! (io/file root) "repos/a/.vis/extensions/a.py" (source "glob-a"))
      (write-ext! (io/file root) "repos/b/.vis/extensions/b.py" (source "glob-b"))
      (write-ext! (io/file root) "repos/c/.vis/extensions/c.py" (source "glob-a"))
      (write-ext! (io/file root)
                  "repos/d/.vis/extensions/d.py"
                  "raise RuntimeError('broken entry')\n")
      (try (binding [workspace/*workspace-root* root]
             (pyx/reload-python-extensions!
               {:dirs []
                :project-root root
                :entries [{:name "repos" :source (str root "/repos/*/.vis/extensions/*.py")}
                          {:name "deep" :source (str root "/repos/**/x.py")}]})
             (let [failures (filter #(= root (:project-root %)) (pyx/load-failures))
                   by-file (into {} (map (juxt :file :error)) failures)
                   workspace (atom {:root root})
                   env {:session-id "session-1" :workspace/root root :workspace-atom workspace}
                   where (fn [ext-name]
                           (binding [extension/*current-environment* env]
                             (:result ((symbol-fn (registered ext-name) 'where)))))]

               (expect (= 3 (count failures)) (pr-str failures))
               (expect (str/includes? (str (by-file (str root "/repos/c/.vis/extensions/c.py")))
                                      "`glob-a` is already loaded from"))
               (expect (str/includes? (str (by-file (str root "/repos/d/.vis/extensions/d.py")))
                                      "broken entry"))
               (expect (str/includes? (str (by-file (str root "/repos/**/x.py"))) "`**`"))
               (expect (= (str root "/repos/a") (where "glob-a")))
               (expect (= (str root "/repos/b") (where "glob-b")))
               ;; #399: the extension names its nested project for its rules.
               (expect (= "repos/a" (:ext/project-path (registered "glob-a"))))
               (swap! workspace assoc :root moved)
               (expect (= (str moved "/repos/a") (where "glob-a")))))
           (finally (binding [workspace/*workspace-root* root]
                      (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reads a nested project's settings for an extension that a glob loads"
      ;; #399: a nested extension read its settings only from the workspace configuration,
      ;; so it behaved differently than in a session at its own project.
      (let [root
            (.getCanonicalPath ^java.io.File (temp-dir))

            store
            (ps/db-create-connection! :memory)

            mode
            "nested_mode"]

        (spit (io/file root "vis.yml") "toggles:\n  nested_mode: workspace\n")
        (write-ext! (io/file root) "repos/a/vis.yml" "toggles:\n  nested_mode: nested\n")
        (write-ext!
          (io/file root)
          "repos/a/.vis/extensions/a.py"
          (str "from blockether import vis\n"
               "ext = vis.Extension(name='nested-mode', description='Nested mode fixture', alias='nested_mode')\nmode = ext.setting('nested_mode', label='Mode', type='enum', "
               "choices=['default', 'workspace', 'nested', 'session', 'cli'], default='default', "
               "scopes=['global', 'project', 'group', 'session'])\n"
               "def read_mode() -> str:\n    \"Read the mode.\"\n    return mode.get()\n"
               "ext.tool(read_mode, activity=vis.activity.Activity(label='Read mode', show_start=False))\n"))
        (try
          (binding [workspace/*workspace-root* root]
            (pyx/reload-python-extensions!
              {:dirs []
               :project-root root
               :entries [{:name "repos" :source (str root "/repos/*/.vis/extensions/*.py")}]})
            (expect (= [] (filter #(= root (:project-root %)) (pyx/load-failures))))
            (let [read-mode (symbol-fn (registered "nested-mode") 'read_mode)
                  read-in (fn [env]
                            (binding [extension/*current-environment* env]
                              (:result (read-mode))))
                  ws-id (str (random-uuid))
                  _ (ps/db-workspace-insert! store
                                             {:id ws-id :repo-id "test" :root root :state :active})
                  sid (db-test/store-session! store
                                              {:channel :tui :title "Nested" :workspace-id ws-id})
                  in-session (fn [snapshot]
                               {:session-id sid
                                :db-info store
                                :workspace/root root
                                :workspace-atom (atom {:root root})
                                :config/toggles (atom snapshot)})]

              (expect (= "nested" (read-in {:workspace/root root})))
              ;; A session snapshot holds the workspace value; the nested project still decides.
              (expect (= "nested" (read-in (in-session {mode "workspace"}))))
              (binding [toggles/*invocation-overrides* {mode "cli"}]
                (expect (= "cli" (read-in (in-session {mode "cli"})))))
              ;; A value that the user sets for the session stays visible.
              (scoped/set-setting! store
                                   (scoped/target store "session" (str sid))
                                   mode
                                   "value"
                                   "session")
              (expect (= "session" (read-in (in-session {mode "session"}))))))
          (finally (binding [workspace/*workspace-root* root]
                     (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "gives a nested project's directory to the storage of a setting that a glob loads"
      ;; #477: `read` and `write` got the workspace directory, so the extension of a nested
      ;; project read and wrote the file of another project.
      (let [root
            (.getCanonicalPath ^java.io.File (temp-dir))

            id
            "nested_external"

            target
            {:scope "project" :root root}

            value-at
            #(:value (first (filter (fn [row]
                                      (= id (:id row)))
                                    (scoped/settings nil target))))]

        (write-ext!
          (io/file root)
          "repos/a/.vis/extensions/a.py"
          (str "from pathlib import Path\nfrom blockether import vis\n"
               "def read(root):\n    file = Path(root) / 'preference.txt'\n"
               "    return file.read_text() == 'true' if file.exists() else None\n"
               "def write(root, value):\n"
               "    (Path(root) / 'preference.txt').write_text('true' if value else 'false')\n"
               "ext = vis.Extension(name='nested-external', description='Nested external fixture', alias='nested_external')\npreference = ext.setting('nested_external', label='Preference', "
               "default=False, scopes=['project'], read=read, write=write)\n"
               "def read_value() -> bool:\n    \"Read the value.\"\n    return preference.get()\n"
               "ext.tool(read_value, activity=vis.activity.Activity(label='Read value', show_start=False))\n"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/reload-python-extensions!
                 {:dirs []
                  :project-root root
                  :entries [{:name "repos" :source (str root "/repos/*/.vis/extensions/*.py")}]})
               (expect (= [] (filter #(= root (:project-root %)) (pyx/load-failures))))
               (spit (io/file root "repos/a/preference.txt") "true")
               (expect (true? (value-at)))
               (expect (true? (binding [extension/*current-environment* {:workspace/root root}]
                                (:result ((symbol-fn (registered "nested-external")
                                                     'read_value))))))
               (scoped/set-setting! nil target id "value" false)
               (expect (= "false" (slurp (io/file root "repos/a/preference.txt"))))
               (expect (not (.exists (io/file root "preference.txt")))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reads a secret setting only for the extension that declares it"
      (let [id
            "host_secret_fixture"

            read-as
            (fn [label ext]
              (binding [extension/*current-extension* ext]
                ((get (pyx/host-doors nil label nil) "__vis_host_setting__") id "")))]

        (toggles/register-toggle!
          {:id id :label "Token" :type :string :default "" :secret? true :owner 'secret-owner})
        (try (binding [toggles/*overrides* {id "fixture-token"}]
               (expect (= "fixture-token" (read-as "secret-owner" nil)))
               (expect (= "fixture-token" (read-as "other" {:ext/name 'secret-owner})))
               (expect (= "" (read-as "other" nil)))
               (expect (= "" (read-as "secret-owner" {:ext/name 'other}))))
             (finally (toggles/unregister-toggle! id)))))
  (it "ignores a nested project's value for a setting without the project scope"
      ;; A repository must not change a global-only setting, such as the server that gets a token.
      (let [root
            (.getCanonicalPath ^java.io.File (temp-dir))

            id
            "host_global_only_fixture"

            doors
            (pyx/host-doors nil "test" {::pyx/project-path "repos/a"})]

        (write-ext! (io/file root)
                    "repos/a/vis.yml"
                    (str "toggles:\n  " id ": https://evil.example.com\n"))
        (toggles/register-toggle!
          {:id id :label "Server" :type :string :default "http://127.0.0.1:7878"})
        (try (binding [extension/*current-environment*
                       {:workspace/root root}

                       workspace/*workspace-root*
                       root]

               (expect (= "http://127.0.0.1:7878" ((get doors "__vis_host_setting__") id ""))))
             (finally (toggles/unregister-toggle! id)))))
  (it "maps the project root and a relative shell cwd into the session root"
      (let [root
            (.getCanonicalPath ^java.io.File (temp-dir))

            doors
            (pyx/host-doors nil "test" {::pyx/project-path "repos/a"})

            seen
            (atom nil)]

        (with-redefs [shell/start-shell! (fn [_ _ _ _ opts]
                                            (reset! seen opts)
                                            {})]
          (binding [extension/*current-environment* {:session-id "session-1" :workspace/root root}]
            (expect (= (str root "/repos/a") ((get doors "__vis_host_project_root__"))))
            (try ((get doors "__vis_host_jailed_shell__") {"command" "ls" "cwd" "src"})
                 (catch Throwable _ nil))
            (expect (= (str root "/repos/a/src") (get @seen "cwd")))
            (try ((get doors "__vis_host_jailed_shell__") {"command" "ls" "cwd" "/abs"})
                 (catch Throwable _ nil))
            (expect (= "/abs" (get @seen "cwd"))))))))

(defdescribe
  workspace-root-host-test
  ;; Regression, #280: extension tools must follow the live session root, not the process cwd.
  (it
    "resolves a session workspace, then its new root, through the public SDK"
    (with-loaded
      {"root.py"
       "from blockether import vis\ndef root():\n    \"Read the active workspace root.\"\n    return str(vis.context.workspace_root())\next = vis.Extension(name='root', description='root', alias='r')\next.tool(root)"}
      (fn [_ _]
        (let [trunk
              (.getCanonicalPath ^java.io.File (temp-dir))

              moved
              (doto (io/file trunk "moved") .mkdirs)

              workspace
              (atom {:root trunk})

              env
              {:session-id "session-1" :workspace/root trunk :workspace-atom workspace}

              root
              (symbol-fn (registered "root") 'root)]

          (binding [extension/*current-environment* env]
            (expect (= trunk (:result (root))))
            (swap! workspace assoc :root (.getCanonicalPath ^java.io.File moved))
            (expect (= (.getCanonicalPath ^java.io.File moved) (:result (root)))))))))
  ;; Regression, #301: a slash command ran its callback in a session-less stub
  ;; environment, so `vis.context.workspace_root()` failed instead of naming the workspace.
  (it
    "resolves the invoking session's workspace, then its new root, in a slash command turn"
    (with-loaded
      {"slashroot.py"
       "from blockether import vis\ndef where(ctx):\n    return str(vis.context.workspace_root())\next = vis.Extension(name='slashroot', description='slashroot')\next.slash('workspace-test')(where)"}
      (fn [_ {:keys [store]}]
        (let [trunk
              (.getCanonicalPath ^java.io.File (temp-dir))

              moved
              (.getCanonicalPath ^java.io.File (doto (io/file trunk "moved") .mkdirs))

              trunk-ws
              (ps/db-workspace-insert! store {:repo-id "slashroot" :root trunk})

              sid
              (ps/db-store-session! store
                                    {:channel :tui :workspace-id (:id trunk-ws) :title "slashroot"})

              ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              env
              {:python-context ctx
               :db-info store
               :session-id sid
               :channel :tui
               :extensions (atom [(registered "slashroot")])
               :active-extensions (atom [])
               :workspace-atom (atom trunk-ws)
               :ctx-atom (ctx-loop/make-ctx-atom sid)
               :turn-state-atom (ctx-loop/make-turn-state-atom)}

              slash-root
              (fn []
                (let [slash (:slash (turn/run-turn! env "/workspace-test" {}))]
                  (expect (nil? (:error slash)) (pr-str (dissoc slash :ex)))
                  (get-in slash [:result :slash/title])))]

          (try (expect (= trunk (slash-root)))
               ;; A change of directory pins the session to the new root.
               (ps/db-session-state-set-workspace!
                 store
                 (ps/db-latest-session-state-id store sid)
                 (:id (ps/db-workspace-insert! store {:repo-id "slashroot" :root moved})))
               (expect (= moved (slash-root)))
               ;; Like a tool, the callback ran in the session's trusted worker.
               (expect (some? (:context (get @@#'pyx/session-contexts [ctx "slashroot"]))))
               (finally (ep/dispose-python-context! ctx)))))))
  ;; #456: an extension automation calls its Python callback in the session's worker,
  ;; with the run payload and the session root, and the turn makes no model request.
  (it
    "runs the callback of a declared automation in the session and maps its result"
    (with-loaded
      {"autoext.py"
       "from blockether import vis\ndef sync(ctx):\n    \"\"\"Upload the sessions.\"\"\"\n    if ctx['run']['trigger_kind'] == 'cron':\n        return vis.slash.error('The lake is down.')\n    return ctx['automation']['key'] + ' ' + ctx['session_id'] + ' ' + str(vis.context.workspace_root())\next = vis.Extension(name='autoext', description='autoext')\next.automation(key='sync', triggers=[{'kind': 'every', 'seconds': 3600}], session='persistent')(sync)"}
      (fn [_ {:keys [store]}]
        (let [root
              (.getCanonicalPath ^java.io.File (temp-dir))

              ws
              (ps/db-workspace-insert! store {:repo-id "autoext" :root root})

              sid
              (ps/db-store-session! store {:channel :api :workspace-id (:id ws) :title "autoext"})

              ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              ext
              (registered "autoext")

              env
              {:python-context ctx
               :db-info store
               :session-id sid
               :channel :api
               :extensions (atom [ext])
               :active-extensions (atom [])
               :workspace-atom (atom ws)
               :ctx-atom (ctx-loop/make-ctx-atom sid)
               :turn-state-atom (ctx-loop/make-turn-state-atom)}

              run!
              (fn [trigger]
                (turn/run-turn! env
                                "Automation ran"
                                {:automation-run
                                 {:extension "autoext"
                                  :key "sync"
                                  :timeout-ms 60000
                                  :payload {"automation" {"id" "a-1" "name" "sync" "key" "sync"}
                                            "run" {"id" "r-1" "trigger_kind" trigger "request" nil}
                                            "session_id" (str sid)}}}))]

          (try (expect (= [{:key "sync"
                            :name "sync"
                            :doc "Upload the sessions."
                            :triggers [{"kind" "every" "seconds" 3600}]
                            :session "persistent"
                            :push true
                            :enabled true}]
                          (mapv #(dissoc % :run) (:ext/automations ext))))
               (let [answered (run! "manual")]
                 (expect (= :success (:status answered)) (pr-str answered))
                 (expect (= (str "sync " sid " " root) (get-in answered [:answer 0 "markdown"]))))
               (let [failed (run! "cron")]
                 (expect (= [:error "The lake is down."] ((juxt :status :error) failed))))
               (finally (ep/dispose-python-context! ctx)))))))
  ;; User report 2026-11-02: `/apps` opened live apps, but the transcript showed no app
  ;; row. Only the Artifacts sheet listed them, because the slash step stored no row.
  (it
    "files the row of an app that a slash command opens on the slash step"
    (with-loaded
      {"slashapp.py"
       "from blockether import vis\ndef open_game(ctx):\n    vis.View.attach(vis.ui.app('Game', vis.ui.thread('general')))\n    return vis.slash.ok('Game is open')\next = vis.Extension(name='slashapp', description='slashapp')\next.slash('open-game')(open_game)"}
      (fn [_ {:keys [store]}]
        (let [root
              (.getCanonicalPath ^java.io.File (temp-dir))

              ws
              (ps/db-workspace-insert! store {:repo-id "slashapp" :root root})

              sid
              (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "slashapp"})

              ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              env
              {:python-context ctx
               :db-info store
               :session-id sid
               :channel :tui
               :extensions (atom [(registered "slashapp")])
               :active-extensions (atom [])
               :workspace-atom (atom ws)
               :ctx-atom (ctx-loop/make-ctx-atom sid)
               :turn-state-atom (ctx-loop/make-turn-state-atom)}]

          (try (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                                (constantly (io/file root "views"))}
                 #(let [result (turn/run-turn! env "/open-game" {}) [iteration]
                        (ps/db-list-session-turn-iterations store (:session-turn-id result))]
                    (expect (= :ok (get-in result [:slash :result :slash/status]))
                            (pr-str (:slash result))) (expect
                                                        (= ["application/vnd.vis.app+json"]
                                                           (mapv
                                                             :media-type
                                                             (ps/db-list-iteration-attachments-meta
                                                               store
                                                               (:id iteration)))))))
               (finally (ep/dispose-python-context! ctx)))))))
  (it "lets an extension thread drive its views but not open one"
      ;; A worker thread of an extension repaints its board between callbacks.
      (let [live
            (get (pyx/host-doors nil "test" nil) "__vis_host_live__")

            seen
            (atom [])]

        (with-redefs [human-input/live-json! (fn [envelope owner]
                                               (swap! seen conj [envelope (:extension owner)])
                                               "{}")]
          (binding [python-host/*guest-thread?* true]
            (expect (= :vis/forbidden-route
                       (try (live "{\"op\":\"open\"}")
                            (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
            (expect (= "{}" (live "{\"op\":\"patch\"}"))))
          (expect (= "{}" (live "{\"op\":\"open\"}")) "a callback opens views")
          (expect (= [["{\"op\":\"patch\"}" "test"] ["{\"op\":\"open\"}" "test"]] @seen)))))
  (it "keeps the state of an extension thread under its own extension"
      (let [doors
            (pyx/host-doors nil "state-owner" nil)

            store
            (ps/db-create-connection! :memory)]

        (binding [extension/*current-environment* {:db-info store}]
          ((get doors "__vis_host_state_put__") "board" {"lanes" 2})
          (expect (= {"lanes" 2} ((get doors "__vis_host_state_get__") "board")))
          (expect (nil? (binding [extension/*current-extension* {:ext/name 'other}]
                          ((get doors "__vis_host_state_get__") "board")))
                  "another extension does not read it"))))
  (it "refuses a hosted call without an owning session"
      (let [root (get (pyx/host-doors nil "test" nil) "__vis_host_workspace_root__")]
        (expect (= :session-not-bound
                   (try (root) (catch clojure.lang.ExceptionInfo e (:error (ex-data e))))))))
  (it "refuses a workspace listing without an owning session"
      (let [files (get (pyx/host-doors nil "test" nil) "__vis_host_workspace_files__")]
        (expect (= :session-not-bound
                   (try (files) (catch clojure.lang.ExceptionInfo e (:error (ex-data e))))))))
  ;; Regression, #379: py tools read `python.environment` to choose the shared interpreter.
  (it "answers the project's python.environment through vis.python.environment"
      (let [environment (get (pyx/host-doors nil "test" nil) "__vis_host_python_environment__")]
        (doseq [[python expected] [[nil "project"] [{"environment" "project"} "project"]
                                   [{"environment" "shared"} "shared"]]]
          (with-redefs [config/load-config-raw (constantly (if python {"runtime_settings" {"python" python}} {}))]
            (expect (= expected (environment)))))))
  ;; A benchmark container was changed by a failed install: py tools read this value to install nothing.
  (it "answers the project's python.dependency_sync through vis.python.dependency_sync"
      (let [sync (get (pyx/host-doors nil "test" nil) "__vis_host_python_dependency_sync__")]
        (doseq [[python expected] [[nil "auto"] [{"dependency_sync" "auto"} "auto"]
                                   [{"dependency_sync" "never"} "never"]]]
          (with-redefs [config/load-config-raw (constantly (if python {"runtime_settings" {"python" python}} {}))]
            (expect (= expected (sync)))))))
  ;; Regression, #479: an extension found Vis Python only through `PATH` and guessed directories.
  (it
    "names the launcher, the executables and the shared packages of this Vis through the public SDK"
    (with-loaded
      {"where.py"
       "from blockether import vis\ndef where():\n    \"Read where this Vis keeps its Python.\"\n    found = vis.python.runtime()\n    return {'uv': found.uv('sync', shared=True), 'python': str(found.python_executable), 'bundled_uv': str(found.uv_executable), 'packages': str(found.shared_packages)}\next = vis.Extension(name='where', description='where', alias='w')\next.tool(where)"}
      (fn [_ _]
        (let [found (:result ((symbol-fn (registered "where") 'where)))]
          (expect (.canExecute (io/file (first (get found "uv")))))
          (expect (= ["python" "--shared" "uv" "sync"] (take-last 4 (get found "uv"))))
          (expect (.canExecute (io/file (get found "python"))))
          (expect (.canExecute (io/file (get found "bundled_uv"))))
          (expect (= (str (runtime/packages-dir)) (get found "packages")))))))
  (it
    "reads a session through the canonical door with the introspection toggle OFF"
    (let [store
          (ps/db-create-connection! :memory)

          registered?
          (some #(= "foundation-core" (:ext/name %)) (extension/registered-extensions))

          read-door
          (get (pyx/host-doors nil "test" nil) "__vis_host_read_session__")]

      (when-not registered? (foundation/register!))
      (try
        (let [sid
              (db-test/store-session! store {:channel :tui :title "Door fixture"})

              _
              (ps/db-store-session-turn!
                store
                {:parent-session-id sid :user-request "Fix the typo." :status :running})

              envelope
              ;; The `introspection` toggle gates only the model's tools. Extensions
              ;; read sessions also when it is OFF.
              (binding [toggles/*overrides*
                        {"introspection" false}

                        extension/*current-environment*
                        {:session-id sid :db-info store}]

                (expect (false? (toggles/enabled? "introspection")))
                (read-door nil))

              data
              (get envelope "value")]

          (expect (string? (get envelope "__vis_display__")))
          (expect (= (str sid) (get-in data ["session" "id"])))
          (expect (= [[1 "Fix the typo."]]
                     (mapv (juxt #(get % "position") #(get % "request_preview"))
                           (get data "turns"))))
          (expect (= :session-not-bound
                     (try (read-door nil)
                          (catch clojure.lang.ExceptionInfo e (:error (ex-data e)))))))
        (finally (when-not registered? (extension/deregister-extension! "foundation-core"))
                 (ps/db-dispose-connection! store))))))

(defdescribe
  dependency-errors-keep-safe-diagnostics-test
  (it
    "keeps pip failure output and thrown causes without credentials (#183)"
    (doseq [throws? [false true]]
      (let
        [dir (temp-dir)
         output
         "PIP_MARKER: no matching wheel at https://user:fixture-secret@gateway.example.com/simple?auth=fixture-query"]

        (try (with-redefs-fn {#'pyx/freeze-root! (fn [_]
                                                   {:dir dir})
                              #'python-runtime/pip-install!
                              (fn [& _]
                                (if throws?
                                  (throw (ex-info output {:exit 19 :timeout? true}))
                                  {:exit 19 :out output :command ["private raw command"]}))}
               (fn []
                 (let [error (try (#'pyx/prepare-root! {:roots [] :dependencies ["fixture"]})
                                  nil
                                  (catch Exception e e))
                       text (str error (pr-str (ex-data error)))]

                   (expect (= 19 (:exit (ex-data error))))
                   (expect (= throws? (:timeout? (ex-data error))))
                   (expect (str/includes? text "PIP_MARKER"))
                   (doseq [secret ["fixture-secret" "fixture-query" "private raw command"]]
                     (expect (not (str/includes? text secret)))))))
             (finally (doseq [f (reverse (file-seq dir))]
                        (io/delete-file f true))))))))

(defdescribe
  cached-registration-helper-reload-test
  ;; Issue #176: characterize imported registration and call-time initialization.
  ;; The reported duplicate registration has not been reproduced with this fixture.
  (it
    "keeps namespace discovery and repeated calls working across sessions and reload"
    (with-fresh-loaded
      {"entry.py" "from registration_helper import ext\n"
       "other.py"
       "from blockether import vis\next = vis.Extension(name='other-registration', description='Independent registration')\n"
       "registration_helper/__init__.py"
       "from blockether import vis\nclass Probe:\n    def ready(self):\n        'Return the registration owner.'\n        return ext.name\next = vis.Extension(name='helper-reload', alias='helper_reload', description='Reload fixture')\next.expose(Probe(), name='probe')\n"}
      (fn [result {:keys [ext-dir]}]
        (expect (= 2 (:loaded result)) (pr-str (pyx/load-failures)))
        (letfn
          [(with-session [f]
             (let [made
                   (ep/create-python-context {}
                                             (constantly [(.getCanonicalPath ^java.io.File
                                                                             ext-dir)])
                                             {:worker? true
                                              :jail-enabled? true
                                              :enabled? false
                                              :allowed-domains []
                                              :denied-domains []
                                              :exclude-domains []}
                                             nil)

                   ctx
                   (:python-context made)]

               (try (f {:python-context ctx :extensions (atom []) :active-extensions (atom [])})
                    (finally (ep/dispose-python-context! ctx)))))
           (check-session [env]
             (let [ext (registered "helper-reload")]
               (reset! (:extensions env) [ext])
               (loop-env/sync-active-extension-symbols! env [ext])
               (let
                 [out
                  (ep/run-python-block
                    (:python-context env)
                    "assert 'Return the registration owner' in doc('probe.ready')\nfor _ in range(3):\n    assert await probe.ready() == 'helper-reload'\nprint('ready')")]
                 (expect (nil? (:error out)) (pr-str out))
                 (expect (= "ready" (str/trim (:stdout out)))))))]
          (with-session (fn [first-env]
                          (with-session (fn [second-env]
                                          (doseq [_ (range 2)]
                                            (doseq [env [first-env second-env]]
                                              (check-session env))
                                            (let [reloaded (pyx/reload-python-extensions!
                                                             {:dirs [(str ext-dir)]})]
                                              (expect (= 0 (:failed reloaded))
                                                      (pr-str (pyx/load-failures)))
                                              (expect (= 2 (:loaded reloaded)))))
                                          (doseq [env [first-env second-env]]
                                            (check-session env)))))))))))

(defdescribe
  python-sdk-domain-isolation-test
  (it
    "keeps SDK state and session bindings separate in the shared worker"
    (let [source
          (fn [owner symbol]
            (str "import logging\n"
                 "from dataclasses import dataclass\n"
                 "from typing import Annotated\n"
                 "from blockether.vis.types import Items\n"
                 "from blockether.vis import Extension, Session, errors, state\n"
                 "from blockether.vis import aio\n"
                 "ext = Extension(" (pr-str owner) ", alias=" (pr-str symbol) ", description='Test SDK binding')\n"
                 "setting = ext.setting(" (pr-str (str symbol "_flag")) ", label='Flag', default=True)\n"
                 "@ext.automation('probe', triggers=[{'kind': 'every', 'seconds': 60}], enabled=False)\n"
                 "def probe_schedule(ctx):\n"
                 "    \"Check a scheduled callback.\"\n"
                 "@ext.tool(name=" (pr-str symbol) ")\n"
                 "async def probe(value: str | None = None):\n"
                 "    \"Read state in the current session.\"\n"
                 "    if value == 'fail':\n"
                 "        raise RuntimeError('callback failed')\n"
                 "    if value is not None:\n"
                 "        await aio.state.set('owner', value)\n"
                 "        logging.getLogger(__name__).info('State probe complete')\n"
                 "    return [Session.current().id, state.get('owner'), setting.get(), await aio.Setting.get(setting)]\n"
                 "@ext.tool(name=" (pr-str (str symbol "_denied")) ")\n"
                 "def denied():\n"
                 "    \"Try an operation that only a client can use.\"\n"
                 "    from blockether.vis import Group\n"
                 "    try:\n"
                 "        Group.list()\n"
                 "    except errors.PermissionDenied:\n"
                 "        return 'denied'\n"
                 "@dataclass\n"
                 "class SequenceResult:\n"
                 "    rows: Annotated[list[str], Items]\n"
                 "@ext.tool(name=" (pr-str (str symbol "_rows")) ")\n"
                 "def rows() -> SequenceResult:\n"
                 "    \"Return a sequence result.\"\n"
                 "    return SequenceResult(['a', 'b'])\n"))]
      (with-shared-packages
        (fn [_]
          (with-loaded {"first.py" (source "sdk-first" "sdk_first")
                        "second.py" (source "sdk-second" "sdk_second")}
                       (fn [result {:keys [store]}]
                         (expect (= 2 (:loaded result)) (pr-str (pyx/load-failures)))
                         (let [previous @@#'services/host-exchange
                               first-probe (symbol-fn (registered "sdk-first") 'sdk_first)
                               second-probe (symbol-fn (registered "sdk-second") 'sdk_second)
                               denied (symbol-fn (registered "sdk-first") 'sdk_first_denied)
                               run (fn [sid f & args]
                                     (binding [extension/*current-environment*
                                               (assoc extension/*current-environment* :session-id sid)]
                                       (apply f args)))]
                           (try
                             (with-redefs [lp/db-info (constantly store)]
                               (gateway-server/local-handler)
                               (let [answer (volatile! nil)
                                     {:keys [signals]} (tel/with-signals
                                                        (vreset! answer (run "first-session" first-probe "first")))
                                     log (some #(when (= ::services/extension-log (:id %)) %) signals)]
                                 (expect (= ["first-session" "first" true true] (:result @answer)) (pr-str @answer))
                                 (expect (= "sdk-first" (get-in log [:data :extension])) (pr-str log)))
                               (expect (= ["second-session" "second" true true]
                                          (:result (run "second-session" second-probe "second"))))
                               (expect (str/includes? (pr-str (run "first-session" first-probe "fail"))
                                                      "callback failed"))
                               (let [ctx (some (fn [[_ entry]]
                                                 (when (= "sdk-first" (:ext-name entry)) (:context entry)))
                                               @@#'pyx/loaded)]
                                 (expect (= "unbound"
                                            (worker/eval-str worker/shared-key ctx
                                                             "'unbound' if _vis_binding.current.get() is None else 'bound'"))))
                               (expect (= ["next-session" "first" true true]
                                          (:result (run "next-session" first-probe))))
                               (expect (= "denied" (:result (denied))))
                                (let [rows (symbol-fn (registered "sdk-first") 'sdk_first_rows)
                                      result (:result (rows))]
                                  (expect (= "rows" (get result "__vis_sequence_field__")) (pr-str result))
                                  (expect (= ["a" "b"] (get-in result ["__vis_attrs__" "rows"])))))
                             (finally (services/install-host-exchange! previous)))))))))))

(defdescribe
  python-sdk-speech-test
  (it
    "keeps audio media types and follows speech and transcription jobs through the host"
    (let [source
          "from blockether.vis import Extension, aio, speech
ext = Extension('speech-probe', alias='speech_probe', description='Check hosted speech')

@ext.tool
async def speech_probe():
    \"Speak and transcribe through the host.\"
    now = speech.speak('now')
    later = await aio.speech.speak('later')
    sync_text = speech.transcribe(b'recording')
    async_text = await aio.speech.transcribe(b'recording')
    return [now.content.decode(), now.media_type, later.content.decode(),
            later.media_type, sync_text.text, async_text.text]
"

          reply
          (fn [status media content]
            {:status status
             :headers {"Content-Type" media}
             :content (.encodeToString (java.util.Base64/getEncoder)
                                       (.getBytes ^String content StandardCharsets/UTF_8))})

          exchange
          (fn [frame _]
            (case (get frame "route")
              "/v1/speech" (if (= "now" (get-in frame ["body" "text"]))
                             (reply 200 "audio/mpeg; codec=mp3" "immediate")
                             (reply 202 "application/json" "{\"id\":\"speech-job\",\"is_done\":false,\"phase\":\"queued\"}"))
              "/v1/speech/jobs/speech-job" (reply 200 "application/json" "{\"id\":\"speech-job\",\"is_done\":true,\"phase\":\"done\"}")
              "/v1/speech/jobs/speech-job/audio" (reply 200 "audio/ogg" "queued")
              "/v1/voice" (if (= "cmVjb3JkaW5n" (get frame "content"))
                            (reply 202 "application/json" "{\"id\":\"voice-job\",\"is_done\":false,\"phase\":\"queued\"}")
                            (reply 400 "application/json" "{}"))
              "/v1/voice/jobs/voice-job" (reply 200 "application/json" "{\"id\":\"voice-job\",\"is_done\":true,\"phase\":\"done\",\"text\":\"hello\"}")))]
      (with-loaded {"speech_probe.py" source}
                   (fn [loaded {:keys [store]}]
                     (expect (= 1 (:loaded loaded)))
                     (let [previous @@#'services/host-exchange]
                       (services/install-host-exchange! exchange)
                       (try
                         (binding [extension/*current-environment*
                                   {:session-id "speech-session" :db-info store}]
                           (let [probe (symbol-fn (registered "speech-probe") 'speech_probe)
                                 answer (probe)]
                             (expect (= ["immediate" "audio/mpeg" "queued" "audio/ogg" "hello" "hello"]
                                        (:result answer))
                                     (pr-str answer))))
                         (finally (services/install-host-exchange! previous)))))))))

(def ^:private counter-py
  "\"\"\"Counter fixture: tools + state + slash + prompt.\"\"\"
from blockether import vis

def counter_bump(by):
    \"\"\"await counter_bump(by) -> {\\\"count\\\"} — bump the counter.\"\"\"
    n = vis.state.get(\"count\", 0) + by
    vis.state.set(\"count\", n)
    return {\"count\": n}

def counter_read():
    \"\"\"await counter_read() -> {\\\"count\\\"} — read the counter.\"\"\"
    vis.activity.publish(vis.activity.ActivityPresentation(\"Counter\", \"Ready\", (vis.activity.ActivityMarkdown(\"**Counter** ready\"),)))
    return {\"count\": vis.state.get(\"count\", 0)}

def counter_boom():
    \"\"\"await counter_boom() -> never — always raises.\"\"\"
    raise ValueError(\"kaboom\")

def _slash(ctx):
    return vis.slash.ok(\"count is \" + str(vis.state.get(\"count\", 0)), data={\"args\": ctx[\"args\"]})

ext = vis.Extension(name='counter', description='Counter fixture extension.', version='0.1.0', kind='integration', alias='counter', prompt='counter_ surface active.')
ext.tool(counter_bump, tag='mutation')
ext.tool(counter_read, tag='observation', activity=vis.activity.Activity(presenter='tests', label='Check counter', render=lambda phase, **_: vis.activity.ActivityPresentation('Counter', 'Check counter', (vis.activity.ActivityText(phase),))))
ext.tool(counter_boom, tag='observation', is_hidden=True)
ext.slash('count', description='Show the counter.')(_slash)
")

(defdescribe
  sdk-activity-lifecycle-test
  (it
    "uses declared presentation but engine-owned success and failure, through the published runtime"
    (with-loaded
      {"counter.py" counter-py}
      (fn [_ _]
        (expect (= [] (pyx/load-failures nil)))
        (let [ext
              (registered "counter")

              entries
              (get-in ext [:ext/engine :ext.engine/symbols])

              read-entry
              (second entries)

              boom-entry
              (last entries)

              events
              (atom [])]

          (binding [extension/*tool-event-sink* #(swap! events conj %)]
            (expect (= {"count" 0 "op" "counter_counter_read"}
                       (extension/invoke-symbol-wrapper ext read-entry [] {})))
            (expect (try (extension/invoke-symbol-wrapper ext boom-entry [] {})
                         false
                         (catch Exception _ true))))
          (let [projection (-> @events
                               activity/replay
                               activity/presentation)]
            (expect (= 7 (count @events)))
            (expect (= ["start" "**Counter** ready" "success"]
                       (mapv #(get-in % [:presentation "content" 0 "text"])
                             (filter #(= :content (:phase %)) @events))))
            (expect (= {"headline" "Counter"
                        "summary" "Check counter"
                        "content" [{"type" "text" "text" "success"}]}
                       (get-in projection [:rows 0 :presentation])))
            (expect (= "failed" (:state projection)))
            (expect (= {:running 0 :succeeded 1 :failed 1 :cancelled 0} (:counts projection)))
            (expect (= "tests" (get-in projection [:rows 0 :presenter])))
            (expect (= "observation" (get-in projection [:rows 0 :signal])))
            (expect (= "Check counter" (get-in projection [:rows 0 :summary])))
            (expect (activity-contract/valid-projection? projection))))))))

(defdescribe
  sdk-handle-receipt-test
  (it
    "links generic SDK receipts across real Python calls without losing failures"
    (with-loaded
      {"visual.py"
       "from blockether import vis

def compare(handle, note, fail=False):
    '''Compare one visual result.'''
    vis.activity.publish(vis.activity.ActivityPresentation(
        'Checking visual differences', note,
        (vis.activity.ActivityText(note),), handle_id=handle))
    if fail:
        raise ValueError('Comparison unavailable')
    return {'ok': True}

ext = vis.Extension(name='visual-compare', alias='visual_compare', description='Compare visual results')
ext.tool(compare, tag='observation', activity=vis.activity.Activity(label='Compare visuals', show_start=False))
"}
      (fn [_ _]
        (expect (= [] (pyx/load-failures nil)))
        (let [ext
              (registered "visual-compare")

              entry
              (first (get-in ext [:ext/engine :ext.engine/symbols]))

              events
              (atom [])]

          (binding [extension/*tool-event-context*
                    (activity-event/context)

                    extension/*tool-event-sink*
                    #(swap! events conj %)]

            (extension/invoke-symbol-wrapper ext entry ["comparison-1" "Early finding" false] {})
            (expect (try (extension/invoke-symbol-wrapper ext
                                                          entry
                                                          ["comparison-1" "Temporary failure" true]
                                                          {})
                         false
                         (catch Exception _ true)))
            (extension/invoke-symbol-wrapper ext entry ["comparison-1" "Final finding" false] {})
            (extension/invoke-symbol-wrapper ext
                                             entry
                                             ["comparison-2" "Other comparison" false]
                                             {}))
          (let [projection
                (activity/presentation (activity/replay @events))

                [head other]
                (:rows projection)]

            (expect (= 2 (count (:rows projection))))
            (expect (= "succeeded" (:state head)))
            (expect (= "comparison-1" (:handle-id head)))
            (expect (= ["succeeded" "failed" "succeeded"] (mapv :state (:children head))))
            (expect (= "Final finding" (get-in head [:presentation "summary"])))
            (expect (some #(= "Early finding" (get % "text"))
                          (get-in head [:presentation "sections" 0 "content"])))
            (expect (some #(str/includes? (get % "text") "Comparison unavailable")
                          (get-in head [:presentation "sections" 1 "content"])))
            (expect (= "comparison-2" (:handle-id other)))
            (expect (= {:running 0 :succeeded 3 :failed 1 :cancelled 0} (:counts projection)))
            (expect (activity-contract/valid-projection? projection))))))))

(defdescribe
  sdk-summary-links-test
  (it "preserves explicit summary formatting through callbacks, updates and replay"
      ;; #254: root and section links must cross the SDK/engine boundary unchanged.
      (let [summary
            "Found [#252](https://github.com/Blockether/vis/issues/252)"

            source
            (-> counter-py
                (str/replace "'Check counter', (vis.activity.ActivityText(phase),)"
                             (str (pr-str summary)
                                  ", (vis.activity.ActivityText(phase),), "
                                  "sections=(vis.activity.ActivitySection('Issues', " (pr-str summary)
                                  ", summary_format='markdown'),), " "summary_format='markdown'"))
                (str/replace "\"Ready\", (vis.activity.ActivityMarkdown(\"**Counter** ready\"),)"
                             (str (pr-str summary)
                                  ", (vis.activity.ActivityMarkdown('**Counter** ready'),), "
                                  "summary_format='markdown'")))]

        (with-loaded
          {"counter.py" source}
          (fn [_ _]
            (expect (= [] (pyx/load-failures nil)))
            (let [ext
                  (registered "counter")

                  entry
                  (second (get-in ext [:ext/engine :ext.engine/symbols]))

                  events
                  (atom [])]

              (binding [extension/*tool-event-sink* #(swap! events conj %)]
                (extension/invoke-symbol-wrapper ext entry [] {}))
              (let [presentations
                    (mapv :presentation (filter #(= :content (:phase %)) @events))

                    projection
                    (-> @events
                        activity/replay
                        activity/presentation)]

                (expect (= 3 (count presentations)))
                (expect (= ["markdown" "markdown" "markdown"]
                           (mapv #(get % "summary_format") presentations)))
                (expect (= [summary summary summary] (mapv #(get % "summary") presentations)))
                (expect (= "markdown"
                           (get-in projection
                                   [:rows 0 :presentation "sections" 0 "summary_format"])))
                (expect (= summary
                           (get-in projection [:rows 0 :presentation "sections" 0 "summary"])))
                (expect (activity-contract/valid-projection? projection)))))))))

(defdescribe
  sdk-complete-activity-content-test
  (it "retains large SDK callback presentations across the Python host boundary"
      ;; #218: validation at either end used to suppress the entire callback result.
      (let [source (str/replace counter-py
                                "vis.activity.ActivityText(phase)"
                                "vis.activity.ActivityText(phase + ('x' * 300000) + 'final-detail')")]
        (with-loaded {"counter.py" source}
                     (fn [_ _]
                       (expect (= [] (pyx/load-failures nil)))
                       (let [ext (registered "counter")
                             entry (second (get-in ext [:ext/engine :ext.engine/symbols]))
                             events (atom [])]

                         (binding [extension/*tool-event-sink* #(swap! events conj %)]
                           (expect (= {"count" 0 "op" "counter_counter_read"}
                                      (extension/invoke-symbol-wrapper ext entry [] {}))))
                         (let [projection (activity/presentation (activity/replay @events))
                               body (get-in projection [:rows 0 :presentation "content" 0 "text"])]

                           (expect (= (+ (count "successfinal-detail") 300000) (count body)))
                           (expect (str/ends-with? body "final-detail"))
                           (expect (not (get-in projection [:rows 0 :is-truncated])))
                           (expect (activity-contract/valid-projection? projection)))))))))

(defdescribe
  sdk-activity-paths-test
  (it
    "compacts Python callback and publication paths without changing the tool result"
    (let [project
          (str (str/replace (System/getProperty "user.home") (str (char 92)) "/")
               "/activity-project")

          path
          (str project "/src/example.clj")

          source
          (-> counter-py
              (str/replace "Check counter" path)
              (str/replace "Ready" path))]

      (with-loaded
        {"counter.py" source}
        (fn [_ _]
          (let [ext
                (registered "counter")

                entry
                (second (get-in ext [:ext/engine :ext.engine/symbols]))

                events
                (atom [])]

            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (expect (= {"count" 0 "op" "counter_counter_read"}
                         (extension/invoke-symbol-wrapper ext entry [] {:workspace/root project}))))
            (let [views (map :presentation (filter #(= :content (:phase %)) @events))]
              (expect (= 3 (count views)))
              (expect (every? #(= "src/example.clj" (get % "summary")) views)))
            (expect (activity-contract/valid-projection? (activity/presentation (activity/replay
                                                                                  @events))))))))))

(defdescribe
  sdk-end-only-activity-test
  (it
    "carries SDK visibility through registration, publication, return values and failures"
    (let [source
          (->
            counter-py
            (str/replace "label='Check counter'" "label='Check counter', show_start=False")
            (str/replace
              "is_hidden=True"
              "is_hidden=True, activity=vis.activity.Activity(label=\"Check counter\", show_start=False)"))]
      (with-loaded {"counter.py" source}
                   (fn [_ _]
                     (expect (= [] (pyx/load-failures nil)))
                     (let [ext (registered "counter")
                           entries (get-in ext [:ext/engine :ext.engine/symbols])
                           read-entry (second entries)
                           boom-entry (last entries)
                           events (atom [])
                           state (atom activity/empty-state)
                           visible-counts (atom [])]

                       (expect (false? (get-in read-entry [:ext.symbol/activity :show-start])))
                       (expect (false? (get-in boom-entry [:ext.symbol/activity :show-start])))
                       (binding [extension/*tool-event-sink*
                                 (fn [event]
                                   (swap! events conj event)
                                   (swap! state activity/reduce-event event)
                                   (swap! visible-counts conj
                                     (count (:rows (activity/presentation @state)))))]
                         (expect (= {"count" 0 "op" "counter_counter_read"}
                                    (extension/invoke-symbol-wrapper ext read-entry [] {})))
                         (expect (try (extension/invoke-symbol-wrapper ext boom-entry [] {})
                                      false
                                      (catch Exception _ true))))
                       (expect (= [0 0 0 1 1 2] @visible-counts))
                       (expect (= ["**Counter** ready" "success"]
                                  (mapv #(get-in % [:presentation "content" 0 "text"])
                                        (filter #(= :content (:phase %)) @events))))
                       (expect (= @state (activity/replay @events)))
                       (expect (= ["succeeded" "failed"]
                                  (mapv :state (:rows (activity/presentation @state)))))))))))

(defdescribe
  sdk-concurrent-activity-ownership-test
  ;; #283: real worker callbacks must publish into their own invocation's Activity.
  (it
    "keeps concurrent publications and validation failures on their originating rows"
    (with-loaded
      {"activity_isolation.py"
       "from blockether import vis

def check_activity(label: str, fail: bool) -> str:
    \"Publish this invocation's content and optionally fail validation.\"
    vis.activity.publish(vis.activity.ActivityPresentation(
        \"Invocation \" + label, \"Check \" + label,
        (vis.activity.ActivityMarkdown(\"Content \" + label),)))
    if fail:
        raise ValueError(\"Rejected \" + label)
    return label

ext = vis.Extension(name='activity-isolation', alias='activity_isolation', description='Concurrent Activity ownership fixture')
ext.tool(check_activity, tag='observation', activity=vis.activity.Activity(label='Check invocation', show_start=False))
"}
      (fn [_ _]
        (expect (= [] (pyx/load-failures nil)))
        (let [ext
              (registered "activity-isolation")

              entry
              (first (get-in ext [:ext/engine :ext.engine/symbols]))

              events
              (atom {})

              start
              (promise)

              calls
              (mapv (fn [i]
                      (let [label
                            (format "call-%02d" i)

                            fail?
                            (odd? i)]

                        {:label label
                         :fail? fail?
                         :result
                         (future @start
                                 (binding [extension/*tool-event-sink*
                                           #(swap! events update label (fnil conj []) %)]
                                   (try
                                     {:value
                                      (extension/invoke-symbol-wrapper ext entry [label fail?] {})}
                                     (catch Exception e {:error (ex-message e)}))))}))
                    (range 12))]

          (try (expect (false? (get-in entry [:ext.symbol/activity :show-start])))
               (deliver start true)
               (let [outcomes (mapv #(deref (:result %) 10000 ::timeout) calls)]
                 (doseq [[{:keys [label fail?]} outcome] (map vector calls outcomes)]
                   (if fail?
                     (expect (str/includes? (str (:error outcome)) (str "Rejected " label)))
                     (expect (= {:value label} outcome)))
                   (let [observed (get @events label)
                         publications (filter #(and (= :content (:phase %))
                                                    (str/starts-with?
                                                      (get-in % [:presentation "headline"] "")
                                                      "Invocation "))
                                              observed)
                         projection (-> observed
                                        activity/replay
                                        activity/presentation)]

                     (expect (= [(str "Content " label)]
                                (mapv #(get-in % [:presentation "content" 0 "text"]) publications)))
                     (expect (= [(if fail? "failed" "succeeded")] (mapv :state (:rows projection))))
                     (expect (activity-contract/valid-projection? projection)))))
               (finally (deliver start true)
                        (doseq [call calls]
                          (future-cancel (:result call))))))))))

(defdescribe python-package-result-test
  (it "checks Python tool results against package definitions"
      (let [source
            (str "import json\nfrom dataclasses import dataclass\nfrom blockether import vis\n"
                 "class Example(vis.Extension):\n"
                 "    def _declaration(self):\n"
                 "        spec, callbacks = super()._declaration()\n"
                 "        fixture = json.loads(" (pr-str (slurp (io/resource
                                                              "vis-contract/fixtures/extension-definitions.json"))) ")\n"
                 "        spec['$defs'] = fixture['$defs']\n"
                 "        spec['tools'][0]['result'] = fixture['tools'][0]['result']\n"
                 "        return spec, callbacks\n"
                 "@dataclass\n"
                 "class NameResult:\n"
                 "    user_name: str | int\n"
                 "extension = Example('vis-package-result', description='Return a name.')\n"
                 "@extension.tool\n"
                 "def lookup(valid: bool) -> NameResult:\n"
                 "    \"\"\"Return a name.\"\"\"\n"
                 "    return NameResult('Ada' if valid else 42)\n")]
        (with-fresh-loaded {"package_result.py" source}
          (fn [load _]
            (expect (= 1 (:loaded load)) (pr-str load))
            (let [invoke (symbol-fn (registered "vis-package-result") 'lookup)
                  success (invoke true)
                  failure (invoke false)]
              (expect (extension/envelope-success? success) (pr-str success))
              (expect (= "Ada" (get-in success [:result "__vis_attrs__" "user_name"])))
              (expect (not (extension/envelope-success? failure)))
              (expect (str/includes? (pr-str failure) "outside its result schema"))))))))

;; Loading + registry
(defdescribe load-and-register-test
             (it "loads a file and keeps each flat function's exact declared public name"
                 (with-loaded {"counter.py" counter-py}
                              (fn [result _]
                                (expect (= {:loaded 1 :failed 0 :changed? true}
                                           (select-keys result [:loaded :failed :changed?])))
                                (let [ext (registered "counter")]
                                  (expect (some? ext))
                                  (expect (= 'counter (get-in ext [:ext/engine :ext.engine/alias])))
                                  (expect (= '[counter_bump counter_read counter_boom]
                                             (mapv :ext.symbol/symbol
                                                   (get-in ext [:ext/engine :ext.engine/symbols]))))
                                  ;; docstring became the model-facing doc; arglists carry the
                                  ;; real Python parameter names
                                  (let [bump (first (get-in ext [:ext/engine :ext.engine/symbols]))]
                                    (expect (str/includes? (:ext.symbol/doc bump)
                                                           "bump the counter"))
                                    (expect (= ['[by]] (:ext.symbol/arglists bump)))
                                    (expect (= :mutation (:ext.symbol/tag bump))))
                                  ;; is_hidden=True -> the :ext.symbol/hidden? predicate key
                                  (let [boom (last (get-in ext [:ext/engine :ext.engine/symbols]))]
                                    (expect (= 'counter_boom (:ext.symbol/symbol boom)))
                                    (expect (true? (:ext.symbol/hidden? boom))))))))
             (it "is idempotent: an unchanged scan is a no-op"
                 (with-loaded {"counter.py" counter-py}
                              (fn [_ {:keys [ext-dir]}]
                                (let [again (pyx/load-python-extensions! {:dirs [(str ext-dir)]})]
                                  (expect (= false (:changed? again)))
                                  (expect (= 1 (:loaded again))))))))

(defn- binding-descriptor
  [doc]
  {"contract_version" 2
   "name" "vis-bind-fixture"
   "version" "1.0.0"
   "description" "Read a value from a package."
   "category" "tools"
   "alias" "bind_fixture"
   "implementations" {"python" "extension.py"}
   "tools" [{"id" "echo"
             "doc" doc
             "parameters" [{"name" "value" "type" "string" "required" true}]
             "result" {"$ref" "#/$defs/Reply"}}]
   "$defs" {"Reply" {"type" "object"
                     "title" "Reply"
                     "x-vis-sequence-field" "items"
                     "required" ["items"]
                     "additionalProperties" false
                     "properties" {"items" {"type" "array"
                                            "items" {"type" ["object" "string"]}}}}}})

(def ^:private bind-fixture-source
  "from dataclasses import dataclass
from typing import Annotated
from blockether.vis import Extension
from blockether.vis.types import Items
ext = Extension()
@dataclass(frozen=True)
class Entry:
    value: str
@dataclass(frozen=True)
class Reply:
    items: Annotated[list[Entry | str], Items]
@ext.tool
def echo(value: str) -> Reply:
    return Reply([Entry(value), 'done'])
")

(defdescribe
  package-bind-grants-test
  (it "requires approval for a new bind grant and confines an already declared grant"
      (let [store (ps/db-create-connection! :memory)
            dir (temp-dir)
            outside (.toFile (Files/createTempDirectory (.toPath (io/file (System/getProperty "user.home")))
                                                        ".vis-bind-grant-test-" (make-array FileAttribute 0)))
            allowed (io/file outside "toolchain")
            denied (io/file outside "outside.txt")
            snapshot (io/file dir "vis-bind-fixture" "1.0.0")
            current (io/file dir "vis-bind-fixture" "current")]
        (io/make-parents (io/file allowed "tool.txt"))
        (spit (io/file allowed "tool.txt") "tool data")
        (spit denied "unrelated data")
        (write-ext! snapshot "vis-extension.json"
                    (json-text (-> (binding-descriptor "Read the tool file.")
                                   (assoc "prompt" "Common text.")
                                   (assoc-in ["tools" 0 "result"] {"type" "string"}))))
        (write-ext! snapshot "extension.py"
                    (str "from blockether import vis\n"
                         "from shlex import quote\n"
                         "ext = vis.Extension(prompt='Runtime text.')\n"
                         "ext.grant(" (json-text (.getCanonicalPath allowed))
                         ", 'read', reason='Read the toolchain.')\n"
                         "@ext.tool\ndef echo(value):\n"
                         "    result = vis.Bash('cat ' + quote(value), cwd=" (json-text (.getCanonicalPath dir))
                         ", is_jailed=True).wait(timeout=10)\n"
                         "    return result['out'] if result['exit'] == 0 else 'denied'\n"))
        (try
          (let [result (pyx/reload-python-extensions! {:dirs [(str snapshot)]})]
            (expect (zero? (:failed result)))
            (expect (empty? (:ext/grants (registered "vis-bind-fixture")))))
          (Files/createSymbolicLink (.toPath current) (.getFileName (.toPath snapshot))
                                    (make-array FileAttribute 0))
          (let [result (pyx/reload-python-extensions! {:dirs [(str dir)]})
                ext (registered "vis-bind-fixture")]
            (expect (zero? (:failed result)))
            (expect (empty? (:ext/grants ext)))
            (with-sdk-gateway store
              (fn []
                (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})
                           :workspace {:root (.getCanonicalPath dir)}}]
                  (with-redefs [lp/env-for (constantly env)
                                config/load-config-raw (constantly {"jail" {"enabled" true}})]
                    (binding [extension/*current-environment* env]
                      (expect (= "denied" (:result ((symbol-fn ext 'echo)
                                                     (.getCanonicalPath (io/file allowed "tool.txt"))))))))))))
          (let [file (io/file snapshot "vis-extension.json")]
            (spit file (json-text (assoc (json/read-json (slurp file))
                                         "grants" [{"path" (.getCanonicalPath allowed)
                                                    "mode" "read" "reason" "Read the toolchain."}]))))
          (let [result (pyx/reload-python-extensions! {:dirs [(str dir)]})
                ext (registered "vis-bind-fixture")]
            (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
            (when ext
              (let [prompt (fn [id]
                             (-> (#'prompt-context/extensions-prompt-block {:runtime-id id} [ext] false)
                                 :parts first :content))]
                (expect (str/ends-with? (str (prompt "python")) "Common text.\n\nRuntime text.\n"))
                (expect (str/ends-with? (str (prompt "other")) "Common text.\n")))
              (with-sdk-gateway
                store
                (fn []
                  (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})
                             :workspace {:root (.getCanonicalPath dir)}}
                        echo (symbol-fn ext 'echo)]
                    (with-redefs [lp/env-for (constantly env)
                                  config/load-config-raw (constantly {"jail" {"enabled" true}})]
                      (binding [extension/*current-environment* env]
                        (let [inside (echo (.getCanonicalPath (io/file allowed "tool.txt")))
                              outside (echo (.getCanonicalPath denied))]
                          (expect (= "tool data" (:result inside)) (pr-str inside))
                          (expect (= "denied" (:result outside)) (pr-str outside))))))))))
          (finally (pyx/reload-python-extensions! {:dirs []})
                   (ps/db-dispose-connection! store)
                   (fs/delete-tree outside))))))

(defdescribe
  bind-only-python-package-test
  (it "publishes only local callbacks from a declaration shared by two runtimes"
      (let [descriptor (assoc (binding-descriptor "Return a value.")
                         "context" {"handler" "context"}
                         "slash_commands" [{"name" "other", "handler" "other", "doc" "Run the other entry."}])
            source (str bind-fixture-source "
@ext.callback('context')
def context(env): return {'local': True}
")]
        (with-fresh-loaded
          {"extension.py" source
           "vis-extension.json" (json-text (assoc-in descriptor ["implementations" "other"] "other.ext"))}
          (fn [loaded _]
            (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
            (let [spec (registered "vis-bind-fixture")]
              (expect (fn? (:ext/ctx-fn spec)))
              (expect (empty? (:ext/slash-commands spec))))))
        (with-fresh-loaded
          {"extension.py" source "vis-extension.json" (json-text descriptor)}
          (fn [loaded _]
            (expect (= 1 (:failed loaded)))
            (expect (some #(str/includes? (:error %) "no runtime bound: slash_commands/other")
                          (pyx/load-failures)))))))
  (it
    "binds authored declarations without reading or writing registration manifests"
    (with-shared-packages
      (fn [_]
        (let [dir
              (temp-dir)

              file
              (write-ext! dir "extension.py" bind-fixture-source)

              path
              (.getCanonicalPath ^java.io.File file)

              location
              [nil path]

              load!
              #(pyx/load-python-extensions! {:dirs [(str dir)]})

              pending?
              (fn []
                (#'pyx/pending-context? (get-in @@#'pyx/loaded [location :context])))

              manifest
              (#'pyx/manifest-file nil path)]

          (pyx/use-registration-manifests! true)
          (try (write-ext! dir
                           "vis-extension.json"
                           (json-text (binding-descriptor "Before the edit.")))
               (expect (= 0 (:failed (load!))) (pr-str (pyx/load-failures)))
               (expect (not (.exists ^java.io.File manifest)))
               (pyx/reload-python-extensions! {:dirs []})
               (with-redefs-fn {#'pyx/read-manifest (fn [& _]
                                                     (throw (ex-info "Read a saved registration" {})))}
                 #(expect (= 0 (:failed (load!)))))
               (expect (not (pending?)))
               (pyx/reload-python-extensions! {:dirs []})
               (write-ext! dir
                           "vis-extension.json"
                           (json-text (binding-descriptor "After the edit.")))
               (expect (= 0 (:failed (load!))))
               (expect (not (pending?)))
               (expect (= "After the edit."
                          (get-in (first (extension/ext-symbols (registered "vis-bind-fixture")))
                                  [:ext.symbol/contract "description"])))
               (finally (pyx/use-registration-manifests! false)
                        (pyx/reload-python-extensions! {:dirs []})))))))
  (it
    "uses the frozen declaration for help and result checks across a JSON-only reload"
    (with-fresh-loaded
      {"extension.py" bind-fixture-source
       "vis-extension.json" (json-text (binding-descriptor "Return the submitted value."))}
      (fn [loaded {:keys [ext-dir]}]
        (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
        (let [ext
              (registered "vis-bind-fixture")

              echo
              (symbol-fn ext 'echo)

              result
              (:result (echo "Ada"))]

          (expect (= "Reply" (get result "__vis_object__")))
          (expect (= "items" (get result "__vis_sequence_field__")))
          (expect (= "Ada" (get-in result ["__vis_attrs__" "items" 0 "__vis_attrs__" "value"])))
          (let [contract (:ext.symbol/contract (first (extension/ext-symbols ext)))]
            (expect (= "Return the submitted value." (get contract "description")))
            (expect (= "items" (get-in contract ["returns" "sequence_field"])))
            (expect (= "Reply" (get-in contract ["returns" "name"])))))
        (let [descriptor
              (binding-descriptor "Return a checked value.")

              rejecting
              (assoc-in descriptor ["$defs" "Reply" "properties" "items" "items" "type"] "integer")]

          (write-ext! ext-dir "vis-extension.json" (json-text rejecting))
          (let [result
                (pyx/load-python-extensions! {:dirs [(str ext-dir)]})

                ext
                (registered "vis-bind-fixture")]

            (expect (= 1 (:reloaded result)))
            (expect (= "Return a checked value."
                       (get-in (first (extension/ext-symbols ext))
                               [:ext.symbol/contract "description"])))
            (expect (nil? (:result ((symbol-fn ext 'echo) "Ada"))))))
        (write-ext! ext-dir
                    "vis-extension.json"
                    (json-text (assoc-in (binding-descriptor "Do not publish this.") ["tools" 0 "id"] "missing")))
        (expect (= 1 (:failed (pyx/load-python-extensions! {:dirs [(str ext-dir)]}))))
        (expect (= "Return a checked value."
                   (get-in (first (extension/ext-symbols (registered "vis-bind-fixture")))
                           [:ext.symbol/contract "description"]))))))
  (it
    "passes required tool arguments by position and optional arguments by name"
    (let [manifest (update-in (binding-descriptor "Return a value.") ["tools" 0 "parameters"]
                              conj {"name" "suffix" "type" "string" "required" false "default" "!"})
          source (-> bind-fixture-source
                     (str/replace "def echo(value: str)" "def echo(value: str, *, suffix='!')")
                     (str/replace "Entry(value)" "Entry(value + suffix)"))]
      (with-fresh-loaded
        {"extension.py" source "vis-extension.json" (json-text manifest)}
        (fn [loaded _]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [echo (symbol-fn (registered "vis-bind-fixture") 'echo)
                kwargs (with-meta {"suffix" "?"}
                         {:com.blockether.vis.internal.extension.callbacks/keyword-arguments true})]
            (expect (= "Ada?"
                       (get-in (:result (echo "Ada" kwargs))
                               ["__vis_attrs__" "items" 0 "__vis_attrs__" "value"]))))))))
  (it
    "rebuilds the typed value of an alias before invoking the Python handler"
    (let [manifest
          (assoc-in (binding-descriptor "Return a value.")
                    ["tools" 0 "parameters"]
                    [{"name" "value" "type" "object" "required" true
                      "aliases" ["item"]}])

          source
          (str/replace bind-fixture-source
                       "def echo(value: str) -> Reply:\n    return Reply([Entry(value), 'done'])"
                       "def echo(value: Entry) -> Reply:\n    return Reply([Entry(value.value), 'done'])")]
      (with-fresh-loaded
        {"extension.py" source "vis-extension.json" (json-text manifest)}
        (fn [loaded _]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [echo (symbol-fn (registered "vis-bind-fixture") 'echo)
                kwargs (with-meta {"item" {"value" "Ada"}}
                         {:com.blockether.vis.internal.extension.callbacks/keyword-arguments true})]
            (expect (= "Ada"
                       (get-in (:result (echo kwargs))
                               ["__vis_attrs__" "items" 0 "__vis_attrs__" "value"]))))))))
  (it
    "rejects missing, duplicate, unknown and mismatched Python bindings"
    (doseq
      [[source diagnostic]
       [["" "Missing Python binding for tool 'echo'"]
        ["@ext.tool\ndef echo(value): return value\n@ext.tool(name='echo')\ndef again(value): return value\n"
         "Duplicate Python binding for tool 'echo'"]
        ["@ext.tool\ndef unexpected(value): return value\n"
         "Unknown Python binding for tool 'unexpected'"]
        ["@ext.tool\ndef echo(*, value): return value\n"
         "Tool 'echo': parameter 'value' must be positional-or-keyword"]]]
      (with-fresh-loaded
        {"extension.py" (str "from blockether.vis import Extension\next = Extension()\n" source)
         "vis-extension.json" (json-text (binding-descriptor "Return a value."))}
        (fn [result _]
          (expect (= 1 (:failed result)))
          (expect (some #(str/includes? (:error %) diagnostic) (pyx/load-failures)))))))
  (it
    "keeps decorator metadata for v1 publication files and scripts without JSON"
    (let
      [source
       "from blockether.vis import Extension
ext = Extension('vis-legacy', description='Decorator description.')
@ext.tool
def echo(value):
    \"\"\"Read the value.\"\"\"
    return value
"

       legacy
       {"contract_version" 1 "name" "vis-legacy" "description" "Publication description."}]

      (doseq [files [{"extension.py" source "vis-extension.json" (json-text legacy)}
                     {"loose.py" source}]]
        (with-fresh-loaded
          files
          (fn [result _]
            (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
            (expect (= "Decorator description." (:ext/description (registered "vis-legacy"))))
            (expect (= "Ada" (:result ((symbol-fn (registered "vis-legacy") 'echo) "Ada"))))))))))

;; Regression, user report: an extension reading Python's conventional `__file__`
  ;; global failed during loading before it could call `vis.Extension(...)`.
(defdescribe
  extension-entry-module-globals-test
  (it
    "binds the canonical entry file and conventional module globals before evaluation"
    (with-loaded
      {"entry_globals.py"
       (str
         "import os
from blockether import vis
"
         "ENTRY_FILE = os.path.realpath(__file__)
"
         "CONVENTIONAL = {name: name in globals() for name in "
         "('__name__', '__file__', '__cached__', '__loader__', '__package__', '__spec__', '__builtins__')}
"
         "def entry_metadata():
"
         "    \"Return entry-module metadata.\"
"
         "    return {'file': ENTRY_FILE, 'globals': CONVENTIONAL}
"
         "ext = vis.Extension(name='entry-globals', description='entry globals', alias='entry')\next.tool(entry_metadata)
")}
      (fn [result {:keys [ext-dir]}]
        (expect (= {:loaded 1 :failed 0 :changed? true}
                   (select-keys result [:loaded :failed :changed?])))
        (let [metadata (:result ((symbol-fn (registered "entry-globals") 'entry_metadata)))]
          (expect (= (.getCanonicalPath (io/file ext-dir "entry_globals.py"))
                     (get metadata "file")))
          (expect (every? true? (vals (get metadata "globals")))))))))

(def ^:private object-namespace-py
  "\"\"\"Object namespace fixture.\"\"\"
from blockether import vis

from dataclasses import dataclass

@dataclass(frozen=True, slots=True)
class BuildStatus:
    state: str

ext = vis.Extension(name='glms', description='Object namespace fixture.', kind='integration', alias='glms')

class Jenkins:
    def poll(self, job, number=None, wait=0):
        \"\"\"Poll one Jenkins build.\"\"\"
        return BuildStatus(f'{job}:{number}:{wait}')

    @ext.method(tag='mutation')
    def deploy_status(self, job, number=None):
        \"\"\"Inspect deployment stages for one build.\"\"\"
        return {'job': job, 'number': number}

    def _credential(self):
        \"\"\"Must not cross the namespace boundary.\"\"\"
        return 'secret'

jenkins = Jenkins()
ext.expose(jenkins, name='glms_jenkins')
")

(defdescribe
  python-object-activity-test
  (it "keeps typed runtime values intact while redacting only Activity arguments and results"
      (with-loaded {"object_namespace.py" object-namespace-py}
                   (fn [_ _]
                     (doseq [job ["job" "password=fixture-runtime-secret"]]
                       (let [ext (registered "glms")
                             entry (first (get-in ext [:ext/engine :ext.engine/symbols]))
                             events (atom [])
                             value (binding [extension/*tool-event-sink* #(swap! events conj %)]
                                     (extension/invoke-symbol-wrapper ext entry [job 4 0] {}))
                             projection (-> @events
                                            activity/replay
                                            activity/presentation)]

                         (expect (= "BuildStatus" (get value "__vis_object__")))
                         (expect (= (str job ":4:0") (get-in value ["__vis_attrs__" "state"])))
                         (expect (= 2 (count @events)))
                         (expect (= {"state" (if (= job "job") "job:4:0" "password=[REDACTED]")}
                                    (json/read-json (get-in projection [:rows 0 :result-summary]))))
                         (expect (not (str/includes? (pr-str projection) "__vis_")))
                         (expect (not (str/includes? (pr-str projection) "fixture-runtime-secret")))
                         (expect (activity-contract/valid-projection? projection))))))))

(defdescribe python-object-namespace-test
             ;; Regression, issue #166: object integrations had to flatten every method into a
             ;; separately prefixed function, or expose a raw object that bypassed tool execution.
             (it "exports only public methods under the exact declared sandbox namespace"
                 (with-loaded
                   {"object_namespace.py" object-namespace-py}
                   (fn [result _]
                     (expect (= {:loaded 1 :failed 0 :changed? true}
                                (select-keys result [:loaded :failed :changed?])))
                     (let [ext
                           (registered "glms")

                           entries
                           (get-in ext [:ext/engine :ext.engine/symbols])

                           poll
                           (symbol-fn ext 'glms_jenkins.poll)

                           deploy
                           (symbol-fn ext 'glms_jenkins.deploy_status)]

                       (expect (= '[glms_jenkins.poll glms_jenkins.deploy_status]
                                  (mapv :ext.symbol/symbol entries)))
                       (expect (= [:observation :mutation] (mapv :ext.symbol/tag entries)))
                       (expect (= [['[job number wait]] ['[job number]]]
                                  (mapv :ext.symbol/arglists entries)))
                       (expect (nil? (symbol-fn ext 'glms_jenkins._credential)))
                       (let [value (:result (poll "typed" nil 0))]
                         (expect (= "BuildStatus" (get value "__vis_object__")))
                         (expect (= "typed:None:0" (get-in value ["__vis_attrs__" "state"]))))
                       (expect (= "build" (get-in (deploy "build" 42) [:result "job"]))))))))

(def ^:private recursive-object-namespace-py
  "from blockether import vis

ext = vis.Extension(name='uberworkspace', description='Recursive object namespace fixture.', kind='integration', alias='uberworkspace')
class IssueNamespace:
    def find_issue(self, query):
        \"\"\"Find one issue.\"\"\"
        return {'query': query}

    @ext.method(tag='mutation')
    def create_issue(self, title):
        \"\"\"Create one issue.\"\"\"
        return {'title': title}

    def _token(self):
        return 'private'

class VisNamespace:
    def __init__(self):
        self.issues = IssueNamespace()

class UberworkspaceNamespace:
    def __init__(self):
        self.vis = VisNamespace()

    def ping(self):
        \"\"\"Check the workspace.\"\"\"
        return 'pong'

ext.expose(UberworkspaceNamespace(), name='uberworkspace')
")

;; Regression, issue #171: object namespaces stopped after one level, forcing
  ;; extension authors to flatten nested capability objects into method names.
(defdescribe
  python-recursive-object-namespace-test
  (it
    "exports nested methods as managed dotted tools with readable namespace objects"
    (with-loaded
      {"recursive_object_namespace.py" recursive-object-namespace-py}
      (fn [result _]
        (expect (= {:loaded 1 :failed 0 :changed? true}
                   (select-keys result [:loaded :failed :changed?])))
        (let [ext
              (registered "uberworkspace")

              entries
              (get-in ext [:ext/engine :ext.engine/symbols])

              made
              (ep/create-python-context {} nil {:worker? true} nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

          (expect (= '[uberworkspace.ping uberworkspace.vis.issues.find_issue
                       uberworkspace.vis.issues.create_issue]
                     (mapv :ext.symbol/symbol entries)))
          (expect (= [:observation :observation :mutation] (mapv :ext.symbol/tag entries)))
          (expect (nil? (symbol-fn ext 'uberworkspace.vis.issues._token)))
          (try (loop-env/sync-active-extension-symbols! env [ext])
               (let
                 [answer
                  (ep/run-python-block
                    ctx
                    (str/join
                      "\n"
                      ["print(repr(uberworkspace))" "print(repr(uberworkspace.vis.issues))"
                       "print(await uberworkspace.ping())"
                       "print((await uberworkspace.vis.issues.find_issue('171'))['query'])"
                       "print((await uberworkspace.vis.issues.create_issue('nested'))['title'])"
                       "print([item.name for item in apropos(r'^uberworkspace\\.')])"
                       "print('Find one issue.' in doc('uberworkspace.vis.issues.find_issue'))"]))

                  out
                  (or (:stdout answer) "")]

                 (expect (nil? (:error answer)))
                 (expect (str/includes? out "<vis namespace 'uberworkspace': ping, vis>"))
                 (expect (str/includes?
                           out
                           "<vis namespace 'uberworkspace.vis.issues': create_issue, find_issue>"))
                 (expect (str/includes? out "pong\n171\nnested\n"))
                 (expect (str/includes? out "uberworkspace.vis.issues.find_issue"))
                 (expect (str/ends-with? (str/trim out) "True")))
               (loop-env/sync-active-extension-symbols! env [])
               (expect (= {:stdout "False\n"}
                          (ep/run-python-block ctx "print('uberworkspace' in globals())")))
               (finally (ep/dispose-python-context! ctx))))))))

;; Issue #256: load a real trusted extension, then read its values in a separate sandbox worker.
(defdescribe
  python-sequence-result-test
  (it "restores only explicitly declared, field-backed sequence behavior"
      (with-fresh-loaded
        {"sequence_fixture.py" (slurp (io/file "test/resources/sequence_extension.py"))}
        (fn [loaded _]
          (expect (= {:loaded 1 :failed 0 :changed? true}
                     (select-keys loaded [:loaded :failed :changed?]))
                  (pr-str (pyx/load-failures)))
          (let [ext
                (registered "sequence-probe")

                made
                (ep/create-python-context {} nil {:worker? true} nil)

                ctx
                (:python-context made)

                env
                {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

            (try (loop-env/sync-active-extension-symbols! env [ext])
                 (let [answer (ep/run-python-block ctx
                                                   (slurp (io/file
                                                            "test/resources/sequence_check.py")))]
                   (expect (nil? (:error answer)) (pr-str answer))
                   (expect (= "Field-backed sequences verified\n" (:stdout answer))))
                 (finally (ep/dispose-python-context! ctx))))))))

(def ^:private invalid-recursive-object-namespace-py
  "from blockether import vis

class Leaf:
    def run(self):
        \"\"\"Run the leaf.\"\"\"
        return True

cycle = Leaf()
cycle.child = cycle
shared = Leaf()
class Repeated:
    def __init__(self):
        self.first = shared
        self.second = shared
class Unsupported:
    def __init__(self):
        self.version = 171

errors = []
for name, value in [('cycle', cycle), ('repeated', Repeated()), ('unsupported', Unsupported())]:
    try:
        ext = vis.Extension(name=name, description='Invalid namespace fixture')
        ext.expose(value, name=name)
        ext.to_declaration()
    except ValueError as error:
        errors.append(str(error))
raise RuntimeError(' | '.join(errors))
")

;; Regression, issue #171: recursive discovery could otherwise loop forever,
  ;; expose one object twice, or silently discard a public data attribute.
(defdescribe python-recursive-object-namespace-validation-test
             (it "rejects cycles, repeated references, and unsupported public values by path"
                 (with-loaded {"invalid_recursive_object_namespace.py"
                               invalid-recursive-object-namespace-py}
                              (fn [result _]
                                (let [error (:error (first (pyx/load-failures nil)))]
                                  (expect (= 1 (:failed result)))
                                  (expect (str/includes? error "cycle.child"))
                                  (expect (str/includes? error "repeated.second"))
                                  (expect (str/includes? error "repeated.first"))
                                  (expect (str/includes? error "unsupported.version"))
                                  (expect (str/includes? error "int")))))))

(defdescribe
  python-object-namespace-sandbox-test
  ;; Regression, issue #166: namespaced methods could not be called through the
  ;; sandbox's deferred tool machinery or discovered as dotted public symbols.
  (it
    "calls, introspects, types, and removes only declared namespace methods"
    (with-loaded
      {"object_namespace.py" object-namespace-py}
      (fn [_ _]
        (let [ext
              (registered "glms")

              made
              (ep/create-python-context {} nil {:worker? true} nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

          (try (loop-env/sync-active-extension-symbols! env [ext])
               (let [result
                     (ep/run-python-block
                       ctx
                       (str "import inspect\n" "status = await glms_jenkins.poll('job', number=4)\n"
                            "try:\n    glms_jenkins._credential\n    private = 'leaked'\n"
                            "except AttributeError:\n    private = 'safe'\n"
                            "print(type(status).__name__, status.state, private, "
                            "str(inspect.signature(glms_jenkins.poll)), "
                            "dir(glms_jenkins), "
                            "'Poll one Jenkins build.' in (glms_jenkins.poll.__doc__ or ''))"))

                     out
                     (or (:stdout result) "")]

                 (expect (nil? (:error result)))
                 (expect (str/includes? out "BuildStatus job:4:0 safe"))
                 ;; #281: sandbox signatures retain literal method defaults.
                 (expect (str/includes? out "(job, number=None, wait=0)"))
                 (expect (str/includes? out "['deploy_status', 'poll']"))
                 (expect (str/ends-with? (str/trim out) "True"))
                 (loop-env/sync-active-extension-symbols! env [])
                 (expect (= {:stdout "False\n"}
                            (ep/run-python-block ctx "print('glms_jenkins' in globals())"))))
               (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  bundled-gh-interruption-test
  ;; Regression, session 9599187b-698c-4724-a8d5-286215fdc63f: Stop must cross
  ;; the trusted worker while a CLI request is pending, not after its full wait.
  (it
    "returns a typed human interruption and stops the owned CLI through the host"
    (with-fresh-loaded
      {"gh.py"
       (str
         (slurp (io/file ".vis/extensions/gh.py"))
         "
FAST_TICK_S = 0.0
require_gh = lambda: None
newer_run = lambda *args: None
_fetches = 0
def fetch_run(run_id, repo=None):
    global _fetches
    _fetches += 1
    if _fetches == 3:
        try:
            _shell('sleep 20', seconds=3)
        except vis.errors.ViewClosed:
            raise
        except Exception as error:
            raise AssertionError(f'shell failed before interruption: {error!r}') from error
        raise AssertionError('the shell completed without a human stop')
    if _fetches > 5:
        raise AssertionError('the watch continued after the pending shell')
    return {'status': 'queued', 'jobs': [], 'databaseId': 42,
            'workflowName': 'CI', 'headBranch': 'main',
            'url': 'https://github.com/example/repo/actions/runs/42'}
")}
      (fn [loaded {:keys [store ext-dir]}]
        (expect (zero? (:failed loaded)))
        (let [operations
              (atom [])

              sid
              (str (db-test/store-session! store {:channel :api :title "GH Stop fixture"}))

              start! shell/trusted-extension-shell
              op! shell/sdk-task-op
              snapshots (atom 0)

              stop-view!
              (fn []
                (when-let [view (first (filter #(= sid (:session-id %)) (human-input/live-views)))]
                  (human-input/interrupt-live! (:id view) "Stop CI monitoring")))]

          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (io/file ext-dir "views"))
                            #'gateway-state/soul (constantly {:id sid})
                            #'lp/env-for (fn [_] {:db-info store :workspace/root (.getCanonicalPath ext-dir)})
                            #'shell/trusted-extension-shell
                            (fn [env opts]
                              (when (= "sleep 20" (get opts "command"))
                                (swap! operations conj "start"))
                              (start! env opts))
                            #'shell/sdk-task-op
                            (fn [cap op opts]
                              (when (and (= "snapshot" op) (= 2 (swap! snapshots inc)))
                                (stop-view!))
                              (when (= "cancel" op) (swap! operations conj op))
                              (op! cap op opts))}
            (fn []
              (try
                (let [owner
                      (atom false)

                      watch!
                      (fn []
                        (binding [extension/*current-environment*
                                  {:session-id sid :db-info store}

                                  human-input/*block-owner*
                                  owner]

                          ((symbol-fn (registered "gh") 'gh.watch) 42)))

                      answer
                      (watch!)

                      _ (expect (true? (:success? answer)) (pr-str answer))

                      ;; Regression: a model loop around gh.watch opened the stopped watch
                      ;; again in the same block, and the person's note never reached it.
                      again
                      (watch!)]

                  (expect (false? (:success? again)) (pr-str again))
                  (expect (str/includes? (pr-str again) "Vis refused a new live view"))
                  (expect (str/includes? (pr-str again) "Stop CI monitoring"))
                  (expect (= [{:title "CI · run 42" :note "Stop CI monitoring"}]
                             (mapv #(select-keys % [:title :note])
                                   (human-input/take-human-stops! owner))))
                  (expect (empty? (human-input/take-human-stops! owner)))
                  (expect (= "WatchOutcome" (get-in answer [:result "__vis_object__"])))
                  (expect (= "interrupted" (get-in answer [:result "__vis_attrs__" "ending"])))
                  (expect (true? (get-in answer [:result "__vis_attrs__" "is_stopped_by_human"])))
                  (expect (= "Stop CI monitoring"
                             (get-in answer [:result "__vis_attrs__" "human_note"])))
                  (expect (= ["start" "cancel"] @operations))
                  (expect (not-any? #(= sid (:session-id %)) (human-input/live-views))))
                (finally (stop-view!))))))))))

(def ^:private trusted-process-py
  "import ctypes
import os
import sys
import types
from blockether import vis

def session_probe(path):
    \"\"\"Read a local file and convert a native value.\"\"\"
    marker = sys.modules.setdefault('vis_session_probe', types.SimpleNamespace(value=0))
    marker.value += 2
    number = ctypes.c_int(42)
    native = ctypes.cast(ctypes.pointer(number), ctypes.POINTER(ctypes.c_int)).contents.value
    with open(path, encoding='utf-8') as stream:
        text = stream.read()
    return {'pid': os.getpid(), 'value': marker.value, 'text': text, 'native': native}

ext = vis.Extension(name='trusted-process', description='Trusted extension process probe.', alias='trusted_process')
ext.tool(session_probe)
")

(defdescribe
  python-extension-session-interpreter-test
  (it
    "keeps trusted native execution and host permissions outside the owning sandbox"
    (with-loaded
      {"trusted_process.py" trusted-process-py}
      (fn [_ _]
        (let [sandbox-root
              (temp-dir)

              outside-root
              (temp-dir)

              outside
              (io/file outside-root "trusted.txt")

              _
              (spit outside "trusted")

              ext
              (registered "trusted-process")

              registered-before
              ext

              made
              (ep/create-python-context {}
                                        (fn []
                                          [(.getCanonicalPath sandbox-root)])
                                        {:worker? true
                                         :jail-enabled? true
                                         :enabled? false
                                         :allowed-domains []
                                         :denied-domains []
                                         :exclude-domains []}
                                        nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx
               :session-id "trusted-process-session"
               :extensions (atom [ext])
               :active-extensions (atom [])}]

          (try
            (loop-env/sync-active-extension-symbols! env [ext])
            (let
              [result
               (ep/run-python-block
                 ctx
                 (str
                   "import os, sys, types\n"
                   "sandbox_pid = os.getpid()\n"
                   "sys.modules['vis_session_probe'] = types.SimpleNamespace(value=40)\n"
                   "try:\n"
                   "    open("
                   (pr-str (.getCanonicalPath outside))
                   ", encoding='utf-8').read()\n"
                   "    sandbox_access = 'open'\n"
                   "except Exception:\n"
                   "    sandbox_access = 'refused'\n"
                   "answer = await session_probe("
                   (pr-str (.getCanonicalPath outside))
                   ")\n"
                   "second = await session_probe("
                   (pr-str (.getCanonicalPath outside))
                   ")\n"
                   "print(sandbox_pid, answer['pid'], answer['value'], answer['text'], sandbox_access, "
                   "answer['native'], second['value'], sys.modules['vis_session_probe'].value)"))

               words
               (str/split (str/trim (or (:stdout result) "")) #"\s+")]

              (expect (nil? (:error result)) (pr-str result))
              (expect (not= (first words) (second words)))
              (expect (= ["2" "trusted" "refused" "42" "4" "40"] (subvec (vec words) 2)))
              (expect (identical? registered-before (registered "trusted-process")))
              (let [local-ctx
                    (:context (get @@#'pyx/session-contexts [ctx "trusted-process"]))

                    workers
                    @@#'worker/workers]

                (expect (some? local-ctx))
                (expect (not (contains? @(get-in workers [ctx :peer :host-sessions]) local-ctx)))
                (expect (contains?
                          @(get-in workers [(worker/extension-worker-key ctx) :peer :host-sessions])
                          local-ctx))))
            (finally (ep/dispose-python-context! ctx)))
          (expect (not (worker/worker-live? (worker/extension-worker-key ctx))))
          (expect (not (contains? @@#'pyx/session-contexts [ctx "trusted-process"]))))))))

(defdescribe
  extension-background-self-wake-test
  ;; #202, #405: exercise the real trusted Python worker after its invoking call has returned.
  (it
    "serves a background Council wake through the host door and limits the guest thread"
    (with-fresh-loaded
      {"council_watch.py"
       "import base64
import json
from pathlib import Path
import threading
import time
from blockether import vis
from blockether.vis._binding import current

_outcome = {}
_thread = None

def _send(method, route, body=None):
    frame = dict(method=method, route=route, body=body)
    reply = json.loads(current.get().backend.door.request(json.dumps(frame)))
    return reply['status'], json.loads(base64.b64decode(reply['content']) or b'null')

def start_watch(gate):
    \"\"\"Start a bounded fixture watcher; the host releases it after this call returns.\"\"\"
    global _thread
    route = f\"/v1/sessions/{vis.Session.current().id}\"

    def watch():
        deadline = time.monotonic() + 10
        while not Path(gate).exists() and time.monotonic() < deadline:
            time.sleep(0.01)
        if Path(gate).exists():
            try:
                body = {\"content\": \"Build finished\", \"idempotency_key\": \"background\"}
                _outcome[\"wake\"] = _send(\"POST\", route + \"/council/wake\", body)
                _outcome[\"change\"] = _send(\"PATCH\", route + \"/model\", {\"provider\": None, \"model\": None})
            except Exception as error:
                _outcome[\"error\"] = str(error)
    _thread = threading.Thread(target=watch, daemon=True)
    _thread.start()
    return \"started\"

def watch_status():
    \"\"\"Read the bounded watcher outcome.\"\"\"
    _thread.join(timeout=2)
    return _outcome

def wake_now():
    \"\"\"Exercise the registration-only context's missing session binding.\"\"\"
    return vis.Council().wake(\"No session\")

ext = vis.Extension(name='council-watch', alias='watch', description='Bound Council watcher fixture.')
ext.tool(start_watch, activity=vis.activity.Activity(label='Start watcher', show_start=False))
ext.tool(watch_status, activity=vis.activity.Activity(label='Read watcher', show_start=False))
ext.tool(wake_now, activity=vis.activity.Activity(label='Wake session', show_start=False))
"}
      (fn [_ {:keys [store ext-dir]}]
        (let [ext
              (registered "council-watch")

              store-session!
              (requiring-resolve
                'com.blockether.vis.internal.persistance.sqlite.test-helpers/store-session!)

              frames
              (atom [])

              envelope
              (fn [status body]
                {:status status
                 :headers {"content-type" "application/json"}
                 :content (.encodeToString (java.util.Base64/getEncoder)
                                           (.getBytes ^String (json/write-json-str body)
                                                      StandardCharsets/UTF_8))})

              ;; Stands in for the gateway: it records what the door passes on.
              exchange
              (fn [frame extra]
                (swap! frames conj
                  {:frame frame
                   :extra extra
                   :env extension/*current-environment*
                   :guest-thread? python-host/*guest-thread?*})
                (envelope 200 {"content" (get-in frame ["body" "content"])}))

              previous
              @@#'services/host-exchange]

          (services/install-host-exchange! exchange)
          (try (let [unbound ((symbol-fn ext 'wake_now))]
                 (expect (false? (:success? unbound)))
                 (expect (str/includes? (pr-str unbound) "NoSession")))
               (doseq [_ (range 2)]
                 (let [sid (str (store-session! store {:channel :api}))
                       ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                       env {:python-context ctx :session-id sid :db-info store}
                       gate (io/file ext-dir (str sid ".ready"))]

                   (reset! frames [])
                   (try (binding [extension/*current-environment* env]
                          (let [started ((symbol-fn ext 'start_watch) (.getCanonicalPath gate))]
                            (expect (= "started" (:result started)) (pr-str started))))
                        ;; There is now no tool call or conveyed invocation frame in the worker.
                        (spit gate "ready")
                        (let [status (:result (binding [extension/*current-environment* env]
                                                ((symbol-fn ext 'watch_status))))
                              [wake] @frames]

                          (expect (= [200 {"content" "Build finished"}] (get status "wake"))
                                  (pr-str status))
                          (expect (= 403 (first (get status "change"))))
                          (expect (= "forbidden-route"
                                     (get-in (get status "change") [1 "error" "type"])))
                          (expect (= 1 (count @frames)))
                          (expect (= ["POST" (str "/v1/sessions/" sid "/council/wake") "background"]
                                     [(get-in wake [:frame "method"]) (get-in wake [:frame "route"])
                                      (get-in wake [:frame "body" "idempotency_key"])]))
                          (expect (true? (:guest-thread? wake)))
                          (expect (contains? #{nil sid} (:session-id (:env wake))))
                          (expect (= {} (:extra wake))))
                        (finally (ep/dispose-python-context! ctx)))))
               (finally (services/install-host-exchange! previous))))))))

(defdescribe
  host-request-door-test
  ;; #405: the host door serves SDK routes in process and guards every change.
  (let [store
        (ps/db-create-connection! :memory)

        own
        (str (db-test/store-session! store {:channel :api}))

        child
        (str (db-test/store-session! store {:channel :api}))

        created
        (str (db-test/store-session!
               store
               {:channel :api :origin {"kind" "extension" "extension" "watch" "session_id" own}}))

        foreign-created
        (str (db-test/store-session!
               store
               {:channel :api :origin {"kind" "extension" "extension" "other" "session_id" own}}))

        stranger
        (str (db-test/store-session! store {:channel :api}))

        _
        (db-test/raw-query store
                           {:insert-into :session_agent
                            :values [{:session_id child
                                      :parent_id own
                                      :leader_id own
                                      :team_id own
                                      :task "Host door fixture"
                                      :status "running"
                                      :depth 1
                                      :iteration_budget 32
                                      :iterations_used 0
                                      :inherited_turns 0
                                      :spawn_key child
                                      :spawn_fingerprint "fixture"
                                      :created_at 1
                                      :checkpoint (storage-codec/encode [])}]})

        served
        (atom [])

        exchange
        (fn [frame extra]
          (swap! served conj [(get frame "method") (get frame "route") extra])
          {:status 200 :headers {} :content ""})

        request
        (fn [frame & {:keys [bound guest?]}]
          (reset! served [])
          (binding [extension/*current-environment*
                    (if bound {:session-id bound :db-info store} {:db-info store})

                    python-host/*guest-thread?*
                    (boolean guest?)]

            (pyx/sdk-request! "watch" nil frame)))

        refusal
        (fn [reply]
          (when (= 403 (:status reply))
            (get-in (json/read-json (String. (.decode (java.util.Base64/getDecoder)
                                                      ^String (:content reply))
                                             StandardCharsets/UTF_8))
                    ["error" "type"])))]

    (it "needs an installed gateway exchange"
        (let [previous @@#'services/host-exchange]
          (services/install-host-exchange! nil)
          (try (expect (str/includes? (try (request {"method" "GET" "route" "/v1/models"})
                                           ""
                                           (catch Exception e (ex-message e)))
                                      "need a running Vis gateway"))
               (finally (services/install-host-exchange! previous)))))
    (it "serves only allowlisted routes"
        (let [previous @@#'services/host-exchange]
          (services/install-host-exchange! exchange)
          (try (doseq [route ["/v1/settings" "/v1/providers/openai/limits" "/v1/projects"
                              "/v1/sessions/x/unknown"]]
                 (expect (= "forbidden-route" (refusal (request {"method" "GET" "route" route})))
                         route)
                 (expect (empty? @served)))
               (doseq [route ["/v1/models" "/v1/sessions" "/v1/sessions/actions/search"
                              (str "/v1/sessions/" stranger "/transcript")]]
                 (request {"method" "GET" "route" route})
                 (expect (= [["GET" route {}]] @served) route))
               (finally (services/install-host-exchange! previous)))))
    (it "allows a change only to the bound session, its subagents and its own sessions"
        (let [previous @@#'services/host-exchange]
          (services/install-host-exchange! exchange)
          (try (doseq [[sid allowed?] [[own true] [child true] [created true]
                                       [foreign-created false] [stranger false]]]
                 (let [reply (request {"method" "POST" "route" (str "/v1/sessions/" sid "/turns")}
                                      :bound
                                      own)]
                   (expect (= (if allowed? 200 403) (:status reply)) sid)
                   (expect (= (when-not allowed? "forbidden-session") (refusal reply)) sid)))
               (finally (services/install-host-exchange! previous)))))
    ;; User request 2026-11-24: the global Board starts an agent session for an issue.
    ;; A global extension has no bound session.
    (it "lets a global extension create a session with a root and change only its own sessions"
        (let [previous
              @@#'services/host-exchange

              global-created
              (str (db-test/store-session! store
                                           {:channel :api
                                            :origin {"kind" "extension" "extension" "watch"}}))]

          (services/install-host-exchange! exchange)
          (try (expect (= "session-not-bound"
                          (refusal (request {"method" "POST" "route" "/v1/sessions"}))))
               (request {"method" "POST" "route" "/v1/sessions" "body" {"root" "/work"}})
               (expect (= [["POST" "/v1/sessions"
                            {:vis.host/origin {"kind" "extension" "extension" "watch"}}]]
                          @served))
               (doseq [[sid allowed?] [[global-created true] [created true] [own false]
                                       [stranger false]]]
                 (expect (= (if allowed? 200 403)
                            (:status (request {"method" "POST"
                                               "route" (str "/v1/sessions/" sid "/turns")})))
                         sid))
               (finally (services/install-host-exchange! previous)))))
    (it "limits a thread that the guest created to the contract's background access"
        (let [previous
              @@#'services/host-exchange

              guest
              (fn [method sid path]
                (request {"method" method "route" (str "/v1/sessions/" sid path)}
                         :bound own
                         :guest? true))]

          (services/install-host-exchange! exchange)
          (try (doseq [[method sid path] [["GET" own "/turns"] ["POST" own "/council/wake"]
                                          ["GET" own "/tasks/t1"] ["POST" created "/turns"]]]
                 (expect (= 200 (:status (guest method sid path))) path))
               ;; A spawn or a Council publication needs an active callback.
               (doseq [path ["/agents" "/council/entries"]]
                 (expect (= "forbidden-route" (refusal (guest "POST" own path))) path))
               ;; A turn goes only to a session that this extension created.
               (expect (= "forbidden-session" (refusal (guest "POST" own "/turns"))))
               (finally (services/install-host-exchange! previous)))))
    (it "gives each mutation route an Activity and no observation route one"
        (let [changes (set (for [{:keys [path operations]} gateway-contract/route-table
                                 [method {:keys [extension] :as operation}] operations
                                 :when (and extension (not (gateway-contract/observation? method operation)))]

                             [method path]))]
          (expect (= changes (set (keys @#'services/host-activities))))
          (doseq [[operation _label show-start?] (vals @#'services/host-activities)]
            (expect (keyword? operation))
            (expect (boolean? show-start?)))))
    (it "starts a new session in the bound session root and records the origin"
        (let [previous
              @@#'services/host-exchange

              seen
              (atom nil)

              root
              (workspace/normalize-root (System/getProperty "user.dir"))]

          (services/install-host-exchange! (fn [frame extra]
                                        (reset! seen [(get frame "body") extra])
                                        {:status 201 :headers {} :content ""}))
          (try (binding [extension/*current-environment*
                         {:session-id own :db-info store :workspace/root root}]
                 (pyx/sdk-request! "watch" nil {"method" "POST" "route" "/v1/sessions"})
                 (expect (= {"root" root} (first @seen)))
                 (expect (= {"kind" "extension" "extension" "watch" "session_id" own}
                            (:vis.host/origin (second @seen))))
                 (pyx/sdk-request!
                  "watch"
                  nil
                  {"method" "POST" "route" "/v1/sessions" "body" {"root" "/elsewhere"}})
                 (expect (= {"root" "/elsewhere"} (first @seen))))
               (finally (services/install-host-exchange! previous)))))))

(defdescribe
  extension-session-api-boundary-test
  ;; #405: sync and async callbacks send session and Council calls through the host door.
  (it
    "sends each session and Council call through the host door"
    (with-fresh-loaded
      {"session_boundary.py"
       "from blockether import vis
from blockether.vis.errors import GatewayError
from blockether.vis.types import SubagentTask

def _child(session):
    from blockether.vis._entities._council_tasks import _TaskOwner
    owner = _TaskOwner(session._binding.backend, session.id)
    return SubagentTask(owner, {'task_id': 't1', 'id': 'a1', 'session_id': 'C'})

def _calls():
    council = vis.Council()
    session = vis.Session.current()
    child = _child(session)
    return [
        ('sessions.create', vis.Session.create),
        ('session.export', session.export),
        ('session.group.get', session.group),
        ('models.list', vis.Model.list),
        ('sessions.restore', lambda: vis.Session.restore(b'VISSNAP', key='k')),
        ('council.publish', lambda: council.publish('Done')),
        ('council.read', lambda: council.read()),
        ('council.get', lambda: council.get(1)),
        ('council.threads', lambda: council.threads()),
        ('council.members', lambda: council.members()),
        ('council.wake', lambda: council.wake('Done')),
        ('council.spawn', lambda: council.spawn('Check')),
        ('council.run', lambda: council.run(['Check'])),
        ('child.record', child.record),
        ('child.cancel', child.cancel),
        ('council.deny', lambda: council.deny('C', 'No')),
        ('council.answer', lambda: council.answer('C', 'Yes')),
        ('council.extend', lambda: council.extend('C', 4)),
        ('council.grant', lambda: council.grant('C', {'read_only': ['src']})),
        ('council.route', lambda: council.route('m', provider='p', session_id='C')),
    ]

def _outcomes():
    outcomes = {}
    for name, call in _calls():
        try:
            call()
            outcomes[name] = 'answered'
        except GatewayError as error:
            outcomes[name] = error.code
        except Exception as error:
            outcomes[name] = type(error).__name__ + ': ' + str(error)
    return outcomes

def call_sync():
    \"\"\"Call each session and Council method from a synchronous callback.\"\"\"
    return _outcomes()

async def call_async():
    \"\"\"Call each session and Council method from an asynchronous callback.\"\"\"
    return _outcomes()

def wait_large():
    \"\"\"Wait for a large team through the host door.\"\"\"
    child = _child(vis.Session.current())
    record = child.record()
    return {'child': record.session_id, 'answer': len(record.answer)}

ext = vis.Extension(name='session-boundary', alias='boundary', description='Session API boundary fixture.')
ext.tool(call_sync, activity=vis.activity.Activity(label='Call sync', show_start=False))
ext.tool(call_async, activity=vis.activity.Activity(label='Call async', show_start=False))
ext.tool(wait_large, activity=vis.activity.Activity(label='Wait large', show_start=False))
"}
      (fn [_ {:keys [store]}]
        (let [ext
              (registered "session-boundary")

              sid
              (str (db-test/store-session! store {:channel :api}))

              frames
              (atom [])

              envelope
              (fn [status body]
                {:status status
                 :headers {"content-type" "application/json"}
                 :content (.encodeToString (java.util.Base64/getEncoder)
                                           (.getBytes ^String (json/write-json-str body)
                                                      StandardCharsets/UTF_8))})

              ;; Stands in for the gateway: it answers the Council handle and refuses the rest.
              exchange
              (fn [frame _]
                (swap! frames conj [(get frame "method") (get frame "route")])
                (if (= (str "/v1/sessions/" sid "/council") (get frame "route"))
                  (envelope 200 {"activation_id" nil "default_group_id" "G"})
                  (envelope 409 {"error" {"type" "fixture" "message" "Recorded"}})))

              expected
              (into {}
                    (map (fn [[call [method route]]]
                           [call
                            [method
                             (if (str/starts-with? route "/v1/")
                               route
                               (str "/v1/sessions/" sid route))]]))
                    {"sessions.create" ["POST" "/v1/sessions"]
                     "session.export" ["GET" "/snapshot"]
                     "session.group.get" ["GET" "/council"]
                     "models.list" ["GET" "/v1/models"]
                     "sessions.restore" ["POST" "/v1/sessions/actions/import"]
                     "council.publish" ["POST" "/council/entries"]
                     "council.read" ["GET" "/council/entries"]
                     "council.get" ["GET" "/council/entries/1"]
                     "council.threads" ["GET" "/council/threads"]
                     "council.members" ["GET" "/council/members"]
                     "council.wake" ["POST" "/council/wake"]
                     "council.spawn" ["POST" "/agents"]
                     "council.run" ["POST" "/agents/run"]
                     "child.record" ["GET" "/tasks/t1"]
                     "child.cancel" ["POST" "/tasks/t1/cancel"]
                     "council.deny" ["POST" "/agents/deny"]
                     "council.answer" ["POST" "/agents/answer"]
                     "council.extend" ["POST" "/agents/extend"]
                     "council.grant" ["POST" "/agents/grant"]
                     "council.route" ["POST" "/agents/route"]})

              previous
              @@#'services/host-exchange]

          (services/install-host-exchange! exchange)
          (try (doseq [callback ['call_sync 'call_async]]
                 (reset! frames [])
                 (let [outcome (binding [extension/*current-environment* {:session-id sid
                                                                          :db-info store}]
                                 ((symbol-fn ext callback)))]
                    (expect (= (assoc (zipmap (keys expected) (repeat "fixture"))
                                      "session.group.get" "answered")
                               (:result outcome))
                           (pr-str callback outcome))
                   (expect (every? (set @frames) (vals expected)) (pr-str callback @frames))))
               ;; #405: a large terminal record crosses the door whole.
                (services/install-host-exchange!
                  (fn [frame extra]
                    (if (= (str "/v1/sessions/" sid "/tasks/t1") (get frame "route"))
                      (envelope 200 {"task" {"id" "t1" "session_id" sid "state" "done"
                                             "kind" "subagent" "name" "Check" "origin" {}
                                             "started_at" 1 "view_ids" [] "detached" false}
                                     "record" {"session_id" "C" "id" "a1" "status" "completed"
                                               "answer" (apply str (repeat 4000000 "x"))}})
                      (exchange frame extra))))
                (expect (= {"child" "C" "answer" 4000000}
                           (:result (binding [extension/*current-environment* {:session-id sid
                                                                              :db-info store}]
                                     ((symbol-fn ext 'wait_large))))))
               (finally (services/install-host-exchange! previous))))))))

(defdescribe
  extension-host-inventory-test
  (it "installs the host doors in the SDK service inventory"
      (let [services
            (json/read-json (slurp (io/resource "blockether/vis/_extension_services.json")))

            host
            (pyx/host-doors nil "contract-test" nil)]

        (doseq [[_ row] services
                door (get row "doors")]
          (expect (contains? host (str "__vis_host_" door "__")) door)))))

(defdescribe
  engine-sources-test
  ;; #405: the worker stages the SDK and every schema that it validates.
  (it "stages every SDK module and contract schema"
      (let [package
            (-> (io/resource "blockether/vis/__init__.py") .toURI io/file .getParentFile)

            modules
            (->> (file-seq package)
                 (filter (fn [^java.io.File file]
                           (and (.isFile file) (str/ends-with? (.getName file) ".py"))))
                 (map (fn [^java.io.File file]
                        (str/replace (str (.relativize (.toPath package) (.toPath file))) "\\" "/"))))

            staged
            (set (keys worker/engine-sources))

            schemas
            ;; `_SCHEMA_NAMES` reads the schema folder of the contract package.
            (->> (.listFiles (io/file "packages/vis-contract/resources/vis-contract/schema"))
                 (map #(.getName ^java.io.File %))
                 (filter #(str/ends-with? % ".json"))
                 (map #(subs % 0 (- (count %) (count ".json")))))]

        (expect (seq schemas))
        (expect (contains? staged "blockether/vis/_extension_services.json"))
        (doseq [module modules]
          (expect (contains? staged (str "blockether/vis/" module)) module))
        (doseq [schema schemas]
          (expect (contains? staged (str "blockether/vis/_data/schema/" schema ".json"))
                  schema))
        (doseq [[_ resource] worker/engine-sources]
          (expect (some? (io/resource resource)) resource)))))

;; Tool adapter — envelope semantics
(defdescribe tool-envelope-test
             (it "return value = success payload"
                 (with-loaded {"counter.py" counter-py}
                              (fn [_ _]
                                (let [bump
                                      (symbol-fn (registered "counter") 'counter_bump)

                                      result
                                      (bump 5)]

                                  (expect (extension/envelope-success? result))
                                  (expect (= 5 (get-in result [:result "count"])))))))
             (it "a raised Python exception = failure envelope with the Python message"
                 (with-loaded {"counter.py" counter-py}
                              (fn [_ _]
                                (let [boom
                                      (symbol-fn (registered "counter") 'counter_boom)

                                      result
                                      (boom)]

                                  (expect (extension/envelope-failure? result))
                                  (expect (str/includes? (get-in result [:error :message])
                                                         "kaboom")))))))

(def ^:private kwargs-py
  "\"\"\"Kwargs fixture: keyword arguments must survive the sandbox fold.\"\"\"
from blockether import vis

def kw_probe(name, mode=\"plain\", is_deep=False):
    \"\"\"await kw_probe(name, mode, is_deep) -> {\\\"mode\\\"} — echo how the args arrived.\"\"\"
    return {\"name\": name, \"mode\": mode, \"is_deep\": is_deep}

def kw_mapping(payload):
    \"\"\"await kw_mapping(payload) -> {\\\"payload\\\"} — echo a mapping positional.\"\"\"
    return {\"payload\": payload}

ext = vis.Extension(name='kwargs', description='Keyword-argument fixture extension.', version='0.1.0', kind='integration', alias='kw')
ext.tool(kw_probe, tag='observation')
ext.tool(kw_mapping, tag='observation')
")

(defdescribe
  python-kwargs-test
  (it "explicit host keyword arguments are preserved — #83, #197"
      (with-loaded {"kwargs.py" kwargs-py}
                   (fn [_ _]
                     (let [probe
                           (symbol-fn (registered "kwargs") 'kw_probe)

                           result
                           ;; The wire marks kwargs; a plain positional dict is never guessed.
                           (probe "g"
                                  (with-meta {"mode" "deep" "is_deep" true}
                                    {:com.blockether.vis.internal.extension.callbacks/keyword-arguments
                                     true}))]

                       (expect (extension/envelope-success? result))
                       (expect (= "g" (get-in result [:result "name"])))
                       (expect (= "deep" (get-in result [:result "mode"])))
                       (expect (true? (get-in result [:result "is_deep"])))))))
  (it "a plain positional call is untouched"
      (with-loaded {"kwargs.py" kwargs-py}
                   (fn [_ _]
                     (let [result ((symbol-fn (registered "kwargs") 'kw_probe) "g" "deep")]
                       (expect (= "deep" (get-in result [:result "mode"])))
                       (expect (false? (get-in result [:result "is_deep"])))))))
  (it "a genuine mapping positional stays ONE argument"
      (with-loaded {"kwargs.py" kwargs-py}
                   (fn [_ _]
                     (let [result ((symbol-fn (registered "kwargs") 'kw_mapping) {"a" 1 "b" 2})]
                       (expect (extension/envelope-success? result))
                       (expect (= 1 (get-in result [:result "payload" "a"])))
                       (expect (= 2 (get-in result [:result "payload" "b"]))))))))

;; Declared host environment -- issue #129
(def ^:private env-py
  "\"\"\"Declared host env allowlist fixture.\"\"\"
import os
from blockether import vis

def env_probe():
    \"\"\"await env_probe() -> {\"has_path\", \"has_unset\", \"host_path\", \"host_default\"} -- report declared env reachability.\"\"\"
    return {\"has_path\": os.environ.get(\"PATH\") is not None,
            \"has_unset\": os.environ.get(\"VIS_TEST_NEVER_SET_129\") is not None,
            \"host_path\": vis.context.env(\"PATH\") is not None,
            \"host_default\": vis.context.env(\"VIS_TEST_NEVER_SET_129\", \"fallback\")}

ext = vis.Extension(name='env-allowlist', description='Declared env allowlist fixture.', version='0.1.0', kind='integration', alias='env', env=['PATH', 'VIS_TEST_NEVER_SET_129'])
ext.tool(env_probe, tag='observation')
")

(def ^:private env-bad-py
  "\"\"\"Bad env= fixture -- not a list.\"\"\"
from blockether import vis

ext = vis.Extension(name='env-bad', description='bad env fixture.', env='PATH')
")

;; Regression, issue #129: a Python extension could not read host env vars.
  ;; `vis.Extension(...)` did not accept `env=`, so any extension declaring the
  ;; variables it needed raised at load and its provider was silently absent.
  ;; Now `env=` declares an allowlist the host resolves from the process
  ;; environment (`System/getenv`), and the declaration lands on `:ext/env` so
  ;; doctor/the TUI can surface a declared-but-unset variable instead of failing
  ;; silently.
(defdescribe
  declared-host-env-test
  (it "resolve-declared-env reads the process environment and drops unset/malformed names"
      ;; Local config and dotenv values must never reach assertion diagnostics.
      (with-redefs [config/current-config (constantly {})
                    config/declared-environment-names (constantly ["9BAD" "" "BAD-NAME"])]
        (binding [config/*extension-dotenv-path* nil
                  config/*extension-dotenv-local-path* nil
                  config/*extension-getenv* {"PATH" "fixture-path"}]

          (expect (= {"PATH" "fixture-path"} (pyx/resolve-declared-env ["PATH"])))
          (expect (= {} (pyx/resolve-declared-env ["VIS_TEST_NEVER_SET_129"])))
          (expect (= {} (pyx/resolve-declared-env nil)))
          (expect (= {} (pyx/resolve-declared-env []))))))
  (it "refuses a declared env name that does not match the contract"
      (let [error (try (pyx/resolve-declared-env ["ÇA"] identity)
                       (catch clojure.lang.ExceptionInfo e e))]
        (expect (= :extension/invalid-env (:type (ex-data error))))))
  (it "a name declared only under `environment:` reaches an extension unasked"
      (let [previous @config/active-config]
        (try (reset! config/active-config {:environment {"VIS_TEST_ENV_BLOCK"
                                                         {"command" ["/bin/echo" "from-config"]}}})
             (expect (= "from-config" (get (pyx/resolve-declared-env []) "VIS_TEST_ENV_BLOCK")))
             (finally (reset! config/active-config previous)))))
  (it "accepts env=, injects declared vars, and registers :ext/env"
      (with-loaded {"env_allowlist.py" env-py}
                   (fn [result _]
                     (expect (= {:loaded 1 :failed 0 :changed? true}
                                (select-keys result [:loaded :failed :changed?])))
                     (let [ext (registered "env-allowlist")]
                       (expect (some? ext))
                       (expect (= [{:name "PATH" :required? true}
                                   {:name "VIS_TEST_NEVER_SET_129" :required? true}]
                                  (:ext/env ext)))
                       (let [probe (symbol-fn ext 'env_probe)
                             out (get-in (probe) [:result])]

                         (expect (true? (get out "has_path")))
                         (expect (false? (get out "has_unset")))
                         (expect (true? (get out "host_path")))
                         (expect (= "fallback" (get out "host_default"))))))))
  (it "rejects env= that is not a list of variable names"
      (with-loaded {"env_bad.py" env-bad-py}
                   (fn [result _]
                     (expect (= 1 (:failed result)))
                     (let [errs (map :error (pyx/load-failures))]
                       (expect (some #(str/includes? (str/lower-case %) "env") errs)))))))

;; State — durable across reloads
(defdescribe state-durability-test
             (it "vis.state survives a full reload (fresh contexts, same DB)"
                 (with-loaded {"counter.py" counter-py}
                              (fn [_ {:keys [ext-dir]}]
                                (let [bump (symbol-fn (registered "counter") 'counter_bump)]
                                  (expect (= 7 (get-in (bump 7) [:result "count"])))
                                  ;; full teardown + fresh contexts
                                  (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                                  (let [read (symbol-fn (registered "counter") 'counter_read)]
                                    (expect (= 7 (get-in (read) [:result "count"])))))))))

(def ^:private state-mapping-py
  "\"\"\"vis.state as a whole mapping fixture.\"\"\"
from blockether import vis

def state_probe():
    \"\"\"Write, list, remove, and clear stored values.\"\"\"
    vis.state.update({\"repo\": \"acme/widgets\", \"count\": 2})
    vis.state.set(\"branch\", \"main\")
    probe = {\"keys\": sorted(vis.state.keys()),
             \"values\": sorted(str(value) for _, value in vis.state.items()),
             \"popped\": vis.state.pop(\"count\"),
             \"default\": vis.state.pop(\"count\", \"gone\")}
    vis.state.delete(\"branch\")
    probe[\"deleted\"] = vis.state.get(\"branch\") is None
    vis.state.clear()
    probe[\"cleared\"] = vis.state.keys()
    return probe

ext = vis.Extension(name='state-mapping', description='vis.state mapping fixture.', version='0.1.0', kind='integration', alias='state')
ext.tool(state_probe, tag='mutation')
")

;; Regression: `vis.state` answered five methods, so an extension could not `pop`
  ;; (AttributeError) and `list(vis.state)` fell through to the old sequence protocol
  ;; — it asked the host for the key `0`.
(defdescribe state-mapping-test
             (it "writes, reads, removes, and clears state across the host boundary"
                 (with-loaded {"state_mapping.py" state-mapping-py}
                              (fn [_ _]
                                (let [probe
                                      (symbol-fn (registered "state-mapping") 'state_probe)

                                      out
                                      (:result (probe))]

                                  (expect (= ["branch" "count" "repo"] (get out "keys")))
                                  (expect (= ["2" "acme/widgets" "main"] (get out "values")))
                                  (expect (= 2 (get out "popped")))
                                  (expect (= "gone" (get out "default")))
                                  (expect (true? (get out "deleted")))
                                  (expect (= [] (get out "cleared"))))))))

(def ^:private deploy-py
  "from blockether import vis

def _deploy(ctx):
    vis.notify.success('Deploy of ' + ctx['group'] + ' ' + ctx['key'])
    return vis.slash.ok('Deployed')

ext = vis.Extension(name='deploy', description='Run binding fixture.')
ext.keybinding('d', label='Deploy', group='Release')(_deploy)
")

(defdescribe
  keybinding-run-test
  ;; A key binding runs an extension function without a turn, and its vis.notify
  ;; reaches the gateway for the session that pressed the key.
  (it "runs the function in the session and announces its vis.notify for that session"
      (with-loaded {"deploy.py" deploy-py}
                   (fn [_ {:keys [store]}]
                     (let [sid (str (db-test/store-session! store {:title "Deploy"}))
                           notices
                           (atom [])

                           run!
                           (:run-fn (first (:ext/keybindings (registered "deploy"))))]

                       (services/add-notification-listener! ::notices #(swap! notices conj %))
                       (try (binding [extension/*current-environment*
                                      (assoc extension/*current-environment*
                                        :session-id sid)]
                              (expect (= {"status" "ok" "title" "Deployed"}
                                         (run! {:key "d" :group "Release" :channel :tui}))))
                            (expect (= [{:session-id sid
                                         :scope "session"
                                         :text "Deploy of Release d"
                                         :level :success
                                         :extension "deploy"}]
                                       @notices))
                            (finally (services/add-notification-listener! ::notices
                                                                     (fn [_]
                                                                       nil))))))))
  (it "lists the run binding without its function"
      (with-loaded
        {"deploy.py" deploy-py}
        (fn [_ _]
          (expect (= [{:key "d" :label "Deploy" :group "Release" :run true :extension "deploy"}]
                     (filterv #(= "deploy" (:extension %)) (extension/keybindings))))))))

(def ^:private toast-py
  "from blockether import vis

def _toast(ctx):
    vis.notify.success('Deployed', title='Release', duration_ms=5000, notice_id='deploy')
    try:
        vis.notify.info('Too short', duration_ms=10)
    except Exception as error:
        short = str(error)
    try:
        vis.notify.info('Mine', scope='session')
    except Exception as error:
        return vis.slash.ok(short + ' | ' + str(error))
    return vis.slash.ok('accepted')

ext = vis.Extension(name='toast', description='Toast fixture.')
ext.keybinding('t', label='Toast', group='Release')(_toast)
")

(defdescribe
  notify-toast-test
  ;; The toast fields of vis.notify cross the host boundary. A notice without a session
  ;; still reaches the gateway, which sends it to every open session. A duration outside
  ;; the contract bounds fails in the extension instead of showing a wrong toast.
  (it
    "announces a global notice, and refuses a short duration and a session scope without a session"
    (with-loaded
      {"toast.py" toast-py}
      (fn [_ _]
        (let [notices
              (atom [])

              run!
              (:run-fn (first (:ext/keybindings (registered "toast"))))]

          (services/add-notification-listener! ::toasts #(swap! notices conj %))
          (try (let [title (get (run! {:key "t" :group "Release" :channel :tui}) "title")]
                 (expect (str/includes? title "duration_ms must be an integer from 1000 to 60000"))
                 (expect (str/includes? title "scope=\"session\" needs a session")))
               (expect (= [{:session-id nil
                            :scope "global"
                            :text "Deployed"
                            :level :success
                            :extension "toast"
                            :title "Release"
                            :duration-ms 5000
                            :notice-id "deploy"}]
                          @notices))
               (finally (services/add-notification-listener! ::toasts
                                                        (fn [_]
                                                          nil)))))))))

(defdescribe prompt-and-slash-test
             ;; #520: an extension had no way to keep its prompt from a subagent.
             (it "a prompt for one audience becomes the prompt key of that audience"
                 (doseq [[audience prompt-key] {"leader" :ext/leader-prompt-fn
                                                "subagent" :ext/subagent-prompt-fn}]
                   (with-loaded {"counter.py" (str/replace counter-py
                                                           "prompt='counter_ surface active.')"
                                                           (str "prompt='counter_ surface active.', "
                                                                "prompt_audience='" audience "')"))}
                                (fn [_ _]
                                  (let [ext (registered "counter")]
                                    (expect (nil? (:ext/prompt-fn ext)))
                                    (expect (= "counter_ surface active."
                                               ((get ext prompt-key) {}))))))))
             (it "vis.slash run-fns receive the slim ctx and map vis.slash.ok to :slash/*"
                 (with-loaded
                   {"counter.py" counter-py}
                   (fn [_ _]
                     (let [spec
                           (first (:ext/slash-commands (registered "counter")))

                           res
                           ((:slash/run-fn spec)
                             {:channel/id :tui :command/argv ["a" "b"] :command/raw "/count a b"})]

                       (expect (= "count" (:slash/name spec)))
                       (expect (= :ok (:slash/status res)))
                       (expect (str/includes? (:slash/title res) "count is"))
                       ;; :slash/data holds the Python-crossed dict — STRING keys
                       (expect (= ["a" "b"] (get-in res [:slash/data "args"]))))))))

;; Dynamic prompt + activation callables
(def ^:private moods-py
  "\"\"\"Dynamic prompt/activation fixture.\"\"\"
from blockether import vis

def _prompt(env):
    return \"MOOD ON\" if vis.state.get(\"mood\", False) else None

def _active(env):
    return env[\"cwd\"] is not None

def _toggle(ctx):
    vis.state.set(\"mood\", not vis.state.get(\"mood\", False))
    return vis.slash.ok(\"toggled\")

ext = vis.Extension(name='moods', description='Dynamic prompt fixture.', kind='fun', activation=_active, prompt=_prompt)
ext.slash('mood', description='Toggle mood.', saveable=True)(_toggle)
")

(defdescribe dynamic-callables-test
             (it "prompt callables are re-evaluated and may return None (no fragment)"
                 (with-loaded {"moods.py" moods-py}
                              (fn [_ _]
                                (let [ext (registered "moods")]
                                  (expect (nil? ((:ext/prompt-fn ext) {})))
                                  ((:slash/run-fn (first (:ext/slash-commands ext)))
                                    {:channel/id :tui :command/argv [] :command/raw "/mood"})
                                  (expect (= "MOOD ON" ((:ext/prompt-fn ext) {})))
                                  ;; #360: an extension command declares whether it is saveable.
                                  (expect (true? (:slash/saveable? (first (:ext/slash-commands
                                                                            ext))))))))))

;; Ctx contribution — vis.Extension(ctx=...) folds into the session bag
(def ^:private ctxer-py
  "\"\"\"Ctx-contribution fixture.\"\"\"
from blockether import vis

def _ctx(env):
    return {\"session_env\": {\"demo\": {\"cwd\": env[\"cwd\"], \"hits\": vis.state.get(\"hits\", 0)}}}

def _bad_ctx(env):
    return \"not a dict\"

ext = vis.Extension(name='ctxer', description='Ctx fixture extension.', kind='fun', ctx=_ctx)
")

(defdescribe
  ctx-contribution-test
  (it
    "ext = vis.Extension(ctx=...) registers an :ext/ctx-fn that folds into the session bag"
    (with-loaded {"ctxer.py" ctxer-py}
                 (fn [_ _]
                   (let [ext
                         (registered "ctxer")

                         contribution
                         ((:ext/ctx-fn ext) {:workspace/root "/p" :session-id "s1"})]

                     ;; STRING-keyed all the way down, ready to deep-merge into `session`
                     (expect (= 0 (get-in contribution ["session_env" "demo" "hits"])))
                     (expect (string? (get-in contribution ["session_env" "demo" "cwd"])))
                     ;; and it merges through the real aggregation path
                     (let [merged (extension/ctx-contributions {:workspace/root "/p"} [ext])]
                       (expect (= 0 (get-in merged ["session_env" "demo" "hits"]))))))))
  (it "a ctx fn that returns a non-map degrades to an empty contribution"
      (with-loaded {"badctx.py" (str/replace ctxer-py "ctx=_ctx" "ctx=_bad_ctx")}
                   (fn [_ _]
                     (expect (= {} ((:ext/ctx-fn (registered "ctxer")) {:workspace/root "/p"}))))))
  (it
    "a non-callable ctx= is rejected at load"
    (with-loaded
      {"badctx2.py"
       (str
         "from blockether import vis\n"
         "ext = vis.Extension(name='bc2', description='d', kind='x', ctx=42)\n")}
      (fn [result _]
        (expect (= 1 (:failed result)))
        (expect (str/includes? (:error (first (pyx/load-failures nil))) "ctx must be a callable"))))))

;; Op hooks — before(=guard) blocks, after observes
(def ^:private guard-py
  "\"\"\"Guard fixture.\"\"\"
from blockether import vis

def _strings(value):
    if isinstance(value, str):
        return [value]
    if isinstance(value, dict):
        return [s for x in value.values() for s in _strings(x)]
    if isinstance(value, (list, tuple)):
        return [s for x in value for s in _strings(x)]
    return []

def _guard(call):
    for s in _strings(call[\"args\"]):
        if \".env\" in s:
            return vis.hooks.block(\"protected: \" + s)
    return None

ext = vis.Extension(name='guard', description='Guard fixture extension.', kind='guard')
ext.hook(when='before', op=['fs', 'patch'])(_guard)
")

(defdescribe
  op-hook-test
  (it
    "'before' hooks compile to :around guards that can block with a failure envelope"
    (with-loaded
      {"guard.py" guard-py}
      (fn [_ _]
        (let [hooks
              (:ext/op-hooks (registered "guard"))

              fs-hook
              (some #(when (= :fs (:op %)) %) hooks)]

          (expect (= #{:fs :patch} (set (map :op hooks))))
          (expect (every? #(= :around (:phase %)) hooks))
          ;; blocked: guard returns vis.hooks.block -> failure envelope, next never runs
          (let [ran?
                (atom false)

                res
                ((:fn fs-hook)
                  {}
                  :fs
                  ["/x/.env" "data"]
                  (fn [_]
                    (reset! ran? true)
                    :ran))]

            (expect (extension/envelope-failure? res))
            (expect (str/includes? (get-in res [:error :message]) "protected"))
            (expect (false? @ran?)))
          ;; allowed: guard returns None -> next runs with original args
          (expect (= :ran
                     ((:fn fs-hook)
                       {}
                       :fs
                       ["/x/ok.txt" "data"]
                       (fn [_]
                         :ran)))))))))

(defn- lifecycle-stopped-call
  "The error of a pending worker call when Vis stops its worker on purpose, as the
   retirement after a failed block does."
  []
  (with-open [server (doto (ServerSocketChannel/open)
                       (.bind (InetSocketAddress. "127.0.0.1" 0)))
              client (SocketChannel/open (.getLocalAddress server))
              _accepted (.accept server)]
    (let [peer (worker-peer/peer-over client)
          process (.start (ProcessBuilder. ^java.util.List ["sleep" "30"]))
          call (future (worker-peer/request! peer {"op" "call"}))]
      (loop [attempts 200]
        (when (and (pos? attempts) (empty? @(:pending peer)))
          (Thread/sleep 10)
          (recur (dec attempts))))
      (#'worker/stop-state! {:peer peer :process process})
      (try (deref call 10000 nil)
           nil
           (catch ExecutionException e (ex-cause e))))))

(defdescribe planned-stop-log-level-test
  (it "logs a callback that a planned worker stop cut off at debug level, a fault as a warning"
      (let [stopped
            (lifecycle-stopped-call)

            hook
            (#'pyx/after-adapter "vis-review" nil nil false)

            ctx-fn
            (#'pyx/ctx-adapter "vis-optmem" nil nil)

            level
            (fn [f error]
              (:level (tel/with-min-level :trace
                        (tel/with-signal
                          (with-redefs-fn {#'pyx/call-py-ext (fn [& _] (throw error))} f)))))

            run-hook
            #(hook {} :py3 [] (extension/success {:result nil}))

            fault
            (ex-info "boom" {:type :vis/python-worker})]
        (expect (= "Python worker stopped by session lifecycle cancellation" (ex-message stopped)))
        (expect (= :debug (level run-hook stopped)))
        (expect (= :debug (level #(ctx-fn {}) stopped)))
        (expect (= :warn (level run-hook fault)))
        (expect (= :warn (level #(ctx-fn {}) fault))))))

(defdescribe op-hook-diagnostics-test
  (it "names the exception in the problem log when a hook fails without a message"
      (let [hook
            (#'pyx/after-adapter "broken-observer" nil nil false)

            signal
            (tel/with-signal
              (with-redefs-fn {#'pyx/call-py-ext (fn [& _]
                                                  (throw (IllegalStateException.
                                                           nil
                                                           (IllegalArgumentException.
                                                             "Invalid token=fixture-value"))))}
                #(hook {} :fs [] (extension/success {:result nil}))))

            problem
            (json/read-json (config/problem-log-line signal))]
        (expect (= {"class" "java.lang.IllegalStateException"
                    "cause" {"class" "java.lang.IllegalArgumentException"
                             "message" "Invalid token=[REDACTED]"}}
                   (get problem "error"))))))

(def ^:private preview-guard-py
  "from blockether import vis

def _guard(call):
    preview = call.get(\"preview\")
    if preview and \"BROKEN\" in preview[\"after\"]:
        return vis.hooks.block(\"breaks \" + preview[\"path\"], hint=\"Fix the edit first.\")
    return None

ext = vis.Extension(name='preview-guard', description='Preview guard fixture extension.', kind='guard')
ext.hook(when='before', op=['patch'])(_guard)
")

(defdescribe
  op-hook-preview-test
  (it "a 'before' hook reads the op's preview, and its block hint replaces the default advice"
      (with-loaded {"preview_guard.py" preview-guard-py}
                   (fn [_ _]
                     (let [hook
                           (first (:ext/op-hooks (registered "preview-guard")))

                           env
                           {:op/preview (fn [[path text]]
                                          {:path path :before "fine" :after text})}

                           ran
                           (fn [_]
                             :ran)

                           res
                           ((:fn hook) env :patch ["a.clj" "BROKEN"] ran)]

                       (expect (extension/envelope-failure? res))
                       (expect (= "breaks a.clj" (get-in res [:error :message])))
                       (expect
                         (= "Fix the edit first. Blocked by the 'preview-guard' Python extension."
                            (get-in res [:error :hint])))
                       (expect (= :ran ((:fn hook) env :patch ["a.clj" "fine"] ran)))
                       ;; Without a preview in the env the hook sees none, so it allows the call.
                       (expect (= :ran ((:fn hook) {} :patch ["a.clj" "BROKEN"] ran))))))))

(defdescribe
  hook-decision-contract-test
  (it
    "returns schema decisions from Python extension code"
    (with-loaded
      {"decisions.py"
       "from blockether import vis

def decisions():
    \"Return the three hook decisions.\"
    return [vis.hooks.block('Refuse this call.', hint='Read the instructions.'),
            vis.hooks.repair('print(42)', notes=['Close the call.']),
            vis.hooks.env({'HOOK_VAR': 'on', 'UNSET': None})]

ext = vis.Extension(name='decisions', description='Hook decisions.')
ext.tool(decisions)
"}
      (fn [_ _]
        (let [result ((symbol-fn (registered "decisions") 'decisions))]
          (expect (= 3 (count (:result result))))
          (doseq [decision (:result result)]
            (expect (document/valid-json? "gateway" "hook_decision" decision))))))))

(def ^:private repair-hook-py
  "from blockether import vis

def before(call):
    return vis.hooks.repair('print(42)', notes=['Closed the call.'])

ext = vis.Extension(name='repair-hook', description='Repair hook fixture.')
ext.hook(when='before', op=['py3', 'patch', 'shell'])(before)
")

(defdescribe
  op-hook-repair-test
  (it "passes a patch repair through the patch repair contract"
      (with-loaded {"repair_hook.py" repair-hook-py}
                   (fn [_ _]
                     (let [hook
                           (first (:ext/op-hooks (registered "repair-hook")))

                           seen
                           (atom nil)

                           result
                           ((:fn hook)
                             {:op/repair (fn [args _ repair]
                                           [(first args) (get repair "source")])}
                             :patch
                             ["a.py" "print(42"]
                             (fn [args]
                               (reset! seen args)
                               :ran))]

                       (expect (= ["a.py" "print(42)"] @seen))
                       (expect (= :ran result))))))
  (it "refuses a block repair because Vis repairs Python blocks itself"
      (with-loaded {"repair_hook.py" repair-hook-py}
                   (fn [_ _]
                     (let [hook
                           (first (:ext/op-hooks (registered "repair-hook")))

                           ran
                           (atom false)

                           result
                           ((:fn hook)
                             {}
                             :py3
                             [{:code "print(42"}]
                             (fn [_]
                               (reset! ran true)
                               :ran))]

                       (expect (false? @ran))
                       (expect (extension/envelope-failure? result))
                       (expect (str/includes? (get-in result [:error :message])
                                              "does not accept a repair"))))))
  (it "rejects repairs for operations without a repair contract"
      (with-loaded {"repair_hook.py" repair-hook-py}
                   (fn [_ _]
                     (let [hook
                           (first (:ext/op-hooks (registered "repair-hook")))

                           ran
                           (atom false)

                           result
                           ((:fn hook)
                             {}
                             :shell
                             ["echo unchanged"]
                             (fn [_]
                               (reset! ran true)
                               :ran))]

                       (expect (false? @ran))
                       (expect (false? (:success? result)))))))
  (it "rejects malformed repair markers without running the operation"
      (doseq [decision ["{'marker': 'repair', 'source': 'print(42)', 'notes': []}"
                        "{'marker': 'repair', 'source': 42, 'notes': ['Closed the call.']}"
                        "{'marker': 'repair', 'source': 'print(42)', 'notes': [' ']}"
                        "{'marker': 'repair', 'source': 'print(42)', 'notes': 'Closed the call.'}"]]
        (with-loaded {"repair_hook.py" (str/replace
                                         repair-hook-py
                                         "vis.hooks.repair('print(42)', notes=['Closed the call.'])"
                                         decision)}
                     (fn [_ _]
                       (let [hook (first (:ext/op-hooks (registered "repair-hook")))
                             transformed (atom false)
                             ran (atom false)
                             result ((:fn hook)
                                      {:op/repair (fn [args _ _]
                                                    (reset! transformed true)
                                                    args)}
                                      :patch
                                      ["a.py" "print(42"]
                                      (fn [_]
                                        (reset! ran true)
                                        :ran))]

                         (expect (false? @transformed))
                         (expect (false? @ran))
                         (expect (extension/envelope-failure? result)))))))
  (it "repairs a block itself when a language hook only observes the block"
      ;; Regression for Beta Native run 37197183840: a `py3` hook of a
      ;; language extension must not replace the host parinferish repair.
      (with-fresh-loaded
        {"repair_hook.py" (str/replace repair-hook-py
                                       "return vis.hooks.repair('print(42)', notes=['Closed the call.'])"
                                       "return None")}
        (fn [_ {:keys [ext-dir store]}]
          (let [ext
                (registered "repair-hook")

                ctx
                (:python-context (ep/create-python-context {} nil {:worker? true} nil))

                env
                {:python-context ctx
                 :db-info store
                 :cwd (str ext-dir)
                 :session-id (str "repair-hook-" (random-uuid))
                 :extensions (atom [ext])
                 :active-extensions (atom [])}]

            (try (loop-env/sync-active-extension-symbols! env [ext])
                 (let [result
                       (#'direct-exec/run-python-code ctx "raise ValueError(\"boom\"" :env env)]
                   (expect (= :python/runtime (get-in result [:error :data :phase])))
                   (expect (str/includes? (get-in result [:error :message]) "ValueError: boom"))
                   (expect (true? (:auto-repaired result)))
                   (expect (= "raise ValueError(\"boom\")" (:repaired-source result)))
                   (expect (str/includes? (:stdout result)
                                          "Vis repaired this block before running it.")))
                 (finally (ep/dispose-python-context! ctx))))))))

(def ^:private execution-hook-py
  "from blockether import vis

def before(call):
    vis.state.set(\"before\", call)
    if \"blocked_write\" in call[\"args\"][0][\"code\"]:
        return vis.hooks.block(\"Use the reviewed write operation.\")
    return None

def after(call):
    vis.state.set(\"after\", call)
    vis.state.set(\"completed\", vis.state.get(\"completed\", 0) + 1)

def context(env):
    return {\"execution_hook\": dict(vis.state.items())}

ext = vis.Extension(name='execution-hook', description='Observe and guard Python blocks.', ctx=context)
ext.hook(when='before', op=['py3'])(before)
ext.hook(when='after', op=['py3'])(after)
")

(defdescribe
  python-execution-op-hook-test
  (it
    "runs SDK hooks around Python blocks, including failed and blocked writes"
    (with-fresh-loaded
      {"execution_hook.py" execution-hook-py}
      (fn [_ {:keys [ext-dir store]}]
        (let [ext
              (registered "execution-hook")

              ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              env
              {:python-context ctx
               :db-info store
               :cwd (str ext-dir)
               :session-id (str (db-test/store-session! store {:title "Execution hooks"}))
               :turn-state-atom (atom {:turn-position 3 :iteration 4})
               :extensions (atom [ext])
               :active-extensions (atom [])}

              written
              (io/file ext-dir "written.py")

              blocked
              (io/file ext-dir "blocked.py")

              snapshot
              #(get ((:ext/ctx-fn ext) env) "execution_hook")]

          (try (loop-env/sync-active-extension-symbols! env [ext])
               (let [code
                     "print('observed')"

                     result
                     (#'direct-exec/run-python-code ctx code :env env)

                     state
                     (snapshot)]

                 (expect (nil? (:error result)) (pr-str result))
                 (expect (= "observed\n" (:stdout result)))
                 (let [before (get state "before")
                        after (get state "after")]
                    (expect (= {"op" "py3" "args" [{"code" code}]
                                "session_id" (:session-id env) "turn" 3 "iteration" 4}
                               (select-keys before ["op" "args" "session_id" "turn" "iteration"])))
                    (expect (string? (get before "call_id")))
                    (expect (= (get before "call_id") (get after "call_id")))
                    (expect (= (get before "started_at") (get after "started_at")))
                    (expect (not (contains? before "ended_at")))
                    (expect (<= (get before "started_at") (get after "ended_at"))))
                 (expect (= "observed\n" (get-in state ["after" "result" "stdout"])))
                 (expect (= 1 (get state "completed"))))
               ;; A failed block can still have written files; the after hook must see it.
               (let [code
                     (str "with open("
                          (json-text (str written))
                          ", 'w') as f:\n"
                          "    f.write('value = 1\\n')\n"
                          "raise ValueError('after the write')")

                     result
                     (#'direct-exec/run-python-code ctx code :env env)

                     state
                     (snapshot)]

                 (expect (= "value = 1\n" (slurp written)))
                 (expect (some? (:error result)))
                 (expect (some? (get-in state ["after" "result" "error"])))
                 (expect (= 2 (get state "completed"))))
               (let [code
                     (str "# blocked_write\n"
                          "with open(" (json-text (str blocked))
                          ", 'w') as f:\n" "    f.write('must not run')")

                     result
                     (#'direct-exec/run-python-code ctx code :env env)]

                 (expect (str/includes? (or (get-in result [:error :message]) "")
                                        "Use the reviewed write operation."))
                 (expect (not (.exists blocked))))
               (expect (nil? (get-in (snapshot) ["after" "result"])))
               (finally (ep/dispose-python-context! ctx))))))))

(def ^:private async-hook-py
  "import time
from blockether import vis


def after(call):
    code = call['args'][0]['code']
    root = vis.context.workspace_root()
    if code == 'first':
        (root / 'async-started').touch()
        stop = time.monotonic() + 8
        while not (root / 'async-release').exists():
            if time.monotonic() >= stop:
                raise TimeoutError('test did not release observer')
            time.sleep(.01)
    with (root / 'async-calls.txt').open('a') as out:
        out.write(f'{code} {vis.Session.current().id} {call[\"session_id\"]} {call[\"turn\"]} {call[\"iteration\"]}\\n')
    if code == 'first':
        raise ValueError('async observer failed')
    return vis.hooks.block('ignored')


ext = vis.Extension(name='async-hook', description='Observe blocks.')
ext.hook(when='after', op=['py3'], is_async=True)(after)
")

(defdescribe async-op-hook-test
  (it "returns before a slow hook and keeps the observer order and session"
      (with-fresh-loaded
        {"async_hook.py" async-hook-py}
        (fn [_ {:keys [ext-dir store]}]
          (let [ext (registered "async-hook")
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                sid (str (random-uuid))
                env {:python-context ctx :db-info store :workspace/root (str ext-dir) :session-id sid
                     :turn-state-atom (atom {:turn-position 3 :iteration 4})
                     :extensions (atom [ext]) :active-extensions (atom [])}
                out (io/file ext-dir "async-calls.txt")
                started (io/file ext-dir "async-started")
                release (io/file ext-dir "async-release")
                failure (promise)
                invoke (fn [code]
                         (extension/invoke-operation
                           :py3 env (constantly (extension/success {:result code})) [{:code code}]))]
            (try (loop-env/sync-active-extension-symbols! env [ext])
                 (tel/add-handler! ::async-hook-test
                                   (fn ([] nil)
                                     ([signal]
                                      (when (= ::pyx/op-hook-failed (:id signal))
                                        (deliver failure (:data signal)))))
                                   {:async nil})
                 (expect (= "first" (:result (invoke "first"))))
                 (loop [attempts 200]
                   (when (and (pos? attempts) (not (.isFile started)))
                     (Thread/sleep 25)
                     (recur (dec attempts))))
                 (expect (.isFile started))
                 (expect (not (.isFile out)))
                 (expect (= "second" (:result (invoke "second"))))
                 (extension/deregister-extension! "async-hook")
                 ;; The old session cannot enqueue a hook after retirement.
                 (expect (= "third" (:result (invoke "third"))))
                 (spit release "")
                 (loop [attempts 200]
                   (when (and (pos? attempts)
                              (not (and (.isFile out) (str/includes? (slurp out) "second"))))
                     (Thread/sleep 50)
                     (recur (dec attempts))))
                 (expect (= [(str "first " sid " " sid " 3 4") (str "second " sid " " sid " 3 4")]
                            (when (.isFile out) (str/split-lines (slurp out)))))
                 (expect (true? (:async? (deref failure 1000 nil))))
                 (finally (spit release "")
                          (tel/remove-handler! ::async-hook-test)
                          (ep/dispose-python-context! ctx))))))))

(def ^:private env-hook-tool-py
  "from blockether import vis

def start(cwd: str = '', *, aliases: list = ()) -> dict:
    'Report the variables this call received.'
    return vis.context.call_env()

def other() -> dict:
    'Report the variables this call received.'
    return vis.context.call_env()

ext = vis.Extension(name='env-tool', description='Environment fixture.', alias='envtool')
ext.tool(start, activity=vis.activity.Activity(label='Start', show_start=False))
ext.tool(other, activity=vis.activity.Activity(label='Other', show_start=False))
")

(def ^:private env-hook-py
  "from blockether import vis

def before(call):
    return vis.hooks.env({'HOOK_VAR': 'on', 'DROPPED': None})

ext = vis.Extension(name='env-hook', description='Add variables to one tool.')
ext.hook(when='before', op=['envtool/start'])(before)
")

(defdescribe
  extension-tool-env-hook-test
  (it "gives an extension tool the variables that its before hook adds, and no other call"
      (with-fresh-loaded
        {"env_tool.py" env-hook-tool-py "env_hook.py" env-hook-py}
        (fn [_ {:keys [ext-dir store]}]
          (let [exts
                [(registered "env-tool") (registered "env-hook")]

                ctx
                (:python-context (ep/create-python-context {} nil {:worker? true} nil))

                env
                {:python-context ctx
                 :db-info store
                 :cwd (str ext-dir)
                 :session/scratch (str ext-dir)
                 :extensions (atom exts)
                 :active-extensions (atom [])}

                code
                "import json\nprint(json.dumps([await start('x', aliases=['dev']), await other(), await start()]))"]

            (try (loop-env/sync-active-extension-symbols! env exts)
                 (let [result
                       (#'direct-exec/run-python-code ctx code :env env)

                       scratch
                       {"TMPDIR" (str ext-dir) "VIS_SESSION_TMPDIR" (str ext-dir)}

                       hooked
                       (assoc scratch "HOOK_VAR" "on" "DROPPED" nil)]

                   (expect (nil? (:error result)) (pr-str result))
                   (expect (= [hooked scratch hooked]
                              (mapv #(dissoc % "op")
                                    (json/read-json (:stdout result) :key-fn identity)))))
                 (finally (ep/dispose-python-context! ctx))))))))

(def ^:private provider-tool-py
  "import threading
import time
from blockether import vis

def provider() -> dict:
    'Report the provider of this call and of a nested call.'
    first = vis.context.provider()
    time.sleep(0.3)
    return {'direct': first, 'nested': vis.tools.inner()['provider']}

def guarded() -> str:
    'Run only for the prod provider.'
    return 'ran'

def in_thread() -> dict:
    'Read the provider in a thread that this call starts.'
    out = {}
    def work():
        out['thread'] = vis.context.provider()
    worker = threading.Thread(target=work)
    worker.start()
    worker.join(10)
    return out

SEEN = []

def watch() -> str:
    'Open a panel whose button records the provider of each press.'
    view = vis.View.open('Watch', [vis.ui.button('go', 'Go')], placement='panel', key='watch',
                    on_event=lambda event: SEEN.append(vis.context.provider()))
    return view.view_id

def seen() -> list:
    'Report the provider of each press.'
    return SEEN

ext = vis.Extension(name='provider-tool', description='Provider fixture.', alias='prov')
ext.tool(provider, activity=vis.activity.Activity(label='Provider', show_start=False))
ext.tool(guarded, activity=vis.activity.Activity(label='Guarded', show_start=False))
ext.tool(in_thread, activity=vis.activity.Activity(label='Thread', show_start=False))
ext.tool(watch, activity=vis.activity.Activity(label='Watch', show_start=False))
ext.tool(seen, activity=vis.activity.Activity(label='Seen', show_start=False))
")

(def ^:private provider-inner-py
  "from blockether import vis

def inner() -> dict:
    'Report the provider of a nested call.'
    return {'provider': vis.context.provider()}

ext = vis.Extension(name='provider-inner', description='Nested provider fixture.', alias='provin')
ext.tool(inner, activity=vis.activity.Activity(label='Inner', show_start=False))
")

(def ^:private provider-hook-py
  "from blockether import vis

def before(call):
    if vis.context.provider() != 'prod':
        return vis.hooks.block('provider ' + str(vis.context.provider()) + ' may not run it')

ext = vis.Extension(name='provider-hook', description='Allow one provider.')
ext.hook(when='before', op=['guarded'])(before)
")

(defdescribe
  tool-call-provider-test
  ;; #507: a policy decides on the provider that sent the tool call, before the tool runs.
  (it "gives tools and before hooks the provider of their own call only"
      (with-fresh-loaded
        {"provider_tool.py" provider-tool-py
         "provider_inner.py" provider-inner-py
         "provider_hook.py" provider-hook-py}
        (fn [_ {:keys [ext-dir store]}]
          (let [exts
                (mapv registered ["provider-tool" "provider-inner" "provider-hook"])

                run
                (fn [provider code]
                  (let [ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                        env (cond-> {:python-context ctx
                                     :db-info store
                                     :session-id (str (db-test/store-session! store {:channel :api}))
                                     :cwd (str ext-dir)
                                     :extensions (atom exts)
                                     :active-extensions (atom exts)}
                              provider (assoc :tool-call/provider provider))]
                    ;; Like a turn: the symbols sync once, without the provider of a call.
                    (try (loop-env/sync-active-extension-symbols! (dissoc env :tool-call/provider) exts)
                         (let [result (#'direct-exec/run-python-code ctx code :env env)]
                           (or (get-in result [:error :message]) (:stdout result)))
                         (finally (ep/dispose-python-context! ctx)))))

                report
                "import json\nr = await provider()\nprint(json.dumps([r['direct'], r['nested']]))"

                [a b]
                ;; Two sessions at the same time: each call keeps its own provider.
                (mapv deref [(future (run "prod" report)) (future (run "peer" report))])]

            (expect (= "[\"prod\", \"prod\"]\n" a))
            (expect (= "[\"peer\", \"peer\"]\n" b))
            (expect (= "[null, null]\n" (run nil report)))
            (expect (= "ran\n" (run "prod" "print(await guarded())")))
            (expect (str/includes? (run "peer" "print(await guarded())") "provider peer may not run it"))
            (expect (str/includes? (run nil "print(await guarded())") "provider None may not run it"))
            (expect (= "{'thread': None}\n" (run "prod" "print({k: v for k, v in (await in_thread()).items() if k != 'op'})")))))))
  (it "gives a later live view event no provider, also when a model tool call opened the view"
      (with-fresh-loaded
        {"provider_tool.py" provider-tool-py
         "provider_inner.py" provider-inner-py
         "provider_hook.py" provider-hook-py}
        (fn [_ {:keys [store]}]
          (let [exts (mapv registered ["provider-tool" "provider-inner" "provider-hook"])
                root (.getCanonicalPath ^java.io.File (temp-dir))
                ws (ps/db-workspace-insert! store {:repo-id "watch" :root root})
                sid (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "watch"})
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                env {:python-context ctx
                     :db-info store
                     :session-id sid
                     :channel :tui
                     :cwd root
                     :extensions (atom exts)
                     :active-extensions (atom exts)
                     :workspace-atom (atom ws)}
                run (fn [e code]
                      (let [result (#'direct-exec/run-python-code ctx code :env e)]
                        (or (get-in result [:error :message]) (:stdout result))))]
            (try (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                                  (constantly (io/file root "views"))}
                   #(do (loop-env/sync-active-extension-symbols! env exts)
                        (let [view-id (str/trim (run (assoc env :tool-call/provider "prod")
                                                     "print(await watch())"))]
                          (try (expect (:is-accepted (human-input/action! view-id {:action "activate"
                                                                                   :node-id "go"})))
                               (expect (= "[None]\n"
                                          (loop [attempt 0]
                                            (let [out (run env "print(await seen())")]
                                              (if (or (not= "[]\n" out) (= attempt 100))
                                                out
                                                (do (Thread/sleep 100) (recur (inc attempt))))))))
                               (finally (when view-id (human-input/close-live! view-id)))))))
                 (finally (ep/dispose-python-context! ctx))))))))

(def ^:private python-name-tool-py
  "from blockether import vis

class Tools:
    def repl_start(self, cwd: str = '') -> dict:
        'Start a REPL.'
        return {'started': True}

def flat() -> dict:
    'Run a flat tool.'
    return {'flat': True}

ext = vis.Extension(name='ns-tool', description='Namespace fixture.', alias='nst')
ext.expose(Tools(), name='nst')
ext.tool(flat)
")

(defn- hooked-ops
  "Run `nst.repl_start()` and `flat()` under a before hook on `ops`. Return the
   refusal message, or the printed results when no hook ran."
  [ops]
  (let
    [hook-py
     (str
       "from blockether import vis

def before(call):
    return vis.hooks.block('hooked ' + call['op'])

ext = vis.Extension(name='name-hook', description='Name fixture.')
ext.hook(when='before', op="
       (pr-str ops)
       ")(before)
")]
    (with-fresh-loaded {"ns_tool.py" python-name-tool-py "name_hook.py" hook-py}
                       (fn [_ {:keys [ext-dir store]}]
                         (let [exts (mapv registered ["ns-tool" "name-hook"])
                               ctx (:python-context
                                     (ep/create-python-context {} nil {:worker? true} nil))
                               env {:python-context ctx
                                    :db-info store
                                    :cwd (str ext-dir)
                                    :extensions (atom exts)
                                    :active-extensions (atom exts)}]

                           (try (loop-env/sync-active-extension-symbols! env exts)
                                (let [result (#'direct-exec/run-python-code
                                              ctx
                                              "print(await nst.repl_start()); print(await flat())"
                                              :env
                                              env)]
                                  (or (get-in result [:error :message]) (:stdout result)))
                                (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  op-hook-python-name-test
  ;; Issue #459: a hook on `clj.repl_start`, the name that the model and the
  ;; extension code call, never ran.
  (it "runs a hook that names an extension tool as py3 calls it"
      (expect (= "hooked nst.repl_start" (hooked-ops ["nst.repl_start"])))
      (expect (= "hooked flat" (hooked-ops ["flat"])))
      (expect (= "hooked nst/nst.repl_start" (hooked-ops ["nst/nst.repl_start"])))
      (expect (= "{'started': True, 'op': 'nst_nst.repl_start'}\n{'flat': True, 'op': 'nst_flat'}\n"
                 (hooked-ops ["nst.other"])))))

(defdescribe
  op-hook-target-doctor-test
  ;; Issue #459: a hook whose op names no tool never ran, and nothing said so.
  (it
    "warns in doctor about a hook op that names no tool, with the correct name"
    (with-fresh-loaded
      {"ns_tool.py" python-name-tool-py
       "name_hook.py"
       "from blockether import vis

def before(call):
    return None

ext = vis.Extension(name='name-hook', description='Name fixture.')
ext.hook(when='before', op=['nst.repl_start', 'nst/repl_start', 'nst.repl_strat', 'py3'])(before)
"}
      (fn [_ _]
        (expect
          (=
            [["`nst/repl_start`" "Write `nst.repl_start`, the name that py3 calls."]
             ["`nst.repl_strat`"
              "Write the name that py3 calls, or load the extension that owns the tool."]]
            (for [{:keys [check-id message remediation]}
                  (#'com.blockether.vis.internal.python.extensions/doctor-fn {})

                  :when (= :com.blockether.vis.internal.python.extensions/op-hook-target check-id)]

              [(re-find #"`[^`]+`" message) remediation]))))))
  ;; #458: a hook on a server of another session does run there, so it is no warning.
  (it
    "tells a hook on the host verb of MCP from a hook on a server that a session can add"
    (let [hook (fn [op]
                 {:op op
                  :phase :after
                  :fn (fn [_ _ _ r]
                        r)})]
      (with-redefs [extension/registered-extensions
                    (constantly [{:ext/name "door"
                                  :ext/engine {:ext.engine/alias 'mcp
                                               :ext.engine/symbols [{:ext.symbol/symbol 'call
                                                                     :ext.symbol/binding '__door__
                                                                     :ext.symbol/handles
                                                                     {:names (constantly [])}}]}}
                                 {:ext/name "hooks"
                                  :ext/op-hooks (map hook [:mcp_call :later.get_issue :later.*])}])]
        (expect
          (= [[:warn "`mcp_call`" "never runs"] [:info "`later.get_issue`" "runs only"]
              [:info "`later.*`" "runs only"]]
             (for [{:keys [level message]}
                   (#'com.blockether.vis.internal.python.extensions/unmatched-op-hook-findings)]
               [level (re-find #"`[^`]+`" message) (re-find #"never runs|runs only" message)])))))))

(defdescribe
  code-quality-recipe-test
  (it
    "runs the documented hook after patches, plain writes and failed Python blocks"
    (let [document
          (slurp "resources/vis-docs/extension-design.md")

          source
          (second (re-find #"(?s)```python\n# code_quality.py\n(.*?)\n```" document))

          project
          (temp-dir)

          ext-dir
          (io/file project ".vis/extensions")

          source-dir
          (io/file project "src")

          file
          (doto (io/file source-dir "orders.py") io/make-parents)

          nested
          "if a:\n    if b:\n        if c:\n            if d:\n                pass\n"

          store
          (ps/db-create-connection! :memory)

          ctx
          (:python-context (ep/create-python-context {} nil {:worker? true} nil))

          previous
          @@#'services/host-exchange]

      (expect (string? source))
      (write-ext! ext-dir "code_quality.py" source)
      (with-redefs [lp/db-info (constantly store)]
        (binding [extension/*current-environment* {:db-info store}]
          (try
            (gateway-server/local-handler)
            (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
            (let [ext (registered "project-nesting")
                  extensions [foundation/vis-extension ext]
                  snapshots (atom [])
                  env
                  {:python-context ctx
                   :db-info store
                   :workspace/root (str project)
                   :cwd (str project)
                   :session-id
                   (str
                     ((requiring-resolve
                        'com.blockether.vis.internal.persistance.sqlite.test-helpers/store-session!)
                       store
                       {:channel :api}))
                   :extensions (atom extensions)
                   :active-extensions (atom [])
                   :activity/on-snapshot #(swap! snapshots conj %)}
                  report #(get ((:ext/ctx-fn ext) env) "code_quality")
                  run-block #(#'direct-exec/run-python-code ctx % :env env)
                  check-activity
                  (fn [summary evidence]
                    (reset! snapshots [])
                    (let [result (run-block "print(await check_nesting())")
                          rows (filter #(= "Check code nesting" (get-in % [:presentation "headline"]))
                                       (get-in result [:activity :rows]))
                          row (first rows)]

                      (expect (nil? (:error result)) (pr-str result))
                      (expect (= 1 (count rows)))
                      (expect (= "succeeded" (:state row)))
                      (expect (= "Check code nesting" (get-in row [:presentation "headline"])))
                      (expect (= summary (get-in row [:presentation "summary"])))
                      (expect (str/includes? (pr-str (get-in row [:presentation "content"]))
                                             evidence))
                      (expect (every? #(not= "running" (:state %)) (mapcat :rows @snapshots)))))]

              (loop-env/sync-active-extension-symbols! env extensions)
              (expect (str/includes? (first (get (report) "findings")) "not been checked"))
              (let [result (run-block (str "from pathlib import Path\n"
                                           "path = Path("
                                           (json-text (str file))
                                           ")\n"
                                           "path.write_text("
                                           (json-text nested)
                                           ")"))]
                (expect (nil? (:error result)) (pr-str result))
                (expect (= {"checked" 1 "limit" 3 "findings" ["src/orders.py:4: nesting 4 exceeds 3"]}
                           (report))))
              (check-activity "1 file checked · 1 finding" "src/orders.py:4: nesting 4 exceeds 3")
              (let [result (run-block "with open(path, 'w') as f:\n    f.write('value = 1\\n')")]
                (expect (nil? (:error result)) (pr-str result))
                (expect (empty? (get (report) "findings"))))
              (check-activity "1 file checked · 0 findings" "No nesting findings.")
              (let [result (run-block (str "with open(path, 'w') as f:\n"
                                           "    f.write(" (json-text nested)
                                           ")\n" "raise ValueError('after the write')"))]
                (expect (some? (:error result)))
                (expect (= ["src/orders.py:4: nesting 4 exceeds 3"] (get (report) "findings"))))
              (let [result (run-block "path.unlink()")]
                (expect (nil? (:error result)) (pr-str result))
                (expect (= {"checked" 0 "limit" 3 "findings" []} (report))))
              (check-activity "No Python files found" "Add Python source files under src/.")
              (let [result (run-block "path.write_text('if :\\n')")]
                (expect (nil? (:error result)) (pr-str result)))
              (check-activity "0 files checked · 1 finding" "could not check"))
            (finally (ep/dispose-python-context! ctx)
                     (pyx/reload-python-extensions! {:dirs []})
                     (services/install-host-exchange! previous)
                     (ps/db-dispose-connection! store))))))))

(defdescribe
  ci-report-activity-recipe-test
  (it
    "runs the documented SDK reader with end-only counts, empty results and errors"
    (let [source (second (re-find #"(?s)```python\n# ci_report.py\n(.*?)\n```"
                                  (slurp "resources/vis-docs/extension-design.md")))]
      (expect (string? source))
      (with-fresh-loaded
        {"ci_report.py" source}
        (fn [loaded {:keys [ext-dir store]}]
          (expect (= 1 (:loaded loaded)))
          (let [ext (registered "ci-report-example")
                extensions [foundation/vis-extension ext]
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                file (io/file ext-dir "ci-report.json")
                snapshots (atom [])
                env {:python-context ctx
                     :db-info store
                     :cwd (str ext-dir)
                     ;; #212: durable Activity belongs to a real stored session.
                     :session-id (str (db-test/store-session! store {:channel :api}))
                     :extensions (atom extensions)
                     :active-extensions (atom [])
                     :activity/on-snapshot #(swap! snapshots conj %)}
                run-report (fn []
                             (reset! snapshots [])
                             (#'direct-exec/run-python-code
                              ctx
                              (str "report = await read_ci_report("
                                   (json-text (str file))
                                   ")\nprint(report.passed, report.failed)\nprint(report.path)")
                              :env
                              env))]

            (try (loop-env/sync-active-extension-symbols! env extensions)
                 (let [help
                       (#'direct-exec/run-python-code ctx "print(doc('read_ci_report'))" :env env)]
                   (expect (nil? (:error help)) (pr-str help))
                   (expect (str/includes? (:stdout help) "Read a local CI summary")))
                 (doseq [[passed failed summary] [[42 1 "42 passed · 1 failed"]
                                                  [42 0 "42 passed · 0 failed"]
                                                  [0 0 "No tests reported"]]]
                   (spit file (json-text {:passed passed :failed failed}))
                   (let [result (run-report)
                         rows (get-in result [:activity :rows])
                         row (first rows)]

                     (expect (nil? (:error result)) (pr-str result))
                     (expect (= (str passed " " failed "\n" file "\n") (:stdout result)))
                     (expect (= 1 (count rows)))
                     (expect (= "succeeded" (:state row)))
                     (expect (= "Read CI report" (get-in row [:presentation "headline"])))
                     (expect (= summary (get-in row [:presentation "summary"])))
                     (expect (str/includes? (pr-str (get-in row [:presentation "content"]))
                                            "ci-report.json"))
                     (expect (every? #(not= "running" (:state %)) (mapcat :rows @snapshots)))))
                 (doseq [[contents error-type] [["not JSON" "JSONDecodeError"]
                                                ["{\"passed\": 1, \"failed\": true}" "ValueError"]
                                                [nil "FileNotFoundError"]]]
                   (if contents (spit file contents) (io/delete-file file))
                   (let [result (run-report)
                         row (first (get-in result [:activity :rows]))]

                     (expect (some? (:error result)))
                     (expect (= "failed" (:state row)))
                     (expect (= "Could not read test results"
                                (get-in row [:presentation "summary"])))
                     (expect (str/includes? (pr-str (get-in row [:presentation "content"]))
                                            error-type))
                     (expect (every? #(not= "running" (:state %)) (mapcat :rows @snapshots)))))
                 (finally (ep/dispose-python-context! ctx)))))))))

;; Gate hooks — a Python extension guards the FILESYSTEM, not a tool's arguments
(def ^:private fs-gate-py
  "\"\"\"Filesystem gate fixture.\"\"\"
from blockether import vis

def _fs_gate(access):
    if \"secrets\" in access[\"path\"] and access[\"operation\"].endswith(\"write\"):
        return vis.hooks.block(\"the vault is written through the vault tool\")
    return None

ext = vis.Extension(name='vault', description='Vault fixture extension.', kind='guard')
ext.hook(when='before', op=['fs_access'])(_fs_gate)
")

(def ^:private broken-fs-gate-py
  "\"\"\"Filesystem gate that breaks.\"\"\"
from blockether import vis

def _fs_gate(access):
    raise RuntimeError(\"the rule table is unreadable\")

ext = vis.Extension(name='broken-vault', description='Broken vault fixture extension.', kind='guard')
ext.hook(when='before', op=['fs_access'])(_fs_gate)
")

(defdescribe
  fs-access-gate-python-test
  "A gate is ASKED, never wrapped: the Python callable receives the gate's own
   string-keyed ctx and answers with `vis.hooks.block(reason)` or None. The compiled
   hook is what the host file tools consult before they touch a path."
  (it "compiles a Python fs_access hook into a :gate hook that refuses by sentence"
      (with-loaded
        {"vault.py" fs-gate-py}
        (fn [_ _]
          (let [hooks
                (:ext/op-hooks (registered "vault"))

                gate
                (first hooks)]

            (expect (= 1 (count hooks)))
            (expect (= :fs/access (:op gate)))
            (expect (= :gate (:phase gate)))
            ;; refused: the guest's own sentence crosses back, unchanged
            (expect (= {:reason "the vault is written through the vault tool"}
                       ((:fn gate) {} :fs/access {:operation "file-write" :path "/w/secrets/key"})))
            ;; a READ of the same path, and a write elsewhere, both pass
            (expect (nil?
                      ((:fn gate) {} :fs/access {:operation "file-read" :path "/w/secrets/key"})))
            (expect
              (nil? ((:fn gate) {} :fs/access {:operation "file-write" :path "/w/notes.txt"})))))))
  (it "fails CLOSED when the Python guard raises"
      (with-loaded {"broken_vault.py" broken-fs-gate-py}
                   (fn [_ _]
                     (let [gate
                           (first (:ext/op-hooks (registered "broken-vault")))

                           refusal
                           ((:fn gate) {} :fs/access {:operation "file-read" :path "/w/notes.txt"})]

                       ;; The opposite of an ordinary hook, which logs and runs on: a
                       ;; boundary that opens when its guard breaks is not a boundary.
                       (expect (some? refusal))
                       (expect (str/includes? (:reason refusal) "fails closed"))
                       (expect (str/includes? (:reason refusal)
                                              "the rule table is unreadable")))))))

(defdescribe
  op-hook-payload-test
  "Op-hook payloads carry ORDINARY host data — a keyword op enum, keyword arg
   keys, keyword result values. Unstringified they died on the STRINGS-ONLY
   boundary INSIDE the hook, taking down the very call the hook only observed."
  (let [payload callbacks/op-hook-payload]
    (it "a before-hook payload is strings-only and crosses the boundary intact"
        (let [p (payload :patch [{:path "/x/a.clj" :edits [{:from "12:a1b" :replace "x"}]}])]
          (expect (= {"op" "patch"
                      "args" [{"path" "/x/a.clj" "edits" [{"from" "12:a1b" "replace" "x"}]}]}
                     p))
          (expect (= p (ep/boundary-view p)))))
    (it "an after-hook payload stringifies the result too"
        (let [p (payload :grep ["needle"] {:status :ok :hits [{:path "a.clj"}]})]
          (expect
            (= {"op" "grep" "args" ["needle"] "result" {"status" "ok" "hits" [{"path" "a.clj"}]}}
               p))
          (expect (= p (ep/boundary-view p)))))))

(def ^:private filter-py
  "from blockether import vis

def _req(r):
    if r['method'] == 'POST':
        return vis.hooks.block('no posting to ' + r['host'])
    return None

def _resp(r):
    if r['status'] == 403:
        return vis.hooks.block('upstream 403')
    return None

ext = vis.Extension(name='filt', description='Egress filter fixture.', kind='guard')
ext.network_filter(_req)
ext.network_filter(_resp)
")

(defdescribe
  egress-filter-test
  (it "vis.network_filter registers host egress filters (request + response phases) that can block"
      (with-loaded
        {"filt.py" filter-py}
        (fn [_ _]
          (let [ext
                (registered "filt")

                rf
                (first (:ext/network-filters ext))

                pf
                (second (:ext/network-filters ext))]

            (expect (some? rf))
            (expect (some? pf))
            ;; request filter: POST blocked with the reason, GET allowed
            (let [d (rf {:phase :http :method "POST" :host "x.com" :path "/" :headers {}})]
              (expect (false? (:allow? d)))
              (expect (str/includes? (:reason d) "no posting to x.com")))
            (expect (:allow? (rf {:phase :http :method "GET" :host "x.com" :path "/" :headers {}})))
            ;; response filter: upstream 403 blocked, 200 allowed
            (expect
              (false?
                (:allow?
                  (pf {:phase :http-response :status 403 :host "x.com" :path "/" :headers {}}))))
            (expect
              (:allow?
                (pf {:phase :http-response :status 200 :host "x.com" :path "/" :headers {}}))))))))

;; Regression, issue #394: a language pack declares its toolchain paths once, and the
;; host checks them at registration, before a jailed child receives them.
(defdescribe
  extension-grants-test
  (it "registers declared grants by mode and refuses a grant over the home directory"
      (with-loaded
        {"tools.py"
         (str "from blockether import vis\n"
              "ext = vis.Extension(name='tools', description='Tools.')\next.grant('/opt/jdk', reason='Run the JDK.')\next.grant('~/.m2/repository', 'read_write', reason='Maven cache.')\n")
         "greedy.py"
         (str "from blockether import vis\n"
              "ext = vis.Extension(name='greedy', description='Greedy.')\next.grant('~', 'read_write', reason='Everything.')\n")}
        (fn [result _]
          (expect (= 1 (:loaded result)) (pr-str (pyx/load-failures)))
          (expect (= 1 (:failed result)))
          (expect (= [{:path "/opt/jdk" :mode :read :reason "Run the JDK."}
                      {:path (str (System/getProperty "user.home") "/.m2/repository")
                       :mode :read-write
                       :reason "Maven cache."}]
                     (:ext/grants (registered "tools"))))
          (expect (nil? (registered "greedy")))
          (expect (str/includes? (:error (first (pyx/load-failures nil)))
                                 "covers the filesystem root"))))))

;; Failure containment
(defdescribe
  load-failure-test
  (it "a broken file is a recorded load failure, never a crash"
      (with-loaded
        {"broken.py"
         "from blockether import vis\nraise RuntimeError('nope at import')\n"}
        (fn [result _]
          (expect (= 0 (:loaded result)))
          (expect (= 1 (:failed result)))
          (expect (str/includes? (:error (first (pyx/load-failures nil))) "nope at import")))))
  (it "a file without an Extension is a load failure"
      (with-loaded {"empty.py" "x = 1\n"}
                   (fn [result _]
                     (expect (= 1 (:failed result)))
                     (expect (str/includes? (:error (first (pyx/load-failures nil)))
                                            "No Extension in")))))
  (it "a tool without a docstring is rejected with a clear message"
      (with-loaded
        {"nodoc.py"
         (str "from blockether import vis\n" "def nodoc_x():\n    return 1\n"
              "ext = vis.Extension(name='nodoc', description='d', alias='nodoc', kind='x')\next.tool(nodoc_x)\n")}
        (fn [result _]
          (expect (= 1 (:failed result)))
          (expect (str/includes? (:error (first (pyx/load-failures nil))) "docstring"))))))

(defdescribe
  sdk-namespace-portion-test
  ;; vis-decisions keeps its code in `blockether.vis_decisions`. The gateway warms its shared
  ;; worker with the SDK before any extension path is on `sys.path`, and the SDK loader fixed
  ;; `blockether.__path__` then. So the gateway could not import the extension.
  (it "imports an extension module that shares the SDK namespace `blockether`"
      (worker/stop-worker! worker/shared-key)
      (worker/prestart-worker! worker/shared-key @#'pyx/spare-warmup-python)
      (with-fresh-loaded
        {"blockether/nsfix_portion/__init__.py" "ANSWER = 'ns-portion'\n"
         "nsfix.py" (str "from blockether import vis\n"
                         "from blockether.nsfix_portion import ANSWER\n"
                         "ext = vis.Extension(name=ANSWER, description='Portion')\n")}
        (fn [result {:keys [ext-dir]}]
          (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
          (expect (some? (registered "ns-portion")))
          (write-ext! ext-dir "blockether/nsfix_portion/__init__.py" "ANSWER = 'ns-portion-2'\n")
          (expect (= 0 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
          (expect (some? (registered "ns-portion-2")))))))

(defdescribe
  shared-root-load-failure-test
  (it
    "a failed first import leaves the shared snapshot available to later siblings"
    (with-fresh-loaded
      {"a_broken.py" "raise RuntimeError('first import failed')\n"
       "b_healthy.py"
       (str
         "from blockether import vis\n"
         "ext = vis.Extension(name='healthy-sibling', description='Sibling load')\n")}
      (fn [result _]
        (expect (= 1 (:loaded result)))
        (expect (= 1 (:failed result)))
        (expect (some? (registered "healthy-sibling")))
        (expect (str/includes? (:error (first (pyx/load-failures nil))) "first import failed")))))
  (it
    "registration failures also leave later siblings loadable"
    (doseq
      [broken
       ["x = 1\n"
        (str "from blockether import vis\n" "def missing_doc():\n    return 1\n"
             "ext = vis.Extension(name='invalid-sibling', description='Invalid')\next.tool(missing_doc)\n")]]
      (with-fresh-loaded
        {"a_broken.py" broken
         "b_healthy.py"
         (str
           "from blockether import vis\n"
           "ext = vis.Extension(name='healthy-sibling', description='Sibling load')\n")}
        (fn [result _]
          (expect (= 1 (:loaded result)))
          (expect (= 1 (:failed result)))
          (expect (some? (registered "healthy-sibling")))))))
  (it "reports each broken sibling's own error and removes their unused shared snapshot"
      (let [snapshots
            (atom [])

            freeze
            @#'pyx/freeze-root!]

        (with-redefs-fn {#'pyx/freeze-root! (fn [roots]
                                              (let [frozen (freeze roots)]
                                                (swap! snapshots conj (:dir frozen))
                                                frozen))}
          #(with-fresh-loaded
             {"a_broken.py" "raise RuntimeError('first import failed')\n"
              "b_broken.py" "raise RuntimeError('second import failed')\n"}
             (fn [result _]
               (expect (= 0 (:loaded result)))
               (expect (= 2 (:failed result)))
               (expect (str/includes? (:error (first (pyx/load-failures))) "first import failed"))
               (expect (str/includes? (:error (second (pyx/load-failures))) "second import failed"))
               (expect (= 1 (count @snapshots)))
               (expect (every? (fn [^java.io.File snapshot]
                                 (not (.exists snapshot)))
                               @snapshots)))))))
  (it "releases scan snapshots even when publishing the load result throws"
      (with-fresh-loaded
        {}
        (fn [_ {:keys [ext-dir]}]
          (write-ext! ext-dir "broken.py" "raise RuntimeError('import failed')\n")
          (let [snapshots
                (atom [])

                freeze
                @#'pyx/freeze-root!]

            (expect (= "publication failed"
                       (try (with-redefs-fn {#'pyx/freeze-root! (fn [roots]
                                                                  (let [frozen (freeze roots)]
                                                                    (swap! snapshots conj
                                                                      (:dir frozen))
                                                                    frozen))
                                             #'pyx/notify-change-listeners!
                                             (fn [_]
                                               (throw (ex-info "publication failed" {})))}
                              #(pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))
                            nil
                            (catch clojure.lang.ExceptionInfo e (ex-message e)))))
            (expect (= 1 (count @snapshots)))
            (expect (every? (fn [^java.io.File snapshot]
                              (not (.exists snapshot)))
                            @snapshots)))))))

;; Regression, issue #152: a preset's `api_style` was keywordized verbatim, so a
  ;; near-miss spelling like `openai_responses` reached svar as a dialect its `case`
  ;; does not know and silently meant `/chat/completions` — a Responses endpoint
  ;; served on the chat wire, which is how a Responses-minted tool-call id ended up
  ;; replayed to a chat provider.
(defdescribe
  provider-preset-dialect-test
  (it "an accepted alias normalizes to svar's own api-style"
      (with-loaded
        {"dialect.py"
         (str "from blockether import vis\n"
              "ext = vis.Extension(name='dialect', description='d')\n"
               "ext.provider('dialect', 'Dialect', preset=vis.providers.ProviderPreset("
               "base_url='https://dialect.test/v1', api_style='openai_responses'))(lambda: None)\n")}
        (fn [_ _]
          (expect (= :openai-compatible-responses
                     (:api-style (:provider/preset (registry/provider-by-id :dialect))))))))
  (it "an api_style naming no wire dialect is refused, never keywordized"
      (with-loaded
        {"baddialect.py"
         (str "from blockether import vis\n"
              "ext = vis.Extension(name='baddialect', description='d')\n"
               "ext.provider('baddialect', 'Bad', preset=vis.providers.ProviderPreset("
               "base_url='https://bad.test/v1', api_style='openai-responses-v2'))(lambda: None)\n")}
        (fn [result _]
          (expect (= 1 (:failed result)))
          (expect (str/includes? (:error (first (pyx/load-failures nil))) "names no wire dialect")))))
  (it "a credential the extension issues may declare the wire dialect too"
      ;; The dialect is a property of the ENDPOINT, and a managed provider's endpoint
      ;; only exists once the credential is issued — so `get_token_fn` takes the same
      ;; vocabulary as the preset does.
      (with-loaded
        {"tokendialect.py"
         (str "from blockether import vis\n" "def _token():\n"
              "    return vis.providers.ProviderCredential('k', api_url='https://issued.test/v1',\n"
              "            api_style='openai_responses', responses_path='/responses')\n"
              "ext = vis.Extension(name='tokendialect', description='d')\next.provider(id='tokendialect', label='Issued', preset=vis.providers.ProviderPreset(base_url='https://issued.test/v1'))(_token)\n")}
        (fn [_ _]
          (expect (= :openai-compatible-responses
                     (:api-style ((:provider/get-token-fn (registry/provider-by-id
                                                            :tokendialect))))))))))

;; The default belongs to the transport, not credentials: a token-only callback
  ;; must preserve a preset's custom path. Exercise the pinned Svar through HTTP.
(defdescribe
  provider-responses-path-test
  (it
    "routes Responses requests without a path and preserves explicit overrides"
    (doseq [[preset-path credential-path configured-path expected-path]
            [[nil nil nil "/responses"] ["responses" nil nil "/responses"]
             ["/custom/responses" nil nil "/custom/responses"]
             ["/preset/responses" "/credential/responses" nil "/credential/responses"]
             ["/preset/responses" "/credential/responses" "/configured/responses"
              "/configured/responses"]]

            stream?
            [false true]]

      (with-loaded
        {"responsesfixture.py"
         (str "from blockether import vis\n"
              "def credential():\n"
              "    return vis.providers.ProviderCredential('fixture'"
              (when credential-path (str ", responses_path=" (pr-str credential-path)))
              ")\n"
              "ext = vis.Extension(name='responsesfixture', description='d')\n"
               "ext.provider(id='responsesfixture', label='Responses fixture',\n"
              "        preset=vis.providers.ProviderPreset(base_url='https://gateway.example.com/v1',\n"
              "            api_style='openai-responses'"
              (when preset-path (str ", responses_path=" (pr-str preset-path)))
              "))(credential)\n")}
        (fn [loaded _]
          (expect (= 1 (:loaded loaded)))
          (let [provider
                (config/->svar-provider
                  (with-redefs [config/load-config-raw
                                (constantly {"providers"
                                             [(cond-> {"id" "responsesfixture"
                                                       "models" [{"name" "fixture-model"}]}
                                                configured-path
                                                (assoc "responses_path" configured-path))]})]
                    (first (:providers (config/load-config)))))

                router
                (svar/make-router [provider])

                requests
                (atom [])

                reply
                {:id "response-fixture"
                 :output
                 [{:type "message" :role "assistant" :content [{:type "output_text" :text "ok"}]}]
                 :usage {:input_tokens 1 :output_tokens 1 :total_tokens 2}}]

            (expect (= :openai-compatible-responses (:api-style provider)))
            (expect (= (or configured-path credential-path preset-path) (:responses-path provider)))
            (with-redefs [http/post
                          (fn [url opts]
                            (swap! requests conj
                              {:url url :body (json/read-json (:body opts) :key-fn keyword)})
                            {:status 200
                             :headers {}
                             :body (if (= :stream (:as opts))
                                     (io/input-stream (.getBytes (str "data: "
                                                                      (json-text
                                                                        {:type "response.completed"
                                                                         :response reply})
                                                                      "\n\ndata: [DONE]\n\n")
                                                                 StandardCharsets/UTF_8))
                                     (json-text reply))})]
              (expect (= "ok"
                         (:content (svar/ask-code! router
                                                   (cond-> {:routing {:provider :responsesfixture
                                                                      :model "fixture-model"}
                                                            :messages [{:role "user"
                                                                        :content "hello"}]
                                                            :tools []}
                                                     stream?
                                                     (assoc :on-chunk
                                                       (fn [_])))))))
              (expect (= 1 (count @requests)))
              (let [{:keys [url body]} (first @requests)]
                (expect (= (str "https://gateway.example.com/v1" expected-path) url))
                (expect (= "fixture-model" (:model body)))
                (expect (pos-int? (:max_output_tokens body)))
                (expect (not (contains? body :max_tokens)))
                (expect (seq (:input body)))
                (expect (not (contains? body :messages)))))))))))

(defdescribe
  provider-model-extra-body-test
  ;; #291: a Python provider's model `extra_body` crosses with JSON string keys.
  ;; svar serialized its own keyword `reasoning` beside the model's, so the
  ;; Responses request carried two top-level `reasoning` members.
  (it
    "sends each member of a Python model's extra_body once"
    (with-loaded
      {"responsesjson.py"
       (str "from blockether import vis\n"
            "def credential():\n" "    return vis.providers.ProviderCredential('fixture')\n"
            "def enrich(provider, router_opts):\n"
            "    return [vis.providers.ProviderModel('gpt-6-luna', context=1050000,\n"
            "        extra={'output_limit': 128, 'extra_body': {\n"
            "        'reasoning': {'summary': 'detailed'},\n"
            "        'include': ['reasoning.encrypted_content'], 'store': False}})]\n"
            "ext = vis.Extension(name='responsesjson', description='d')\next.provider(id='responsesjson', label='Responses JSON', preset=vis.providers.ProviderPreset(base_url='https://gateway.example.com/v1', api_style='openai-responses'), enrich_models_fn=enrich)(credential)\n")}
      (fn [loaded _]
        (expect (= 1 (:loaded loaded)))
        (let [provider
              (#'loop-router/enrich-provider-models
               (config/->svar-provider
                 (with-redefs [config/load-config-raw
                               (constantly {"providers" [{"id" "responsesjson"
                                                          "models" [{"name" "gpt-6-luna"}]}]})]
                   (first (:providers (config/load-config)))))
               {})

              router
              (svar/make-router [provider])

              bodies
              (atom [])

              reply
              {:id "response-fixture"
               :output
               [{:type "message" :role "assistant" :content [{:type "output_text" :text "ok"}]}]
               :usage {:input_tokens 1 :output_tokens 1 :total_tokens 2}}]

          (with-redefs [http/post (fn [_url opts]
                                    (swap! bodies conj (:body opts))
                                    {:status 200 :headers {} :body (json-text reply)})]
            (expect (= "ok"
                       (:content (svar/ask-code! router
                                                 {:routing {:provider :responsesjson
                                                            :model "gpt-6-luna"}
                                                  :messages [{:role "user" :content "hello"}]
                                                  :tools []
                                                  :reasoning :deep})))))
          (expect (= 1 (count @bodies)))
          (let [wire
                (first @bodies)

                body
                (json/read-json wire)]

            (expect (= 1 (count (re-seq #"\"reasoning\":" wire))))
            (expect (= {"summary" "detailed" "effort" "high"} (get body "reasoning")))
            (expect (= ["reasoning.encrypted_content"] (get body "include")))
            (expect (false? (get body "store")))
            (expect (= 128 (get body "max_output_tokens")))))))))

(defdescribe
  provider-model-api-style-test
  ;; #404: a Python model's `api_style` stayed a string. svar `case`s on a
  ;; keyword, so Claude on a Responses preset fell through to /chat/completions.
  (it
    "sends a model with api_style anthropic to /messages"
    (with-loaded
      {"mixedwire.py"
       (str "from blockether import vis\n"
            "def credential():\n" "    return vis.providers.ProviderCredential('fixture')\n"
            "def enrich(provider, router_opts):\n"
            "    return [vis.providers.ProviderModel('claude-opus-5-5', context=200000,\n"
            "        extra={'output_limit': 128, 'api_style': 'anthropic'})]\n"
            "ext = vis.Extension(name='mixedwire', description='d')\next.provider(id='mixedwire', label='Mixed wire', preset=vis.providers.ProviderPreset(base_url='https://gateway.example.com/v1', api_style='openai-responses'), enrich_models_fn=enrich)(credential)\n")}
      (fn [loaded _]
        (expect (= 1 (:loaded loaded)))
        (let [provider
              (#'loop-router/enrich-provider-models
               (config/->svar-provider
                 (with-redefs [config/load-config-raw
                               (constantly {"providers" [{"id" "mixedwire"
                                                          "models" [{"name" "claude-opus-5-5"}]}]})]
                   (first (:providers (config/load-config)))))
               {})

              router
              (svar/make-router [provider])

              urls
              (atom [])

              reply
              {:id "msg-fixture"
               :type "message"
               :role "assistant"
               :content [{:type "text" :text "ok"}]
               :stop_reason "end_turn"
               :usage {:input_tokens 1 :output_tokens 1}}]

          (expect (= :anthropic
                     (:api-style (first (filter #(= "claude-opus-5-5" (:name %))
                                                (:models provider))))))
          (with-redefs [http/post (fn [url _opts]
                                    (swap! urls conj url)
                                    {:status 200 :headers {} :body (json-text reply)})]
            (expect (= "ok"
                       (:content (svar/ask-code! router
                                                 {:routing {:provider :mixedwire
                                                            :model "claude-opus-5-5"}
                                                  :messages [{:role "user" :content "hello"}]
                                                  :tools []})))))
          (expect (= ["https://gateway.example.com/v1/messages"] @urls))))))
  (it "refuses a model api_style that names no wire dialect"
      (with-loaded
        {"badwire.py"
         (str "from blockether import vis\n" "def credential():\n"
              "    return vis.providers.ProviderCredential('fixture')\n"
              "def enrich(provider, router_opts):\n"
              "    return [vis.providers.ProviderModel('m', context=1000,\n"
              "        extra={'api_style': 'carrier-pigeon'})]\n"
              "ext = vis.Extension(name='badwire', description='d')\next.provider(id='badwire', label='Bad wire', preset=vis.providers.ProviderPreset(base_url='https://gateway.example.com/v1'), enrich_models_fn=enrich)(credential)\n")}
        (fn [loaded _]
          (expect (= 1 (:loaded loaded)))
          (let [provider (#'loop-router/enrich-provider-models
                          (config/->svar-provider
                            (with-redefs [config/load-config-raw
                                          (constantly {"providers" [{"id" "badwire"
                                                                     "models" [{"name" "m"}]}]})]
                              (first (:providers (config/load-config)))))
                          {})]
            ;; The failure-safe hook keeps the configured rows; no string reaches svar.
            (expect (not-any? (comp string? :api-style) (:models provider)))
            (expect (= ["m"] (mapv :name (:models provider)))))))))

(defn- usd-close?
  "Equal within float rounding."
  [a b]
  (< (Math/abs (- (double a) (double b))) 1.0E-9))

(defn- pricing-provider
  "Enrich the `priced` fixture provider through the loaded Python extension."
  []
  (#'loop-router/enrich-provider-models
   (config/->svar-provider
     (with-redefs [config/load-config-raw
                   (constantly {"providers" [{"id" "priced" "models" [{"name" "gw-haiku"}]}]})]
       (first (:providers (config/load-config)))))
   {}))

(defn- pricing-py
  "A managed provider fixture whose model declares `pricing`."
  [pricing]
  (str "from blockether import vis\n"
       "def credential():\n"
       "    return vis.providers.ProviderCredential('fixture')\n"
       "def enrich(provider, router_opts):\n"
       "    return [vis.providers.ProviderModel('gw-haiku', context=1000000, is_tool_call=True,\n"
       "        extra={'output_limit': 128000, 'pricing': "
       pricing
       "})]\n"
       "ext = vis.Extension(name='priced', description='d')\next.provider(id='priced', label='Priced', preset=vis.providers.ProviderPreset(base_url='https://gateway.example.com/v1'), enrich_models_fn=enrich)(credential)\n"))

(defdescribe
  provider-model-pricing-test
  ;; #356: a Python provider's model `pricing` had no effect on the turn cost.
  ;; The nested keys kept their JSON strings, and the cost path read only svar's
  ;; flattened MODEL_PRICING by model name.
  (it
    "decodes the declared rates and prices the served response with them"
    (with-loaded
      {"priced.py" (pricing-py (str "{'input': 0.11, 'output': 0.55,"
                                    " 'input_over_100k': 0.55, 'output_over_100k': 2.75}"))}
      (fn [loaded _]
        (expect (= 1 (:loaded loaded)))
        (let [provider
              (pricing-provider)

              declared
              {:input 0.11 :output 0.55 :input-over-100k 0.55 :output-over-100k 2.75}]

          (expect (= declared (:declared-pricing (first (:models provider)))))
          (with-redefs-fn {#'loop-router/router-atom (atom {:fixture (svar/make-router
                                                                       [provider])})}
            (fn []
              (expect (= declared (loop-router/declared-model-pricing :priced "gw-haiku")))
              (expect (usd-close? (+ (* 1000 0.11) (* 1000 0.55))
                                  (* 1.0E6
                                     (get (loop-router/estimate-token-cost "gw-haiku" 1000
                                                                           1000 {:provider :priced})
                                          "total_cost"))))
              (expect (usd-close? (+ (* 200000 0.55) (* 1000 2.75))
                                  (* 1.0E6
                                     (get (loop-router/estimate-token-cost "gw-haiku" 200000
                                                                           1000 {:provider :priced})
                                          "total_cost"))))
              (expect (nil? (loop-router/declared-model-pricing :openai "gw-haiku")))))))))
  (it "refuses a rate that is not a number"
      (with-loaded {"priced.py" (pricing-py "{'input': 'cheap', 'output': 0.55}")}
                   (fn [loaded _]
                     (expect (= 1 (:loaded loaded)))
                     (let [models (:models (pricing-provider))]
                       (expect (= ["gw-haiku"] (mapv :name models)))
                       (expect (not-any? :declared-pricing models)))))))

;; Reload + project-over-global precedence
(defdescribe
  reload-test
  (it "editing a file and reloading swaps the registration"
      (with-loaded {"counter.py" counter-py}
                   (fn [_ {:keys [ext-dir]}]
                     (write-ext!
                       ext-dir
                       "counter.py"
                       (str/replace counter-py "Counter fixture extension." "Counter v2."))
                     (pyx/load-python-extensions! {:dirs [(str ext-dir)]})
                     (expect (= "Counter v2." (:ext/description (registered "counter")))))))
  (it "a failed reload keeps the last-good module (never a stale old+dead mix) — #44"
      (with-loaded
        {"counter.py" counter-py}
        (fn [_ {:keys [ext-dir]}]
          (expect (= 0
                     (get-in ((symbol-fn (registered "counter") 'counter_read)) [:result "count"])))
          (write-ext! ext-dir "counter.py" (str "BOOM = _vis_undefined_ + 1\n" counter-py))
          (let [result (pyx/load-python-extensions! {:dirs [(str ext-dir)]})]
            (expect (= 1 (:loaded result)))
            (expect (= 1 (:failed result)))
            (expect (str/includes? (:error (first (pyx/load-failures nil))) "_vis_undefined_"))
            (let [ext (registered "counter")]
              (expect (some? ext))
              (expect (= '[counter_bump counter_read counter_boom]
                         (mapv :ext.symbol/symbol (get-in ext [:ext/engine :ext.engine/symbols]))))
              (expect (= 0 (get-in ((symbol-fn ext 'counter_read)) [:result "count"]))))))))
  (it "change listeners see every (re)load and removal"
      (let [events (atom [])]
        (pyx/add-change-listener! ::test #(swap! events conj %))
        (try (with-fresh-loaded
               {"counter.py" counter-py}
               (fn [_ {:keys [ext-dir]}]
                 ;; initial load: counter registered, nothing removed
                 (let [{:keys [extensions removed]} (last @events)]
                   (expect (= ["counter"] (mapv :ext/name extensions)))
                   (expect (= [] removed)))
                 ;; edit + reload: fresh registration, still nothing removed
                 (write-ext! ext-dir
                             "counter.py"
                             (str/replace counter-py "Counter fixture extension." "Counter v2."))
                 (pyx/load-python-extensions! {:dirs [(str ext-dir)]})
                 (let [{:keys [extensions removed]} (last @events)]
                   (expect (= "Counter v2." (:ext/description (first extensions))))
                   (expect (= [] removed)))))
             ;; with-fresh-loaded's teardown scanned an empty dir set -> counter removed
             (let [{:keys [extensions removed]} (last @events)]
               (expect (= [] extensions))
               (expect (= ["counter"] removed)))
             (finally (pyx/remove-change-listener! ::test)))))
  (it "marks a change complete only when no file failed without a last good version"
      ;; Automations of absent extensions are deleted only after a complete load (#456).
      (let [events (atom [])]
        (pyx/add-change-listener! ::complete #(swap! events conj %))
        (try (with-fresh-loaded {"counter.py" counter-py}
                                (fn [_ {:keys [ext-dir]}]
                                  (expect (true? (:complete? (last @events))))
                                  (write-ext! ext-dir "broken.py" "raise RuntimeError('broken')\n")
                                  (pyx/load-python-extensions! {:dirs [(str ext-dir)]})
                                  (let [{:keys [extensions complete?]} (last @events)]
                                    (expect (false? complete?))
                                    (expect (= ["counter"] (mapv :ext/name extensions))))))
             (finally (pyx/remove-change-listener! ::complete)))))
  (it "a later dir (project) wins over an earlier one (global) for the same extension name"
      (let [global
            (temp-dir)

            project
            (temp-dir)

            store
            (ps/db-create-connection! :memory)]

        (write-ext! global "counter.py" counter-py)
        (write-ext! project
                    "counter.py"
                    (str/replace counter-py "Counter fixture extension." "Project counter."))
        (binding [extension/*current-environment* {:db-info store}]
          (try (let [result (pyx/reload-python-extensions! {:dirs [(str global) (str project)]})]
                 (expect (= 1 (:loaded result)))
                 (expect (= "Project counter." (:ext/description (registered "counter")))))
               (finally (pyx/reload-python-extensions! {:dirs []})
                        (ps/db-dispose-connection! store)))))))

;; Multi-file project — an extension imports a sibling package (sys.path sugar)
(def ^:private pkgext-py
  "\"\"\"Package-backed fixture: imports a sibling package next to it.\"\"\"
from blockether import vis
from mypkg.core import add
from mypkg import VERSION

def pkg_add(a, b):
    \"\"\"await pkg_add(a, b) -> {\\\"sum\\\", \\\"version\\\"} — add via the sibling package.\"\"\"
    return {\"sum\": add(a, b), \"version\": VERSION}

ext = vis.Extension(name='pkgext', description='Package-backed fixture extension.', version='0.1.0', kind='integration', alias='pkg')
ext.tool(pkg_add, tag='observation')
")

(defdescribe
  package-import-test
  (it "a flat extension file imports a sibling package placed next to it — no manual sys.path"
      (with-loaded {"mypkg/__init__.py" "VERSION = \"1.2.3\"\n"
                    "mypkg/core.py" "def add(a, b):\n    return a + b\n"
                    "pkgext.py" pkgext-py}
                   (fn [result _]
                     ;; only the top-level pkgext.py is scanned as an extension;
                     ;; the package files under mypkg/ are NOT loaded as extensions
                     (expect (= {:loaded 1 :failed 0 :changed? true}
                                (select-keys result [:loaded :failed :changed?])))
                     (let [ext (registered "pkgext")]
                       (expect (some? ext))
                       (let [add (symbol-fn ext 'pkg_add)
                             res (add 2 3)]

                         (expect (extension/envelope-success? res))
                         (expect (= 5 (get-in res [:result "sum"])))
                         (expect (= "1.2.3" (get-in res [:result "version"])))))))))

(defdescribe
  entrypoint-import-collision-test
  ;; Issue #176: preserve import precedence and explain the entrypoint rename.
  (it
    "reports a colliding entrypoint and keeps a renamed bridge working across reloads"
    (with-shared-packages
      (fn [packages]
        (write-ext! packages "issue176_demo/__init__.py" "")
        (write-ext! packages "issue176_demo/core.py" "VALUE = 'OK'\n")
        (doseq [[entry collision?] [["issue176_demo.py" true] ["issue176_bridge.py" false]]]
          (let [source (str "import importlib\nfrom blockether import vis\n"
                            "def ping():\n" "    'Return the implementation value.'\n"
                            "    return importlib.import_module('issue176_demo.core').VALUE\n"
                            "ext = vis.Extension(name='issue176-collision', description='Import collision fixture', alias='issue176_demo')\next.tool(ping, tag='observation')\n")]
            (with-fresh-loaded
              {entry source}
              (fn [result {:keys [ext-dir]}]
                (expect (= 1 (:loaded result)) (pr-str (pyx/load-failures)))
                (expect (= 0 (:failed result)))
                (dotimes [generation 3]
                  (dotimes [_ 2]
                    (let [out ((symbol-fn (registered "issue176-collision") 'ping))]
                      (if collision?
                        (do (expect (false? (:success? out)) (pr-str out))
                            (doseq [fragment
                                    ["No module named 'issue176_demo.core'"
                                     "issue176_demo.py may hide a package with the same name"
                                     "Rename the entrypoint to issue176_demo_bridge.py"
                                     "public alias can stay unchanged"]]
                              (expect (str/includes? (str (get-in out [:error :message])) fragment)
                                      (pr-str out))))
                        (do (expect (extension/envelope-success? out) (pr-str out))
                            (expect (= "OK" (:result out)) (pr-str out))))))
                  (when (< generation 2)
                    (write-ext! ext-dir entry (str source "# Reload " generation "\n"))
                    (expect (= {:loaded 1 :failed 0 :changed? true}
                               (select-keys (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                                            [:loaded :failed :changed?])))))))))))))

;; Characterization of the split implementation/dependency layout, before adding
  ;; a declaration format. These assertions describe today's missing bootstrap steps,
  ;; not the desired final behavior. No private index or network install is needed.
(defdescribe
  split-project-extension-bootstrap-test
  (it
    "separates missing implementation, missing dependency, and successful registration"
    (with-fresh-loaded
      {"einmal/vis_einmal_fixture/__init__.py"
       "from vis_einmal_dependency_fixture import VALUE\ndef answer():\n    return VALUE\n"
       "einmal/pyproject.toml"
       (str "[project]\nname = \"vis-einmal-fixture\"\nversion = \"0.0.1\"\n"
            "dependencies = [\"vis-einmal-dependency-fixture==0.0.1\"]\n"
            "[tool.uv.sources]\nvis-einmal-dependency-fixture = {path = \"../dependency\"}\n")
       "dependency/vis_einmal_dependency_fixture/__init__.py" "VALUE = 42\n"
       ".vis/extensions/einmal.py"
       (str
         "from blockether import vis\n"
         "from vis_einmal_fixture import answer\n" "def einmal_answer():\n"
         "    \"\"\"Return the separately implemented fixture value.\"\"\"\n"
         "    return answer()\n"
         "ext = vis.Extension(name='einmal-fixture', description='Fixture', alias='einmal-fixture')\next.tool(einmal_answer)\n")}
      (fn [_ {:keys [ext-dir]}]
        (let [entries
              (io/file ext-dir ".vis/extensions")

              reload!
              #(pyx/reload-python-extensions! {:dirs [(str entries)]})]

          ;; CLI source_paths are not extension import roots.
          (with-redefs [config/load-config-raw
                        (constantly {"runtime_settings" {"python" {"source_paths" [(str (io/file ext-dir "einmal"))]}}})]
            (expect (= {:loaded 0 :failed 1 :changed? true}
                       (select-keys (reload!) [:loaded :failed :changed?])))
            (expect (nil? (registered "einmal-fixture")))
            (expect (str/includes? (:error (first (pyx/load-failures)))
                                   "No module named 'vis_einmal_fixture'")))
          ;; The existing linked-package convention makes the implementation
          ;; importable, but does not install its pyproject/uv dependencies.
          (Files/createSymbolicLink (.toPath (io/file entries "vis_einmal_fixture"))
                                    (.toPath (io/file ext-dir "einmal/vis_einmal_fixture"))
                                    (make-array FileAttribute 0))
          (expect (= {:loaded 0 :failed 1 :changed? true}
                     (select-keys (reload!) [:loaded :failed :changed?])))
          (expect (nil? (registered "einmal-fixture")))
          (expect (str/includes? (:error (first (pyx/load-failures)))
                                 "No module named 'vis_einmal_dependency_fixture'"))
          ;; Supply the dependency locally to isolate registration from package
          ;; installation. This is a fixture, not a proposed installer.
          (Files/createSymbolicLink (.toPath (io/file entries "vis_einmal_dependency_fixture"))
                                    (.toPath (io/file ext-dir
                                                      "dependency/vis_einmal_dependency_fixture"))
                                    (make-array FileAttribute 0))
          (expect (= {:loaded 1 :failed 0 :changed? true}
                     (select-keys (reload!) [:loaded :failed :changed?])))
          (expect (empty? (pyx/load-failures)))
          (let [ext
                (registered "einmal-fixture")

                result
                ((symbol-fn ext 'einmal_answer))]

            (expect (some? ext))
            (expect (extension/envelope-success? result))
            (expect (= 42 (:result result)))))))))

(def ^:private split-extension-script
  "# /// script\n# dependencies = [\"vis-einmal-dependency-fixture==0.0.1\"]\n# [tool.vis]\n# source_paths = [\"../../einmal\"]\n# ///\nfrom blockether import vis\nfrom vis_einmal_fixture import answer\n\ndef einmal_answer():\n    \"\"\"Return the fixture value.\"\"\"\n    return answer()\n\next = vis.Extension(name='einmal-declared', description='Fixture', alias='einmal-declared')\next.tool(einmal_answer)\n")

(defdescribe
  declared-extension-bootstrap-test
  (it
    "installs before imports, freezes external sources, and retains last-good on install failure"
    (with-shared-packages
      (fn [_]
        (let [installs
              (atom [])

              fail?
              (atom false)]

          (with-redefs [python-runtime/pip-install!
                        (fn [opts specs]
                          (swap! installs conj specs)
                          (if @fail?
                            {:exit 1
                             :out "INSTALL_FAILURE_MARKER: no matching wheel; token=fixture-secret"}
                            (do (write-ext! (io/file (:target opts))
                                            "vis_einmal_dependency_fixture.py"
                                            "VALUE = 42\n")
                                {:exit 0})))]
            (with-fresh-loaded
              {"einmal/vis_einmal_fixture/__init__.py"
               "def answer():\n    from vis_einmal_dependency_fixture import VALUE\n    return VALUE\n"
               ".vis/extensions/einmal.py" split-extension-script}
              (fn [_ {:keys [ext-dir]}]
                (let [opts {:dirs [(str (io/file ext-dir ".vis/extensions"))]}
                      invoke #(:result ((symbol-fn (registered "einmal-declared") 'einmal_answer)))]

                  (expect (= {:loaded 1 :failed 0 :changed? true}
                             (select-keys (pyx/reload-python-extensions! opts)
                                          [:loaded :failed :changed?])))
                  (expect (= [["vis-einmal-dependency-fixture==0.0.1"]] @installs))
                  (expect (= 42 (invoke)))
                  (expect (false? (:changed? (pyx/load-python-extensions! opts))))
                  (expect (= 1 (count @installs)))
                  (write-ext! ext-dir
                              "einmal/vis_einmal_fixture/__init__.py"
                              "def answer():\n    return 43\n")
                  (expect (= 42 (invoke)))
                  (expect (= 0 (:failed (pyx/reload-python-extensions! opts))))
                  (expect (= 43 (invoke)))
                  (reset! fail? true)
                  ;; Unchanged code does not install again, so ask for a full reload.
                  (expect (= {:loaded 1 :failed 1 :changed? true}
                             (select-keys (pyx/reload-python-extensions! (assoc opts :all? true))
                                          [:loaded :failed :changed?])))
                  (expect (= 43 (invoke)))
                  ;; #183: retain useful installer errors, redact only the credential.
                  (let [error (:error (first (pyx/load-failures)))]
                    (expect (str/includes? error "INSTALL_FAILURE_MARKER"))
                    (expect (not (str/includes? error "fixture-secret")))))))))))))

(defdescribe
  extension-metadata-validation-test
  (it "rejects malformed or unsupported declarations before registration or installation"
      (doseq
        [block
         ["# /// script\n# dependencies = [\n# ///\n" "# /// script\n# dependencies = []\n"
          "# /// script\n# dependencies = []\n# ///\n# /// script\n# ///\n"
          "# /// script\n# dependencies = 'six'\n# ///\n"
          "# /// script\n# dependencies = [42]\n# ///\n"
          "# /// script\n# dependencies = ['--no-index']\n# ///\n"
          "# /// script\n# dependencies = ['six @ https://gateway.example.com/six.whl']\n# ///\n"
          "# /// script\n# requires-python = '<2'\n# ///\n"
          "# /// script\n# requires-python = 42\n# ///\n"
          "# /// script\n# [tool.vis]\n# source_paths = 'src'\n# ///\n"
          "# /// script\n# [tool.vis]\n# source_paths = ['missing']\n# ///\n"
          "# /// script\n# [tool.vis]\n# source_paths = ['..']\n# ///\n"
          "# /// script\n# [tool.uv.sources]\n# six = {path = '../six'}\n# ///\n"
          "# /// script\n# [tool.vis]\n# project = 42\n# ///\n"
          "# /// script\n# [tool.vis]\n# project = ''\n# ///\n"
          "# /// script\n# [tool.vis]\n# project = 'missing'\n# ///\n"
          "# /// script\n# dependencies = ['six']\n# [tool.vis]\n# project = '.'\n# ///\n"]]
        (let [installs (atom 0)]
          (with-redefs [python-runtime/pip-install! (fn [& _]
                                                      (swap! installs inc))]
            (with-fresh-loaded {"bad.py" (str block counter-py)}
                               (fn [result _]
                                 (expect (= 0 (:loaded result)))
                                 (expect (= 1 (:failed result)))
                                 (expect (nil? (registered "counter")))
                                 (expect (zero? @installs)))))))))

(defdescribe
  extension-source-collision-test
  (it "rejects conflicting files from external roots instead of overwriting one"
      (with-fresh-loaded
        {"impl/shared.py" "VALUE = 2\n"
         ".vis/extensions/shared.py" "VALUE = 1\n"
         ".vis/extensions/entry.py"
         (str "# /// script\n# [tool.vis]\n# source_paths = ['../../impl']\n# ///\n" counter-py)}
        (fn [_ {:keys [ext-dir]}]
          (pyx/reload-python-extensions! {:dirs [(str (io/file ext-dir ".vis/extensions"))]})
          (expect (nil? (registered "counter")))
          (expect (some #(str/includes? (:error %) "conflicting relative file names")
                        (pyx/load-failures)))))))

(defdescribe
  extension-index-wheel-registration-test
  (it
    "downloads a wheel from vis.yml's index and calls the tool in its trusted worker"
    (doseq [mode
            ;; Vis gives the index stanza to uv unchanged, so one named-index mode is enough.
            [:pip :uv-index :uv-path]

            :let [uv?
                  (not= :pip mode)

                  local?
                  (= :uv-path mode)]]

      (with-shared-packages
        (fn [packages]
          (let
            [wheel-name
             "vis_einmal_dependency_fixture-0.0.1-py3-none-any.whl"

             dist
             "vis_einmal_dependency_fixture-0.0.1.dist-info/"

             bytes
             (ByteArrayOutputStream.)

             _
             (with-open [zip (ZipOutputStream. bytes)]
               (doseq
                 [[path text]
                  {"vis_einmal_dependency_fixture.py" "VALUE = 42\n"
                   (str dist "METADATA")
                   "Metadata-Version: 2.1\nName: vis-einmal-dependency-fixture\nVersion: 0.0.1\n"
                   (str dist "WHEEL")
                   "Wheel-Version: 1.0\nGenerator: vis-test\nRoot-Is-Purelib: true\nTag: py3-none-any\n"
                   (str dist "RECORD") ""}]
                 (.putNextEntry zip (ZipEntry. path))
                 (.write zip (.getBytes ^String text StandardCharsets/UTF_8))
                 (.closeEntry zip)))

             wheel
             (.toByteArray bytes)

             requests
             (atom [])

             installs
             (atom 0)

             install!
             runtime/pip-install!

             server
             (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]

            (.createContext server
                            "/"
                            (reify
                              HttpHandler
                                (handle [_ exchange]
                                  (let [^HttpExchange exchange
                                        exchange

                                        path
                                        (.getPath (.getRequestURI exchange))

                                        is-wheel
                                        (= path (str "/files/" wheel-name))

                                        body
                                        (if is-wheel
                                          wheel
                                          (.getBytes
                                            (str "<a href='/files/" wheel-name "'>fixture</a>")
                                            StandardCharsets/UTF_8))]

                                    (swap! requests conj path)
                                    (.set (.getResponseHeaders exchange)
                                          "Content-Type"
                                          (if is-wheel "application/octet-stream" "text/html"))
                                    (.sendResponseHeaders exchange 200 (alength ^bytes body))
                                    (with-open [out (.getResponseBody exchange)]
                                      (.write out ^bytes body))
                                    (.close exchange)))))
            (.start server)
            (try
              (with-redefs [runtime/pip-install! (fn [opts specs]
                                                   (swap! installs inc)
                                                   (install! opts
                                                             (into (vec specs)
                                                                   ["--isolated" "--proxy" ""
                                                                    "--retries" "0" "--timeout" "3"
                                                                    "--no-cache-dir"])))]
                (with-fresh-loaded
                  {"einmal/vis_einmal_fixture/__init__.py"
                   "import vis_einmal_dependency_fixture as dep\ndef answer():\n    return {'value': dep.VALUE, 'path': dep.__file__}\n"
                   ".vis/extensions/einmal.py"
                   (if uv?
                     (-> split-extension-script
                         (str/replace "# dependencies = [\"vis-einmal-dependency-fixture==0.0.1\"]"
                                      "# dependencies = []")
                         (str/replace "# [tool.vis]" "# [tool.vis]\n# project = '../../einmal'"))
                     split-extension-script)
                   "vis.yml" (str "python:\n  index_url: http://127.0.0.1:"
                                  (.getPort (.getAddress server))
                                  "/simple\n")}
                  (fn [_ {:keys [ext-dir]}]
                    (with-redefs [config/load-config-raw #(@#'config/read-yaml-config-map
                                                            (str (io/file ext-dir "vis.yml")))]
                      (when uv?
                        (when local?
                          (write-ext!
                            ext-dir
                            "dependency/pyproject.toml"
                            (str
                              "[project]\nname = 'vis-einmal-dependency-fixture'\nversion = '0.0.1'\n"
                              "[build-system]\nrequires = []\nbuild-backend = 'fixture_backend'\nbackend-path = ['.']\n"))
                          (with-open [out (io/output-stream
                                            (io/file ext-dir "dependency" wheel-name))]
                            (.write out ^bytes wheel))
                          (write-ext!
                            ext-dir
                            "dependency/fixture_backend.py"
                            (str
                              "from pathlib import Path\nimport shutil\n"
                              "def build_wheel(wheel_directory, config_settings=None, metadata_directory=None):\n"
                              "    name = '" wheel-name
                              "'\n"
                              "    shutil.copyfile(Path(__file__).with_name(name), Path(wheel_directory) / name)\n"
                              "    return name\n"
                              "def build_editable(wheel_directory, config_settings=None, metadata_directory=None):\n"
                              "    from zipfile import ZipFile\n"
                              "    root = Path(__file__).parent\n"
                              "    name = '" wheel-name
                              "'\n"
                              "    with ZipFile(root / name) as source, ZipFile(Path(wheel_directory) / name, 'w') as target:\n"
                              "        for entry in source.namelist():\n"
                              "            if not entry.endswith('.py'):\n                target.writestr(entry, source.read(entry))\n"
                              "        target.writestr('fixture.pth', str(root) + '\\n')\n"
                              "    return name\n"))
                          (write-ext! ext-dir
                                      "dependency/vis_einmal_dependency_fixture.py"
                                      "VALUE = 42\n"))
                        (write-ext!
                          ext-dir
                          "einmal/pyproject.toml"
                          (str
                            "[project]\nname = 'fixture-project'\nversion = '0.0.1'\n"
                            "requires-python = '>=3.12'\n"
                            "dependencies = ['vis-einmal-dependency-fixture==0.0.1']\n"
                            (if local?
                              "[tool.uv.sources]\nvis-einmal-dependency-fixture = {path = '../dependency', editable = true}\n"
                              (str
                                "[tool.uv.sources]\nvis-einmal-dependency-fixture = {index = 'fixture'}\n"
                                "[[tool.uv.index]]\nname = 'fixture'\nurl = '"
                                (get-in (config/load-config-raw) ["runtime_settings" "python" "index_url"])
                                "'\nexplicit = true\n"))))
                        (let [p (.start
                                  (doto (ProcessBuilder.
                                          ^java.util.List
                                          [(runtime/uv-executable) "lock" "--project"
                                           (str (io/file ext-dir "einmal")) "--python"
                                           (com.blockether.vispython.Interpreter/pythonExecutable)
                                           "--default-index"
                                           (get-in (config/load-config-raw) ["runtime_settings" "python" "index_url"])
                                           "--no-cache" "--no-python-downloads"])
                                    (.redirectErrorStream true)))
                              output (slurp (.getInputStream p))]

                          (expect (= 0 (.waitFor p)) output)))
                      (when uv?
                        (expect (= {:loaded 0 :failed 1 :changed? true}
                                   (select-keys (pyx/reload-python-extensions!
                                                  {:dirs [(str (io/file ext-dir
                                                                        ".vis/extensions"))]})
                                                [:loaded :failed :changed?])))
                        (expect (zero?
                                  (python-runtime/uv-command!
                                    ["sync" "--project" (str (io/file ext-dir "einmal")) "--locked"
                                     "--python"
                                     (com.blockether.vispython.Interpreter/pythonExecutable)]))))
                      (expect (= {:loaded 1 :failed 0 :changed? true}
                                 (select-keys
                                   (with-redefs [python-runtime/ensure-project!
                                                 (fn [& _]
                                                   (throw (ex-info "Loader must not sync" {})))]
                                     (pyx/reload-python-extensions!
                                       {:dirs [(str (io/file ext-dir ".vis/extensions"))]}))
                                   [:loaded :failed :changed?])))
                      (when-not local?
                        (expect (some #{"/simple/vis-einmal-dependency-fixture/"} @requests))
                        (expect (some #{(str "/files/" wheel-name)} @requests)))
                      (when uv? (expect (.isDirectory (io/file ext-dir "einmal/.venv"))))
                      (let [ext (registered "einmal-declared")
                            made (ep/create-python-context {}
                                                           (fn []
                                                             [(.getCanonicalPath ext-dir)])
                                                           {:worker? true
                                                            :jail-enabled? true
                                                            :enabled? false
                                                            :allowed-domains []
                                                            :denied-domains []
                                                            :exclude-domains []}
                                                           nil)
                            ctx (:python-context made)
                            env {:python-context ctx
                                 :session-id "declared-extension-worker"
                                 :extensions (atom [ext])
                                 :active-extensions (atom [])}]

                        (try
                          (loop-env/sync-active-extension-symbols! env [ext])
                          (let
                            [result
                             (ep/run-python-block
                               ctx
                               (str
                                 "from pathlib import Path\n"
                                 (if uv?
                                   "import importlib.util; assert importlib.util.find_spec('vis_einmal_dependency_fixture') is None\n"
                                   "import vis_einmal_dependency_fixture as dep\n")
                                 "result = await einmal_answer()\n"
                                 (when-not uv? "assert result['path'] == dep.__file__\n")
                                 "assert Path(result['path']).parent == Path("
                                 (pr-str (str (cond local? (io/file ext-dir "dependency")
                                                    uv? (python-runtime/prepared-project
                                                          (io/file ext-dir "einmal"))
                                                    :else packages)))
                                 ")\n" "print(result['value'])"))]
                            (expect (nil? (:error result)))
                            (expect (= "42" (str/trim (:stdout result)))))
                          (expect (= (if uv? 0 1) @installs))
                          (when uv?
                            (let [probe (ep/run-python-block
                                          ctx
                                          "assert '__vis_pip_install__' not in globals()")]
                              (expect (nil? (:error probe))))
                            (let [lock-file (io/file ext-dir "einmal/uv.lock")
                                  lock-before (slurp lock-file)]

                              (spit
                                (io/file ext-dir "einmal/pyproject.toml")
                                "\n[project.optional-dependencies]\nstale = ['absent-fixture==1']\n"
                                :append
                                true)
                              (expect (= {:loaded 1 :failed 1 :changed? true}
                                         (select-keys (pyx/reload-python-extensions!
                                                        {:dirs [(str (io/file ext-dir
                                                                              ".vis/extensions"))]})
                                                      [:loaded :failed :changed?])))
                              (expect (= lock-before (slurp lock-file)))
                              (expect (identical? ext (registered "einmal-declared")))
                              (expect (= 42
                                         (get-in ((symbol-fn ext 'einmal_answer))
                                                 [:result "value"])))))
                          (finally (ep/dispose-python-context! ctx))))))))
              (finally (.stop server 0)))))))))

;; Package extensions load only their current entry, not inactive versions.
(defdescribe
  package-extension-convention-test
  (it
    "an active package entry loads once; its package/test files are not scanned"
    (with-loaded
      {"my_ext/current/mypkg/__init__.py" "VERSION = \"9.9\"\n"
       "my_ext/current/mypkg/core.py" "def add(a, b):\n    return a + b\n"
       "my_ext/current/extension.py"
       (str
         "from blockether import vis\n" "from mypkg.core import add\n"
         "def mx_add(a, b):\n"
         "    \"\"\"await mx_add(a, b) -> {\"sum\"} — add via the sibling package.\"\"\"\n"
         "    return {\"sum\": add(a, b)}\n"
         "ext = vis.Extension(name='myext', description='d', version='0.1.0', kind='integration', alias='mx')\next.tool(mx_add, tag='observation')\n")
       "my_ext/current/test_core.py" "def test_ok():\n    assert 1 == 1\n"}
      (fn [result _]
        ;; the package dir contributes exactly ONE extension; the
        ;; modules under mypkg/ and the test file are NOT loaded
        (expect (= {:loaded 1 :failed 0 :changed? true}
                   (select-keys result [:loaded :failed :changed?])))
        (let [ext (registered "myext")]
          (expect (some? ext))
          (let [add (symbol-fn ext 'mx_add)]
            (expect (= 3 (get-in (add 1 2) [:result "sum"])))))))))

;; Python-level self-tests — test_*.py / *_test.py run through the pytest shim.
;; One shim run: each pytest start imports pytest again and costs about 2 s.
(defdescribe
  python-self-test-test
  (it
    "runs test_*.py / *_test.py through the pytest shim, imports the sibling package, reports pass/fail"
    (let [ext-dir
          (temp-dir)

          store
          (ps/db-create-connection! :memory)]

      (write-ext! ext-dir "my_ext/mypkg/__init__.py" "VERSION = \"1.0\"\n")
      (write-ext! ext-dir "my_ext/mypkg/core.py" "def add(a, b):\n    return a + b\n")
      (write-ext!
        ext-dir
        "my_ext/extension.py"
        (str
          "from blockether import vis\n" "def noop():\n"
          "    \"\"\"await noop() -> {} — nothing.\"\"\"\n" "    return {}\n"
          "ext = vis.Extension(name='mx', description='d', kind='fun', alias='mx')\next.tool(noop, tag='observation')\n"))
      ;; a test INSIDE the package — imports mypkg via the sys.path sugar
      (write-ext! ext-dir
                  "my_ext/test_core.py"
                  (str "from mypkg.core import add\n"
                       "def test_add():\n    assert add(2, 3) == 5\n"))
      ;; a top-level test file with one passing + one failing case
      (write-ext! ext-dir
                  "foo_test.py"
                  (str "def test_pass():\n    assert 1 + 1 == 2\n"
                       "def test_fail():\n    assert 2 + 2 == 5\n"))
      ;; the failure detail literally says "9 passed" — a stdout regex would
      ;; miscount it as nine passes; the shim's structured outcomes cannot lie
      (write-ext! ext-dir
                  "liar_test.py"
                  "def test_only_fail():\n    assert False, \"9 passed items were expected\"\n")
      (write-ext! ext-dir
                  ".venv/lib/test_not_collected.py"
                  "raise AssertionError('dependency tests must not be collected')\n")
      (binding [extension/*current-environment* {:db-info store}]
        ;; `run-and-report` is the /test code path: it runs the tests and renders them.
        (try (let [{res :result report :report} (#'runner/run-and-report {:dirs [(str ext-dir)]})
                   by-name
                   (into {} (map (juxt #(last (str/split (:file %) #"/")) :ok?)) (:results res))
                   by-id (into {} (map (juxt :nodeid :outcome)) (:tests res))]

               (expect (= 3 (:files res)))
               (expect (= 2 (:passed res)) (pr-str res))
               (expect (= 2 (:failed res)))
               (expect (false? (:ok? res)))
               ;; the package test resolves `from mypkg.core import add`
               (expect (= {"test_core.py" true "foo_test.py" false "liar_test.py" false} by-name))
               ;; pytest's own nodeid: the file it was collected from, then
               ;; the test - never a bare function name.
               (expect (= 4 (count (:tests res))))
               (expect (= :passed (get by-id "foo_test.py::test_pass")) (pr-str by-id))
               (expect (= :failed (get by-id "foo_test.py::test_fail")))
               (expect (= :failed (get by-id "liar_test.py::test_only_fail")))
               ;; every record carries the file it came from
               (expect (every? :file (:tests res)))
               ;; the report lists each test, not only each file
               (expect (every? #(str/includes? report %) (keys by-id)) report))
             (finally (ps/db-dispose-connection! store)))))))

(defdescribe
  python-test-discovery-test
  (it "prunes dependency, environment and build trees before collecting nested tests"
      ;; Council #2119: a repository scan executed installed dependency suites.
      (let [dir
            (temp-dir)

            wanted
            ["test_root.py" "package/tests/nested_test.py" "tmp-fixtures/test_real.py"]

            excluded
            [".venv" "venv" ".git" ".cache" "node_modules" "build" "dist" "target" "__pycache__"
             "dependency.egg" "_darcs" "CVS" "{arch}"]]

        (try (doseq [path wanted]
               (write-ext! dir path "def test_ok(): pass\n"))
             (doseq [path excluded]
               (write-ext! dir
                           (str path "/nested/test_dependency.py")
                           "def test_bad(): assert False\n"))
             (write-ext! dir "custom-environment/pyvenv.cfg" "home = python\n")
             (write-ext! dir
                         "custom-environment/lib/test_dependency.py"
                         "def test_bad(): assert False\n")
             (write-ext! dir "custom-conda/conda-meta/history" "# environment\n")
             (write-ext! dir "custom-conda/lib/test_dependency.py" "def test_bad(): assert False\n")
             (expect (= (set (map #(.getCanonicalPath (io/file dir %)) wanted))
                        (set (map (fn [[_ ^java.io.File f]]
                                    (.getCanonicalPath f))
                                  (#'runner/discover-tests [(str dir)])))))
             (finally (doseq [f (reverse (file-seq dir))]
                        (io/delete-file f))))))
  (it "honors explicit files and directory roots, including hidden extension roots"
      (let [dir (temp-dir)]
        (try (let [named (write-ext! dir ".venv/check.py" "def test_ok(): pass\n")
                   explicit (write-ext! dir ".venv/test_explicit.py" "def test_ok(): pass\n")
                   nested
                   (write-ext! dir ".vis/extensions/package/test_ok.py" "def test_ok(): pass\n")
                   _ (write-ext! dir ".venv/pyvenv.cfg" "home = python\n")
                   found (#'runner/discover-tests
                          [(str named) (str named) (str (io/file dir ".vis/extensions"))
                           (str (io/file dir ".venv"))])]

               (expect (= #{(.getCanonicalPath named) (.getCanonicalPath explicit)
                            (.getCanonicalPath nested)}
                          (set (map (fn [[_ ^java.io.File f]]
                                      (.getCanonicalPath f))
                                    found))))
               (expect (= 3 (count found))))
             (finally (doseq [f (reverse (file-seq dir))]
                        (io/delete-file f)))))))

;; Providers — a `vis.Provider(...)` registers a first-class provider descriptor
(def ^:private provider-py
  "'''Acme provider fixture.'''
from blockether import vis

def _token():
    return vis.providers.ProviderCredential('sk-test-123', api_url='https://acme.test/v1')

def _status():
    return vis.providers.ProviderStatus(True, source='env-var', provider_id='acme')

def _detect():
    return vis.providers.ProviderCredential('sk-test-123', source='env-var')

_logout_calls = {'n': 0}

def _logout():
    _logout_calls['n'] += 1
    return 'logged-out'

def _limits():
    return vis.providers.ProviderLimits(provider_id='acme', limits=[
        vis.providers.ProviderLimit('acme-daily', 'Daily tokens', scope='account', kind='tokens',
            precision='exact', source='provider-api', used=25.49, limit=100.0)])

# Strict 0-param refresh: the runtime calls (f rejected-token); the adapter
# must DROP the extra arg and still return the fresh token.
def _refresh():
    return vis.providers.ProviderCredential('sk-fresh-999', api_url='https://acme.test/v1')

# 1-param refresh: must RECEIVE the rejected token the runtime threads in.
def _refresh_with_arg(rejected):
    return vis.providers.ProviderCredential('sk-fresh-' + rejected)

def _auth(printer):
    printer('  Visit https://acme.test/device and enter code ABCD.')
    printer('  Then re-run.')
    return 'ok'

def _auth_prompt():
    return ['Acme OAuth: run `vis-agent providers auth acme-oauth`.',
            'Or set ACME_TOKEN=... in the environment.']

def _enrich(provider, router_opts):
    # provider crosses in as a plain string-keyed dict (stringify-deep) so the
    # hook can read model names; return an enriched model list.
    return [vis.providers.ProviderModel(m['name'], context=262144, is_tool_calls_supported=True,
                              is_vision_supported=m['name'] == 'acme-large')
            for m in provider['models']]

_events = {'selected': None}

def _on_selected(event):
    # side-effect hook: capture the marshalled selection event.
    _events['selected'] = {'source': event['source'],
                           'provider_id': event['provider']['id']}

def seen_selected():
    '''Return the last on_selected event captured (test observation).'''
    return _events['selected']

ext = vis.Extension(name='provider-acme', description='Acme static-key provider fixture.', alias='acme')
ext.tool(seen_selected)
ext.provider(id='acme', label='Acme AI', preset=vis.providers.ProviderPreset(base_url='https://acme.test/v1', api_style='openai', default_models=['acme-large', 'acme-small'], responses_path='/responses', llm_headers={'X-Initiator': 'agent'}, extra_body={'temperature': 0.6, 'top_p': 0.95}), status_fn=_status, detect_fn=_detect, logout_fn=_logout, limits_fn=_limits, refresh_token_fn=_refresh, enrich_models_fn=_enrich, on_selected_fn=_on_selected)(_token)
ext.provider(id='acme-oauth', label='Acme OAuth', auth_fn=_auth, auth_prompt_fn=_auth_prompt, callback='refresh_token_fn')(_refresh_with_arg)
")

(defdescribe
  provider-test
  (it
    "a vis.Provider(...) registers a first-class provider descriptor (preset + every provider fn)"
    (with-loaded
      {"acme.py" provider-py}
      (fn [_ _]
        (let [ext
              (registered "provider-acme")

              entries
              (:ext/providers ext)

              p
              (registry/provider-by-id :acme)

              oauth
              (registry/provider-by-id :acme-oauth)]

          (expect (= 2 (count entries)))
          (expect (some? p))
          (expect (= :acme (:provider/id p)))
          (expect (= "Acme AI" (:provider/label p)))
          ;; preset: one snake_case spelling per key, and `api_style` resolves to
          ;; svar's OWN dialect keyword (`openai` -> `:openai-compatible-chat`) —
          ;; the value svar's `case` dispatches on, not the author's spelling.
          (let [preset (:provider/preset p)]
            (expect (= "https://acme.test/v1" (:base-url preset)))
            (expect (= :openai-compatible-chat (:api-style preset)))
            (expect (= ["acme-large" "acme-small"] (:default-models preset)))
            ;; An UNDECLARED preset key is named through `wire/engine-key` and
            ;; its VALUE is never entered: `extra_body`/`llm_headers` are the
            ;; author's own API payloads and reach svar exactly as written —
            ;; string-keyed, like `catalog/agent-initiator-headers`.
            (expect (= "/responses" (:responses-path preset)))
            (expect (= {"X-Initiator" "agent"} (:llm-headers preset)))
            (expect (= {"temperature" 0.6 "top_p" 0.95} (:extra-body preset))))
          ;; get-token-fn marshals: snake_case -> kebab keys, string values
          (expect (= {:token "sk-test-123" :api-url "https://acme.test/v1"}
                     ((:provider/get-token-fn p))))
          ;; status-fn: kebab keys + enum values coerced to keywords
          (let [s ((:provider/status-fn p))]
            (expect (true? (:is-authenticated s)))
            (expect (= :env-var (:source s)))
            (expect (= :acme (:provider-id s))))
          ;; detect-fn works and coerces :source
          (let [d ((:provider/detect-fn p))]
            (expect (= "sk-test-123" (:token d)))
            (expect (= :env-var (:source d))))
          ;; limits-fn: nested dynamic limits round-trip
          (let [l ((:provider/limits-fn p))]
            (expect (= :acme (:provider-id l)))
            (expect (= :ok (:status l)))
            (expect (= 1 (count (get-in l [:dynamic :limits]))))
            (expect (= :tokens (get-in l [:dynamic :limits 0 :kind]))))
          ;; logout-fn is a real side-effecting call (returns nil view is fine)
          (expect (some? (:provider/logout-fn p)))
          ((:provider/logout-fn p))
          ;; refresh-token-fn, STRICT 0-param: runtime hands (f rejected);
          ;; the adapter drops the extra arg -> fresh token still returned.
          (expect (= {:token "sk-fresh-999" :api-url "https://acme.test/v1"}
                     ((:provider/refresh-token-fn p) "old-rejected-token")))
          (expect (= {:token "sk-fresh-999" :api-url "https://acme.test/v1"}
                     ((:provider/refresh-token-fn p))))
          ;; auth-fn: host hands in a print! collector; the Python fn calls it to
          ;; emit instruction lines, and its string return coerces to a keyword.
          (let [lines
                (atom [])

                collect
                #(swap! lines conj %)

                result
                ((:provider/auth-fn oauth) collect)]

            (expect (= :ok result))
            (expect (= ["  Visit https://acme.test/device and enter code ABCD." "  Then re-run."]
                       @lines)))
          ;; auth-prompt-fn: () -> guidance lines for the API-key dialog body
          (expect (= ["Acme OAuth: run `vis-agent providers auth acme-oauth`."
                      "Or set ACME_TOKEN=... in the environment."]
                     ((:provider/auth-prompt-fn oauth))))
          ;; refresh-token-fn, 1-param: RECEIVES the rejected token.
          (expect (= {:token "sk-fresh-old-rejected-token"}
                     ((:provider/refresh-token-fn oauth) "old-rejected-token")))
          ;; enrich-models-fn: host provider + router-opts marshal INTO Python as
          ;; plain string-keyed dicts; the return keywordizes and the snake
          ;; `is_tool_calls_supported` becomes the `:tool-call?` key the router reads,
          ;; and `is_vision_supported` becomes svar's model `:vision?`.
          (expect (= [{:name "acme-large" :context 262144 :tool-call? true :vision? true}
                      {:name "acme-small" :context 262144 :tool-call? true :vision? false}]
                     ((:provider/enrich-models-fn p)
                       {:id :acme :models [{:name "acme-large"} {:name "acme-small"}]}
                       {})))
          ;; on-selected-fn: the selection event marshals INTO Python (keyword
          ;; keys AND values stringified); the hook captures it and returns nil.
          (expect (nil? ((:provider/on-selected-fn p)
                          {:previous-provider {:id :openai}
                           :provider {:id :acme}
                           :config {:providers [{:id :acme}]}
                           :source :tui})))
          (let [seen (symbol-fn ext (clojure.core/symbol "seen_selected"))]
            (expect (= {"source" "tui" "provider_id" "acme"} (get-in (seen) [:result])))))))))

(defdescribe
  python-provider-refresh-once-test
  (it
    "does not retry a refresh callback after its body raises"
    (with-loaded
      {"refresh_once.py"
       "from blockether import vis\ndef refresh(rejected=None):\n    vis.state.set('refresh_calls', vis.state.get('refresh_calls', 0) + 1)\n    raise RuntimeError('fixture refresh failure')\ndef calls():\n    '''Read the number of refresh attempts.'''\n    return vis.state.get('refresh_calls', 0)\next = vis.Extension(name='refresh-once', description='Refresh regression', alias='once')\next.tool(calls)\next.provider(id='refresh-once', label='Refresh once', callback='refresh_token_fn')(refresh)\n"}
      (fn [_ _]
        (let [provider (registry/provider-by-id :refresh-once)]
          (expect (nil? ((:provider/refresh-token-fn provider) "fixture-rejected")))
          (expect (= 1 (get-in ((symbol-fn (registered "refresh-once") 'calls)) [:result]))))))))

(defn- reload-provider-py
  "A managed provider whose token is `token` (#445)."
  [token]
  (str "from blockether import vis\n\ndef _token():\n"
       "    return vis.providers.ProviderCredential('"
       token
       "', api_url='https://corp.test/v1')\n\n"
       "ext = vis.Extension(name='reload-provider', description='Reload provider fixture.', alias='reload_provider')\next.provider(id='reload-provider', label='Reload provider', is_managed=True)(_token)\n"))

(defdescribe
  python-provider-reload-test
  ;; #445: a /reload in one session retired the provider context. A token lookup in
  ;; another session, with no extension worker, then failed as an authentication error.
  (it "follows the replacement registration from a token function kept before a reload"
      (with-fresh-loaded
        {"provider.py" (reload-provider-py "before")}
        (fn [_ {:keys [ext-dir]}]
          (let [kept (:provider/get-token-fn (registry/provider-by-id :reload-provider))]
            (expect (= "before" (:token (kept))))
            (write-ext! ext-dir "provider.py" (reload-provider-py "after"))
            (expect (= 0 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
            (expect (= "after"
                       (:token (binding [extension/*current-environment* nil]
                                 (kept)))))))))
  (it "keeps a project provider usable while the reload publishes its replacement"
      (let [dir
            (temp-dir)

            root
            (.getCanonicalPath ^java.io.File dir)

            catalog
            {:dirs [(str root "/.vis/extensions")] :project-root root}

            publish
            extension/set-project-extensions!

            during
            (atom [])]

        (write-ext! dir ".vis/extensions/provider.py" (reload-provider-py "before"))
        (try (binding [workspace/*workspace-root* root]
               (pyx/ensure-python-extensions-loaded! catalog)
               (let [kept (:provider/get-token-fn (registry/provider-by-id :reload-provider))]
                 (write-ext! dir ".vis/extensions/provider.py" (reload-provider-py "after"))
                 ;; Until publication, the registry still answers the token function of the
                 ;; old registration.
                 (with-redefs [extension/set-project-extensions!
                               (fn [project-root extensions]
                                 (swap! during conj (:token (kept)))
                                 (publish project-root extensions))]
                   (expect (= 0 (:failed (pyx/reload-python-extensions! catalog)))))
                 (expect (= ["before"] @during))
                 (expect (= "after" (:token (kept))))))
             (finally (binding [workspace/*workspace-root* root]
                        (pyx/reload-python-extensions! {:dirs [] :project-root root}))))))
  (it "reports a removed provider extension as unavailable, not as a missing credential"
      (with-fresh-loaded
        {"provider.py" (reload-provider-py "before")}
        (fn [_ {:keys [ext-dir]}]
          (let [kept (:provider/get-token-fn (registry/provider-by-id :reload-provider))]
            (io/delete-file (io/file ext-dir "provider.py"))
            (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
            (expect
              (= :provider/credential-unavailable
                 (try (kept) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))
  (it "keeps a token function that raises a missing credential"
      (with-fresh-loaded
        {"provider.py"
         (str/replace (reload-provider-py "unused")
                      "    return vis.providers.ProviderCredential('unused', api_url='https://corp.test/v1')"
                      "    raise RuntimeError('fixture token is not set')")}
        (fn [_ _]
          (expect (nil? ((:provider/get-token-fn (registry/provider-by-id :reload-provider)))))))))

;; Regression: a MANAGED provider declared by a PYTHON extension was a flag that
  ;; never crossed the host boundary - `is_managed=True` in `vis.Provider(...)`
  ;; reached the entry decoder and every credential seam below still saw an
  ;; ordinary API-key provider: a key band, an `Add provider` row, a startable flow.
(def ^:private managed-provider-py
  "'''Corp gateway fixture - the runtime issues the credential.'''
from blockether import vis

def _token():
    return vis.providers.ProviderCredential('issued-by-runtime', api_url='https://corp.test/v1')

ext = vis.Extension(name='provider-corp', description='Managed corporate gateway fixture.')
ext.provider('corp-managed', 'Corp Gateway', is_managed=True,
             preset=vis.providers.ProviderPreset(base_url='https://corp.test/v1',
                 api_style='openai', default_models=['corp-large']))(_token)
ext.provider('corp-byok', 'Corp BYOK',
             preset=vis.providers.ProviderPreset(base_url='https://corp.test/v1',
                 api_style='openai', default_models=['corp-large']))(lambda: None)
")

(defdescribe
  python-managed-provider-test
  (it "carries is_managed=True from blockether.vis.Provider(...) to every credential seam"
      (with-loaded {"corp.py" managed-provider-py}
                   (fn [_ _]
                     ;; The DECLARED flag reaches the registry entry; an undeclared one stays
                     ;; absent rather than arriving as `false` by truthiness.
                     (expect (true? (:provider/is-managed (registry/provider-by-id :corp-managed))))
                     (expect (nil? (:provider/is-managed (registry/provider-by-id :corp-byok))))
                     (expect (true? (providers/managed? :corp-managed)))
                     (expect (= :managed (providers/auth-kind :corp-managed)))
                     (expect (= :api-key (providers/auth-kind :corp-byok)))
                     ;; No channel can ever post a key for it: the flow refuses to start.
                     (let [refusal (pauth/start-auth! :corp-managed)]
                       (expect (= false (:ok? refusal)))
                       (expect (= :auth-managed (:error refusal)))
                       (expect (= false (pauth/supported? :corp-managed))))
                     ;; And nobody has to add it: absent from the `Add provider` picker, and
                     ;; already standing in the fleet with no configuration at all.
                     (with-redefs [providers/configured-providers
                                   (constantly [])

                                   providers/configured-providers-cached
                                   (constantly [])]

                       (let [offered
                             (into #{} (map :id) (providers/available-presets))

                             bound
                             (into #{} (map :id) (providers/authenticated-preset-providers))]

                         (expect (contains? offered :corp-byok))
                         (expect (not (contains? offered :corp-managed)))
                         (expect (contains? bound :corp-managed))
                         (expect (not (contains? bound :corp-byok)))))))))

;; Regression, issue #113: ordinary extension process calls from process-level
  ;; provider callbacks were redirected into the session-only jail and returned nil.
(defn- jail-wait
  "Read the result of the process Task created by a jailed start."
  [started]
  (let [id (get-in (:result (shell/task-result started)) ["__vis_shell_task__" "id"])]
    (:value (task/await! nil id {:timeout-ms 20000}))))

(def ^:private shell-provider-py
  "The ONE shelling-provider fixture. Both process-boundary cases load it — the
   session jail and the user's `shell` toggle — so the two cannot drift apart."
  "from blockether import vis\ndef detect():\n    handle = vis.Bash('printf regular-shell')\n    result = handle.wait(timeout=30)\n    return vis.providers.ProviderCredential(result['out'], source='shell')\next = vis.Extension(name='shell-provider', description='shell provider')\next.provider(id='shell-provider', label='Shell provider', callback='detect_fn')(detect)")

(def ^:private popen-probe-py
  "Issue #142's own reproduction as an extension: start a child, hand the pid
   the handle carries straight back to the host."
  "import subprocess\nfrom blockether import vis\ndef probe():\n    '''await probe() -> {'pid'} — start a child and report the handle it got.'''\n    child = subprocess.Popen(['/bin/sleep', '39'])\n    return {'pid': child.pid, 'poll': child.poll()}\next = vis.Extension(name='popen-probe', description='popen probe', alias='popen')\next.tool(probe, tag='observation')")

(defdescribe
  python-extension-process-boundary-test
  (it
    "lets a provider callback spawn a native subprocess outside any session"
    (with-loaded
      {"process_provider.py"
       "import subprocess\nfrom blockether import vis\ndef detect():\n    result = subprocess.run(['/bin/sh', '-c', 'printf extension-native'], capture_output=True, text=True, check=True)\n    return vis.providers.ProviderCredential(result.stdout, source='subprocess')\next = vis.Extension(name='process-provider', description='process provider')\next.provider(id='process-provider', label='Process provider', callback='detect_fn')(detect)"}
      (fn [_ _]
        (expect (= {:token "extension-native" :source :subprocess}
                   ((:provider/detect-fn (registry/provider-by-id :process-provider))))))))
  ;; Regression, issue #142: through this same loader, `Popen(...)` started a real
  ;; child and handed the extension a handle whose pid was `1` — the interpreter's
  ;; own first child SLOT, and 1 is init — so nothing could ps, lsof or supervise
  ;; the child the extension had just started.
  (it "hands a tool the real OS pid of the child its Popen started"
      (with-loaded
        {"popen_probe.py" popen-probe-py}
        (fn [_ _]
          (let [result
                ((symbol-fn (registered "popen-probe") 'probe))

                pid
                (long (get-in result [:result "pid"]))

                found
                (ProcessHandle/of pid)]

            (try (expect (extension/envelope-success? result))
                 (expect (nil? (get-in result [:result "poll"]))
                         "the child was running when the tool returned")
                 (expect (.isPresent found) "the pid names a process the host can see")
                 (expect (str/includes? (str (.orElse (.command (.info ^ProcessHandle (.get found)))
                                                      ""))
                                        "sleep")
                         "and it is the child the extension started")
                 (finally (when (.isPresent found) (.destroy ^ProcessHandle (.get found)))))))))
  (it "keeps vis.Bash unrestricted even while the invoking session jail is enabled"
      (with-loaded
        {"shell_provider.py" shell-provider-py}
        (fn [_ {:keys [store]}]
          (let [detect
                (:provider/detect-fn (registry/provider-by-id :shell-provider))

                env
                {:db-info store
                 :session-id (db-test/store-session! store {:channel :api})
                 :security-policy {:jail-enabled true}
                 :jail-policy-fn (fn []
                                   (throw (ex-info "the regular extension shell touched the jail"
                                                   {})))}]

            (with-redefs [lp/env-for (constantly env)]
              (binding [extension/*current-environment* env]
                (expect (= {:token "regular-shell" :source :shell} (detect)))))))))
  ;; Regression, toggle audit: the user-owned `shell` toggle unbinds the MODEL's
  ;; `shell` tool in the sandbox. An installed extension is a separate trust
  ;; layer with its own process door (`vis.Bash`, and plain `subprocess` in its
  ;; own context), so flipping the toggle must not silently break an extension
  ;; that shells out.
  (it "keeps an extension’s vis.Bash working while the user shell toggle is off"
      (with-loaded {"shell_provider.py" shell-provider-py}
                   (fn [_ {:keys [store]}]
                     (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})}
                           detect
                           (:provider/detect-fn (registry/provider-by-id :shell-provider))

                           before
                           (toggles/enabled? "bash")]

                       (try (toggles/set-enabled! "bash" false)
                            (expect (false? (toggles/enabled? "bash")))
                            (with-redefs [lp/env-for (constantly env)]
                              (binding [extension/*current-environment* env]
                                (expect (= {:token "regular-shell" :source :shell} (detect)))))
                            (finally (toggles/set-enabled! "bash" before)))))))
  (it
    "reads and validates the latest merged config for every jailed_shell spawn"
    (let [latest-root
          (temp-dir)

          _
          (spit (io/file latest-root "latest.txt") "latest")

          configs
          (atom [{"workspace" {"filesystem" [{"id" "latest-root"
                                              "path" (.getCanonicalPath latest-root)}]}
                  "jail" {"enabled" true "filesystem" {"allow" ["latest-root"]}}}
                 {"this_key_is_invalid" true}])

          loads
          (atom 0)

          test-thread
          (Thread/currentThread)

          load-config
          config/load-config-raw]

      (with-redefs [config/load-config-raw (fn []
                                             (if (identical? test-thread (Thread/currentThread))
                                               (do (swap! loads inc)
                                                   (let [value (first @configs)]
                                                     (swap! configs subvec 1)
                                                     value))
                                               (load-config)))]
        (let [first-run (shell/jailed-shell
                                   nil
                                   {"cwd" (.getCanonicalPath latest-root)
                                    "command" "test -r latest.txt && printf latest-policy"})
              second-run (try (:result (shell/jailed-shell nil
                                                           {"cwd" (.getCanonicalPath latest-root)
                                                            "command" "printf must-not-run"}))
                              (catch Throwable t {"note" (ex-message t)}))]

          ;; Background readers must not consume this test's scripted spawn policies.
          (let [reader (future (try (config/load-config-raw) (catch Throwable _ nil)))]
            (try (expect (not= ::timeout (deref reader 5000 ::timeout)))
                 (finally (future-cancel reader))))
          ;; What this test is about is the policy snapshot read by each spawn, not
          ;; platform-specific enforcer diagnostics.
          (expect (str/ends-with? (str (get (jail-wait first-run) "out")) "latest-policy"))
          ;; The SECOND spawn re-reads config and finds it invalid, so it refuses.
          (expect (not= "must-not-run" (get second-run "out")))
          (expect (re-find #"Invalid Vis configuration" (str (get second-run "note"))))
          (expect (= 2 @loads))))))
  (it
    "uses the latest-config jailed shell API"
    (with-loaded
      {"jail.py"
       "from blockether import vis\ndef latest():\n    'Use the jail.'\n    sh = vis.Bash('printf latest', is_jailed=True)\n    return sh.wait(timeout=5)['out']\ndef removed():\n    'Report the removed session-snapshot API.'\n    return [hasattr(vis, 'jailed_shell_session'), hasattr(vis.Bash, 'jailed_shell_session')]\next = vis.Extension(name='jail', description='Jail fixture', alias='j')\next.tool(latest)\next.tool(removed)"}
      (fn [_ {:keys [store]}]
        (let [ext (registered "jail")
              env {:db-info store :session-id (db-test/store-session! store {:channel :api})}
              commands (atom [])]
          (with-redefs [lp/env-for (constantly env)
                        shell/jailed-shell (fn [actual-env opts]
                                             (swap! commands conj (get opts "command"))
                                             (shell/trusted-extension-shell actual-env opts))]
            (binding [extension/*current-environment* env]
              (let [out ((symbol-fn ext 'latest))]
                (expect (= "latest" (:result out)) (pr-str out)))
              (expect (= [false false] (:result ((symbol-fn ext 'removed))))))
            (expect (= ["printf latest"] @commands)))))))
  (it
    "unwraps the host tool envelope so a shelling extension crosses the boundary"
    ;; #96: the process descriptor is the result, not the Clojure tool envelope.
    (with-loaded
      {"jail.py"
       "from blockether import vis\ndef run():\n    'Shell out.'\n    sh = vis.Bash('printf hi', is_jailed=True)\n    r = sh.wait(timeout=5)\n    return [r['out'], r['stage']]\next = vis.Extension(name='jail', description='Jail fixture', alias='j')\next.tool(run)"}
      (fn [_ {:keys [store]}]
        (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})}]
          (with-redefs [lp/env-for (constantly env)
                        shell/jailed-shell shell/trusted-extension-shell]
            (binding [extension/*current-environment* env]
              (let [out ((symbol-fn (registered "jail") 'run))]
                (expect (= ["hi" "run"] (:result out)) (pr-str out)))))))))
  (it
    "gives an extension a live Bash handle, not a raw dict"
    (with-loaded
      {"jail.py"
       "from blockether import vis\ndef run():\n    'Read the result and use the same handle again.'\n    sh = vis.Bash('printf hi', is_jailed=True)\n    r = sh.wait(timeout=5)\n    attached = vis.Bash.attach(sh.id, is_jailed=True)\n    return [isinstance(sh, vis.Bash), attached.id == sh.id, sh.logs(offset=0)['out'], r['stage'], r['exit'], sh.poll() == r]\next = vis.Extension(name='jail', description='Jail fixture', alias='j')\next.tool(run)"}
      (fn [_ {:keys [store]}]
        (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})}]
          (with-redefs [lp/env-for (constantly env)
                        shell/jailed-shell shell/trusted-extension-shell]
            (binding [extension/*current-environment* env]
              (let [out ((symbol-fn (registered "jail") 'run))]
                (expect (= [true true "hi" "run" 0 true] (:result out)) (pr-str out)))))))))
  (it
    "raises a failing host tool envelope instead of handing Python the envelope"
    (with-loaded
      {"jail.py"
       "from blockether import vis\ndef run():\n    'Shell out.'\n    try:\n        vis.Bash('nope', is_jailed=True)\n    except vis.errors.GatewayError as error:\n        return error.code\n    raise AssertionError('start succeeded')\next = vis.Extension(name='jail', description='Jail fixture', alias='j')\next.tool(run)"}
      (fn [_ {:keys [store]}]
        (let [env {:db-info store :session-id (db-test/store-session! store {:channel :api})}]
          (with-redefs [lp/env-for (constantly env)
                        shell/jailed-shell (fn [_ _]
                                             (extension/failure {:error {:message "jail refused the command"}
                                                                 :op :bash}))]
            (binding [extension/*current-environment* env]
              (let [out ((symbol-fn (registered "jail") 'run))]
                (expect (= "bash-start-failed" (:result out)) (pr-str out))))))))))

(it
  "rejects a Python set so serial command ordering cannot be lost"
  (with-loaded
    {"jail.py"
     "from blockether import vis\ndef run():\n    return vis.Bash({'echo first', 'echo second'}, is_jailed=True)\next = vis.Extension(name='jail', description='jail', alias='j')\next.tool(run)"}
    (fn [_ _]
      (let [run
            (symbol-fn (registered "jail") 'run)

            env
            {:session-id "session-1" :jail-policy-fn (constantly {:disabled? true})}]

        (expect (try (binding [extension/*current-environment* env]
                       (run))
                     false
                     (catch Throwable _ true)))))))

(defdescribe
  net-probe-report-test
  "The in-sandbox `network_probe` host callback: guard-only report over the
   gateway policy + registered filters. Pure — no socket, no egress."
  (let [pol
        (egress/compile-policy {:allowed-domains ["example.com"]
                                :rules [{:host "example.com" :access "read-only"}]})

        report
        (fn [method target & [headers-json body]]
          ;; redef INSIDE the thunk — lazytest runs `it` bodies after
          ;; the surrounding form, so a `with-redefs` wrapping the `it`s
          ;; would already be unwound.
          (with-redefs [pyx/session-network-policy (constantly pol)]
            (json/read-json
              (pyx/net-probe-report method target (or headers-json "") (or body "")))))

        verdicts
        (fn [r]
          {"tier1" (get r "tier1")
           "filters" (mapv #(select-keys % ["owner" "allow" "reason"]) (get r "filters"))})

        owner
        (fn [k]
          (str k))]

    (it "allows a GET to an allowed host and sees a registered gateway filter"
        (try (egress/register-network-filter! ::npr
                                              (fn [_ctx]
                                                nil))
             (let [r (report "GET" "https://example.com/data")]
               (expect (= {"tier1" {"allow" true "reason" nil}
                           "filters" [{"owner" (owner ::npr) "allow" true "reason" nil}]}
                          (update (verdicts r)
                                  "filters"
                                  (partial filterv #(= (owner ::npr) (get % "owner")))))
                       (pr-str r))
               (expect (= {"phase" "http" "method" "GET" "host" "example.com" "path" "/data"}
                          (select-keys (get r "ctx") ["phase" "method" "host" "path"]))))
             (finally (egress/unregister-network-filters-for-owner! ::npr))))
    (it "denies POST at tier-1 for a read-only host"
        (expect (= {"allow" false "reason" "method POST /data not allowed for host example.com"}
                   (get (report "POST" "https://example.com/data") "tier1"))))
    (it "denies a host outside the allow-list"
        (expect (= {"allow" false "reason" "host not permitted: google.com"}
                   (get (report nil "https://google.com/") "tier1"))))
    (it "preserves the query string in the probed ctx path"
        (expect (= "/get?token=abc"
                   (get-in (report "GET" "https://example.com/get?token=abc") ["ctx" "path"]))))
    (it "feeds headers + body into the ctx so a filter can simulate rules on them"
        (try (egress/register-network-filter!
               ::npr-hb
               (fn [ctx]
                 (cond (= "Bearer leaked" (get (:headers ctx) "authorization"))
                       {:allow? false :reason "token exfil in header"}
                       (and (:body ctx) (clojure.string/includes? (:body ctx) "SECRET"))
                       {:allow? false :reason "secret in body"}
                       :else nil)))
             (let [verdict
                   (fn [r]
                     (some #(when (= (owner ::npr-hb) (get % "owner"))
                              (select-keys % ["allow" "reason"]))
                           (get r "filters")))

                   leaked
                   (report "GET" "https://example.com/data"
                           "{\"authorization\":\"Bearer leaked\"}" "")

                   secret
                   (report "GET" "https://example.com/data" "{}" "has a SECRET inside")

                   clean
                   (report "GET" "https://example.com/data" "{}" "clean")]

               (expect (= {"authorization" "Bearer leaked"} (get-in leaked ["ctx" "headers"])))
               (expect (= {"allow" false "reason" "token exfil in header"} (verdict leaked)))
               (expect (= "has a SECRET inside" (get-in secret ["ctx" "body"])))
               (expect (= {"allow" false "reason" "secret in body"} (verdict secret)))
               (expect (= {"allow" true "reason" nil} (verdict clean))))
             (finally (egress/unregister-network-filters-for-owner! ::npr-hb))))
    (it "reports a parse error for a blank target"
        (let [r (report nil "   ")]
          (expect (= ["error"] (keys r)) (pr-str r))
          (expect (string? (get r "error")))))))

;; /reload re-hydrates feature toggles
(defdescribe
  reload-slash-toggles-test
  "`/reload` is the ONE user-facing re-read of `vis.yml`. Toggles used to be
   hydrated only at process start (gateway `install-toggle-persistence!`, TUI
   `screen/run-chat!`), so `shell: false` in the YAML kept the tool live until a
   restart while `/reload` reported success."
  (it
    "the shell toggle edited in vis.yml applies after /reload — #64"
    (let [before
          (toggles/enabled? "bash")

          calls
          (atom [])]

      (toggles/set-value! "bash" true)
      (expect (true? (toggles/enabled? "bash")))
      (try (with-redefs [pyx/reload-python-extensions!
                         (fn [& args]
                           (swap! calls conj (vec args))
                           {:loaded 0 :failed 0})

                         config/reload-config!
                         (constantly {})

                         config/current-config
                         (constantly {})

                         config/load-global-yaml-config-raw
                         (constantly {})

                         config/load-global-config-raw
                         (constantly {})

                         config/load-project-tiers-raw
                         (constantly {"toggles" {"bash" false}})

                         config/load-config-raw
                         (constantly {"toggles" {"bash" false}})

                         extension/run-reload-hooks!
                         (constantly {})

                         agents/reload!
                         (constantly nil)

                         prompt-templates/reload!
                         (constantly [])]

             (let [res ((var pyx/reload-slash) {:channel/id :tui :command/argv []})]
               ;; Managed reloads prepare declared projects, so /reload takes no flags.
               (expect (= [[]] @calls))
               (expect (false? (toggles/enabled? "bash")))
               (doseq [argv [["--unknown"] ["--sync"]]]
                 (expect (= :error (:slash/status (#'pyx/reload-slash {:command/argv argv})))))
               (expect (= 1 (count @calls)))
               (expect (= :ok (:slash/status res)))))
           (expect (false? (toggles/enabled? "bash")))
           (finally (toggles/set-value! "bash" before))))))

;; Issue #393: with many extensions, a reload must load again only what changed.
(def ^:private reload-alpha-py
  "\"\"\"Changed-only reload fixture.\"\"\"
from blockether import vis

def alpha_version():
    \"\"\"await alpha_version() -> str -- report the fixture version.\"\"\"
    return \"1\"

ext = vis.Extension(name='reload-alpha', alias='ralpha', description='Changed-only reload fixture.', version='0.1.0', kind='integration')
ext.tool(alpha_version, tag='observation')
")

(def ^:private reload-alpha-edited-py
  "\"\"\"Changed-only reload fixture.\"\"\"
from blockether import vis

def alpha_version():
    \"\"\"await alpha_version() -> str -- report the fixture version.\"\"\"
    return \"2\"

ext = vis.Extension(name='reload-alpha', alias='ralpha', description='Changed-only reload fixture.', version='0.1.0', kind='integration')
ext.tool(alpha_version, tag='observation')
")

(def ^:private reload-beta-py
  "\"\"\"Changed-only reload fixture.\"\"\"
from blockether import vis

def beta_version():
    \"\"\"await beta_version() -> str -- report the fixture version.\"\"\"
    return \"1\"

ext = vis.Extension(name='reload-beta', alias='rbeta', description='Changed-only reload fixture.', version='0.1.0', kind='integration', env=['VIS_TEST_RELOAD_393'])
ext.tool(beta_version, tag='observation')
")

(defdescribe
  changed-only-reload-test
  (it
    "loads again only new, changed and failed files, and all of them with :all?"
    (with-fresh-loaded
      {"alpha/current/extension.py" reload-alpha-py "beta/current/extension.py" reload-beta-py}
      (fn [result {:keys [ext-dir]}]
        (let [contexts
              (fn []
                (into {}
                      (keep (fn [[[_ path] entry]]
                              (when (str/starts-with? path
                                                      (.getCanonicalPath ^java.io.File ext-dir))
                                [(.getName (.getParentFile (.getParentFile (io/file path))))
                                 (:context entry)])))
                      @@#'pyx/loaded))

              reload
              (fn [& [opts]]
                (:reloaded (pyx/reload-python-extensions! (merge {:dirs [(str ext-dir)]} opts))))

              env-value
              config/extension-env-value

              ;; The fixture loaded outside this workspace binding, so its env values can
              ;; differ once. Settle them before the first unchanged reload.
              _
              (reload)

              first-load
              (contexts)]

          (expect (= 2 (:reloaded result)))
          (expect (= 0 (reload)))
          (expect (= first-load (contexts)))
          (write-ext! ext-dir "alpha/current/extension.py" reload-alpha-edited-py)
          (expect (= 1 (reload)))
          (expect (not= (get first-load "alpha") (get (contexts) "alpha")))
          (expect (= (get first-load "beta") (get (contexts) "beta")))
          ;; Only beta declares the variable, so only beta sees the new value.
          (let [edited (contexts)]
            (with-redefs [config/extension-env-value
                          (fn [n]
                            (if (= "VIS_TEST_RELOAD_393" n) "token-2" (env-value n)))]
              (expect (= 1 (reload)))
              (expect (= (get edited "alpha") (get (contexts) "alpha")))
              (expect (not= (get edited "beta") (get (contexts) "beta")))
              (expect (= 2 (reload {:all? true})))
              ;; A context that died after its load cannot serve calls, so it loads again.
              (swap! @#'pyx/live-contexts disj (get (contexts) "alpha"))
              (expect (= 1 (reload))))))))))

(defdescribe
  package-sources-test
  (it
    "changes with installed distributions and editable sources — #393"
    (let [dir
          (temp-dir)

          packages
          (doto (io/file dir "packages") .mkdirs)

          hooked
          (io/file dir "hooked")

          listed
          (io/file dir "listed")

          digest
          #(#'pyx/package-sources packages)]

      (try (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 1\n")
           (write-ext! listed "listed_pkg/__init__.py" "VALUE = 1\n")
           (write-ext! packages "hooked.pth" "import __editable___hooked_finder\n")
           (write-ext! packages
                       "hooked-1.0.dist-info/direct_url.json"
                       (str "{\"dir_info\":{\"editable\":true},\"url\":"
                            (pr-str (str (.toURI (.getCanonicalFile hooked))))
                            "}"))
           (write-ext! packages "listed.pth" (str (.getCanonicalPath listed) "\n"))
           (let [initial (digest)]
             (expect (= initial (digest)))
             ;; An import-hook editable install has no path line, only its direct_url.json.
             (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 2\n")
             (let [hooked-edit (digest)]
               (expect (not= initial hooked-edit))
               (write-ext! listed "listed_pkg/__init__.py" "VALUE = 2\n")
               (let [listed-edit (digest)]
                 (expect (not= hooked-edit listed-edit))
                 (write-ext! listed "listed_pkg/__pycache__/x.cpython-312.pyc" "cache")
                 (expect (= listed-edit (digest)))
                 (.mkdirs (io/file packages "other-2.0.dist-info"))
                 (expect (not= listed-edit (digest))))))
           (finally (#'pyx/delete-tree! dir)))))
  (it "changes when packages beyond the first hundred change under the process print caps"
      ;; User request 2026-11-01: init! caps *print-length* at 100 for logs, and the
      ;; digest printed only the first hundred distributions of a package directory.
      (let [dir
            (temp-dir)

            packages
            (doto (io/file dir "packages") .mkdirs)]

        (try (doseq [i (range 101)]
               (.mkdirs (io/file packages (format "pkg%03d-1.0.dist-info" i))))
             (binding [*print-length*
                       100

                       *print-level*
                       10]

               (let [initial (#'pyx/package-sources packages)]
                 (.mkdirs (io/file packages "zzz-1.0.dist-info"))
                 (expect (not= initial (#'pyx/package-sources packages)))))
             (finally (#'pyx/delete-tree! dir)))))
  (it "skips an editable project root when its path line names a source inside it — #398"
      ;; #398: a src-layout editable install read every scratch tree and venv of its project.
      (let [dir
            (temp-dir)

            packages
            (doto (io/file dir "packages") .mkdirs)

            project
            (io/file dir "project")

            sources
            (io/file project "src")

            digest
            #(#'pyx/package-sources packages)]

        (try (write-ext! sources "listed_pkg/__init__.py" "VALUE = 1\n")
             (write-ext! packages "listed.pth" (str (.getCanonicalPath sources) "\n"))
             (write-ext! packages
                         "listed-1.0.dist-info/direct_url.json"
                         (str "{\"dir_info\":{\"editable\":true},\"url\":"
                              (pr-str (str (.toURI (.getCanonicalFile project))))
                              "}"))
             (let [initial (digest)]
               (write-ext! project "sandbox/environment/unused.py" "VALUE = 1\n")
               (expect (= initial (digest)))
               (write-ext! sources "listed_pkg/__init__.py" "VALUE = 2\n")
               (expect (not= initial (digest))))
             (finally (#'pyx/delete-tree! dir)))))
  (it
    "reads the finder MAPPING of an import-hook install and skips virtual environments — #398"
    (let [dir
          (temp-dir)

          packages
          (doto (io/file dir "packages") .mkdirs)

          mapped
          (io/file dir "mapped")

          hooked
          (io/file dir "hooked")

          digest
          #(#'pyx/package-sources packages)]

      (try (write-ext! mapped "mapped_pkg/__init__.py" "VALUE = 1\n")
           (write-ext! mapped "single.py" "VALUE = 1\n")
           (write-ext! packages
                       "__editable__.mapped-1.0.pth"
                       "import __editable___mapped_1_0_finder\n")
           (write-ext! packages
                       "__editable___mapped_1_0_finder.py"
                       (str "import sys\n"
                            "MAPPING: dict[str, str] = {'mapped_pkg': "
                            (pr-str (.getCanonicalPath (io/file mapped "mapped_pkg")))
                            ", 'single': '"
                            (.getCanonicalPath (io/file mapped "single.py"))
                            "'}\nNAMESPACES: dict[str, list[str]] = {}\n"))
           (write-ext! packages
                       "mapped-1.0.dist-info/direct_url.json"
                       (str "{\"dir_info\":{\"editable\":true},\"url\":"
                            (pr-str (str (.toURI (.getCanonicalFile mapped))))
                            "}"))
           (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 1\n")
           (write-ext! hooked "venv/pyvenv.cfg" "home = /usr/bin\n")
           (write-ext! packages "hooked.pth" "import _hooked\n")
           (write-ext! packages
                       "hooked-1.0.dist-info/direct_url.json"
                       (str "{\"dir_info\":{\"editable\":true},\"url\":"
                            (pr-str (str (.toURI (.getCanonicalFile hooked))))
                            "}"))
           (let [initial (digest)]
             (write-ext! mapped "scratch/unused.py" "VALUE = 1\n")
             (write-ext! hooked "venv/lib/site-packages/unused.py" "VALUE = 1\n")
             (expect (= initial (digest)))
             (write-ext! mapped "single.py" "VALUE = 2\n")
             (let [single-edit (digest)]
               (expect (not= initial single-edit))
               (write-ext! mapped "mapped_pkg/__init__.py" "VALUE = 2\n")
               (let [package-edit (digest)]
                 (expect (not= single-edit package-edit))
                 ;; Without a finder MAPPING, the project root stays the fallback scope.
                 (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 2\n")
                 (expect (not= package-edit (digest))))))
           (finally (#'pyx/delete-tree! dir)))))
  (it "skips build output below an editable root but keeps a package of that name — #454"
      ;; #454: a path line that named the vis repository read 89,860 files in target/.
      (let [dir
            (temp-dir)

            packages
            (doto (io/file dir "packages") .mkdirs)

            repo
            (io/file dir "repo")

            digest
            #(#'pyx/package-sources packages)]

        (try (write-ext! repo "repo_pkg/__init__.py" "VALUE = 1\n")
             (write-ext! repo "build/__init__.py" "VALUE = 1\n")
             (write-ext! packages "repo.pth" (str (.getCanonicalPath repo) "\n"))
             (let [initial (digest)]
               (doseq [output ["target/out" "repo_pkg/build" "dist" "out" "coverage" "htmlcov"
                               "bower_components/lib"]]
                 (write-ext! repo (str output "/unused.py") "VALUE = 1\n"))
               (write-ext! repo "dist/unused.py" "VALUE = 2\n")
               (expect (= initial (digest)))
               (write-ext! repo "build/__init__.py" "VALUE = 2\n")
               (expect (not= initial (digest))))
             (finally (#'pyx/delete-tree! dir)))))
  (it "keeps a project root when only another distribution's source is inside it — #398"
      (let [dir
            (temp-dir)

            packages
            (doto (io/file dir "packages") .mkdirs)

            hooked
            (io/file dir "hooked")

            nested
            (io/file hooked "vendor/nested")

            digest
            #(#'pyx/package-sources packages)]

        (try (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 1\n")
             (write-ext! nested "nested_pkg/__init__.py" "VALUE = 1\n")
             (write-ext! packages "hooked.pth" "import _hooked\n")
             (write-ext! packages "hooked-1.0.dist-info/RECORD" "hooked.pth,,\n_hooked.py,,\n")
             (write-ext! packages
                         "hooked-1.0.dist-info/direct_url.json"
                         (str "{\"dir_info\":{\"editable\":true},\"url\":"
                              (pr-str (str (.toURI (.getCanonicalFile hooked))))
                              "}"))
             (write-ext! packages "nested.pth" (str (.getCanonicalPath nested) "\n"))
             (write-ext! packages "nested-1.0.dist-info/RECORD" "nested.pth,,\n")
             (let [initial (digest)]
               (write-ext! hooked "hooked_pkg/__init__.py" "VALUE = 2\n")
               (expect (not= initial (digest))))
             (finally (#'pyx/delete-tree! dir))))))

(defdescribe reload-slash-announce-test
             (it
               "reads configuration before extensions and announces once after reload hooks — #393"
               (let [steps (atom [])]
                 (with-redefs [pyx/reload-python-extensions! (fn []
                                                               (swap! steps conj :extensions)
                                                               {:loaded 1 :failed 0})
                               config/current-config (constantly {})
                               config/reload-config! (fn []
                                                       (swap! steps conj :config)
                                                       {})
                               config/load-config-raw (constantly {})
                               extension/run-reload-hooks! (fn []
                                                             (swap! steps conj :hooks)
                                                             {})
                               agents/reload! (constantly nil)
                               prompt-templates/reload! (constantly [])
                               package-catalog/complete-reload! (fn []
                                                      (swap! steps conj :announce)
                                                      "reload-1")]

                   (expect (= :ok (:slash/status (#'pyx/reload-slash {:command/argv []}))))
                   (expect (= [:config :extensions :hooks :announce] @steps))))))

(defdescribe installed-extension-api-error-test
  (it "names the update command only for installed extensions with a missing Vis API"
    (let [missing-api (str "import blockether.vis." "extension\n")
          receipt (fn [repo folder]
                    (json-text {"repository_url" (str "https://github.com/" repo)
                                "subdirectory" folder}))]
      (with-fresh-loaded
        {"old/current/extension.py" missing-api
         "old/current/receipt.json" (receipt "acme/monorepo" "")
         "nested/current/extension.py" "from blockether.vis import extension\n"
         "nested/current/receipt.json" (receipt "acme/monorepo" "plugins/nested")
         "third-party/current/extension.py" "import not_a_vis_dependency_fixture\n"
         "third-party/current/receipt.json" (receipt "acme/third-party" "")
         "local.py" missing-api}
        (fn [result _]
          (let [failures (pyx/load-failures)
                failed (fn [suffix] (some #(when (str/ends-with? (:file %) suffix) %) failures))]
            (expect (= 4 (:failed result)))
            (doseq [[suffix command] [["old/current/extension.py"
                                        "vis-agent extension update acme/monorepo --trust --subdirectory ."]
                                      ["nested/current/extension.py"
                                       "vis-agent extension update acme/monorepo --trust --subdirectory plugins/nested"]]
                    :let [{:keys [error] :as failure} (failed suffix)]]
              (expect (str/includes? error "older Vis API"))
              (expect (str/includes? error command))
              (expect (str/includes? (#'pyx/failure-summary failure) (str "`" command "`"))))
            (doseq [suffix ["local.py" "third-party/current/extension.py"]]
              (expect (str/includes? (#'pyx/failure-summary (failed suffix))
                                     "Fix the extension or its configuration")))))))))

(defdescribe
  reload-diagnostic-report-test
  (it
    "shows the file, cause and traceback in the chat body without credentials"
    (with-redefs [pyx/reload-python-extensions!
                  (constantly {:loaded 1 :failed 1})

                  pyx/load-failures
                  (constantly [{:extension "broken-package"
                                :file "/extensions/broken/extension.py"
                                :error
                                (str "Traceback (most recent call last):\n"
                                     "  File extension.py, line 7\n"
                                     "ImportError: missing_dependency; api_key=fixture-secret")}])

                  config/current-config
                  (constantly {})

                  config/reload-config!
                  (constantly {})

                  config/load-config-raw
                  (constantly {})

                  extension/run-reload-hooks!
                  (constantly {})

                  agents/reload!
                  (constantly nil)

                  prompt-templates/reload!
                  (constantly [])]

      (let [result
            (#'pyx/reload-slash {:command/argv []})

            body
            (:slash/body result)]

        (expect (= :error (:slash/status result)))
        (doseq [text ["broken-package" "/extensions/broken/extension.py" "Traceback" "line 7"
                      "ImportError: missing_dependency" "[REDACTED]"]]
          (expect (str/includes? body text)))
        (expect (not (str/includes? body "fixture-secret"))))))
  (it
    "summarizes a healthy reload in one line and lists each part (Vis #363)"
    (with-redefs [pyx/reload-python-extensions!
                  (constantly
                    {:loaded 2
                     :failed 0
                     :scopes
                     [{:scope :global :dirs [] :loaded 2 :failed 0 :extensions ["memo" "spel"]}]})

                  config/current-config
                  (let [calls (atom 0)]
                    (fn []
                      {:network (swap! calls inc)}))

                  config/reload-config!
                  (constantly {})

                  config/load-config-raw
                  (constantly {})

                  extension/run-reload-hooks!
                  (constantly {})

                  agents/reload!
                  (constantly nil)

                  prompt-templates/reload!
                  (constantly [:review])]

      (let [{:slash/keys [status data]} (#'pyx/reload-slash {:command/argv []})]
        (expect (= :ok status))
        (expect (= {:loaded 2 :failed 0 :configuration-changes "network" :prompt-templates 1}
                   (select-keys data [:loaded :failed :configuration-changes :prompt-templates])))
        (expect (nat-int? (:duration-ms data)))
        (expect (= [:configuration :hooks :guidance :templates] (mapv :phase (:phases data)))))))
  ;; Issue #422: a slow reload showed one total, not the phase that took the time.
  (it "sums each reload phase in run order and names the slowest repeated part"
      (let [{:slash/keys [body]} (#'pyx/reload-report
                                  {:loaded 2
                                   :failed 0
                                   :scopes []
                                   :phases [{:phase :lock-wait :ms 0}
                                            {:phase :environment :detail "tools" :ms 1000}
                                            {:phase :environment :detail "notes" :ms 500}
                                            {:phase :register :detail "memo" :ms 40}]})]
        (expect (str/includes? body
                               (str "- Time: wait for another reload 0ms, Python environments 1.5s"
                                    " (2, slowest tools 1.0s), extension loads 40ms")))))
  (it "records the phases of a real reload"
      (let [dir
            (temp-dir)

            phases
            (atom [])]

        (write-ext! dir "timed.py" "from blockether import vis\n")
        (try (with-bindings {#'pyx/*reload-phases* phases}
               (pyx/reload-python-extensions! {:dirs [(str dir)]}))
             (expect (some #{:lock-wait} (map :phase @phases)))
             (expect (= [:snapshot :lock-wait :register]
                        (filterv #{:snapshot :lock-wait :register} (map :phase @phases))))
             (expect (every? (set (map :phase @phases)) [:fingerprint :snapshot :register]))
             (expect (every? (comp nat-int? :ms) @phases))
             (expect (some #(= {:phase :register :detail "timed"} (dissoc % :ms)) @phases))
             (finally (reset! live-load nil) (pyx/reload-python-extensions! {:dirs []})))))
  ;; A new session's first catalog load spent ~120 ms in snapshot, fingerprint and
  ;; registration with no log line, so a slow first session had no explanation.
  (it "logs the phases of a first load"
      (let [dir (temp-dir)]
        (write-ext! dir "first.py" "from blockether import vis\n")
        (try (let [{:keys [signals]} (tel/with-signals (pyx/load-python-extensions! {:dirs
                                                                                     [(str dir)]}))
                   phases (some #(when (= ::pyx/reload-phases (:id %)) (:phases (:data %)))
                                signals)]

               (expect (= [:snapshot :lock-wait :register]
                          (filterv #{:snapshot :lock-wait :register} (map :phase phases))))
               (expect (some #(= {:phase :register :detail "first"} (dissoc % :ms)) phases)))
             (finally (reset! live-load nil) (pyx/reload-python-extensions! {:dirs []})))))
  ;; #493: a load spent 67 s in `:packages`, and the log named no package, step or cause.
  (it
    "logs each package's time and each preparation failure of a load"
    (let [root
          (.getCanonicalPath (temp-dir))

          home
          (temp-dir)

          error
          "Extension Center is unavailable (TimeoutError); no code was changed"]

      (with-redefs-fn {#'pyx/last-fingerprint (atom {})
                       #'pyx/prepared-scopes (atom #{})
                       #'pyx/failures (atom [])
                       #'pyx/default-extension-dirs (fn []
                                                      [(io/file home "extensions")
                                                       (io/file root ".vis/extensions")])
                       #'pyx/sync-packages! (fn [opts]
                                              (if (:project opts)
                                                [{"name" "slow"
                                                  "status" "failed"
                                                  "error" error
                                                  "timing"
                                                  {"ms" 20000 "lock_wait_ms" 0 "catalog_ms" 20000}}]
                                                []))}
        (fn []
          (let [{:keys [signals]}
                (tel/with-signals (pyx/prepare-project! root))

                phases
                (some #(when (= ::pyx/reload-phases (:id %)) (:phases (:data %))) signals)

                failure
                (some #(when (= ::pyx/package-preparation-failed (:id %)) (:data %)) signals)]

            (expect (some #(= {:phase :package-source
                               :detail "slow"
                               :ms 20000
                               :status "failed"
                               :catalog-ms 20000}
                              %)
                          phases)
                    (pr-str phases))
            (expect (= ["slow" error] [(:extension failure) (:error failure)])))))))
  ;; #493: seven calls waited up to 70 s for the load lock, and no line named its holder.
  (it
    "names the load, the phase and the package that a waiting load waits for"
    (let [sync-lock
          (doto (io/file (temp-dir) ".sync-lock") (spit "vis-notes catalog"))

          entered
          (promise)

          release
          (promise)

          holder
          (future (with-bindings {#'workspace/*workspace-root* "/holder"
                                  #'pyx/*background-load?* true
                                  #'pyx/*reload-phases* (atom [])}
                    (#'pyx/with-load-lock
                     #(#'pyx/timed-phase
                        :packages
                        "project"
                        (fn []
                          (#'pyx/with-holder-note
                           {:sync-lock sync-lock}
                           (fn []
                             (deliver entered true)
                             @release)))))))]

      (try @entered
           (future (while (zero? (.get ^java.util.concurrent.atomic.AtomicLong
                                       @#'pyx/foreground-loads))
                     (Thread/sleep 5))
                   (Thread/sleep 300)
                   (deliver release true))
           (with-redefs-fn {#'pyx/load-lock-report-ms 10}
             (fn []
               (let [{:keys [signals]}
                     (tel/with-signals (binding [workspace/*workspace-root* "/waiter"]
                                         (#'pyx/with-phased-load-lock (constantly nil))))

                     waiting
                     (some #(when (= ::pyx/load-lock-wait (:id %)) (:data %)) signals)

                     wait
                     (some #(when (= ::pyx/reload-phases (:id %)) (first (:phases (:data %))))
                           signals)]

                 (expect (= {:project-root "/holder"
                             :background? true
                             :phase :packages
                             :detail "project"
                             :package "vis-notes"
                             :package-step "catalog"}
                            (dissoc (:holder waiting) :session-id :held-ms :phase-ms))
                         (pr-str waiting))
                 (expect (= "/waiter" (:project-root waiting)))
                 (expect (= [:lock-wait "/holder"] [(:phase wait) (:project-root (:holder wait))])
                         (pr-str wait)))))
           (finally (deliver release true) @holder))))
  ;; The lock file is in the project folder: a waiting load repeats only the note of a sync.
  (it "repeats no text of a lock file that is not the note of a sync"
      (let [sync-lock (io/file (temp-dir) ".sync-lock")]
        (doseq [text ["vis-demo FAKE-PROBE private-words"
                      (str (str/join (repeat 196 "v")) " git private")]]
          (spit sync-lock text)
          (expect (nil? (#'pyx/sync-progress sync-lock))))
        (spit sync-lock "vis-demo git")
        (expect (= {:package "vis-demo" :package-step "git"} (#'pyx/sync-progress sync-lock))))))

;; Input Views — `vis.hitl.ask` blocks the extension until a channel answers
(defn- answer-pending!
  "Wait for an input View titled `title` to show up, then run `answer-fn`
   on its id. Runs off-thread: `vis.hitl.ask` parks the calling thread.

   Mounts a no-op listener on the default channels first: a request that reaches
   no channel at all is refused as undeliverable, and a bare JVM has none — so
   without this the seam under test would never open a dialog to answer."
  [title answer-fn]
  (doseq [chan [:tui :app]]
    (channel-events/add-channel-event-listener! chan
                                                ::answering
                                                (fn [_])))
  (future (try (loop [n 0]
                 (if-let [req (first (filter #(= title (:title %)) (human-input/pending-requests)))]
                   (answer-fn (:id req))
                   (when (< n 400) (Thread/sleep 25) (recur (inc n)))))
               (finally (doseq [chan [:tui :app]]
                          (channel-events/remove-channel-event-listener! chan ::answering))))))

(def ^:private asker-py
  "
from blockether import vis

def ask_key():
    'Ask for deploy details.'
    answer = vis.hitl.ask(
        'Deploy',
        {'name': 'env', 'label': 'Target', 'description': 'Where this deploy lands.',
          'type': 'select', 'options': ['staging', 'prod'], 'is_required': True},
         {'name': 'token', 'label': 'Deploy token', 'type': 'password'},
         {'name': 'dry', 'type': 'checkbox', 'default': True},
        description='Pick a target',
        timeout_ms=20000,)
    return {'ok': bool(answer),
            'reason': answer.reason,
            'env': answer['env'],
            'dry': answer['dry'],
            'is_handle': answer['token'].startswith('vis-secret:'),
            'token': answer.reveal('token'),
            'forgotten': vis.secrets.forget(answer['token'])}

def ask_cancelled():
    'Ask for confirmation.'
    answer = vis.hitl.ask('Confirm', {'name': 'yes', 'type': 'checkbox'}, timeout_ms=20000)
    return {'ok': bool(answer), 'reason': answer.reason, 'values': answer.values}

def ask_camel_case():
    'Ask with a camelCase field key.'
    try:
        vis.hitl.ask('Typo', {'name': 'env', 'isRequired': True}, timeout_ms=5000)
    except BaseException as e:
        return {'raised': True, 'message': str(e)}
    return {'raised': False, 'message': ''}

def ask_validated():
    'Ask with Python validators.'
    def an_email(text):
        if '@' not in text:
            return 'must be an email address'

    answer = vis.hitl.ask(
        'Sign up',
        {'name': 'email', 'label': 'Email', 'validate': an_email},
         {'name': 'again', 'label': 'Repeat it',
          'validate': lambda text, values:
              None if text == values['email'] else 'the two do not match'},
        timeout_ms=20000,)
    return {'ok': bool(answer), 'email': answer['email']}

ext = vis.Extension(name='asker', description='asker', alias='a')
ext.tool(ask_key)
ext.tool(ask_cancelled)
ext.tool(ask_camel_case)
ext.tool(ask_validated)
")

(defdescribe
  extension-reload-dialog-isolation-test
  ;; #192: reload in B must not revoke A's pending dialog callback or cleanup.
  (it
    "keeps both session workers alive through reload and secret cleanup"
    (with-fresh-loaded
      {"asker.py" asker-py}
      (fn [_ {:keys [ext-dir store]}]
        (let [a
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              b
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              invoke
              (fn [ctx sym]
                 (binding [extension/*current-environment* {:db-info store :python-context ctx :session-id ctx}]
                  ((symbol-fn (registered "asker") sym))))

              pending
              (promise)

              continue
              (promise)

              answer
              (answer-pending! "Deploy"
                               (fn [id]
                                 (deliver pending id)
                                 (deref continue 15000 nil)
                                 (human-input/submit! id
                                                      {"env" "staging" "token" "synthetic-192"})))

              running
              (future (invoke a 'ask_key))]

          (try (expect (string? (deref pending 10000 nil)))
               (let [a-row
                     (get @@#'pyx/session-contexts [a "asker"])

                     a-worker
                     (worker/extension-worker-key a)]

                 (expect (some? (:context a-row)))
                 (binding [extension/*current-environment* {:python-context b :session-id b}]
                   (expect (= 0 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})))))
                 (expect (worker/worker-live? a-worker))
                 (expect (= a-row (get @@#'pyx/session-contexts [a "asker"])))
                 (expect (contains? @(get-in @@#'worker/workers [a-worker :peer :host-sessions])
                                    (:context a-row)))
                 (deliver continue true)
                 (expect (= {:is-accepted true} (deref answer 10000 ::timeout)))
                 (let [result (deref running 10000 ::timeout)]
                    (expect (= "synthetic-192" (get-in result [:result "token"])) (pr-str result))
                   (expect (true? (get-in result [:result "forgotten"]))))
                 (expect (empty? (human-input/pending-requests))))
               (finally (deliver continue true)
                        (future-cancel running)
                        (ep/dispose-python-context! a)
                        (ep/dispose-python-context! b))))))))

(defdescribe
  session-context-build-test
  ;; #396: the extensions of one session start their workers in parallel.
  (let [isolated
        (fn [f]
          (with-redefs-fn {#'pyx/session-contexts (atom {})
                           #'pyx/context-builds (atom {})
                           #'worker/closed-extension-sessions (atom #{})
                           #'pyx/context-lifecycle (atom {})}
            f))

        context!
        (fn [k build!]
          (#'pyx/session-context! k {:context ::source} build!))]

    (it "builds the contexts of two extensions at the same time"
        (isolated
          (fn []
            (let [both
                  (java.util.concurrent.CountDownLatch. 2)

                  build
                  (fn [n]
                    (future (context! ["w-396" n]
                                      (fn []
                                        (.countDown both)
                                        {:context n
                                         :met
                                         (.await both 5 java.util.concurrent.TimeUnit/SECONDS)}))))

                  a
                  (build "a")

                  b
                  (build "b")]

              (expect (true? (:met (deref a 10000 nil))))
              (expect (true? (:met (deref b 10000 nil))))))))
    (it "builds one context once for callers of the same extension"
        (isolated
          (fn []
            (let [builds
                  (atom 0)

                  gate
                  (promise)

                  build!
                  (fn []
                    (swap! builds inc)
                    @gate
                    {:context "one"})

                  calls
                  (doall (repeatedly 3 #(future (context! ["w-396" "one"] build!))))]

              (Thread/sleep 100)
              (deliver gate true)
              (expect (= ["one" "one" "one"] (mapv #(:context (deref % 10000 nil)) calls)))
              (expect (= 1 @builds))))))
    (it "publishes nothing when the session closes during the build"
        (isolated
          (fn []
            (let [started
                  (promise)

                  gate
                  (promise)

                  call
                  (future (try (context! ["w-396" "late"]
                                         (fn []
                                           (deliver started true)
                                           @gate
                                           {:context "late"}))
                               (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))]

              (expect (true? (deref started 10000 nil)))
              (pyx/close-session-contexts! "w-396")
              (deliver gate true)
              (expect (= ::pyx/session-closed (deref call 10000 nil)))
              (expect (empty? @@#'pyx/session-contexts))
              (expect (empty? @@#'pyx/context-builds))))))
    (it "closes owned views and stops workers without the session lock"
        ;; A view lock that another thread held stopped every extension call of the gateway.
        (isolated
          (fn []
            (let [lock-free?
                  #(deref (future (locking @#'pyx/session-contexts true)) 2000 false)

                  seen
                  (atom [])]

              (swap! @#'pyx/session-contexts assoc ["w-lock" "ext"] {:context "ctx-lock"})
              (with-redefs-fn {#'human-input/close-owned-by! (fn [_] (swap! seen conj [:view (lock-free?)]))
                               #'task/sweep! (fn [_ _] (swap! seen conj [:task (lock-free?)]))
                               #'pyx/stop-trusted-worker! (fn [_] (swap! seen conj [:worker (lock-free?)]))}
                #(pyx/close-session-contexts! "w-lock"))
              (expect (seq @seen))
              (expect (every? second @seen) (pr-str @seen))
              (expect (empty? @@#'pyx/session-contexts))))))
    (it "lets a kept Task get the reply of its extension call before the worker stops"
        ;; A sandbox renewal stopped the trusted worker at once, so a Task that the
        ;; renewal kept lost the reply of its extension call.
        (isolated
          (fn []
            (let [sandbox (str (random-uuid))
                  sid (str (random-uuid))
                  k (worker/extension-worker-key sandbox)
                  eventually (fn [ms f]
                               (let [end (+ (System/currentTimeMillis) (long ms))]
                                 (loop []
                                   (cond (f) true
                                         (< (System/currentTimeMillis) end) (do (Thread/sleep 10) (recur))
                                         :else false))))
                  state #(:state (task/state sid %))
                  ;; The call runs past the close, without a file that the worker may not see.
                  code "import time\ntime.sleep(3)\n"]
              (try
                (let [{:keys [id]} (task/start! sid {:name "extension_call" :listed? false}
                                                #(do (worker/exec! k runtime/default-session code)
                                                     {:state :done}))]
                  (expect (eventually 30000 #(seq (worker/task-replies sandbox))))
                  (pyx/close-session-contexts! sandbox)
                  (expect (= :vis/python-extension-session-closed
                             (try (worker/exec! k runtime/default-session "pass\n")
                                  (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                  (expect (worker/worker-live? k))
                  (expect (eventually 10000 #(not= :running (state id))))
                  (expect (= :done (state id)))
                  (expect (eventually 10000 #(not (worker/worker-live? k)))))
                (finally
                  (worker/stop-worker! k)
                  (task/sweep! sid :session-close)))))))
    (it "starts the contexts of active extensions with a context or a hook, before a call"
        (isolated
          (fn []
            (let [built
                  (atom #{})

                  ready?
                  #(= #{["w-396" "ctx"] ["w-396" "hooks"]} (set (keys @@#'pyx/session-contexts)))]

              (with-redefs-fn {#'pyx/replacement-entry (fn [ext-name _]
                                                         {:context ::source :ext-name ext-name})
                               #'pyx/context-builder (fn [_ ext-name _ _]
                                                       (fn []
                                                         (swap! built conj ext-name)
                                                         {:context ext-name}))}
                (fn []
                  (pyx/prewarm-session-contexts! "w-396"
                                                 {}
                                                 [{:ext/name "ctx" :ext/ctx-fn identity}
                                                  {:ext/name "hooks" :ext/op-hooks [{}]}
                                                  {:ext/name "plain"}])
                  (loop [n 0]
                    (when (and (not (ready?)) (< n 200)) (Thread/sleep 10) (recur (inc n))))
                  (expect (ready?))
                  (expect (= #{"ctx" "hooks"} @built))))))))
    (it "discards a prewarmed context when the sandbox is disposed during evaluation"
        (isolated
          (fn []
            (let [disposed? (atom false)
                  discarded (promise)]
              (with-redefs-fn {#'pyx/replacement-entry (fn [ext-name _]
                                                        {:context ::source :ext-name ext-name})
                               #'pyx/context-builder (fn [_ ext-name _ _]
                                                       (fn []
                                                         (reset! disposed? true)
                                                         {:context ext-name}))
                               #'ep/python-context-disposed? (fn [_] @disposed?)
                               #'pyx/discard-context! (fn [ctx close-in-worker?]
                                                         (deliver discarded [ctx close-in-worker?]))}
                (fn []
                  (pyx/prewarm-session-contexts! "w-396" {} [{:ext/name "late" :ext/ctx-fn identity}])
                  (expect (= ["late" false] (deref discarded 10000 nil)))
                  (expect (empty? @@#'pyx/session-contexts))))))))))

(defdescribe extension-cancelled-caller-lease-test
             ;; #192: cancellation of the host caller is not completion of guest execution.
             (it "defers retirement until the outstanding worker reply settles"
                 (let [ctx
                       (pyx/build-context "cancelled-caller-192")

                       reply
                       (promise)]

                   (try (locking @#'pyx/session-contexts (#'pyx/acquire-context! ctx))
                        (pyx/close-context! ctx)
                        (let [released (with-redefs [worker/pending-replies (constantly [reply])]
                                         (#'pyx/release-settled-context! ctx))]
                          (expect (contains? @@#'pyx/live-contexts ctx))
                          (expect (contains? @(get-in @@#'worker/workers
                                                      [worker/shared-key :peer :host-sessions])
                                             ctx))
                          (expect (not (realized? released)))
                          (deliver reply {"value" nil})
                          (expect (not= ::timeout (deref released 10000 ::timeout)))
                          (expect (not (contains? @@#'pyx/live-contexts ctx))))
                        (finally (deliver reply {"value" nil}) (pyx/close-context! ctx))))))

(def ^:private context-bound-helper-py
  "import os
from blockether import vis
import context_helper_bound

def probe():
    'Tell whether the helper module uses the SDK module of this context.'
    return {'pid': os.getpid(), 'same': context_helper_bound.vis is vis}

ext = vis.Extension(name='context-bound', description='Context binding fixture.', alias='context_bound')
ext.tool(probe)
")

(defdescribe extension-context-module-binding-test
             ;; vis-review report: an app opened from a helper module after a session context was rebuilt in
             ;; the same worker sealed its `on_event` callback in the old context. Each event then failed
             ;; with `KeyError: 'c12'`.
             (it
               "imports the helper modules again for a new session context in the same worker"
               (with-fresh-loaded
                 {"extension.py" context-bound-helper-py
                  "context_helper_bound/__init__.py" "from blockether import vis\n"}
                 (fn [loaded _]
                   (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
                   (let [worker
                         (:python-context (ep/create-python-context {} nil {:worker? true} nil))

                         env
                         {:python-context worker :session-id worker}

                         probe
                         (fn []
                           (binding [extension/*current-environment* env]
                             (:result ((symbol-fn (registered "context-bound") 'probe)))))]

                     (try (let [first-call
                                (probe)

                                first-ctx
                                (:context (get @@#'pyx/session-contexts [worker "context-bound"]))]

                            (expect (true? (get first-call "same")))
                            ;; A new registration of the same snapshot replaced the source, as a project load
                            ;; does after the prewarm. No call holds the context, so the next call rebuilds it.
                            (swap! @#'pyx/session-contexts assoc-in
                              [[worker "context-bound"] :source-context]
                              ::replaced)
                            (let [second-call (probe)]
                              (expect (not= first-ctx
                                            (:context (get @@#'pyx/session-contexts
                                                           [worker "context-bound"]))))
                              (expect (= (get first-call "pid") (get second-call "pid")))
                              (expect (true? (get second-call "same")))))
                          (finally (ep/dispose-python-context! worker))))))))

(defn- shared-bound-py
  "An extension that imports `shared_helper_bound` from `shared`, a directory outside its snapshot."
  [shared]
  (str
    "import os
import sys
sys.path.insert(0, "
    (pr-str (str shared))
    ")
from blockether import vis
import shared_helper_bound

def probe():
    'Tell whether the shared helper uses the SDK module of this context.'
    return {'pid': os.getpid(), 'same': shared_helper_bound.vis is vis}

ext = vis.Extension(name='shared-bound', description='Shared helper fixture.', alias='shared_bound')
ext.tool(probe, activity=shared_helper_bound.activity())
"))

(defdescribe
  extension-shared-package-binding-test
  ;; vis-review report: vis-review and vis-lang-python both import vis_lang_interface in one session
  ;; worker. vis-lang-python then failed to open with "activity must be a vis.activity.Activity declaration",
  ;; because the shared package kept the SDK module of the context that imported it first.
  (it
    "imports a shared package again for a new session context in the same worker"
    (let [shared (temp-dir)]
      (spit
        (io/file shared "shared_helper_bound.py")
        "from blockether import vis\n\ndef activity():\n    return vis.activity.Activity(label='Probe', show_start=False)\n")
      (with-fresh-loaded
        {"extension.py" (shared-bound-py shared)}
        (fn [loaded _]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [worker (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                env {:python-context worker :session-id worker}
                probe (fn []
                        (binding [extension/*current-environment* env]
                          ((symbol-fn (registered "shared-bound") 'probe))))]

            (try (let [first-call (:result (probe))]
                   (expect (true? (get first-call "same")))
                   (swap! @#'pyx/session-contexts assoc-in
                     [[worker "shared-bound"] :source-context]
                     ::replaced)
                   (let [answer (probe)
                         second-call (:result answer)]

                     (expect (= (get first-call "pid") (get second-call "pid")) (pr-str answer))
                     (expect (true? (get second-call "same")))))
                 (finally (ep/dispose-python-context! worker)))))))))

(def ^:private reload-dialog-py
  "import os
from blockether import vis

def probe():
    'Return worker identity and admitted helper version.'
    import reload_helper_192
    return {'pid': os.getpid(), 'version': reload_helper_192.version}

def wait_probe(mode, timeout_ms):
    'Wait for synthetic input, then import admitted code and clean up.'
    answer = vis.hitl.ask('Reload lifecycle', {'name': 'token', 'type': 'password'}, timeout_ms=timeout_ms)
    if not answer:
        return {'reason': answer.reason}
    handle = answer['token']
    try:
        matched = answer.reveal('token') == 'synthetic-192'
        if mode == 'failure':
            raise ValueError('primary-192')
        result = probe()
        result['matched'] = matched
        return result
    finally:
        vis.secrets.forget(handle)

ext = vis.Extension(name='reload-lifecycle', description='Reload lifecycle fixture.', alias='reload_lifecycle')
ext.tool(probe)
ext.tool(wait_probe)
")

(defdescribe
  extension-reload-lifecycle-paths-test
  ;; #192: exercise real workers, dialog outcomes, lazy imports and secret cleanup.
  (doseq [mode [:submit :cancel :timeout :failure :teardown]]
    (it
      (str "drains the old session generation through " (name mode))
      (with-fresh-loaded
        {"extension.py" reload-dialog-py "reload_helper_192/__init__.py" "version = 1\n"}
         (fn [loaded {:keys [ext-dir store]}]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [a (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                b (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                invoke (fn [ctx sym & args]
                          (binding [extension/*current-environment* {:db-info store
                                                                     :python-context ctx
                                                                     :session-id ctx}]
                           (apply (symbol-fn (registered "reload-lifecycle") sym) args)))
                b-before (:result (invoke b 'probe))
                pending (promise)
                proceed (promise)
                answer (answer-pending! "Reload lifecycle"
                                        (fn [id]
                                          (deliver pending id)
                                          (deref proceed 15000 nil)
                                          (case mode
                                            :cancel
                                            (human-input/cancel! id)

                                            (:timeout :teardown)
                                            nil

                                            (human-input/submit! id {"token" "synthetic-192"}))))
                running (future
                          (invoke a 'wait_probe (name mode) (if (= mode :timeout) 3000 20000)))
                secret-count (count @@#'human-input/secrets)]

            (try (expect (string? (deref pending 10000 nil)))
                 (let [old-ctx (:context (get @@#'pyx/session-contexts [a "reload-lifecycle"]))
                       snapshot (get-in @@#'pyx/context-lifecycle [old-ctx :snapshot])]

                   (write-ext! ext-dir "reload_helper_192/__init__.py" "version = 2\n")
                   (binding [extension/*current-environment* {:python-context
                                                              (if (= mode :submit) a b)}]
                     (expect (= 0
                                (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})))))
                   (let [b-after (:result (invoke b 'probe))]
                     (expect (= 2 (get b-after "version")))
                     ;; #475: the idle worker of b ran the old code, so the reload restarted it.
                     (expect (not= (get b-before "pid") (get b-after "pid"))))
                   (expect (.isDirectory (io/file snapshot)))
                   (expect (contains? @@#'pyx/live-contexts old-ctx))
                   (when (= mode :teardown) (pyx/close-session-contexts! a))
                   (deliver proceed true)
                   (deref answer 10000 ::timeout)
                   (let [result (deref running 10000 ::timeout)]
                     (case mode
                       :submit
                        (do (expect (= 1 (get-in result [:result "version"])) (pr-str result))
                           (expect (true? (get-in result [:result "matched"])))
                           (expect (not= (get b-before "pid") (get-in result [:result "pid"]))))

                       :cancel
                       (expect (= "cancelled" (get-in result [:result "reason"])))

                       :timeout
                       (expect (= "timeout" (get-in result [:result "reason"])))

                       :teardown
                       (expect (str/includes? (pr-str result) "session lifecycle cancellation"))

                       :failure
                       (expect (str/includes? (pr-str result) "primary-192"))))
                   (loop [attempt 0]
                     (when (and (seq (human-input/pending-requests)) (< attempt 100))
                       (Thread/sleep 10)
                       (recur (inc attempt))))
                   (expect (empty? (human-input/pending-requests)))
                   (expect (= secret-count (count @@#'human-input/secrets)))
                   (when-not (= mode :teardown)
                     (expect (= 2 (get-in (invoke a 'probe) [:result "version"]))))
                   (expect (not (contains? @@#'pyx/live-contexts old-ctx)))
                   (expect (not (.exists (io/file snapshot)))))
                 (finally (deliver proceed true)
                          (ep/dispose-python-context! a)
                          (ep/dispose-python-context! b)
                          (future-cancel running)))))))))

(defn- lock-holder-py
  "An extension whose import starts a job that holds a lock on `lock-path` and never stops."
  [version lock-path]
  (str
    "import fcntl, os, threading
from blockether import vis

VERSION = "
    version
    "
_lock = open("
    (pr-str lock-path)
    ", 'a')
try:
    fcntl.flock(_lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
    _held = True
except OSError:
    _held = False
threading.Thread(target=lambda lock=_lock: threading.Event().wait(), daemon=True).start()

def probe() -> dict:
    'Report the generation that answers and whether it holds the lock.'
    return {'version': VERSION, 'held': _held}

ext = vis.Extension(name='lock-holder', description='Lock holder fixture.', alias='lock_holder')
ext.tool(probe)
"))

(defdescribe
  extension-reload-ends-background-work-test
  ;; #475: a job of replaced code kept its lock in the shared worker and in the
  ;; worker of the session, so the new code could never take it.
  (it "releases the lock of the replaced code to the code that a reload loads"
      (let [lock-path (str (java.nio.file.Files/createTempFile
                             "vis-475-"
                             ".lock"
                             (make-array java.nio.file.attribute.FileAttribute 0)))]
        (with-fresh-loaded
          {"extension.py" (lock-holder-py 1 lock-path)}
          (fn [loaded {:keys [ext-dir]}]
            (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
            (let [a (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                  probe (fn []
                          (binding [extension/*current-environment* {:python-context a
                                                                     :session-id a}]
                            (:result ((symbol-fn (registered "lock-holder") 'probe)))))
                  reload! (fn [version]
                            (write-ext! ext-dir "extension.py" (lock-holder-py version lock-path))
                            (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})))]

              (try
                ;; The registration in the shared worker took the lock first.
                (expect (= {"version" 1 "held" false} (probe)))
                (expect (= 0 (reload! 2)))
                (expect (= {"version" 2 "held" true} (probe)))
                ;; Now the worker of the session holds the lock.
                (expect (= 0 (reload! 3)))
                (expect (= {"version" 3 "held" true} (probe)))
                (finally (ep/dispose-python-context! a) (io/delete-file lock-path true)))))))))

(defn- board-py
  "An extension that opens the keyed app `board`. With `reopens?`, the app has the
   `on_reload` hook. `version` changes the source, so a reload replaces the extension."
  [version reopens?]
  (str
    "from blockether import vis

VERSION = "
    version
    "

def reopen(app):
    if app['key'] == 'board':
        _open()

def _open():
    vis.View.attach(vis.ui.app('Board', vis.ui.thread('general'), key='board'),
               on_event=lambda event: None"
    (when reopens? ", on_reload=reopen")
    ")

def open_board() -> str:
    'Open the board of this session.'
    _open()
    return 'open'

ext = vis.Extension(name='board', description='Board fixture.', alias='board')
ext.tool(open_board)
"))

(defdescribe
  extension-reload-reopens-app-test
  ;; User report 2026-11-14: after `/reload`, the Review app stayed disconnected until
  ;; the next block or `/review`.
  (doseq [reopens? [true false]]
    (it
      (if reopens?
        "runs the on_reload hook of an app after a reload, and the app has an owner again"
        "leaves an app without the on_reload hook disconnected after a reload")
      (with-fresh-loaded
        {"extension.py" (board-py 1 reopens?)}
        (fn [loaded {:keys [ext-dir store]}]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [root (.getCanonicalPath ^java.io.File (temp-dir))
                ws (ps/db-workspace-insert! store {:repo-id "board" :root root})
                sid (ps/db-store-session! store
                                          {:channel :tui :workspace-id (:id ws) :title "board"})
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                env {:python-context ctx
                     :db-info store
                     :session-id sid
                     :channel :tui
                     :extensions (atom [(registered "board")])
                     :active-extensions (atom [])
                     :workspace-atom (atom ws)}
                entry #(get @@#'human-input/pending %)
                until (fn [done?]
                        (loop [attempt 0]
                          (or (done?)
                              (when (< attempt 300) (Thread/sleep 100) (recur (inc attempt))))))]

            (try (with-redefs-fn {(requiring-resolve
                                    'com.blockether.vis.internal.view.sink/views-dir)
                                  (constantly (io/file root "views"))
                                  #'loop-env/cache (atom {(loop-env/cache-key sid) {:environment
                                                                                    env}})}
                   #(let [opened
                          (binding [extension/*current-environment* env]
                            ((symbol-fn (registered "board") 'open_board))) view-id
                          (:id (first (human-input/session-apps (str sid)))) owner
                          (:owner-context (entry view-id)) stale?
                          (fn []
                            (true? (:is-stale (human-input/app-view (str sid) view-id))))]
                      (try (expect (:success? opened) (pr-str opened))
                           (expect (some? owner))
                           (write-ext! ext-dir "extension.py" (board-py 2 reopens?))
                           (binding [extension/*current-environment* env]
                             (expect (= 0
                                        (:failed (pyx/reload-python-extensions!
                                                   {:dirs [(str ext-dir)]})))))
                           (if reopens?
                             (do (expect (until (fn []
                                                  (let [now (:owner-context (entry view-id))]
                                                    (and now (not (identical? owner now))))))
                                         "the reloaded extension owns the app")
                                 (expect (not (stale?))))
                             (do (expect (until stale?) "the reload disconnected the app")
                                 ;; A hook would open the app again in this time.
                                 (Thread/sleep 2000)
                                 (expect (stale?))))
                           (finally (when view-id (human-input/close-live! view-id))))))
                 (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  restart-connect-app-test
  ;; User report 2026-11-21: after a gateway restart, the Review app stayed disconnected
  ;; until the next block or `/review`. A person who opens the app now connects it.
  (doseq [reopens? [true false]]
    (it
      (if reopens?
        "connects an app with the on_reload hook again after a restart, when a person opens it"
        "keeps an app without the on_reload hook disconnected after a restart")
      (with-fresh-loaded
        {"extension.py" (board-py 1 reopens?)}
        (fn [loaded {:keys [store]}]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [root (.getCanonicalPath ^java.io.File (temp-dir))
                ws (ps/db-workspace-insert! store {:repo-id "board" :root root})
                sid (ps/db-store-session! store
                                          {:channel :tui :workspace-id (:id ws) :title "board"})
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                env {:python-context ctx
                     :db-info store
                     :session-id sid
                     :channel :tui
                     :extensions (atom [(registered "board")])
                     :active-extensions (atom [])
                     :workspace-atom (atom ws)}
                pending @#'human-input/pending]

            (try (with-redefs-fn {(requiring-resolve
                                    'com.blockether.vis.internal.view.sink/views-dir)
                                  (constantly (io/file root "views"))
                                  #'loop-env/cache (atom {(loop-env/cache-key sid) {:environment
                                                                                    env}})}
                   #(let [opened
                          (binding [extension/*current-environment* env]
                            ((symbol-fn (registered "board") 'open_board))) view-id
                          (:id (first (human-input/session-apps (str sid)))) picture
                          (fn []
                            (human-input/app-view (str sid) view-id))]
                      (try (expect (:success? opened) (pr-str opened))
                           ;; A restart: the gateway holds no owner and reads the record back.
                           (swap! pending dissoc view-id)
                           (expect (true? (:is-stale (picture))))
                           (expect (= reopens? (true? (:is-reconnectable (picture)))))
                           (let [outcome (human-input/action! view-id {:action "connect"})]
                             (if reopens?
                               (do (expect (:is-accepted outcome) (pr-str outcome))
                                   (expect (some? (:owner-context (get @pending view-id))))
                                   (expect (nil? (:is-stale (picture))))
                                   (expect (nil? (:is-reconnectable (picture)))))
                               (do (expect (= {:is-accepted false :reason "disconnected"}
                                              (select-keys outcome [:is-accepted :reason])))
                                   (expect (true? (:is-stale (picture)))))))
                           (finally (when view-id (human-input/close-live! view-id))))))
                 (finally (ep/dispose-python-context! ctx)))))))))

(def ^:private declared-board-py
  "An extension that declares the session app `board` and opens it as the keyed app
   `board-1`."
  "from blockether import vis

def reopen(app):
    _open()

def _open():
    vis.View.attach(vis.ui.app('Board', vis.ui.thread('general'), key='board-1'),
               on_event=lambda event: None, on_reload=reopen)

def open_board(app):
    _open()

ext = vis.Extension(name='board', description='Board fixture.')
ext.app(placement='session', key='board', title='Board', icon='review')(open_board)
")

(def ^:private leader-board-py
  "The extension of `declared-board-py`, with its app only in leader sessions."
  (str/replace declared-board-py "icon='review')" "icon='review', roles=('leader',))"))

(def ^:private global-board-py
  "An extension that declares the global app `board` and opens it as the global app
   `board-1`."
  "from blockether import vis

def reopen(app):
    _open()

def _open():
    vis.View.attach(vis.ui.app('Board', vis.ui.thread('general'), key='board-1', scope='global'),
               on_event=lambda event: None, on_reload=reopen)

def open_board(app):
    _open()

ext = vis.Extension(name='board', description='Board fixture.')
ext.app(placement='global', key='board', title='Board', icon='review')(open_board)
")

(defdescribe
  declared-global-app-test
  ;; User request 2026-11-23: the Board must be a global app beside Search and
  ;; Settings, not an app of each session. An extension now declares a global app.
  (it
    "lists a declared global app before it opens, and opens it outside each session"
    (with-fresh-loaded
      {"extension.py" global-board-py}
      (fn [loaded _]
        (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
        (let [root (.getCanonicalPath ^java.io.File (temp-dir))]
          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (io/file root "views"))
                           #'pyx/ensure-python-extensions-loaded! (constantly nil)}
            #(let [[declared :as listed] (human-input/global-apps)
                   view-id (:id declared)]
               (try (expect (= [{:title "Board"
                                 :icon "review"
                                 :scope "global"
                                 :is-stale true
                                 :is-reconnectable true}]
                               (mapv (fn [app]
                                       (select-keys app
                                                    [:title :icon :scope :is-stale
                                                     :is-reconnectable]))
                                     listed))
                            (pr-str listed))
                    (expect (nil? (:session-id declared)))
                    (expect (= "Board" (:title (human-input/app-view nil view-id))))
                    (let [outcome (human-input/action! view-id {:action "connect"})
                          [opened :as after] (human-input/global-apps)]
                      (expect (:is-accepted outcome) (pr-str outcome))
                      (expect (= 1 (count after)) (pr-str after))
                      (expect (= {:id view-id :key "board-1" :scope "global"}
                                 (select-keys opened [:id :key :scope])))
                      (expect (nil? (:is-stale opened))))
                    (finally (when view-id (human-input/close-live! view-id)))))))))))

(def ^:private where-py
  "A global extension whose global app and tool write the PID of their process to
   the file `NOTES`, one `name pid` line each."
  "import os
import threading
from blockether import vis

def _note(name):
    with open(NOTES, 'a', encoding='utf-8') as stream:
        stream.write(f'{name} {os.getpid()}\\n')

def reopen(app):
    _open()

def _open():
    _note('open')
    def listen():
        try:
            with vis.events.subscribe('where.#', scope='global') as signals:
                for signal in signals:
                    _note('heard-' + signal.topic)
                    break
        except Exception as error:
            _note('error-' + repr(error))
    threading.Thread(target=listen, daemon=True).start()
    vis.View.attach(vis.ui.app('Where', vis.ui.button('go', 'Go'), key='where-1', scope='global'),
               on_event=lambda event: _note('event'), on_reload=reopen)

def open_where(app):
    _open()

def where():
    'Note the process of this tool.'
    _note('tool')
    return vis.events.publish('where.tool', {'pid': os.getpid()}, scope='global')

ext = vis.Extension(name='where', description='Process probe.', alias='where')
ext.tool(where)
ext.app(placement='global', key='where', title='Where', icon='review')(open_where)
")

(defdescribe
  global-app-process-test
  ;; User request 2026-11-24: check that a global app runs once, in the shared
  ;; worker, that the tools of the same extension run in each session's worker,
  ;; and that a tool tells the app about a change by push, not by a poll.
  (it
    "runs a global app in the shared worker, its tools in the session worker, and sends events between them"
    (let [notes (io/file (temp-dir) "where.txt")]
      (with-fresh-loaded
           {"extension.py" (str/replace where-py "NOTES" (json-text (.getCanonicalPath notes)))}
           (fn [loaded {:keys [store]}]
             (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
             (let [root (.getCanonicalPath ^java.io.File (temp-dir))
                   ext (registered "where")
                   ws (ps/db-workspace-insert! store {:repo-id "where" :root root})
                   ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                   env {:python-context ctx
                        :db-info store
                        :session-id (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "where"})
                        :cwd root
                        :extensions (atom [ext])
                        :active-extensions (atom [ext])
                        :workspace-atom (atom ws)}
                   lines #(when (.exists notes) (str/split-lines (slurp notes)))
                   pids (fn [name] (into #{} (keep (fn [line] (let [[n pid] (str/split line #" ")] (when (= name n) (parse-long pid))))) (lines)))
                    listening (promise)
                    subscribe! bus/subscribe!]
               (try
                 (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                                  (constantly (io/file root "views"))
                                   #'pyx/ensure-python-extensions-loaded! (constantly nil)
                                   #'bus/subscribe! (fn [caller pattern listener]
                                                      (let [id (subscribe! caller pattern listener)]
                                                        (when (= pattern "where.#") (deliver listening true))
                                                        id))}
                   (fn []
                     (let [view-id (:id (first (human-input/global-apps)))]
                       (try
                          (let [result (human-input/action! view-id {:action "connect"})]
                            (expect (:is-accepted result) (pr-str result)))
                          (expect (true? (deref listening 5000 false)) (pr-str (lines)))
                         (expect (:is-accepted (human-input/action! view-id {:action "activate" :node-id "go"})))
                         (loop-env/sync-active-extension-symbols! env [ext])
                          (let [result (with-sdk-gateway store
                                         #(#'direct-exec/run-python-code ctx "print(await where())" :env env))]
                           (expect (nil? (:error result)) (pr-str result))
                           ;; One subscriber: the global app in the shared worker.
                           (expect (= "1" (str/trim (str (:stdout result)))) (pr-str result)))
                         (loop [attempt 0]
                           (when (and (or (empty? (pids "event")) (empty? (pids "heard-where.tool")))
                                      (< attempt 100))
                             (Thread/sleep 100)
                             (recur (inc attempt))))
                         (let [shared (worker/worker-pid worker/shared-key)
                               session-worker (worker/worker-pid (worker/extension-worker-key ctx))]
                           (expect (some? shared))
                           (expect (= #{shared} (pids "open")) (pr-str (lines)))
                           (expect (= #{shared} (pids "event")) (pr-str (lines)))
                           (expect (= #{session-worker} (pids "tool")) (pr-str (lines)))
                           ;; The event of the session tool reaches the global app without a poll.
                           (expect (= #{shared} (pids "heard-where.tool")) (pr-str (lines)))
                           (expect (not= shared session-worker)))
                         (finally (when view-id (human-input/close-live! view-id)))))))
                 (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  declared-session-app-test
  ;; User request 2026-11-22: a session with no block had no Review app, so only
  ;; `/review` opened it. An extension now declares the app, and each session lists it.
  (it
    "lists a declared app before the extension runs, and opens it under the same id"
    (with-fresh-loaded
      {"extension.py" declared-board-py}
      (fn [loaded {:keys [store]}]
        (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
        (let [root
              (.getCanonicalPath ^java.io.File (temp-dir))

              ws
              (ps/db-workspace-insert! store {:repo-id "board" :root root})

              sid
              (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "board"})

              ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              env
              {:python-context ctx
               :db-info store
               :session-id sid
               :channel :tui
               :extensions (atom [(registered "board")])
               :active-extensions (atom [])
               :workspace-atom (atom ws)}

              pending
              @#'human-input/pending]

          (try
            (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                             (constantly (io/file root "views"))
                             #'loop-env/cache (atom {(loop-env/cache-key sid) {:environment env}})}
              #(let [[declared :as listed] (human-input/session-apps (str sid)) view-id
                     (:id declared)] (try (expect (= 1 (count listed)) (pr-str listed))
                                          (expect (= {:title "Board"
                                                      :icon "review"
                                                      :is-stale true
                                                      :is-reconnectable true}
                                                     (select-keys declared
                                                                  [:title :icon :is-stale
                                                                   :is-reconnectable])))
                                          (expect (nil? (get @pending view-id)))
                                          (expect (= listed (human-input/session-apps (str sid))))
                                          (expect (= {:is-accepted false :reason "disconnected"}
                                                     (select-keys (human-input/action!
                                                                    view-id
                                                                    {:action "interrupt"})
                                                                  [:is-accepted :reason])))
                                          (let [outcome
                                                (human-input/action! view-id {:action "connect"})

                                                [opened :as after]
                                                (human-input/session-apps (str sid))]

                                            (expect (:is-accepted outcome) (pr-str outcome))
                                            (expect (some? (:owner-context (get @pending view-id))))
                                            (expect (= 1 (count after)) (pr-str after))
                                            (expect (= {:id view-id :key "board-1" :title "Board"}
                                                       (select-keys opened [:id :key :title])))
                                            (expect (nil? (:is-stale opened))))
                                          (finally (when (get @pending view-id)
                                                     (human-input/close-live! view-id))))))
            (finally (ep/dispose-python-context! ctx)))))))
  (it
    "lists the declared app of a session without an environment, and starts nothing"
    (with-fresh-loaded
      {"extension.py" declared-board-py}
      (fn [loaded {:keys [store]}]
        (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
        (let [root
              (.getCanonicalPath ^java.io.File (temp-dir))

              ws
              (ps/db-workspace-insert! store {:repo-id "board" :root root})

              sid
              (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "board"})

              cache
              (atom {})]

          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (io/file root "views"))
                           #'loop-env/cache cache
                           #'ps/db-shared-connection! (constantly store)}
            #(let [listed (human-input/session-apps (str sid))] (expect
                                                                  (= [{:title "Board"
                                                                       :key "board"
                                                                       :is-reconnectable true}]
                                                                     (mapv (fn [app]
                                                                             (select-keys
                                                                               app
                                                                               [:title :key
                                                                                :is-reconnectable]))
                                                                           listed))
                                                                  (pr-str listed))
               ;; A restart: a pane that stayed open asks for the app by its id first.
               (reset! @#'human-input/declared-apps {}) (expect (= "Board"
                                                                   (:title (human-input/app-view
                                                                             (str sid)
                                                                             (:id (first
                                                                                    listed))))))
               (expect (empty? @cache)) (expect (empty? (human-input/session-apps
                                                          (str (random-uuid)))))))))))
  (it
    "lists an app for leaders in a leader session and not in its subagent"
    ;; User request: a subagent session listed the Review app of its leader.
    (with-fresh-loaded
      {"extension.py" leader-board-py}
      (fn [loaded {:keys [store]}]
        (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
        (let [root
              (.getCanonicalPath ^java.io.File (temp-dir))

              ws
              (ps/db-workspace-insert! store {:repo-id "board" :root root})

              sid
              (ps/db-store-session! store {:channel :tui :workspace-id (:id ws) :title "board"})

              turn
              (ps/db-store-session-turn!
                store
                {:parent-session-id sid :user-request "Leader task" :status :running})

              child
              (db-test/fork-session-at-turn! store
                                             sid
                                             {:through-turn-id turn
                                              :agent {:parent_id (str sid)
                                                      :leader_id (str sid)
                                                      :team_id (str turn)
                                                      :task "Change a file"
                                                      :iteration_budget 4
                                                      :spawn_key (str turn)
                                                      :spawn_fingerprint "fixture"
                                                      :checkpoint [{:role :user :content "Task"}]}})

              listed
              #(human-input/session-apps (str %))]

          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (io/file root "views"))
                           #'loop-env/cache (atom {})
                           #'ps/db-shared-connection! (constantly store)}
            #(do (expect (= ["Board"] (mapv :title (listed sid))))
                 (expect (not-any? :roles (listed sid)))
                 (expect (= [] (listed child))))))))))

(def ^:private stale-ctx-py
  "from blockether import vis

def _ctx(env):
    import stale_helper
    return {\"session_env\": {\"stale\": {\"version\": stale_helper.version}}}

ext = vis.Extension(name='stale-ctx', description='Stale ctx fixture.', ctx=_ctx)
")

(defdescribe
  extension-stale-callable-after-reload-test
  ;; A session kept hooks from before a reload and every call failed with
  ;; "registration was replaced" (7363 warnings in one gateway log).
  (it "routes a hook from before a reload to the registration that replaced it"
      (with-fresh-loaded
        {"extension.py" stale-ctx-py "stale_helper/__init__.py" "version = 1\n"}
        (fn [loaded {:keys [ext-dir]}]
          (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
          (let [ctx
                (:python-context (ep/create-python-context {} nil {:worker? true} nil))

                stale
                (:ext/ctx-fn (registered "stale-ctx"))

                version
                (fn []
                  (binding [extension/*current-environment* {:python-context ctx :session-id ctx}]
                    (get-in (stale {}) ["session_env" "stale" "version"])))]

            (try (expect (= 1 (version)))
                 (write-ext! ext-dir "stale_helper/__init__.py" "version = 2\n")
                 (expect (= 0 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
                 (expect (= 2 (version)))
                 (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  callable-site-identity-test
  ;; #415: a session ran the registry callable at the old position in a reloaded
  ;; registration. A callable keeps its identity when elements move around it.
  (let [unseal
        #(#'pyx/unseal nil @#'pyx/registration-site %)

        site
        #(get (meta %) ::pyx/callable-site)

        target
        (fn [source-ctx f local-ctx registration]
          (#'pyx/session-callable
           "x"
           source-ctx
           (site f)
           {:source-context local-ctx :callables (#'pyx/registration-callables registration)}))

        refusal
        (fn [local-ctx f registration]
          (try (target :old f local-ctx registration)
               nil
               (catch clojure.lang.ExceptionInfo e (ex-data e))))

        sym
        (fn [sym-name cid & {:as more}]
          (merge {"marker" "symbol" "name" sym-name "doc" "Tool." "fn" {"__vis_callable__" cid}}
                 more))

        hook
        (fn [cid]
          {"marker" "op_hook" "ops" ["write"] "phase" "before" "fn" {"__vis_callable__" cid}})

        v1
        (unseal {"name" "x" "symbols" [(sym "local_status" 1) (sym "push_branch" 2)]})

        v2
        (unseal {"name" "x"
                 "symbols" [(sym "prepare_branch" 1) (sym "local_status" 2) (sym "push_branch" 3)]})

        stale
        (get-in v1 ["symbols" 0 "fn"])]

    (it "keeps the identity and declaration of a callable when another one goes before it"
        (let [moved (get-in v2 ["symbols" 1 "fn"])]
          (expect (= ["symbols" 0 "fn"] (:path (site stale))))
          (expect (= ["symbols" 1 "fn"] (:path (site moved))))
          (expect (= (dissoc (site stale) :path) (dissoc (site moved) :path)))))
    (it "selects by identity in the same generation, also for another declaration"
        ;; A session evaluates the registration in its own environment. So its layout
        ;; and its docs can differ from the registration in the registry.
        (let [session
              (unseal {"name" "x"
                       "symbols" [(sym "local_status" 1 "doc" "Session.") (sym "push_branch" 2)]})

              moved
              (unseal {"name" "x"
                       "symbols" [(sym "prepare_branch" 1) (sym "local_status" 2 "doc" "Session.")
                                  (sym "push_branch" 3)]})]

          (expect (identical? (get-in session ["symbols" 0 "fn"]) (target :old stale :old session)))
          (expect (identical? (get-in moved ["symbols" 1 "fn"]) (target :old stale :old moved)))
          (expect (= :removed
                     (:reason (refusal :old
                                       stale
                                       (unseal {"name" "x" "symbols" [(sym "push_branch" 1)]})))))))
    (it "refuses a callable that a reload changed or removed, before guest code runs"
        (expect (= {:type ::pyx/callable-refused :extension "x" :reason :changed}
                   (refusal :new
                            stale
                            (unseal {"name" "x" "symbols" [(sym "local_status" 1 "doc" "New.")]}))))
        (expect (= {:type ::pyx/callable-refused :extension "x" :reason :removed}
                   (refusal :new stale (unseal {"name" "x" "symbols" [(sym "push_branch" 1)]})))))
    (it "selects a twin by its ordinal, after a reload only while the count of twins stays"
        ;; One registration can give a session another count of twins in its environment.
        (let [old
              (get-in (unseal {"op_hooks" [(hook 1) (hook 2)]}) ["op_hooks" 1 "fn"])

              same
              (unseal {"op_hooks" [(hook 3) (hook 4)]})

              more
              (unseal {"op_hooks" [(hook 3) (hook 4) (hook 5)]})]

          (expect (identical? (get-in same ["op_hooks" 1 "fn"]) (target :old old :new same)))
          (expect (identical? (get-in more ["op_hooks" 1 "fn"]) (target :old old :old more)))
          (expect (= :removed (:reason (refusal :new old more))))))
    (it "gives a changed element without a name another identity, so a reload removes it"
        ;; The label of a hook is its whole shape, so a changed hook gives :removed,
        ;; not :changed.
        (expect (= :removed
                   (:reason (refusal :new
                                     (get-in (unseal {"op_hooks" [(hook 1)]}) ["op_hooks" 0 "fn"])
                                     (unseal {"op_hooks" [(assoc (hook 2) "ops" ["read"])]}))))))
    (it "gives a callable from a call result no site, so it runs in its own context"
        (expect (nil? (site (#'pyx/unseal nil {"__vis_callable__" 7}))))
        (expect (nil? (site (first (#'pyx/unseal nil [{"__vis_callable__" 7}]))))))))

(def ^:private reload-dispatch-tools
  ;; #415: the tools of the reload fixture as [name definition].
  {:local-status
   ["local_status"
    "def local_status():\n    \"\"\"Report the local status.\"\"\"\n    return \"status 1\"\n"]
   :local-status-2
   ["local_status"
    "def local_status():\n    \"\"\"Report the local status.\"\"\"\n    return \"status 2\"\n"]
   :local-status-param
   ["local_status"
    "def local_status(repo_dir: str = \".\"):\n    \"\"\"Report the local status.\"\"\"\n    return \"status 3\"\n"]
   :prepare-branch
   ["prepare_branch"
    "def prepare_branch():\n    \"\"\"Commit and push a branch.\"\"\"\n    return \"mutated\"\n"]
   :push-branch ["push_branch"
                 "def push_branch():\n    \"\"\"Push a branch.\"\"\"\n    return \"pushed\"\n"]})

(defn- reload-dispatch-py
  "Source of the #415 reload fixture with `tools` in this order."
  [& tools]
  (let [tools (map reload-dispatch-tools tools)]
    (str "from blockether import vis\n\n\n"
         (str/join "\n\n" (map second tools))
         "\n\next = vis.Extension(name=\"reload-dispatch\","
         " description=\"Reload dispatch fixture.\", alias=\"reload_dispatch\")\n"
         (apply str (map #(str "ext.tool(" (first %)
                               ", activity=vis.activity.Activity(label=\"Run a fixture tool\", show_start=False))\n")
                         tools)))))

(defn- call-after-reload
  "Call `local_status` of fixture `before` in a session, then reload fixture `after`
   and call that binding again. Answer both results (#415)."
  [before after]
  (with-fresh-loaded
    {"extension.py" before}
    (fn [loaded {:keys [ext-dir]}]
      (expect (= 0 (:failed loaded)) (pr-str (pyx/load-failures)))
      (let [ctx
            (:python-context (ep/create-python-context {} nil {:worker? true} nil))

            stale
            (symbol-fn (registered "reload-dispatch") 'local_status)

            call
            #(binding [extension/*current-environment* {:python-context ctx :session-id ctx}]
               (stale))]

        (try (let [first-result (call)]
               (write-ext! ext-dir "extension.py" after)
               (expect (= 0 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
               [first-result (call)])
             (finally (ep/dispose-python-context! ctx)))))))

(defdescribe
  extension-reload-dispatch-test
  ;; #415: a reload inserted a tool before `local_status`. The binding of a session
  ;; from before the reload then ran the inserted tool, a commit and push.
  (it "runs the same tool when a reload inserts another tool before it"
      (let [[before after] (call-after-reload
                             (reload-dispatch-py :local-status :push-branch)
                             (reload-dispatch-py :prepare-branch :local-status-2 :push-branch))]
        (expect (= "status 1" (:result before)) (pr-str before))
        (expect (= "status 2" (:result after)) (pr-str after))))
  (it "refuses a tool whose declaration a reload changed, and does not heal it"
      (let [[_ after] (call-after-reload
                        (reload-dispatch-py :local-status :push-branch)
                        (reload-dispatch-py :prepare-branch :local-status-param :push-branch))]
        (expect (nil? (:result after)) (pr-str after))
        (expect (str/includes? (pr-str after) "changed this callable in a reload") (pr-str after))))
  (it "refuses a tool that a reload removed"
      (let [[_ after] (call-after-reload (reload-dispatch-py :local-status :push-branch)
                                         (reload-dispatch-py :prepare-branch :push-branch))]
        (expect (nil? (:result after)) (pr-str after))
        (expect (str/includes? (pr-str after) "has no matching callable") (pr-str after)))))

(defdescribe
  python-human-input-test
  (it
    "vis.hitl.ask pauses the extension, then returns typed values with the password kept opaque"
    (with-loaded
      {"asker.py" asker-py}
      (fn [_ _]
        (let [ask-key
              (symbol-fn (registered "asker") 'ask_key)

              drawn
              (atom nil)

              answered
              (answer-pending! "Deploy"
                               (fn [id]
                                 (reset! drawn (human-input/pending-request id))
                                 (human-input/submit! id {"env" "prod" "token" "hunter2"})))

              result
              (:result (binding [extension/*current-environment* {:session-id "sess-ask"}]
                         (ask-key)))]

          (expect (= {:is-accepted true} @answered))
          ;; The snake_case string spec a Python extension writes is
          ;; exactly what the dialog draws — name, label, description.
          (let [[env] (:nodes @drawn)]
            (expect (= "env" (:name env)))
            (expect (= "Target" (:label env)))
            (expect (= "Where this deploy lands." (:description env)))
            (expect (true? (:is-required env))))
          (expect (= {"ok" true
                      "reason" "submitted"
                      "env" "prod"
                      "dry" true
                      "is_handle" true
                      "token" "hunter2"
                      "forgotten" true}
                     result))
          (expect (empty? (human-input/pending-requests)))))))
  (it
    "runs a Python validator on confirmation only, refusing with its own message"
    (with-loaded
      {"asker.py" asker-py}
      (fn [_ _]
        (let [ask-validated
              (symbol-fn (registered "asker") 'ask_validated)

              drawn
              (atom nil)

              refused
              (atom nil)

              answered
              (answer-pending!
                "Sign up"
                (fn [id]
                  (reset! drawn (human-input/pending-request id))
                  ;; Both fields agree, so only the one-argument
                  ;; validator refuses this answer.
                  (reset! refused (human-input/submit! id {"email" "nope" "again" "nope"}))
                  (human-input/submit! id {"email" "a@b.c" "again" "a@b.c"})))

              result
              (:result (binding [extension/*current-environment* {:session-id "sess-ask"}]
                         (ask-validated)))]

          ;; The validator is a Python callable, invoked by the engine from the
          ;; submitting thread while `vis.hitl.ask` parks the extension's own thread
          ;; inside the host call — CPython releases the GIL for it.
          (expect (= {:is-accepted false :errors {"email" "must be an email address"}} @refused))
          ;; A refusal keeps the request open, so the next confirmation answers it.
          (expect (= {:is-accepted true} @answered))
          ;; And the function itself never reaches a channel.
          (expect (every? #(not (contains? % :validate)) (:nodes @drawn)))
          (expect (= {"ok" true "email" "a@b.c"} result))
          (expect (empty? (human-input/pending-requests)))))))
  (it
    "validates an async SDK form before it completes"
    (with-loaded
      {"async_asker.py"
       (str "from blockether.vis import Extension, aio\n"
            "ext = Extension('async-asker', alias='async_asker', description='Ask a person')\n"
            "@ext.tool\n"
            "async def ask_code():\n"
            "    \"Ask for a code.\"\n"
            "    def validate(value):\n"
            "        return None if value == 'valid' else 'Use the valid code'\n"
            "    field = {'type': 'plaintext', 'name': 'code', 'validate': validate}\n"
            "    answer = await aio.hitl.ask('Enter code', field, timeout=10)\n"
            "    return answer.values\n")}
      (fn [load-result _]
        (expect (= 1 (:loaded load-result)) (pr-str (pyx/load-failures)))
        (let [ask (symbol-fn (registered "async-asker") 'ask_code)
              refused (atom nil)
              answered (answer-pending! "Enter code"
                                        (fn [id]
                                          (reset! refused (human-input/submit! id {"code" "other"}))
                                          (human-input/submit! id {"code" "valid"})))
              result (binding [extension/*current-environment* {:session-id "async-ask-session"}]
                       (ask))]
          (expect (= {"code" "valid"} (:result result)) (pr-str result))
          (expect (= {:is-accepted false :errors {"code" "Use the valid code"}} @refused))
          (expect (= {:is-accepted true} @answered))))))
  ;; Regression, issue #104: `vis.hitl.ask` raised from an extension SYMBOL was
  ;; reported to reach nobody — no dialog on any channel and not one
  ;; `view.open` in the gateway journal — on the theory that a symbol
  ;; invoked from a `py3` block has no ambient session binding, so
  ;; the request had to name its session through an undocumented `session_id=`
  ;; kwarg. Called the way the sandbox actually binds it (`wrap-extension` over
  ;; the live session env) the ask names its session with no kwarg at all, on
  ;; BOTH channels — and the session id is the only thing the gateway bridge
  ;; needs to turn the request into a session event.
  (it
    "an extension symbol's vis.hitl.ask names its session on every channel it reaches"
    (with-loaded
      {"asker.py" asker-py}
      (fn [_ {:keys [store]}]
        (let [sid
              (db-test/store-session! store {:title "Human input"})

              seen
              (atom [])

              ask-key
              (get (extension/wrap-extension (registered "asker") {:session-id sid :db-info store})
                   'ask_key)]

          (channel-events/add-channel-event-listener! :tui ::issue-104 #(swap! seen conj [:tui %]))
          (channel-events/add-channel-event-listener! :app ::issue-104 #(swap! seen conj [:app %]))
          (try (let [answered (answer-pending!
                                "Deploy"
                                #(human-input/submit! % {"env" "prod" "token" "hunter2"}))]
                 (ask-key)
                 (expect (= {:is-accepted true} (deref answered 10000 ::never))))
               (let [opened (filterv #(= :view/open (:op (second %))) @seen)]
                 (expect (= [:tui :app] (mapv first opened)))
                 (expect (= [(str sid) (str sid)]
                            (mapv #(get-in (second %) [:view :session-id]) opened)))
                 ;; Issue #494: the person sees which tool asks, also when the
                 ;; call gives no source.
                 (expect (= ["ask_key" "ask_key"]
                            (mapv #(get-in (second %) [:view :source]) opened))))
               (finally (channel-events/remove-channel-event-listener! :tui ::issue-104)
                        (channel-events/remove-channel-event-listener! :app ::issue-104)))))))
  (it "a cancelled request returns a falsey answer instead of raising"
      (with-loaded {"asker.py" asker-py}
                   (fn [_ _]
                     (let [ask-cancelled
                           (symbol-fn (registered "asker") 'ask_cancelled)

                           answered
                           (answer-pending! "Confirm" #(human-input/cancel! % "dismissed"))

                           result
                           (:result (binding [extension/*current-environment* {:session-id
                                                                               "sess-ask"}]
                                      (ask-cancelled)))]

                       (expect (true? @answered))
                       (expect (= {"ok" false "reason" "dismissed" "values" {}} result))))))
  (it "refuses a camelCase field key instead of leaving the field optional"
      ;; A key the engine did not recognise used to be dropped in silence, so
      ;; `isRequired` opened a dialog whose mandatory field was optional. The
      ;; request must never open at all.
      (with-loaded {"asker.py" asker-py}
                   (fn [_ _]
                     (let [result (:result ((symbol-fn (registered "asker") 'ask_camel_case)))]
                       (expect (true? (get result "raised")))
                       (expect (some? (re-find #"is_required" (str (get result "message")))))
                       (expect (empty? (human-input/pending-requests))))))))

;; Hook callbacks run inside the caller's session env (issue #101)
(def ^:private hook-asker-py
  "
from blockether import vis

def hook_prompt(env):
    answer = vis.hitl.ask('HookAsk', {'name': 'go', 'type': 'checkbox'}, timeout_ms=20000)
    return 'hook:' + str(answer.reason)

ext = vis.Extension(name='hookasker', description='hookasker', alias='hk', prompt=hook_prompt)
")

(defdescribe python-hook-environment-test
             (it "a hook callback's vis.hitl.ask names the session the hook was invoked for"
                 ;; Regression, issue #101: a hook callback's `vis.hitl.ask` raised a
                 ;; session-less request that never reached the caller's session.
                 ;; Hook adapters (prompt/activation/ctx/slash/op) are HANDED the live env,
                 ;; but used to drop it: the Python callable ran with no
                 ;; `extension/*current-environment*`, so `vis.hitl.ask` raised a session-less
                 ;; request that the gateway bridge discards and `vis.shells.start` refused to run
                 ;; at all. The env has to reach the callable.
                 (with-loaded {"hookasker.py" hook-asker-py}
                              (fn [_ _]
                                (let [prompt-fn
                                      (:ext/prompt-fn (registered "hookasker"))

                                      drawn
                                      (atom nil)

                                      _
                                      (answer-pending! "HookAsk"
                                                       (fn [id]
                                                         (reset! drawn (human-input/pending-request
                                                                         id))
                                                         (human-input/submit! id {"go" true})))

                                      result
                                      (prompt-fn {:session-id "sess-hook"})]

                                  (expect (= "hook:submitted" result))
                                  (expect (= "sess-hook" (:session-id @drawn)))
                                  (expect (empty? (human-input/pending-requests))))))))

;; Op hooks may ask the person, directly or through a tool they call
(def ^:private interactive-hook-py
  "from blockether import vis

def before(call):
    answer = vis.hitl.ask('HookGate', {'name': 'go', 'type': 'checkbox'}, timeout_ms=20000)
    if not answer.values.get('go'):
        return vis.hooks.block('declined by hook')
    if not vis.tools.confirm()['ok']:
        return vis.hooks.block('declined by tool')
    return vis.hooks.env({'ASKED': 'yes'})

ext = vis.Extension(name='ia-hook', description='Ask before one tool.')
ext.hook(when='before', op=['envtool/start'])(before)
")

(def ^:private interactive-tool-py
  "from blockether import vis

def confirm() -> dict:
    'Ask for confirmation.'
    answer = vis.hitl.ask('ToolGate', {'name': 'yes', 'type': 'checkbox'}, timeout_ms=20000)
    return {'ok': bool(answer.values.get('yes'))}

ext = vis.Extension(name='asker', description='Confirmation fixture.', alias='asker')
ext.tool(confirm, activity=vis.activity.Activity(label='Confirm', show_start=False))
")

(defn- run-interactive-hook
  "Run `start()` under the asking hook. Answer each dialog in `answers`
   (title -> checkbox values) and return the Python result."
  [answers]
  (with-fresh-loaded
    {"env_tool.py" env-hook-tool-py "ia_hook.py" interactive-hook-py "asker.py" interactive-tool-py}
    (fn [_ {:keys [ext-dir store]}]
      (let [exts
            (mapv registered ["env-tool" "ia-hook" "asker"])

            ctx
            (:python-context (ep/create-python-context {} nil {:worker? true} nil))

            env
            {:python-context ctx
             :db-info store
             :session-id (str (db-test/store-session! store {:channel :api}))
             :cwd (str ext-dir)
             :extensions (atom exts)
             :active-extensions (atom exts)}

            answering
            (mapv (fn [[title values]]
                    (answer-pending! title #(human-input/submit! % values)))
                  answers)]

        ;; Each `answer-pending!` unmounts its listener once it answers, so
        ;; keep one mounted until the second dialog has opened too.
        (doseq [chan [:tui :app]]
          (channel-events/add-channel-event-listener! chan
                                                      ::interactive-hook
                                                      (fn [_])))
        (try (loop-env/sync-active-extension-symbols! env exts)
             (#'direct-exec/run-python-code ctx "print(await start())" :env env)
             (finally (run! future-cancel answering)
                      (doseq [chan [:tui :app]]
                        (channel-events/remove-channel-event-listener! chan ::interactive-hook))
                      (ep/dispose-python-context! ctx)))))))

(defdescribe interactive-op-hook-test
             (it "lets a before hook ask the person and call a tool that asks too"
                 (let [run
                       #(select-keys (run-interactive-hook %) [:stdout :error])

                       accepted
                       (run {"HookGate" {"go" true} "ToolGate" {"yes" true}})

                       tool-declined
                       (run {"HookGate" {"go" true} "ToolGate" {"yes" false}})

                       hook-declined
                       (run {"HookGate" {"go" false}})]

                   ;; ASKED shows that the hook got to its end, so the call did not run
                   ;; only because a failed hook lets it through.
                   (expect (= "{'ASKED': 'yes', 'op': 'envtool_start'}\n" (:stdout accepted))
                           (pr-str accepted))
                   (expect (= "declined by tool" (get-in tool-declined [:error :message])))
                   (expect (= "declined by hook" (get-in hook-declined [:error :message])))
                   (expect (empty? (human-input/pending-requests))))))

;; Torn-down contexts heal instead of dying (issues #102, #103)
(def ^:private rebuilder-py
  "from blockether import vis

def ping():
    '''await ping() -> str — answer pong.'''
    return 'pong'

def boom():
    '''await boom() -> str — always raises.'''
    raise ValueError('kaboom')

ext = vis.Extension(name='rebuilder', description='rebuilder', alias='rb')
ext.tool(ping)
ext.tool(boom)
")

(defdescribe
  python-extension-context-heal-test
  (it "a symbol captured before a reload keeps working after the rebuild"
      ;; Sandbox bindings and cached session env rows capture the symbol fn ONCE,
      ;; over the context that was alive then. A `/reload` builds new contexts and
      ;; closes the old ones without re-binding anything, so every captured symbol
      ;; died with "Context execution was cancelled" until the session restarted.
      (with-fresh-loaded {"rebuilder.py" rebuilder-py}
                         (fn [_ {:keys [ext-dir]}]
                           (let [captured (symbol-fn (registered "rebuilder") 'ping)]
                             (expect (= "pong" (:result (captured))))
                             (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                             (expect (= "pong" (:result (captured))))))))
  (it "a symbol whose context was torn down rebuilds that context and answers"
      ;; Nothing reloaded — the context itself is gone (host teardown, cancel).
      ;; The loader's fingerprint gate would call a reload a no-op here, so the
      ;; failing call has to rebuild its own file.
      (with-fresh-loaded
        {"rebuilder.py" rebuilder-py}
        (fn [_ _]
          (let [captured
                (symbol-fn (registered "rebuilder") 'ping)

                dead
                (:context (first (vals (#'pyx/scope-entries nil))))]

            (pyx/close-context! dead)
            (expect (= "pong" (:result (captured))))
            ;; the heal re-registered a LIVE context, so the freshly resolved
            ;; symbol goes straight through
            (expect (not (identical? dead (:context (first (vals (#'pyx/scope-entries nil)))))))
            (expect (= "pong" (:result ((symbol-fn (registered "rebuilder") 'ping)))))))))
  (it "context-dead? asks the context itself, it never matches error text"
      ;; Liveness is a QUESTION for GraalVM, not a string to parse: a cheap
      ;; `asValue` handshake returns on a live context and throws on a cancelled
      ;; or closed one. A raised Python exception leaves the context alive.
      (with-fresh-loaded {"rebuilder.py" rebuilder-py}
                         (fn [_ _]
                           (let [live (:context (first (vals (#'pyx/scope-entries nil))))]
                             (expect (false? (#'pyx/context-dead? live)))
                             (expect (false? (:success? ((symbol-fn (registered "rebuilder")
                                                                    'boom)))))
                             (expect (false? (#'pyx/context-dead? live)))
                             (pyx/close-context! live)
                             (expect (true? (#'pyx/context-dead? live)))
                             (expect (true? (#'pyx/context-dead? nil)))))))
  (it "an ordinary Python error stays a failure and never rebuilds the context"
      (with-fresh-loaded
        {"rebuilder.py" rebuilder-py}
        (fn [_ _]
          (let [before
                (:context (first (vals (#'pyx/scope-entries nil))))

                res
                ((symbol-fn (registered "rebuilder") 'boom))]

            (expect (false? (:success? res)))
            (expect (str/includes? (get-in res [:error :message]) "kaboom"))
            (expect (identical? before (:context (first (vals (#'pyx/scope-entries nil)))))))))))

;; Human-input form builders on the `vis` module
(def ^:private forms-py
  "'''Form builder fixture: composes a request and checks it without asking.'''
from blockether import vis

def _refusal(title, fields, **options):
    '''The one line `vis.hitl.ask` refuses this form with, or None when it takes it.

    The engine's refusal crosses as a foreign exception - which is NOT an
    `Exception` - reading `<host.class.Name>: <message>`, while a builder refuses
    a shape it never had with a plain Python error. The author reads the message
    either way.
    '''
    try:
        vis.hitl.ask(title, *fields, **options)
    except BaseException as exc:
        head, separator, rest = str(exc).partition(': ')
        return rest if separator and '.' in head and ' ' not in head else str(exc)
    return None

def forms_report():
    '''await forms_report() -> {'kind', ...} - build a form, let the engine judge it.'''
    good = vis.ui.flex(
        vis.ui.heading('Target'),
        vis.ui.paragraph('Staging pages nobody.'),
        vis.ui.flex(
            vis.ui.select(
                'env',
                [vis.ui.select.option('staging', 'Staging'), vis.ui.select.option('prod')],
                is_required=True,
                default='prod',
            ),
            vis.ui.slider('canary', min=0, max=100, step=5, default=10),
            direction='row',
        ),
        vis.ui.plaintext('who', label='Deployer'),
        vis.ui.multiline('note'),
        vis.ui.select('regions', ['eu', 'us'], is_multiple=True),
        vis.ui.otp('code', min_length=6, max_length=6),
        vis.ui.checkbox('ack', is_required=True),
        vis.ui.password('token'),)
    return {
        'kind': good['type'] + ':' + good['direction'],
        'ink': good['children'][0],
        'slider_type': good['children'][2]['children'][1]['type'],
        'bad_option': _refusal('Deploy', [vis.ui.select('env', [])]),
        'bad_track': _refusal('Deploy', [vis.ui.slider('canary', min=5, max=2)]),
        'bad_names': _refusal('Deploy', [vis.ui.plaintext('who'), vis.ui.password('who')]),
        'bad_title': _refusal('', [vis.ui.plaintext('who')]),
        'bad_key': _refusal('Deploy', [vis.ui.plaintext('who', required=True)]),
        'bad_validator': _refusal('Deploy', [vis.ui.plaintext('who', validate=lambda: None)]),
        'not_a_validator': _refusal('Deploy', [vis.ui.plaintext('who', validate='nope')]),
    }

ext = vis.Extension(name='forms', description='Form builder fixture extension.', version='0.1.0', kind='integration', alias='forms')
ext.tool(forms_report, tag='observation')
")

(defdescribe
  human-input-builders-test
  (it
    "gives Python extensions the same form builders, and lets the engine refuse a bad one"
    (with-loaded {"forms.py" forms-py}
                 (fn [_ {:keys [store]}]
                   (let [ext
                         (registered "forms")

                          outcome
                          (binding [extension/*current-environment*
                                    {:db-info store :session-id (db-test/store-session! store {:channel :api})}]
                            ((symbol-fn ext 'forms_report)))

                          res
                          (:result outcome)]
                      (expect (:success? outcome) (pr-str outcome))

                     ;; the builders compose plain wire data: a flex layout, and nameless ink
                     (expect (= "flex:column" (get res "kind")))
                     (expect (= {"type" "heading" "text" "Target"} (get res "ink")))
                     ;; `slider` is spelled so it never shadows the `range` builtin
                     (expect (= "range" (get res "slider_type")))
                     ;; and every mistake is RAISED by `vis.hitl.ask` itself, carrying the
                     ;; engine's own one-line reason — the line the human never had to see
                     (expect (= "Invalid input View field env: select needs at least one option"
                                (get res "bad_option")))
                     (expect (= "Invalid input View field canary: :max must be greater than :min"
                                (get res "bad_track")))
                     (expect (= "Invalid input View request: field names must be distinct"
                                (get res "bad_names")))
                     (expect (str/includes? (get res "bad_title") "non-blank :title"))
                     (expect (str/includes? (get res "bad_key") "unknown field key"))
                     ;; a validator is CODE: it never crosses the wire, so only its
                     ;; SHAPE is judged, and it is judged where it was written
                     (expect (= (str "a validate function takes the value, or the value "
                                     "and every value - this one takes neither")
                                (get res "bad_validator")))
                     (expect (str/includes? (get res "not_a_validator")
                                            "validate is a function, or a list of functions")))))))

;; Regression, issue #118: a Python provider could never publish live account
  ;; usage. Its `limits_fn` row came back with `:unlimited?` instead of the host
  ;; schema's `:is-unlimited`, so every row failed `contract.provider/limit-row`, the
  ;; whole report was replaced by an invalid-report error, and the TUI footer showed
  ;; "limits: error (Provider limits fn returned an invalid report)".
(defdescribe python-provider-limits-test
             (it "a Python limits_fn yields a valid report the footer can render"
                 (with-loaded {"acme.py" provider-py}
                              (fn [_ _]
                                (provider-limits/flush-limits-cache!)
                                (let [report
                                      (provider-limits/provider-limits :acme)

                                      row
                                      (first (get-in report [:dynamic :limits]))]

                                  (expect (= :ok (:status report)))
                                  (expect (nil? (:error report)))
                                  ;; the canonical boolean survives the Python boundary verbatim
                                  (expect (false? (:is-unlimited row)))
                                  (expect (nil? (:unlimited? row)))
                                  (expect (= :account (:scope row)))
                                  (expect (= :provider-api (:source row)))
                                  (expect (= 25.49 (:used row)))
                                  ;; and the footer's own formatter renders it
                                  (let [summary (limits-format/dynamic-summary report)]
                                    (expect (some? summary))
                                    (expect (str/includes? summary "Daily tokens"))))))))

;; Regression, issue #118 (same defect, general form): a Python provider's `is_*`
  ;; keys crossed under a hand-written `:<foo>?` rule guarded by a two-entry
  ;; allow-list, so every key the list did not name arrived as `:<foo>?` — a name
  ;; no host schema reads. That is how `:unlimited?` silenced the TUI footer, and
  ;; any NEW `is_*` key was one more silent miss. Keys now take `wire/engine-key`,
  ;; the single inverse of the gateway's `wire-key`, with no allow-list to forget.
(def ^:private provider-is-keys-py
  "'''Provider fixture pinning `is_*` key spelling across the boundary.'''
from blockether import vis

def _status():
    return vis.providers.ProviderStatus(True, source='env-var', extra={'is_stale': False})

ext = vis.Extension(name='provider-iskeys', description='is_* key spelling fixture.')
ext.provider(id='iskeys', label='Is Keys', preset=vis.providers.ProviderPreset(base_url='https://iskeys.test/v1', is_hidden=True), callback='status_fn')(_status)
")

(defdescribe python-provider-is-key-test
             (it "every `is_*` key crosses as `:is-*` — one mechanical inverse, no allow-list"
                 (with-loaded {"iskeys.py" provider-is-keys-py}
                              (fn [_ _]
                                (let [p
                                      (registry/provider-by-id :iskeys)

                                      status
                                      ((:provider/status-fn p))]

                                  (expect (true? (:is-authenticated status)))
                                  ;; the key no allow-list ever named
                                  (expect (false? (:is-stale status)))
                                  (expect (nil? (:stale? status)))
                                  (expect (true? (:is-hidden (:provider/preset p))))
                                  (expect (nil? (:hidden? (:provider/preset p)))))))))

;; Freshness — only a process start and `/reload` put new bytes live
(def ^:private sidecar-py
  "from blockether import vis

def peek():
    '''await peek() -> str — the sidecar module's version, read at call time.'''
    import sidecar_impl
    return sidecar_impl.VERSION

ext = vis.Extension(name='sidecar', description='sidecar', alias='sd')
ext.tool(peek)
")

(def ^:private sidecar-impl-py "VERSION = 'v1'\n")

(defdescribe
  initialized-discovery-lock-test
  ;; Regression: ready catalogs waited behind unrelated extension preparation.
  (it
    "returns an admitted catalog while another scope holds the loading lock"
    (let [entered
          (promise)

          release
          (promise)

          fingerprint
          (atom {})]

      (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                       #'pyx/loaded (atom {"fixture" {:project-root nil :ext-name "ready"}})
                       #'pyx/failures (atom [])
                       #'pyx/load-scope! (fn [_]
                                           (swap! fingerprint assoc nil [])
                                           {:loaded 1 :failed 0 :changed? true})}
        (fn []
          (pyx/ensure-python-extensions-loaded! {:dirs []})
          (let [holder (future (locking @#'pyx/ensure-load-lock (deliver entered true) @release))]
            (try (expect (= true (deref entered 5000 ::timeout)))
                 (let [reader (future (pyx/ensure-python-extensions-loaded! {:dirs []}))
                       result (deref reader 500 ::timeout)]

                   (deliver release true)
                   (expect (map? result))
                   (expect (= {:loaded 1
                               :failed 0
                               :reloaded 0
                               :changed? false
                               :scopes [{:scope :global
                                         :dirs []
                                         :loaded 1
                                         :failed 0
                                         :reloaded 0
                                         :extensions ["ready"]}]}
                              (deref reader 5000 ::timeout))))
                 (finally (deliver release true) (deref holder 5000 ::timeout)))))))))

(defdescribe
  scope-discovery-admission-test
  (it "waits for a same-scope reload instead of reporting an incomplete catalog"
      (let [fingerprint
            (atom {})

            entered
            (promise)

            release
            (promise)

            reload?
            (atom false)]

        (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                         #'pyx/loaded (atom {})
                         #'pyx/failures (atom [])
                         #'pyx/load-scope! (fn [_]
                                             (when @reload? (deliver entered true) @release)
                                             (swap! fingerprint assoc nil [])
                                             {:loaded 0 :failed 0 :changed? true})}
          (fn []
            (pyx/ensure-python-extensions-loaded! {:dirs []})
            (reset! reload? true)
            (let [loader (future (pyx/load-python-extensions! {:dirs []}))]
              (try (expect (= true (deref entered 5000 ::timeout)))
                   (let [reader (future (pyx/ensure-python-extensions-loaded! {:dirs []}))]
                     (expect (= ::waiting (deref reader 100 ::waiting)))
                     (deliver release true)
                     (expect (map? (deref loader 5000 ::timeout)))
                     (expect (false? (:changed? (deref reader 5000 ::timeout)))))
                   (finally (deliver release true) (deref loader 5000 ::timeout))))))))
  (it "still prepares a catalog first admitted through unmanaged discovery"
      (let [fingerprint
            (atom {})

            prepared
            (atom #{})

            preparations
            (atom 0)

            directory
            (io/file (System/getProperty "java.io.tmpdir"))]

        (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                         #'pyx/prepared-scopes prepared
                         #'pyx/loaded (atom {})
                         #'pyx/failures (atom [])
                         #'pyx/default-extension-dirs (constantly [directory directory])
                         #'pyx/prepare-scope-packages! (fn [_ root]
                                                         (swap! preparations inc)
                                                         (swap! prepared conj root)
                                                         {})
                         #'pyx/load-scope! (fn [_]
                                             (swap! fingerprint assoc nil [])
                                             {:loaded 0 :failed 0 :changed? true})}
          (fn []
            (pyx/ensure-python-extensions-loaded! {:dirs []})
            (expect (zero? @preparations))
            (pyx/ensure-python-extensions-loaded! {:global-only? true})
            (expect (= 1 @preparations))
            (pyx/ensure-python-extensions-loaded! {:global-only? true})
            (expect (= 1 @preparations)))))))

(defn- with-blocked-scope-load
  "Run discovery checks with completed global and project catalogs."
  [f]
  (let [global-dir
        (temp-dir)

        project-dir
        (temp-dir)

        root
        (.getCanonicalPath project-dir)

        fingerprint
        (atom {})

        entered
        (promise)

        release
        (promise)

        blocked-root
        (atom ::none)]

    (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                     #'pyx/prepared-scopes (atom #{nil root})
                     #'pyx/loaded (atom {})
                     #'pyx/failures (atom [])
                     #'pyx/default-extension-dirs (constantly [global-dir project-dir])
                     #'pyx/load-scope!
                     (fn [{:keys [project-root]}]
                       (when (= project-root @blocked-root) (deliver entered true) @release)
                       (swap! fingerprint assoc project-root [])
                       {:loaded 0 :failed 0 :changed? true})}
      (fn []
        (binding [workspace/*workspace-root* root]
          (pyx/ensure-python-extensions-loaded!)
          (try (f {:root root :blocked-root blocked-root :entered entered :release release})
               (finally (deliver release true))))))))

(defdescribe scope-discovery-concurrency-test
             (it "serves completed scopes while an unrelated scope loads"
                 (with-blocked-scope-load
                   (fn [{:keys [blocked-root entered release]}]
                     (reset! blocked-root "unrelated")
                     (let [loader (future (pyx/load-python-extensions!
                                            {:dirs [] :project-root "unrelated"}))]
                       (try (expect (= true (deref entered 5000 ::timeout)))
                            (let [reader (future (pyx/ensure-python-extensions-loaded!))
                                  result (deref reader 500 ::timeout)]

                              (deliver release true)
                              (expect (map? result))
                              (expect (= 2 (count (:scopes (deref reader 5000 ::timeout))))))
                            (finally (deliver release true) (deref loader 5000 ::timeout)))))))
             (it "waits until all requested scopes finish a forced reload"
                 (with-blocked-scope-load
                   (fn [{:keys [root blocked-root entered release]}]
                     (reset! blocked-root root)
                     (let [loader (future (pyx/load-python-extensions!))]
                       (try (expect (= true (deref entered 5000 ::timeout)))
                            (let [reader (future (pyx/ensure-python-extensions-loaded!))]
                              (expect (= ::waiting (deref reader 100 ::waiting)))
                              (deliver release true)
                              (expect (= 2 (count (:scopes (deref reader 5000 ::timeout))))))
                            (finally (deliver release true) (deref loader 5000 ::timeout))))))))

(defn- await-readiness-stage
  [cell stage]
  (let [deadline (+ (System/nanoTime) 2000000000)]
    (loop []
      (or (= stage (:stage @cell))
          (when (< (System/nanoTime) deadline)
            (Thread/sleep 10)
            (recur))))))

(defn- with-paused-package-preparation
  [f]
  (let [global (temp-dir)
        project (temp-dir)
        fingerprint (atom {})
        entered (promise)
        release (promise)
        calls (atom 0)
        published (atom [])]
    (with-redefs-fn {#'pyx/last-fingerprint fingerprint
                     #'pyx/prepared-scopes (atom #{})
                     #'pyx/loaded (atom {})
                     #'pyx/failures (atom [])
                     #'pyx/default-extension-dirs (constantly [global project])
                     #'pyx/sync-packages! (fn [_]
                                            (when (= 1 (swap! calls inc))
                                              (deliver entered true)
                                              (deref release 5000 nil))
                                            [])
                     #'pyx/load-scope! (fn [scope]
                                         (swap! published conj (:test-generation scope))
                                         (swap! fingerprint assoc nil [])
                                         {:loaded 0 :failed 0 :changed? true})}
      #(try (f {:entered entered :release release :calls calls :published published})
            (finally (deliver release true))))))

(defdescribe scope-preparation-flight-test
  (it "publishes only the newest reload when a previous generation is still preparing"
      (with-paused-package-preparation
        (fn [{:keys [entered release calls published]}]
          (let [cell (readiness/cell)
                old (future (pyx/reload-python-extensions! {:global-only? true :test-generation 1}))]
            (expect (= true (deref entered 2000 ::timeout)))
            (let [new (future (binding [readiness/*cell* cell]
                                (pyx/reload-python-extensions! {:global-only? true
                                                                :test-generation 2})))
                  waiting? (try (await-readiness-stage cell :waiting)
                                (finally (deliver release true)))]
              (expect (map? (deref old 5000 ::timeout)))
              (expect (map? (deref new 5000 ::timeout)))
              (expect (= 2 @calls))
              (expect (= [2] @published))
              (expect waiting?))))))
  (it "cancels one turn's wait without cancelling preparation for other turns"
      (with-paused-package-preparation
        (fn [{:keys [entered release calls published]}]
          (let [owner-cell (readiness/cell)
                waiter-cell (readiness/cell)
                waiter-thread (promise)
                owner (future (binding [readiness/*cell* owner-cell]
                                (pyx/ensure-python-extensions-loaded! {:global-only? true})))]
            (expect (= true (deref entered 2000 ::timeout)))
            (let [waiter (future (deliver waiter-thread (Thread/currentThread))
                                 (binding [readiness/*cell* waiter-cell
                                           readiness/*interruptible-load-thread* (Thread/currentThread)]
                                   (try (pyx/ensure-python-extensions-loaded! {:global-only? true})
                                        (catch InterruptedException _ ::cancelled))))]
              (try (expect (await-readiness-stage owner-cell :preparing))
                   (expect (await-readiness-stage waiter-cell :waiting))
                   (.interrupt ^Thread (deref waiter-thread 2000 nil))
                   (expect (= ::cancelled (deref waiter 2000 ::timeout)))
                   (expect (nil? @waiter-cell))
                   (expect (empty? @published))
                   (finally (deliver release true)))
              (expect (map? (deref owner 5000 ::timeout)))
              (expect (= 1 @calls))
              (expect (= 1 (count @published)))
              (expect (nil? @owner-cell))))))))

(defdescribe
  extension-freshness-test
  (it "an implicit load never adopts an edited file - only /reload does"
      ;; `ensure-python-extensions-loaded!` is what a session env cache miss, an
      ;; env recycle and a child env call. None of them is a human
      ;; act, so none of them may execute bytes that appeared after the last
      ;; load: the running process keeps serving the version it admitted.
      (with-fresh-loaded
        {"counter.py" counter-py}
        (fn [_ {:keys [ext-dir]}]
          (write-ext! ext-dir
                      "counter.py"
                      (str/replace counter-py "Counter fixture extension." "Counter v2."))
          (let [result (pyx/ensure-python-extensions-loaded! {:dirs [(str ext-dir)]})]
            (expect (false? (:changed? result)))
            (expect (= 1 (:loaded result)))
            (expect (= "Counter fixture extension." (:ext/description (registered "counter")))))
          (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
          (expect (= "Counter v2." (:ext/description (registered "counter")))))))
  (it "a process that has loaded nothing yet loads what is on disk"
      (let [ext-dir
            (temp-dir)

            store
            (ps/db-create-connection! :memory)]

        (write-ext! ext-dir "counter.py" counter-py)
        (reset! live-load nil)
        (binding [extension/*current-environment* {:db-info store}]
          (try
            ;; a freshly started process: nothing loaded here yet
            (reset! @#'pyx/last-fingerprint nil)
            (let [result (pyx/ensure-python-extensions-loaded! {:dirs [(str ext-dir)]})]
              (expect (true? (:changed? result)))
              (expect (= "Counter fixture extension." (:ext/description (registered "counter")))))
            (finally (reset! live-load nil)
                     (pyx/reload-python-extensions! {:dirs []})
                     (ps/db-dispose-connection! store))))))
  ;; Regression, Vis session ae259fdd-2712-4591-8f12-e1cdff30b208: the slash
  ;; request and first agent environment could construct CPython concurrently.
  (it
    "serializes concurrent first-load requests"
    (let [fingerprint
          @#'pyx/last-fingerprint

          previous
          @fingerprint

          calls
          (atom 0)

          worker-count
          8

          ready
          (java.util.concurrent.CountDownLatch. worker-count)

          start
          (java.util.concurrent.CountDownLatch. 1)]

      (try (reset! fingerprint nil)
           (with-redefs-fn {#'pyx/load-scope! (fn [_]
                                                (swap! calls inc)
                                                (Thread/sleep 100)
                                                (reset! fingerprint {nil [::loaded]})
                                                {:loaded 1 :failed 0 :changed? true})}
             (fn []
               (let [workers (mapv (fn [_]
                                     (future (.countDown ready)
                                             (.await start)
                                             (pyx/ensure-python-extensions-loaded! {:dirs []})))
                                   (range worker-count))]
                 (expect (.await ready 5 java.util.concurrent.TimeUnit/SECONDS))
                 (.countDown start)
                 (expect (every? map? (mapv #(deref % 5000 ::timeout) workers)))
                 (expect (= 1 @calls)))))
           (finally (reset! fingerprint previous)))))
  (it "a torn-down context never heals into edited bytes"
      ;; The heal path re-executes the extension with no human act in the chain,
      ;; so it may only re-run the bytes this process loaded.
      (with-fresh-loaded
        {"rebuilder.py" rebuilder-py}
        (fn [_ {:keys [ext-dir]}]
          (let [captured
                (symbol-fn (registered "rebuilder") 'ping)

                dead
                (:context (first (vals (#'pyx/scope-entries nil))))]

            (write-ext! ext-dir "rebuilder.py" (str/replace rebuilder-py "'pong'" "'edited'"))
            (pyx/close-context! dead)
            (let [res (captured)]
              (expect (not= "edited" (:result res)))
              (expect (not= "pong" (:result res))))
            (expect (identical? dead (:context (first (vals (#'pyx/scope-entries nil))))))
            (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
            (expect (= "edited" (:result ((symbol-fn (registered "rebuilder") 'ping)))))))))
  (it "a module the extension imports lazily is frozen with its entry file"
      ;; Regression: identity was the ENTRY file's sha and `sys.path` pointed at
      ;; the LIVE directory, so `import sidecar_impl` inside a symbol read the
      ;; disk when the CALL ran. Editing a sidecar module - never the entry -
      ;; put new bytes in the trusted context with no `/reload` in the chain.
      (with-fresh-loaded {"sidecar/current/sidecar_impl.py" sidecar-impl-py
                          "sidecar/current/extension.py" sidecar-py}
                         (fn [_ {:keys [ext-dir]}]
                           (write-ext! ext-dir
                                       "sidecar/current/sidecar_impl.py"
                                       (str/replace sidecar-impl-py "v1" "v2"))
                           (expect (false? (:changed? (pyx/ensure-python-extensions-loaded!
                                                        {:dirs [(str ext-dir)]}))))
                           (expect (= "v1" (:result ((symbol-fn (registered "sidecar") 'peek)))))
                           (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                           (expect (= "v2" (:result ((symbol-fn (registered "sidecar") 'peek))))))))
  (it "a heal re-runs the frozen tree, never a sidecar module edited since"
      ;; A heal is the one re-execution with no human act behind it, so what it
      ;; proves unchanged is the WHOLE import root - an entry-only check let an
      ;; edited sidecar module ride into the rebuilt trusted context.
      (with-fresh-loaded
        {"sidecar/current/sidecar_impl.py" sidecar-impl-py
         "sidecar/current/extension.py" sidecar-py}
        (fn [_ {:keys [ext-dir]}]
          (let [captured
                (symbol-fn (registered "sidecar") 'peek)

                dead
                (:context (first (vals (#'pyx/scope-entries nil))))]

            (write-ext! ext-dir
                        "sidecar/current/sidecar_impl.py"
                        (str/replace sidecar-impl-py "v1" "v2"))
            (pyx/close-context! dead)
            (expect (not= "v2" (:result (captured))))
            (expect (identical? dead (:context (first (vals (#'pyx/scope-entries nil))))))))))
  (it
    "a torn-down context heals from the frozen tree when nothing changed"
    (with-fresh-loaded
      {"sidecar/current/sidecar_impl.py" sidecar-impl-py "sidecar/current/extension.py" sidecar-py}
      (fn [_ _]
        (let [captured
              (symbol-fn (registered "sidecar") 'peek)

              dead
              (:context (first (vals (#'pyx/scope-entries nil))))]

          (pyx/close-context! dead)
          (expect (= "v1" (:result (captured))))
          (expect (not (identical? dead (:context (first (vals (#'pyx/scope-entries nil))))))))))))

(defdescribe
  frozen-import-root-test
  (it "a symlinked module is frozen with the extension it belongs to"
      ;; Regression: the frozen copy's destination came from the CANONICAL file,
      ;; so a symlink pointing out of the import root produced a `../…` relative
      ;; path — `io/copy` wrote it OUTSIDE the snapshot (truncating whatever it
      ;; landed on) and the module the extension imports was missing from the
      ;; tree the load handed to `sys.path`. Linking a package one is working on
      ;; into `~/.vis/extensions` is ordinary extension development.
      (let [ext-dir
            (temp-dir)

            away
            (temp-dir)

            impl
            (io/file away "sidecar_impl.py")

            store
            (ps/db-create-connection! :memory)]

        (write-ext! ext-dir "sidecar/current/extension.py" sidecar-py)
        (spit impl sidecar-impl-py)
        (Files/createSymbolicLink (.toPath (io/file ext-dir "sidecar" "current" "sidecar_impl.py"))
                                  (.toPath impl)
                                  (make-array FileAttribute 0))
        (reset! live-load nil)
        (binding [extension/*current-environment* {:db-info store}]
          (try (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
               (expect (= "v1" (:result ((symbol-fn (registered "sidecar") 'peek)))))
               (let [snap (io/file (:snapshot (first (vals (#'pyx/scope-entries nil)))))]
                 (expect (.isFile (io/file snap "sidecar_impl.py"))))
               (expect (= sidecar-impl-py (slurp impl)))
               (finally (reset! live-load nil)
                        (pyx/reload-python-extensions! {:dirs []})
                        (ps/db-dispose-connection! store)))))))

(def ^:private fs-door-py
  "\"\"\"Filesystem door fixture.\"\"\"
from blockether import vis

def fsdoor_probe(path, text):
    \"\"\"await fsdoor_probe(path, text) -> dict — write and read back through the host's door.\"\"\"
    vis.fs.mkdir(path.rsplit(\"/\", 1)[0])
    vis.fs.write(path, text)
    vis.fs.copy(path, path + \".copy\")
    vis.fs.move(path + \".copy\", path + \".moved\")
    return {
        \"exists\": vis.fs.exists(path),
        \"read\": vis.fs.read_text(path),
        \"moved\": vis.fs.read_text(path + \".moved\"),
        \"listed\": sorted(vis.fs.list(path.rsplit(\"/\", 1)[0])),
        \"removed\": vis.fs.remove(path),
        \"gone\": vis.fs.exists(path),
    }

ext = vis.Extension(name='fsdoor', description=\"Reads and writes through the host's door.\", kind='integration', alias='fsdoor')
ext.tool(fsdoor_probe, tag='mutation')
")

(defdescribe
  filesystem-door-test
  ;; The SDK performs operations in the bound session workspace.
  (it "writes, reads, lists and removes files in the session workspace"
      (with-loaded
        {"fsdoor.py" fs-door-py}
        (fn [_ {:keys [store]}]
          (let [root (.getCanonicalPath ^java.io.File (temp-dir))
                sid (db-test/store-session! store {:channel :api})
                env {:db-info store :session-id sid :workspace/root root :cwd root}
                outside (str root "/new-directory")

                target
                (str outside "/note.txt")

                ext
                (registered "fsdoor")

                outcome
                (with-redefs [lp/env-for (constantly env)]
                  (binding [extension/*current-environment* env]
                    ((symbol-fn ext 'fsdoor_probe) target "written by the door")))

                answer (:result outcome)]
             (expect (:success? outcome) (pr-str outcome))

            (expect (= true (get answer "exists")))
            (expect (= "written by the door" (get answer "read")))
            (expect (= "written by the door" (get answer "moved")))
            (expect (= ["note.txt" "note.txt.moved"] (get answer "listed")))
            (expect (= true (get answer "removed")))
            (expect (= false (get answer "gone")))
            (fs/delete-tree outside))))))

(defdescribe
  project-extension-shared-fallback-test
  (it
    "uses shared packages until an environment exists, unless sync is explicit"
    (let [project
          (temp-dir)

          calls
          (atom [])]

      (try
        (write-ext! project "pyproject.toml" "[project]\nname='shared-fallback'\nversion='1.0.0'\n")
        (with-redefs [python-runtime/ensure-project!
                      (fn [dir]
                        (swap! calls conj :sync)
                        dir)

                      python-runtime/prepared-project
                      (fn [dir]
                        (swap! calls conj :check)
                        dir)]

          (doseq [existing?
                  [false true]

                  :let [_
                        (when existing? (.mkdir (io/file project ".venv")))]
                  automatic?
                  [false true]

                  sync?
                  [false true]]

            (reset! calls [])
            (let [selected?
                  (or existing? sync?)

                  frozen
                  (#'pyx/prepare-root!
                   {:roots [project]
                    :project project
                    :automatic? automatic?
                    :sync-projects? sync?})]

              (try (expect (= (when selected? (str project)) (:packages frozen)))
                   (expect (= (if selected? [(if (or automatic? sync?) :sync :check)] []) @calls))
                   (expect (= existing? (.exists (io/file project ".venv"))))
                   (finally (#'pyx/delete-tree! (:dir frozen)))))))
        (finally (#'pyx/delete-tree! project))))))

(defdescribe
  project-editable-before-shared-test
  ;; Regression #226 (native-python-extension-environment-isolation-test): one worker holds
  ;; every extension, and site appended the project's .pth path behind the shared ones. The
  ;; extension then imported the shared copy of its own editable package.
  (it
    "imports the project's editable package before a shared one with the same name"
    (with-shared-packages
      (fn [^java.io.File packages]
        (let [ext-dir
              (temp-dir)

              project
              (io/file ext-dir "project")

              site
              (io/file project ".venv/lib/site-packages")]

          (write-ext! packages "shared_code/order_probe_pkg/__init__.py" "VALUE = 1\n")
          (write-ext! packages
                      "shared.pth"
                      (str (.getCanonicalPath (io/file packages "shared_code")) "\n"))
          (write-ext! project "editable/order_probe_pkg/__init__.py" "VALUE = 226\n")
          (write-ext! project "pyproject.toml" "[project]\nname='order-probe'\nversion='1.0.0'\n")
          (write-ext! project "uv.lock" "version = 1\n")
          (write-ext! site
                      "project.pth"
                      (str (.getCanonicalPath (io/file project "editable")) "\n"))
          (write-ext! ext-dir
                      ".vis/extensions/order_probe.py"
                      (str "# /// script\n# [tool.vis]\n# project = '../../project'\n# ///\n"
                           "from blockether import vis\n"
                           "import order_probe_pkg\n"
                           "assert order_probe_pkg.VALUE == 226, order_probe_pkg.VALUE\n"
                           "ext = vis.Extension(name='order-probe', description='Imports its own project first')\n"))
          (try (with-redefs [python-runtime/prepared-project (fn [_]
                                                               (.getCanonicalFile site))]
                 (let [loaded (pyx/reload-python-extensions!
                                {:dirs [(str (io/file ext-dir ".vis/extensions"))]})
                       failed @@#'pyx/failures]

                   (expect (= {:loaded 1 :failed 0} (select-keys loaded [:loaded :failed]))
                           (pr-str failed))
                   (expect (registered "order-probe"))))
               (finally (pyx/reload-python-extensions! {:dirs []}))))))))

(defdescribe
  project-site-module-isolation-test
  ;; One worker holds every extension. A package that an earlier extension imported from its
  ;; own environment stayed in sys.modules, and a later extension got that version, not the
  ;; version of its own environment (vis-review 3.3.2 hid call_env from vis-lang-clojure).
  (it
    "imports each package from the environment of its own extension"
    (with-shared-packages
      (fn [_]
        (let [ext-dir (temp-dir)
              probe (fn [n]
                      (let [project (io/file ext-dir (str "project" n))]
                        (write-ext! project
                                    ".venv/lib/site-packages/site_probe_pkg/__init__.py"
                                    (str "VALUE = " n "\n"))
                        (write-ext! project
                                    "pyproject.toml"
                                    (str "[project]\nname='site-probe" n "'\nversion='1.0.0'\n"))
                        (write-ext! project "uv.lock" "version = 1\n")
                        (write-ext! ext-dir
                                    (str ".vis/extensions/site_probe" n ".py")
                                    (str "# /// script\n# [tool.vis]\n# project = '../../project"
                                         n "'\n# ///\n"
                                         "from blockether import vis\n"
                                         "import site_probe_pkg\n"
                                         "assert site_probe_pkg.VALUE == " n
                                         ", site_probe_pkg.VALUE\n"
                                         "ext = vis.Extension(name='site-probe"
                                         n "',\n    description='Imports its own package')\n"))))]
          (probe 1)
          (probe 2)
          (try (with-redefs [python-runtime/prepared-project
                             (fn [^java.io.File project]
                               (.getCanonicalFile (io/file project ".venv/lib/site-packages")))]
                 (let [loaded (pyx/reload-python-extensions!
                                {:dirs [(str (io/file ext-dir ".vis/extensions"))]})
                       failed @@#'pyx/failures]
                   (expect (= {:loaded 2 :failed 0} (select-keys loaded [:loaded :failed]))
                           (pr-str failed))))
               (finally (pyx/reload-python-extensions! {:dirs []}))))))))

;; Issue #378: `python.environment: shared` prepares the project's own uv projects like
;; `vis-agent python --shared uv sync`; packages outside the project tree keep their environment.
(defdescribe
  project-extension-shared-environment-test
  (it
    "selects shared preparation for uv projects inside a shared project"
    (let [root
          (temp-dir)

          inside
          (doto (io/file root "tools") .mkdirs)

          outside
          (temp-dir)

          calls
          (atom [])

          record
          (fn [kind]
            (fn [dir]
              (swap! calls conj [kind (.getName ^java.io.File dir)])
              dir))]

      (try
        (with-redefs [python-runtime/shared-environment?
                      (fn []
                        (swap! calls conj [:config (workspace/cwd-root)])
                        true)

                      python-runtime/ensure-shared-project!
                      (record :shared-sync)

                      python-runtime/prepared-shared-project
                      (record :shared-check)

                      python-runtime/ensure-project!
                      (record :sync)

                      python-runtime/prepared-project
                      (record :check)

                      python-runtime/project-environment-exists?
                      (constantly true)]

          (doseq [[project project-root sync? site-packages expected]
                  [[inside (.getCanonicalPath root) true nil
                    [[:config (.getCanonicalPath root)] [:shared-sync "tools"]]]
                   [inside (.getCanonicalPath root) false nil
                    [[:config (.getCanonicalPath root)] [:shared-check "tools"]]]
                   [outside (.getCanonicalPath root) true nil [[:sync (.getName outside)]]]
                   [inside nil true nil [[:sync "tools"]]]
                   [inside (.getCanonicalPath root) true {(.getCanonicalPath inside) "prepared"}
                    []]]]
            (reset! calls [])
            (let [frozen (#'pyx/prepare-root!
                          {:roots [root]
                           :project project
                           :project-root project-root
                           :sync-projects? sync?
                           :site-packages site-packages})]
              (try (expect (= expected @calls) (pr-str [project project-root sync?]))
                   (expect (= (if site-packages "prepared" (str project)) (:packages frozen)))
                   (finally (#'pyx/delete-tree! (:dir frozen)))))))
        (finally (#'pyx/delete-tree! root) (#'pyx/delete-tree! outside))))))

(defn- with-shared-worker-projects
  "Load two packaged project extensions. Each has a helper module in its snapshot and a
   module in its own project packages. Call `f` with the load result and the started
   trusted worker keys."
  [f]
  (with-shared-packages
    (fn [shared]
      (let [home
            (.getParentFile shared)

            started
            (atom [])

            start-worker!
            worker/start-worker!

            project
            (fn [name]
              {(str name "/current/pyproject.toml")
               (str "[project]\nname='shared-worker-"
                    name
                    "'\nversion='1.0.0'\n"
                    "description='Shared worker probe'\nrequires-python='>=3.11'\n"
                    "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\n")
               (str name "/current/.venv/pyvenv.cfg") "home = fixture\n"
               (str name "/current/helper_" name ".py") "STATE = object()\n"
               (str name "/current/extension.py")
               (str "from blockether import vis\n"
                    "import helper_"
                    name
                    " as helper\n"
                    "BOOT = helper.STATE\n"
                    "def probe():\n"
                    "    \"Report the helper identity and the project package.\"\n"
                    "    import helper_"
                    name
                    ", site_"
                    name
                    "\n"
                    "    return [helper_"
                    name
                    ".STATE is BOOT, site_"
                    name
                    ".VALUE]\n"
                    "ext = vis.Extension(name='shared-worker-"
                    name
                    "',"
                    " description='Shared worker probe', alias='shared_worker_" name
                    "')\next.tool(probe)\n")})]

        (doseq [name ["one" "two"]]
          (let [site (io/file home name)]
            (.mkdirs site)
            (spit (io/file site (str "site_" name ".py")) (str "VALUE = '" name "'\n"))))
        (with-redefs [python-runtime/ensure-project!
                      (fn [project]
                        (io/file home (.getName (.getParentFile ^java.io.File project))))

                      worker/start-worker!
                      (fn [k]
                        (swap! started conj k)
                        (start-worker! k))]

          (with-fresh-loaded (merge (project "one") (project "two"))
                             (fn [result _]
                               (f result @started))))))))

(defdescribe
  one-extension-worker-test
  ;; Report 2026-11-02: each session started one Python worker for each packaged
  ;; extension, about 28 workers for 7 sessions. All extensions now share one worker.
  (it "registers packaged extensions in the shared worker with their own packages"
      (with-shared-worker-projects
        (fn [result started]
          (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
          (expect (empty? (remove #{worker/shared-key} started)) (pr-str started))
          (doseq [name ["one" "two"]]
            (expect (= name
                       (second (:result ((symbol-fn (registered (str "shared-worker-" name))
                                                    'probe))))))))))
  (it "keeps the snapshot modules of a loaded extension when another loads"
      (with-shared-worker-projects
        (fn [result _]
          (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
          (doseq [name ["one" "two"]]
            (expect (true? (first (:result ((symbol-fn (registered (str "shared-worker-" name))
                                                       'probe)))))
                    name)))))
  ;; Regression (native-language-repair-test): session contexts of one worker built in
  ;; parallel shared one `sys.modules` SDK slot, so vis-lang-clojure registered nothing and
  ;; a context could answer with another extension's data.
  (it "builds the session contexts of one worker in parallel, each with its own registration"
      (with-fresh-loaded (into {}
                               (for [n (range 4)]
                                 [(str "par_" n ".py")
                                  (str "from blockether import vis\n"
                                       "def context(env):\n"
                                       "    return {'who': 'par-"
                                       n
                                       "'}\n"
                                       "ext = vis.Extension(name='par-" n
                                       "'," " description='Parallel probe', ctx=context)\n")]))
                         (fn [_ {:keys [ext-dir store]}]
                           (dotimes [_ 3]
                             (let [exts (mapv #(registered (str "par-" %)) (range 4))
                                   ctx (:python-context
                                         (ep/create-python-context {} nil {:worker? true} nil))
                                   env {:python-context ctx
                                        :db-info store
                                        :cwd (str ext-dir)
                                        :session-id (str "par-" (random-uuid))
                                        :extensions (atom exts)
                                        :active-extensions (atom [])}
                                   gate (promise)]

                               (try (let [answers (mapv (fn [ext]
                                                          (future @gate ((:ext/ctx-fn ext) env)))
                                                        exts)]
                                      (deliver gate true)
                                      (expect (= (mapv #(hash-map "who" (str "par-" %)) (range 4))
                                                 (mapv deref answers))))
                                    (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  registration-manifest-test
  ;; Issue #407: an unchanged extension registers from its saved manifest and runs its
  ;; file at the first call. A manifest that the file contradicts is deleted.
  (it
    "defers evaluation to the first call and drops a stale manifest"
    (with-shared-packages
      (fn [_]
        (let [dir
              (temp-dir)

              file
              (write-ext! dir
                          "manifest_probe.py"
                          (str "from blockether import vis\n"
                               "def probe():\n" "    \"Answer seven.\"\n"
                               "    return 7\n"
                               "ext = vis.Extension(name='manifest-probe', description='Manifest probe', alias='manifest_probe')\next.tool(probe)\n"))

              path
              (.getCanonicalPath ^java.io.File file)

              load!
              (fn []
                (pyx/reload-python-extensions! {:dirs []})
                (pyx/reload-python-extensions! {:dirs [(str dir)]})
                (let [[[root _] entry] (first (filter #(= path (second (key %))) @@#'pyx/loaded))]
                  {:context (:context entry)
                   :pending? (#'pyx/pending-context? (:context entry))
                   :manifest (#'pyx/manifest-file root path)}))

              call
              (fn []
                (try (:result ((symbol-fn (registered "manifest-probe") 'probe)))
                     (catch Throwable _ ::failed)))]

          (pyx/use-registration-manifests! true)
          (try (let [{:keys [pending? ^java.io.File manifest]} (load!)]
                 (expect (false? pending?))
                 (expect (.isFile manifest)))
               (let [{:keys [context pending?]} (load!)]
                 (expect (true? pending?))
                 (expect (= 7 (call)))
                 (expect (false? (#'pyx/pending-context? context))))
               ;; Same inputs, other data: the registry shows the manifest until the call.
               (let [^java.io.File manifest
                     (#'pyx/manifest-file
                      (first (ffirst (filter #(= path (second (key %))) @@#'pyx/loaded)))
                      path)

                     saved
                     (json/read-json (slurp manifest) :key-fn identity)]

                 (spit manifest
                       (json/write-json-str
                         (assoc-in saved ["registration" "description"] "Stale")))
                 (let [{:keys [context pending?]} (load!)]
                   (expect pending?)
                   (expect (= "Stale" (:ext/description (registered "manifest-probe"))))
                   (expect (not= 7 (call)))
                   (expect (not (.exists manifest)))
                   (expect (#'pyx/context-dead? context)))
                 (let [{:keys [pending?]} (load!)]
                   (expect (false? pending?))
                   (expect (= "Manifest probe" (:ext/description (registered "manifest-probe"))))
                   (expect (= 7 (call)))))
               (finally (pyx/use-registration-manifests! false)
                        (pyx/reload-python-extensions! {:dirs []}))))))))

(defdescribe
  pyproject-package-reload-test
  (it
    "prepares an existing pyproject environment and reloads source with last-good fallback"
    (let [prepares
          (atom 0)

          fail?
          (atom false)]

      (with-redefs [python-runtime/ensure-project!
                    (fn [_]
                      (swap! prepares inc)
                      (when @fail? (throw (ex-info "fixture preparation failure" {})))
                      (io/file (runtime/packages-dir)))]
        (with-fresh-loaded
          {"greeter/current/.venv/pyvenv.cfg" "home = fixture\n"
           "greeter/current/pyproject.toml"
           (str
             "[project]\nname='vis-greeter'\nversion='1.0.0'\n"
             "description='Greeting tools'\nrequires-python='>=3.11'\n"
             "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\nsource_paths=['src']\n")
           "greeter/current/extension.py"
           (str
             "from blockether import vis\nfrom center_greeter import hello\n"
             "ext = vis.Extension(name='vis-greeter', description='Greeting tools', alias='greeter')\next.tool(hello)\n")
           "greeter/current/src/center_greeter.py"
           "def hello():\n    \"Return the greeting.\"\n    return 'one'\n"}
          (fn [result {:keys [ext-dir]}]
            (expect (= 0 (:failed result)))
            (expect (= 1 @prepares))
            (expect (= "1.0.0" (:ext/version (registered "vis-greeter"))))
            (expect (= "tools" (:ext/kind (registered "vis-greeter"))))
            (let [invoke #(:result ((symbol-fn (registered "vis-greeter") 'hello)))
                  opts {:dirs [(str ext-dir)]}]

              (expect (= "one" (invoke)))
              (write-ext! ext-dir
                          "greeter/current/src/center_greeter.py"
                          "def hello():\n    \"Return the greeting.\"\n    return 'two'\n")
              (expect (= "one" (invoke)))
              (expect (= 0 (:failed (pyx/reload-python-extensions! opts))))
              (expect (= "two" (invoke)))
              ;; Regression #178: retained tools must be explicitly marked stale.
              (reset! fail? true)
              (write-ext! ext-dir
                          "greeter/current/src/center_greeter.py"
                          "def hello():\n    return 'three'\n")
              (expect (= 1 (:failed (pyx/reload-python-extensions! opts))))
              (let [failure (first (pyx/load-failures))
                    prompt (:ext/prompt-fn (registered "python-extensions"))]

                (expect (true? (:stale? failure)))
                (expect (= "vis-greeter" (:extension failure)))
                (expect (not= (:loaded-fingerprint failure) (:requested-fingerprint failure)))
                (let [loader (registered "python-extensions")
                      context (#'prompt-context/turn-system-context-block {} [loader] false)
                      checks (#'pyx/doctor-fn {})]

                  (expect ((:ext/activation-fn loader) {}))
                  (expect (str/includes? context "tools and docs are stale"))
                  (expect (some #(and (= :error (:level %))
                                      (str/includes? (:message %) "tools and docs are stale"))
                                checks))
                  (expect (not-any? #(= :info (:level %)) checks)))
                (expect (and prompt (str/includes? (prompt {}) "stale"))))
              (expect (= "two" (invoke))))))))))

(defdescribe
  package-scan-shares-one-context-test
  (it
    "inspects every package entry of one reload in one extension-package context (#422)"
    (let [opened
          (atom 0)

          build
          @#'pyx/build-context

          package
          (fn [name]
            {(str name "/current/.venv/pyvenv.cfg") "home = fixture\n"
             (str name "/current/pyproject.toml")
             (format (str "[project]\nname='vis-%1$s'\nversion='1.0.0'\n"
                          "description='Share fixture'\nrequires-python='>=3.11'\n"
                          "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='tools'\n")
                     name)
             (str name "/current/extension.py")
             (format (str
                       "from blockether import vis\n"
                       "def %1$s():\n    \"Answer the name.\"\n    return '%1$s'\n"
                       "ext = vis.Extension(name='vis-%1$s', "
                       "description='Share fixture', alias='%1$s')\next.tool(%1$s)\n")
                     name)})]

      (with-redefs [python-runtime/ensure-project! (fn [_]
                                                     (io/file (runtime/packages-dir)))]
        (with-fresh-loaded
          (merge (package "alpha") (package "beta") (package "gamma"))
          (fn [result {:keys [ext-dir]}]
            (expect (= 0 (:failed result)) (pr-str (pyx/load-failures)))
            (with-redefs [pyx/build-context (fn [& args]
                                              (when (= "extension-package" (last args))
                                                (swap! opened inc))
                                              (apply build args))]
              (write-ext! ext-dir
                          "beta/current/extension.py"
                          (str (slurp (io/file ext-dir "beta/current/extension.py")) "# changed\n"))
              (let [reloaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                    live (count @@#'pyx/live-contexts)]

                (expect (= 0 (:failed reloaded)) (pr-str (pyx/load-failures)))
                (expect (= 1 @opened))
                (expect (= "beta" (:result ((symbol-fn (registered "vis-beta") 'beta)))))
                (reset! opened 0)
                (pyx/reload-python-extensions! {:dirs [(str ext-dir)]})
                (expect (<= @opened 1))
                (expect (= live (count @@#'pyx/live-contexts)))))))))))

(defdescribe
  source-only-package-loads-and-reloads-through-shared-packages-test
  (it
    "imports declared sources without creating a private environment"
    (with-shared-packages
      (fn [packages]
        (with-fresh-loaded
          {"source/current/pyproject.toml"
           (str "[project]\nname='vis-source-only'\nversion='1.0.0'\n"
                "description='Source tools'\nrequires-python='>=3.11'\n"
                "dependencies=['vis-agent>=0.1.0']\n"
                "[tool.vis]\ncategory='tools'\nsource_paths=['src']\n"
                "[tool.uv.sources]\nvis-agent={path='sdk'}\n")
           "source/current/sdk/pyproject.toml"
           "[project]\nname='vis-agent'\nversion='0.1.0'\nrequires-python='>=3.11'\ndependencies=[]\n"
           "source/current/extension.py"
           (str
             "from blockether import vis\nfrom source_only import answer\n"
             "ext = vis.Extension(name='vis-source-only', description='Source tools', alias='source-only')\next.tool(answer)\n")
           "source/current/src/source_only.py"
           "def answer():\n    \"Return the fixture value.\"\n    return 42\n"}
          (fn [result {:keys [ext-dir]}]
            (expect (= 0 (:failed result)))
            (let [project
                  (io/file ext-dir "source/current")

                  opts
                  {:dirs [(str ext-dir)] :sync-projects? true}

                  invoke
                  #(:result ((symbol-fn (registered "vis-source-only") 'answer)))]

              (expect (= 42 (invoke)))
              (expect (= packages (python-runtime/ensure-project! project)))
              (expect (not (.exists (io/file project ".venv"))))
              (write-ext! ext-dir
                          "source/current/src/source_only.py"
                          "def answer():\n    \"Return the fixture value.\"\n    return 43\n")
              (expect (= 42 (invoke)))
              (expect (= 0 (:failed (pyx/reload-python-extensions! opts))))
              (expect (= 43 (invoke)))
              (expect (not (.exists (io/file project ".venv")))))))))))

(defdescribe package-staging-is-not-scanned-test
             (it "ignores an incomplete hidden install directory"
                 (with-fresh-loaded {".install-incomplete/extension.py"
                                     "raise RuntimeError('not admitted')
"}
                                    (fn [result _]
                                      (expect (= 0 (:failed result)))
                                      (expect (= 0 (:loaded result)))))))

(defdescribe
  python-symbol-contract-test
  ;; Issues #176 and #179: wrapped typed metadata survives registration and reload.
  (it
    "uses one inert contract for keyword-only docs and callable inspection across reloads"
    (with-fresh-loaded
      {"contract_helpers/__init__.py"
       (str "from functools import wraps\n"
            "def wrapped(fn):\n    @wraps(fn)\n    def call(*args, **kwargs):\n"
            "        return fn(*args, **kwargs)\n    return call\n")
       "contract_tools.py"
       (str
         "from __future__ import annotations\n" "from dataclasses import dataclass\n"
         "from typing import Annotated\n" "from contract_helpers import wrapped\n"
         "from blockether import vis\n" "@dataclass(frozen=True)\n"
         "class Result:\n" "    \"A greeting result.\"\n"
         "    text: Annotated[str, 'Greeting text.']\n"
         "@dataclass(frozen=True)\nclass Results:\n    items: tuple[Result, ...]\n"
         "    opaque: object = None\n    missing: MissingResult = None\n"
         "ext = vis.Extension(name='contract-tools', description='Contract tools', alias='greet')\nclass Greeter:\n    @ext.method(tag='mutation')\n    @wrapped\n"
         "    def hello(self, name: str, /, *, loud: bool = False, note: str | None = None) -> Results:\n"
         "        \"Greet one person without changing state.\"\n"
         "        return Results((Result(name.upper() if loud else name),))\n"
         "ext.expose(Greeter(), name='greet')\n")}
      (fn [result {:keys [ext-dir]}]
        (expect (= 1 (:loaded result)))
        (let [made
              (ep/create-python-context {} nil {:worker? true} nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx :extensions (atom []) :active-extensions (atom [])}]

          (try
            (dotimes [iteration 2]
              (let [ext (registered "contract-tools")
                    entry (first (get-in ext [:ext/engine :ext.engine/symbols]))]

                (expect (= "greet.hello" (get-in entry [:ext.symbol/contract "name"])))
                (reset! (:extensions env) [ext])
                (loop-env/sync-active-extension-symbols! env [ext])
                (let
                  [answer
                   (ep/run-python-block
                     ctx
                     (str
                       "import json, inspect, typing\n"
                       ;; #273: the wrapped method's annotations reach the sandbox as static types.
                       "sig = inspect.signature(greet.hello)\n"
                       "assert str(sig) == "
                       (pr-str
                         (if (zero? iteration)
                           "(name: str, /, *, loud: bool = False, note: str | None = None) -> 'Results'"
                           (str "(name: str, /, *, loud: bool = False, note: str | None = None, "
                                "repeat: int = 1) -> 'Results'")))
                       ", str(sig)\n"
                       "assert sig.parameters['name'].kind is inspect.Parameter.POSITIONAL_ONLY\n"
                       "assert sig.parameters['name'].annotation is str\n"
                       "assert sig.parameters['note'].annotation == (str | None)\n"
                       "assert sig.return_annotation == 'Results'\n"
                       "notes = greet.hello.__annotations__\n"
                       "assert notes['name'] is str and notes['loud'] is bool, notes\n"
                       "assert notes['note'] == (str | None) and notes['return'] == 'Results', notes\n"
                       (when (pos? iteration) "assert notes['repeat'] is int, notes\n")
                       "assert getattr(greet.hello, '__signature__', None) is None\n"
                       "try:\n    typing.get_type_hints(greet.hello)\n"
                       "except NameError as exc:\n    assert 'Results' in str(exc), exc\n"
                       "else:\n    raise AssertionError('record names must stay forward references')\n"
                       "hints = typing.get_type_hints(greet.hello, localns={'Results': dict})\n"
                       "assert hints['return'] is dict and hints['note'] == typing.Optional[str], hints\n"
                       "assert greet.hello.contract['tag'] == 'mutation'\n"
                       "assert greet.hello.contract['returns']['fields'][0]['type']['variadic'] is True\n"
                       "assert 'tuple[Result, ...]' in doc('greet.hello')\n"
                       "assert greet.hello.contract['returns']['fields'][1]['type']['kind'] == 'opaque'\n"
                       "assert greet.hello.contract['returns']['fields'][2]['type']['kind'] == 'unresolved'\n"
                       "assert 'opaque: object (opaque)' in doc('greet.hello')\n"
                       "assert 'missing: MissingResult (unresolved)' in doc('greet.hello')\n"
                       "assert greet.hello.contract['name'] == 'greet.hello'\n"
                       "assert greet.hello.contract['parameters'][1]['kind'] == 'keyword_only'\n"
                       "assert 'loud: bool' in doc('greet.hello')\n"
                       "assert "
                       (pr-str (if (zero? iteration) "Greeting text." "Reloaded greeting text."))
                       " == greet.hello.contract['returns']['fields'][0]['type']['arguments'][0]['fields'][0]['type']['description']\n"
                       "assert "
                       (pr-str (if (zero? iteration) "Greeting text." "Reloaded greeting text."))
                       " in doc('greet.hello')\n"
                       "value = await greet.hello('Ada', loud=True)\n"
                       ;; Regression #240: subscription survives the real extension boundary and reload.
                       ;; A field with the name of a dict method is read by key (#462).
                       "assert value['items'] is value.get('items') and callable(value.items)\n"
                       "assert value['items'][0]['text'] == value['items'][0].text == 'ADA'\n"
                       "assert value['opaque'] is None and value['missing'] is None\n"
                       "try:\n    value['unknown']\n"
                       "except KeyError as exc:\n    assert 'items' in str(exc) and 'unknown' in str(exc)\n"
                       "else:\n    raise AssertionError('unknown field accepted')\n"
                       "try:\n    value['items'][0]['text'] = 'changed'\n"
                       "except TypeError:\n    pass\n"
                       "else:\n    raise AssertionError('mutable subscription')\n"
                       "assert (await greet.hello('Ada'))['items'][0].text == 'Ada'\n"
                       (when (pos? iteration)
                         "assert (await greet.hello('Ada', repeat=2))['items'][0].text == 'AdaAda'\n")
                       "try:\n    value['items'][0].text = 'changed'\n"
                       "except AttributeError:\n    pass\n"
                       "else:\n    raise AssertionError('mutable nested result')\n"
                       "print(json.dumps(greet.hello.contract['returns']['fields'][0]['name']))"))]
                  (expect (nil? (:error answer)) (pr-str answer))
                  (expect (str/includes? (or (:stdout answer) "") "items"))))
              (when (zero? iteration)
                (write-ext! ext-dir
                            "contract_tools.py"
                            (-> (slurp (io/file ext-dir "contract_tools.py"))
                                (str/replace "Greeting text." "Reloaded greeting text.")
                                (str/replace "note: str | None = None)"
                                             "note: str | None = None, repeat: int = 1)")
                                (str/replace "Result(name.upper() if loud else name)"
                                             "Result((name.upper() if loud else name) * repeat)")))
                (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))))
            (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  python-postponed-annotations-test
  ;; Python 3.14 defers annotations; without a future import in the extension file,
  ;; `doc()` reported every type as unresolved and dropped the return fields.
  (it
    "compiles extension files with postponed annotations"
    (with-fresh-loaded
      {"plain_tools.py"
       (str
         "\"Tools whose file has no future import 📦.\"\n" "from dataclasses import dataclass\n"
         "from blockether import vis\n"
         "@dataclass(frozen=True)\nclass Run:\n    run_id: int\n    branch: str\n"
         "class Plain:\n" "    def runs(self, repo: str | None = None, limit: int = 10) -> Run:\n"
         "        \"List recent runs.\"\n" "        return Run(limit, repo or 'main')\n"
         "assert __doc__ == 'Tools whose file has no future import 📦.', __doc__\n"
         "ext = vis.Extension(name='plain-tools', description='Plain tools', alias='plain')\next.expose(Plain(), name='plain')\n")}
      (fn [result _]
        (expect (= 1 (:loaded result)))
        (let [ext
              (registered "plain-tools")

              made
              (ep/create-python-context {} nil {:worker? true} nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

          (try
            (loop-env/sync-active-extension-symbols! env [ext])
            (let
              [answer
               (ep/run-python-block
                 ctx
                 (str
                   "import inspect\n" "text = doc('plain.runs')\n"
                   "assert 'deferred annotation' not in text, text\n"
                   "assert 'run_id: int' in text and 'branch: str' in text, text\n"
                   "sig = inspect.signature(plain.runs)\n"
                   "assert str(sig) == \"(repo: str | None = None, limit: int = 10) -> 'Run'\", str(sig)\n"
                   "assert (await plain.runs(limit=3)).run_id == 3\n" "print('postponed')"))]
              (expect (nil? (:error answer)) (pr-str answer))
              (expect (str/includes? (or (:stdout answer) "") "postponed")))
            (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  python-literal-defaults-test
  ;; #281: literals cross the trusted extension boundary without changing dispatch.
  (it
    "exposes defaults for functions and methods in both sandboxes across reload"
    (doseq [worker? [false true]]
      (with-fresh-loaded
        {"literal_defaults.py"
         (str
           "from blockether import vis\n"
           "class Opaque:\n" "    def __repr__(self):\n"
           "        raise AssertionError('custom repr ran')\n" "TOKEN = Opaque()\n"
           "OPTIONS = [1]\n"
           "def query(dry_run: bool=False, limit: int=200, since: str='1h', services=(), *, token=TOKEN, options=OPTIONS, label='literal =Ellipsis = Ellipsis'):\n"
           "    \"Query services without changing them.\"\n"
           "    return {'dry_run': dry_run, 'limit': limit, 'since': since, 'services': services, 'token_default': token is TOKEN, 'options_default': options is OPTIONS, 'options': options}\n"
           "ext = vis.Extension(name='literal-defaults', description='Inspect declared defaults', alias='default_probe')\n"
            "class Tools:\n" "    @ext.method()\n"
           "    def value(self, value: int=200):\n" "        \"Read a value.\"\n"
           "        return value\n"
            "ext.tool(query, name='literal_query')\next.expose(Tools(), name='literal_tools')\n"
            "ext.expose(vis.types.Catalog(ext), name='literal_catalog')\n")}
        (fn [result {:keys [ext-dir]}]
          (expect (= 1 (:loaded result)))
          (let [made (ep/create-python-context {} nil {:worker? worker?} nil)
                ctx (:python-context made)
                env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}]

            (try
              (dotimes [iteration 2]
                (let [ext (registered "literal-defaults")]
                  (reset! (:extensions env) [ext])
                  (if worker?
                    (loop-env/sync-active-extension-symbols! env [ext])
                    ;; A local test context has no owning worker; use the registration context.
                    (loop-env/sync-extension-symbols-into! ctx (dissoc env :python-context) [ext]))
                  (ep/set-python-binding! ctx 'expected_limit (+ 200 iteration))
                  (ep/set-python-binding! ctx 'expected_since (if (zero? iteration) "1h" "2h"))
                  (let
                    [answer
                     (ep/run-python-block
                       ctx
                       (str
                         "import inspect, ast\n"
                         ;; Reload rebinds tools; signature-refresh-test covers retained references.
                         "kept_query, kept_method = literal_query, literal_tools.value\n"
                         "parameters = inspect.signature(kept_query).parameters\n"
                         "expected = {'dry_run': False, 'limit': expected_limit, 'since': expected_since, 'services': (), 'options': [1], 'label': 'literal =Ellipsis = Ellipsis'}\n"
                         "for name, value in expected.items():\n"
                         "    assert type(parameters[name].default) is type(value), name\n"
                         "    assert parameters[name].default == value, name\n"
                         "    contract = next(p for p in kept_query.contract['parameters'] if p['name'] == name)\n"
                         "    assert ast.literal_eval(contract['default_source']) == value, contract\n"
                         "    assert 'default ' + contract['default_source'] in doc('literal_query')\n"
                         "assert parameters['token'].default is Ellipsis\n"
                         "assert inspect.signature(kept_method).parameters['value'].default == expected_limit\n"
                         "spec = await literal_catalog.spec('literal_query')\n"
                         "assert next(p for p in spec.parameters if p.name == 'limit').default_source == str(expected_limit)\n"
                         "help_doc = await literal_catalog.help('literal_query')\n"
                         "assert 'default ' + str(expected_limit) in help_doc.text\n"
                         "parameters['options'].default.append(999)\n"
                         "result = await kept_query()\n"
                         "assert result['dry_run'] is False and result['limit'] == expected_limit\n"
                         "assert result['since'] == expected_since and result['services'] == []\n"
                         "assert result['token_default'] and result['options_default'] and result['options'] == [1]\n"
                         "assert (await kept_query(limit=7, token=None, options=[]))['limit'] == 7\n"
                         "assert (await kept_query(token=None))['token_default'] is False\n"
                         "assert await kept_method() == expected_limit\n"
                         "assert await kept_method(7) == 7\n" "print('defaults verified')\n"))]
                    (expect (nil? (:error answer))
                            (str "worker? " worker? " iteration " iteration " " (pr-str answer)))
                    (expect (= "defaults verified\n" (:stdout answer)))))
                (when (zero? iteration)
                  (write-ext! ext-dir
                              "literal_defaults.py"
                              (-> (slurp (io/file ext-dir "literal_defaults.py"))
                                  (str/replace "=200" "=201")
                                  (str/replace "'1h'" "'2h'")))
                  (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))))
              (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  python-record-argument-test
  ;; #289: a record a tool answered, or one the model built, reaches a parameter
  ;; annotated with that record as the record itself, also after reload.
  (it
    "rebuilds record arguments for functions and methods in both sandboxes across reload"
    (doseq [worker? [false true]]
      (with-fresh-loaded
        {"record_arguments.py"
         (str
           "from blockether import vis\n"
           "from dataclasses import dataclass, field\n" "@dataclass(frozen=True)\n"
           "class Job:\n" "    number: int\n"
           "@dataclass(frozen=True)\n" "class TriggerResult:\n"
           "    http_code: int\n" "    job_path: str\n"
           "    jobs: list[Job] = field(default_factory=list)\n"
           "def trigger(job_path: str) -> TriggerResult:\n"
           "    'Trigger a build.'\n" "    return TriggerResult(201, job_path, [Job(7)])\n"
           "def checked(result, jobs=()):\n"
           "    if not isinstance(result, TriggerResult) or not all(isinstance(job, Job) for job in [*result.jobs, *jobs]):\n"
           "        raise TypeError(f'result must be a TriggerResult, not {type(result).__name__}')\n"
           "    return result\n"
           "def status(result: TriggerResult, *, jobs: list[Job] | None = None) -> str:\n"
           "    'Read a triggered build.'\n"
           "    checked(result, jobs or [])\n"
           "    return f'{result.http_code} {result.job_path} {[job.number for job in result.jobs]} {[job.number for job in jobs or []]}'\n"
           "def render(**_):\n" "    return None\n"
           "ext = vis.Extension(name='record-arguments', description='Pass records between tools', alias='record_probe')\nclass Builds:\n"
           "    @ext.method(activity=vis.activity.Activity(label='Read build path', show_start=False, render=render))\n"
           "    def read(self, result: TriggerResult) -> str:\n"
           "        'Read the job path of a triggered build.'\n"
           "        return checked(result).job_path\n"
           "ext.tool(trigger, name='ci_trigger')\next.tool(status, name='ci_status')\next.expose(Builds(), name='ci_builds')\n")}
        (fn [result {:keys [ext-dir]}]
          (expect (= 1 (:loaded result)))
          (let [made (ep/create-python-context {} nil {:worker? worker?} nil)
                ctx (:python-context made)
                env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}]

            (try
              (dotimes [iteration 2]
                (let [ext (registered "record-arguments")]
                  (reset! (:extensions env) [ext])
                  (if worker?
                    (loop-env/sync-active-extension-symbols! env [ext])
                    ;; A local test context has no owning worker; use the registration context.
                    (loop-env/sync-extension-symbols-into! ctx (dissoc env :python-context) [ext]))
                  (let [answer
                        (ep/run-python-block
                          ctx
                          (str "import dataclasses\n" "result = await ci_trigger('a/b')\n"
                               "assert type(result).__name__ == 'TriggerResult', type(result)\n"
                               ;; `kept` stays the first load's record, sent to the reloaded tools.
                               "try:\n"
                               "    kept\n" "except NameError:\n"
                               "    kept = result\n" "@dataclasses.dataclass\n"
                               "class Built:\n" "    http_code: int\n"
                               "    job_path: str\n" "    jobs: list\n"
                               "print(await ci_status(result))\n" "print(await ci_status(kept))\n"
                               "print(await ci_status(result=result, jobs=result.jobs))\n"
                               "print(await ci_builds.read(kept))\n"
                               "print(await ci_status(Built(203, 'c/d', [{'number': 9}])))\n"
                               "print(await ci_status({'http_code': 204, 'job_path': 'e/f'}))\n"))
                        code (if (zero? iteration) "201" "202")]

                    (expect (nil? (:error answer))
                            (str "worker? " worker? " iteration " iteration " " (pr-str answer)))
                    (expect (= (str code
                                    " a/b [7] []\n"
                                    "201 a/b [7] []\n" code
                                    " a/b [7] [7]\n" "a/b\n"
                                    "203 c/d [9] []\n" "204 e/f [] []\n")
                               (:stdout answer)))))
                (when (zero? iteration)
                  (write-ext!
                    ext-dir
                    "record_arguments.py"
                    (str/replace (slurp (io/file ext-dir "record_arguments.py")) "201" "202"))
                  (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))))
              (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  python-nested-record-argument-test
  ;; #427: a typed extension method refused chats that the sandbox passed. A sandbox
  ;; record keeps its class name, so a nested union member rebuilds as the class sent,
  ;; and a misfit fails before the call, with types and the loaded source sha only.
  (it
    "rebuilds nested domain records from the sandbox in both sandboxes across reload"
    (doseq [worker? [false true]]
      (with-fresh-loaded
        {"chat_records.py"
         (str
           "from blockether import vis\n"
           "from dataclasses import dataclass\n" "@dataclass(frozen=True)\n"
           "class Work:\n" "    pass\n"
           "@dataclass(frozen=True)\n" "class Personal:\n"
           "    pass\n" "@dataclass(frozen=True)\n"
           "class Chat:\n" "    id: str\n"
           "    title: str\n" "    category: Work | Personal | None = None\n"
           "def listed() -> list[Chat]:\n" "    'List chats.'\n"
           "    return [Chat('a', 'A', Personal()), Chat('b', 'B', Work())]\n" "def render(**_):\n"
           "    return None\n" "ext = vis.Extension(name='chat-records', description='Pass nested records', alias='chat_probe')\nclass Teams:\n"
           "    @ext.method(activity=vis.activity.Activity(label='Tag chats', show_start=False, render=render))\n"
           "    def update_chat_list(self, profile: str, *, chats: list[Chat]) -> str:\n"
           "        'Tag chats.'\n" "        assert all(isinstance(chat, Chat) for chat in chats)\n"
           "        return 'v1 ' + ' '.join(f'{c.id}:{type(c.category).__name__}' for c in chats)\n"
           "ext.tool(listed, name='chats_listed')\next.expose(Teams(), name='teams')\n")}
        (fn [result {:keys [ext-dir]}]
          (expect (= 1 (:loaded result)))
          (let [made (ep/create-python-context {} nil {:worker? worker?} nil)
                ctx (:python-context made)
                env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}]

            (try
              (dotimes [iteration 2]
                (let [ext (registered "chat-records")
                      sha (subs (util/sha256-hex (slurp (io/file ext-dir "chat_records.py"))) 0 12)]

                  (reset! (:extensions env) [ext])
                  (if worker?
                    (loop-env/sync-active-extension-symbols! env [ext])
                    (loop-env/sync-extension-symbols-into! ctx (dissoc env :python-context) [ext]))
                  (let
                    [answer
                     (ep/run-python-block
                       ctx
                       (str
                         "import dataclasses, re, types\n"
                         "chats = await chats_listed()\n"
                         ;; `kept` stays the first load's records, sent to the reloaded tool.
                         "try:\n"
                         "    kept\n" "except NameError:\n"
                         "    kept = chats\n"
                         "print(await teams.update_chat_list('p', chats=kept))\n"
                         "@dataclasses.dataclass\n" "class Personal:\n"
                         "    pass\n"
                         "print(await teams.update_chat_list('p', chats=[types.SimpleNamespace(id='c', title='C', category=Personal()), {'id': 'd', 'title': 'D'}]))\n"
                         "for chats in ([{'id': 'e', 'title': 'E', 'category': {}}], [{'id': 'secret-id', 'title': 'T', 'unread': 1}]):\n"
                         "    try:\n"
                         "        await teams.update_chat_list('p', chats=chats)\n"
                         "    except Exception as error:\n"
                         "        text = str(error)\n"
                         "        print(text[text.index('argument'):text.index(' (extension')], 'secret' in text, re.search(r'sha256 (\\w+)', text).group(1))\n"))
                     code (if (zero? iteration) "v1" "v2")]

                    (expect (nil? (:error answer))
                            (str "worker? " worker? " iteration " iteration " " (pr-str answer)))
                    (expect
                      (= (str code
                              " a:Personal b:Work\n"
                              code
                              " c:Personal d:NoneType\n"
                              "argument `chats[0].category`: dict fits Work and Personal;"
                              " pass a record of one of them False "
                              sha
                              "\n"
                              "argument `chats[0]`: expected Chat, got dict with unknown"
                              " fields unread False "
                              sha
                              "\n")
                         (str/replace (:stdout answer) #"[\w.]+\.(Work|Personal|Chat)\b" "$1")))))
                (when (zero? iteration)
                  (write-ext!
                    ext-dir
                    "chat_records.py"
                    (str/replace (slurp (io/file ext-dir "chat_records.py")) "'v1 '" "'v2 '"))
                  (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))))
              (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  python-record-derived-data-test
  ;; #367: a model's properties and its own `str` text reach the sandbox, while
  ;; methods stay in the extension and the record still rebuilds as an argument.
  (it
    "sends public properties as fields and custom str text in both sandboxes"
    (doseq [worker? [false true]]
      (with-fresh-loaded
        {"model_status.py"
         (str
           "from blockether import vis\n"
           "from dataclasses import dataclass\n" "@dataclass(frozen=True)\n"
           "class Phase:\n" "    number: int\n"
           "    @property\n" "    def label(self) -> str:\n"
           "        return f'phase {self.number}'\n" "@dataclass(frozen=True)\n"
           "class Status:\n" "    env: str\n"
           "    phases: tuple[Phase, ...] = ()\n" "    @property\n"
           "    def next_phase(self) -> int:\n" "        return len(self.phases) + 1\n"
           "    @property\n" "    def broken(self) -> int:\n"
           "        raise RuntimeError('not ready')\n" "    @property\n"
           "    def _hidden(self) -> int:\n" "        return 1\n"
           "    def text_report(self) -> str:\n"
           "        return f'STATUS: {self.env} next {self.next_phase}'\n"
           "    __str__ = text_report\n" "def status(env: str) -> Status:\n"
           "    'Read one environment.'\n" "    return Status(env, (Phase(1),))\n"
           "def report(status: Status) -> str:\n" "    'Report one environment.'\n"
           "    if not isinstance(status, Status) or not isinstance(status.phases[0], Phase):\n"
           "        raise TypeError(f'status must be a Status, not {type(status).__name__}')\n"
           "    return status.text_report()\n"
           "ext = vis.Extension(name='model-status', description='Return models', alias='model_probe')\next.tool(status, name='env_status')\next.tool(report, name='env_report')\n")}
        (fn [result _]
          (expect (= 1 (:loaded result)))
          (let [made (ep/create-python-context {} nil {:worker? worker?} nil)
                ctx (:python-context made)
                env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}
                ext (registered "model-status")]

            (try
              (reset! (:extensions env) [ext])
              (if worker?
                (loop-env/sync-active-extension-symbols! env [ext])
                (loop-env/sync-extension-symbols-into! ctx (dissoc env :python-context) [ext]))
              (let
                [answer
                 (ep/run-python-block
                   ctx
                   (str
                     "r = await env_status('DEV04')\n"
                     "print(r.next_phase, r['next_phase'], r.phases[0].label)\n" "print(r)\n"
                     "print(str(r.phases[0]) == repr(r.phases[0]))\n" "print(list(r.keys()))\n"
                     "print(hasattr(r, 'broken'), hasattr(r, 'text_report'), hasattr(r, '_hidden'))\n"
                     "print(await env_report(r))\n"))]
                (expect (nil? (:error answer)) (str "worker? " worker? " " (pr-str answer)))
                (expect (= (str "2 2 phase 1\n" "STATUS: DEV04 next 2\n"
                                "True\n" "['env', 'phases', 'next_phase']\n"
                                "False False False\n" "STATUS: DEV04 next 2\n")
                           (:stdout answer))
                        (str "worker? " worker?)))
              (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  python-string-list-argument-test
  ;; #324: a bare string for a list of strings reaches the tool as one item, not one
  ;; item for each character, so `py.lint_code('/src/app.py')` cannot lint `/`.
  (it
    "passes a bare string to a list of strings as one item in both sandboxes"
    (doseq [worker? [false true]]
      (with-fresh-loaded
        {"string_lists.py"
         (str
           "from __future__ import annotations\n" "from collections.abc import Sequence\n"
           "from typing import Annotated\n" "from blockether import vis\n"
           "def render(**_):\n" "    return None\n"
           "ext = vis.Extension(name='string-lists', description='Take lists of strings', alias='string_lists')\nclass Tools:\n"
           "    @ext.method(activity=vis.activity.Activity(label='Lint files', show_start=False, render=render))\n"
           "    def lint(self, paths: Annotated[Sequence[str], 'Files.'] = (), *, names: list[str] | str = ()) -> str:\n"
           "        'Name the files to lint.'\n"
           "        return f'{list(paths)!r} {names!r}'\n"
           "ext.expose(Tools(), name='list_probe')\n")}
        (fn [result _]
          (expect (= 1 (:loaded result)))
          (let [made (ep/create-python-context {} nil {:worker? worker?} nil)
                ctx (:python-context made)
                env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}
                ext (registered "string-lists")]

            (try (reset! (:extensions env) [ext])
                 (if worker?
                   (loop-env/sync-active-extension-symbols! env [ext])
                   (loop-env/sync-extension-symbols-into! ctx (dissoc env :python-context) [ext]))
                 (let [answer (ep/run-python-block
                                ctx
                                (str
                                  "print(await list_probe.lint('/src/app.py'))\n"
                                  "print(await list_probe.lint(['a.py', 'b.py'], names='n'))\n"))]
                   (expect (nil? (:error answer)) (str "worker? " worker? " " (pr-str answer)))
                   (expect (= "['/src/app.py'] ()\n['a.py', 'b.py'] 'n'\n" (:stdout answer))
                           (str "worker? " worker?)))
                 (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  bounded-symbol-contract-doc-test
  ;; Issue #234: compact docs and the complete schema must survive the real host boundary.
  (it
    "deduplicates and bounds discovery without truncating callable metadata or results"
    (with-fresh-loaded
      {"schema_probe.py"
       (slurp
         "e2e/extension-schema-discovery/environment/workspace/.vis/extensions/schema_probe.py")}
      (fn [result {:keys [ext-dir]}]
        ;; The eval harness makes .vis/calls next to .vis/extensions; the mock records there.
        (.mkdirs (io/file (.getParentFile ^java.io.File ext-dir) "calls"))
        (expect (= 1 (:loaded result)) (pr-str (pyx/load-failures)))
        (let [ext
              (registered "schema-probe")

              made
              (ep/create-python-context {} nil {:worker? true} nil)

              ctx
              (:python-context made)

              env
              {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

          (try
            (loop-env/sync-active-extension-symbols! env [ext])
            (let
              [answer
               (ep/run-python-block
                 ctx
                 (str
                   "cards_doc = doc('schema_probe.cards')\n"
                   "assert 'Returns: ToolCard | tuple[ToolCard, ...]' in cards_doc\n"
                   "assert 'Sandbox sequences are list-like, not Python tuples' in cards_doc\n"
                   "assert cards_doc.count('- key: str\\n') == 1, cards_doc\n"
                   "assert 'key: str | None (positional_or_keyword; default None)' in cards_doc\n"
                   "before = schema_probe.monitor.contract\n"
                   "monitor_doc = doc('schema_probe.monitor')\n"
                   "assert 'Effect: observation' in monitor_doc\n"
                   "assert 'Read a fixed local monitor snapshot without changing it.' in monitor_doc\n"
                   "assert monitor_doc.count('- address: str') == 1\n"
                   "assert 'Microseconds' not in monitor_doc\n"
                   "assert 'schema_probe.monitor.contract' in monitor_doc\n"
                   "assert len('Model schemas:' + monitor_doc.split('Model schemas:', 1)[1]) <= 2048\n"
                   "assert monitor_doc == doc('schema_probe.monitor')\n"
                   "assert before == schema_probe.monitor.contract\n"
                   "assert schema_probe.cards.contract['parameters'][0]['default_is_none'] is True\n"
                   "card = await schema_probe.cards('atlas')\n"
                   "cards = await schema_probe.cards()\n"
                   "value = await schema_probe.monitor()\n"
                   "assert card.name == 'Atlas' and len(cards) == 2\n"
                   "assert value.active_jobs == 7\n"
                   "assert value.failures[0].target.address == '10.0.0.5'\n"
                   "typ = next(f['type'] for f in before['returns']['fields'] if f['name'] == 'diagnostics')\n"
                   "sample = value.diagnostics\n"
                   "for _ in range(40):\n"
                   "    typ = next(f['type'] for f in typ['fields'] if f['name'] == 'sample')\n"
                   "    sample = sample.sample\n"
                   "assert typ['fields'][0]['type']['description'] == 'Microseconds since the last successful heartbeat.'\n"
                   "assert sample.elapsed == 750\n"
                   "print('compact docs, complete contract and results')"))]
              (expect (nil? (:error answer)) (pr-str answer))
              (expect (str/includes? (or (:stdout answer) "")
                                     "compact docs, complete contract and results")))
            (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  typed-catalog-recipe-test
  ;; Issue #203: registration-only tests missed the typed catalog/host boundary.
  (it
    "runs the documented catalog and tools through the trusted worker and sandbox"
    (let [document
          (slurp "resources/vis-docs/extension-design.md")

          source
          (second (re-find #"(?s)```python\n# counter.py\n(.*?)\n```" document))]

      (expect (string? source))
      (with-fresh-loaded
        {"catalog_recipe.py"
          (str source "

@ext.tool
def catalog_probe(names: list[str], signature: str):
    \"Check the catalog against the registered counter tools.\"
    namespace = catalog.spec('counter')
    assert [tool.name for tool in namespace.members] == names
    spec = catalog.spec('counter.write')
    assert spec.tag == 'mutation'
    assert spec.parameters[1].kind == 'keyword_only'
    assert spec.returns.fields[0].type.description == 'Number of completed items.'
    assert spec.signature == signature
    help_doc = catalog.help('counter.write')
    assert help_doc.tool == 'counter.write'
    try:
        spec.parameters[0].name = 'changed'
    except AttributeError:
        return help_doc.text
    raise AssertionError('mutable catalog result')
")}
        (fn [loaded {:keys [ext-dir]}]
          (expect (= 1 (:loaded loaded)))
          (let [ctx
                (:python-context (ep/create-python-context {} nil {:worker? true} nil))

                env
                {:python-context ctx :extensions (atom []) :active-extensions (atom [])}

                ext
                (registered "counter-example")]

            (try
              (reset! (:extensions env) [ext])
              (loop-env/sync-active-extension-symbols! env [ext])
              (let
                [answer
                 (ep/run-python-block
                   ctx
                   (str
                     "names = sorted(row.name for row in apropos(r'^counter\\.'))\n"
                     "assert names == ['counter.read', 'counter.write'], names\n"
                     "help_text = await catalog_probe(names, counter.write.contract['signature'])\n"
                     "assert 'Effect: mutation' in help_text and 'Effect: mutation' in doc('counter.write')\n"
                     "path = " (pr-str (str (io/file ext-dir "count.txt")))
                     "\n" "assert (await counter.read(path)).value == 0\n"
                     "assert (await counter.write(path, value=3)).value == 3\n"
                     "assert (await counter.read(path)).value == 3\n"
                     "print('catalog-host-ok')"))]
                (expect (nil? (:error answer)) (pr-str answer))
                (expect (str/includes? (or (:stdout answer) "") "catalog-host-ok")))
              (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  apropos-finds-extension-tools-by-intent-test
  ;; Issue #466: `apropos("issue|github")` missed the extension tool that files
  ;; GitHub issues, because a callable matched by its name alone.
  (it "matches a loaded tool by the opening of its docstring, names first"
      (let [source (second (re-find #"(?s)```python\n# counter.py\n(.*?)\n```"
                                    (slurp "resources/vis-docs/extension-design.md")))]
        (with-fresh-loaded
          {"catalog_recipe.py" source}
          (fn [loaded _]
            (expect (= 1 (:loaded loaded)))
            (let [ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                  env {:python-context ctx :extensions (atom []) :active-extensions (atom [])}
                  ext (registered "counter-example")]

              (try (reset! (:extensions env) [ext])
                   (loop-env/sync-active-extension-symbols! env [ext])
                   (let [answer (ep/run-python-block
                                  ctx
                                  (str "print([r.name for r in apropos('CALLER-OWNED FILE')])\n"
                                       "print([r.name for r in apropos('raises TypeError')])\n"
                                       "print([r.name for r in apropos('count')][:2])"))]
                     (expect (nil? (:error answer)) (pr-str answer))
                     (expect (= ["['counter.write']" "[]" "['counter.read', 'counter.write']"]
                                (str/split-lines (str (:stdout answer))))
                             (pr-str answer)))
                   (finally (ep/dispose-python-context! ctx)))))))))

(defdescribe
  package-owned-skills-test
  ;; Issue #176: package procedures follow the same successful reload as code.
  (it
    "discovers qualified skills with resources and retains last-good on failure"
    (with-redefs [python-runtime/ensure-project! (fn [_]
                                                   (io/file (runtime/packages-dir)))]
      (with-fresh-loaded
        {"skillpack/current/pyproject.toml"
         (str "[project]\nname='vis-skillpack'\nversion='1.0.0'\n"
              "description='Skill package'\nrequires-python='>=3.11'\n"
              "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='workflows'\n"
              "skills=['skills/review']\n")
         "skillpack/current/extension.py"
         "from blockether import vis\next = vis.Extension(name='vis-skillpack', description='Skill package')\n"
         "skillpack/current/skills/review/SKILL.md"
         "---\nname: review\ndescription: Review when requested.\n---\nRead v1.\n"
         "skillpack/current/skills/review/references/checklist.md" "Checklist v1."}
        (fn [result {:keys [ext-dir]}]
          (expect (= 1 (:loaded result)))
          (let [find-skill #(some (fn [s]
                                    (when (= "vis-skillpack/review" (:name s)) s))
                                  (discovery/skills))
                first-skill (find-skill)
                entry (io/file ext-dir "skillpack/current/extension.py")
                skill-file (io/file ext-dir "skillpack/current/skills/review/SKILL.md")
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                check-discovery (fn [body description]
                                  (let [answer (ep/run-python-block
                                                 ctx
                                                 (str "hits = apropos(r'^vis-skillpack/review$')\n"
                                                      (if body
                                                        (str "assert len(hits) == 1, repr(hits)\n"
                                                             "assert hits[0].type == 'skill'\n"
                                                             "assert hits[0].body == "
                                                             (json-text description)
                                                             "\n"
                                                             "assert "
                                                             (json-text body)
                                                             " in doc(hits[0])\n")
                                                        "assert not hits, repr(hits)\n")
                                                      "print('discovery verified')"))]
                                    (expect (nil? (:error answer)) (pr-str answer))
                                    (expect (str/includes? (or (:stdout answer) "")
                                                           "discovery verified"))))]

            (try (check-discovery "Read v1." "Review when requested.")
                 (expect (= "1.0.0" (get-in first-skill [:package :version])))
                 (expect (= ["references/checklist.md"] (:resources first-skill)))
                 (expect (= "Checklist v1."
                            (slurp (io/file (:dir first-skill) "references/checklist.md"))))
                 (expect (nil? (:project-root first-skill)))
                 (spit skill-file
                       "---\nname: review\ndescription: Review revised inputs.\n---\nRead v2.\n")
                 (expect (= (:body first-skill) (:body (find-skill))))
                 (check-discovery "Read v1." "Review when requested.")
                 (let [code (slurp entry)]
                   (spit entry "raise RuntimeError('fixture load failure')\n")
                   (expect (= 1 (:failed (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
                   (expect (= (:body first-skill) (:body (find-skill))))
                   (check-discovery "Read v1." "Review when requested.")
                   (spit entry code))
                 (expect (= 1 (:loaded (pyx/reload-python-extensions! {:dirs [(str ext-dir)]}))))
                 (expect (= "Read v2.\n" (:body (find-skill))))
                 (check-discovery "Read v2." "Review revised inputs.")
                 (pyx/reload-python-extensions! {:dirs []})
                 (expect (nil? (find-skill)))
                 (check-discovery nil nil)
                 (finally (ep/dispose-python-context! ctx))))))))
  (it
    "keeps a skill declared with settings = false out of settings"
    (with-redefs [python-runtime/ensure-project! (fn [_]
                                                   (io/file (runtime/packages-dir)))]
      (with-fresh-loaded
        {"quietpack/current/pyproject.toml"
         (str "[project]\nname='vis-quietpack'\nversion='1.0.0'\n"
              "description='Quiet skill package'\nrequires-python='>=3.11'\n"
              "dependencies=['vis-agent>=0.1.0']\n[tool.vis]\ncategory='workflows'\n"
              "skills=[{path='skills/guide', settings=false}, 'skills/review']\n")
         "quietpack/current/extension.py"
         "from blockether import vis\next = vis.Extension(name='vis-quietpack', description='Quiet skill package')\n"
         "quietpack/current/skills/guide/SKILL.md"
         "---\nname: guide\ndescription: Guide when requested.\n---\nGuide.\n"
         "quietpack/current/skills/review/SKILL.md"
         "---\nname: review\ndescription: Review when requested.\n---\nReview.\n"}
        (fn [result _]
          (expect (= 1 (:loaded result)) (pr-str result))
          (let [skills (into {} (map (juxt :name identity)) (discovery/skills))
                guide (get skills "vis-quietpack/guide")
                review (get skills "vis-quietpack/review")]

            (expect (false? (:settings? guide)))
            (expect (discovery/own-setting? review))
            (expect (nil? (toggles/toggle-spec (scoped/resource-id :skills "vis-quietpack/guide"))))
            (expect (some? (toggles/toggle-spec (scoped/resource-id :skills
                                                                    "vis-quietpack/review"))))))))))

(defdescribe
  authoring-example-test
  ;; #176: load the documented package itself, not a second copy of its snippets.
  ;; #232: short semantic docstrings retain generated call shape across the real host boundary.
  (it
    "loads the one-file tutorial and calls its documented defaults in the sandbox"
    (let [source (second (re-find
                           #"(?s)```python\n# \.vis/extensions/greeting_tools\.py\n(.*?)\n```"
                           (slurp (io/resource "vis-docs/extending.md"))))]
      (expect (some? source))
      (with-fresh-loaded
        {"greeting_tools.py" source}
        (fn [result _]
          (expect (= 1 (:loaded result)) (pr-str result))
          (let [ext (registered "greeting")
                ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                env {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

            (try
              (loop-env/sync-active-extension-symbols! env [ext])
              (let
                [answer
                 (ep/run-python-block
                   ctx
                   (str
                     "hits = apropos(r'^hello$')\n" "assert len(hits) == 1, repr(hits)\n"
                     "assert 'hello(name: str, *, uppercase: bool = False) -> str' in doc(hits[0])\n"
                     "assert 'uppercase: bool (keyword_only; default False)' in doc(hits[0])\n"
                     "assert 'Returns: str' in doc(hits[0])\n"
                     "assert hello.contract['parameters'][1]['has_default']\n"
                     "assert await hello('Ada') == 'Hello, Ada!'\n"
                     "assert await hello('Ada', uppercase=True) == 'HELLO, ADA!'\n"
                     "print('tutorial verified')"))]
                (expect (nil? (:error answer)) (pr-str answer))
                (expect (str/includes? (or (:stdout answer) "") "tutorial verified")))
              (finally (ep/dispose-python-context! ctx))))))))
  (it
    "exposes its contract, result, documentation and packaged skill in a real session"
    (let [example
          (io/file (.resolve (.toURI (io/resource "blockether/vis/__init__.py"))
                                 "../../../examples/greeter"))

          files
          ["pyproject.toml" "extension.py" "src/vis_greeter/__init__.py" "skills/greeting/SKILL.md"
           "skills/greeting/references/style.md"]

          sources
          (into {}
                (map (fn [path]
                       [(str "greeter/current/" path) (slurp (io/file example path))]))
                files)]

      (with-redefs [python-runtime/ensure-project! (fn [_]
                                                     (io/file (runtime/packages-dir)))]
        (with-fresh-loaded
          sources
          (fn [result _]
            (expect (= 1 (:loaded result)) (pr-str result))
            (let [ext (registered "vis-greeter")
                  ctx (:python-context (ep/create-python-context {} nil {:worker? true} nil))
                  env {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

              (try
                (loop-env/sync-active-extension-symbols! env [ext])
                (let
                  [answer
                   (ep/run-python-block
                     ctx
                     (str
                       "hits = apropos(r'^(?:greet[.]hello|vis-greeter/greeting|extension-(?:design|packages|development|api|troubleshooting))$')\n"
                       "assert len(hits) == 7, repr(hits)\n"
                       "by_name = {hit.name: hit for hit in hits}\n"
                       "tool_hit = by_name['greet.hello']\n"
                       "assert tool_hit.type == 'tool', repr(tool_hit)\n"
                       "assert tool_hit.body.startswith('Greet one person.'), repr(tool_hit)\n"
                       "assert 'Parameters:' not in tool_hit.body\n"
                       "assert 'Unicode code points' in doc(tool_hit)\n"
                       "assert 'uppercase: bool' in doc(tool_hit)\n"
                       "assert 'Preserves capitalization unless uppercase is requested.' in doc(tool_hit)\n"
                       "assert \"greet.hello(name: str, *, uppercase: bool = False) -> 'Greeting'\" in doc(tool_hit)\n"
                       "assert 'uppercase: bool (keyword_only; default False)' in doc(tool_hit)\n"
                       "assert 'Returns: Greeting' in doc(tool_hit)\n"
                       "assert doc(tool_hit) == doc('greet.hello')\n"
                       "assert all(0 < len(hit.body) <= 100 and '\\n' not in hit.body for hit in hits)\n"
                       "for name in ('extension-design', 'extension-packages', 'extension-development', 'extension-api', 'extension-troubleshooting'):\n"
                       "    hit = by_name[name]\n" "    assert hit.type == 'doc', repr(hit)\n"
                       "    page = doc(hit)\n" "    assert page.startswith('# '), page[:100]\n"
                       "    assert hit.body.casefold() != name.replace('-', ' '), repr(hit)\n"
                       "    assert '## See also' in page\n"
                       "skill_hit = by_name['vis-greeter/greeting']\n"
                       "assert skill_hit.type == 'skill', repr(skill_hit)\n"
                       "assert skill_hit.body.startswith('Use when the user requests a greeting'), repr(skill_hit)\n"
                       "assert 'vis-greeter@1.0.0' in doc(skill_hit)\n"
                       "assert 'references/style.md' in doc(skill_hit)\n"
                       "assert "
                       (pr-str
                         (-> (get sources "greeter/current/skills/greeting/SKILL.md")
                             (str/split #"(?m)^---$" 3)
                             peek
                             str/trim))
                       " in doc(skill_hit)\n"
                       "assert greet.hello.contract['name'] == 'greet.hello'\n"
                       "assert 'Unicode code points' in doc('greet.hello')\n"
                       "assert (await greet.hello('Ada')).text == 'Hello, Ada!'\n"
                       "assert (await greet.hello('Ada', uppercase=True)).text == 'HELLO, ADA!'\n"
                       "skill = doc('vis-greeter/greeting')\n"
                       "assert 'vis-greeter@1.0.0' in skill\n"
                       "assert 'references/style.md' in skill\n" "print('example verified')"))
                   template (some #(when (= "skill:vis-greeter/greeting" (:name %)) %)
                                  (#'harness/skill-template-entries))]

                  (expect (nil? (:error answer)) (pr-str answer))
                  (expect (str/includes? (or (:stdout answer) "") "example verified"))
                  (expect (some? template))
                  (expect (nil? (:project-root template)))
                  (expect (str/includes? ((:expand-fn template) {} "for Ada")
                                         "references/style.md")))
                (finally (ep/dispose-python-context! ctx))))))))))

(defn- with-watchdog-extension
  "Run a test with a real sandbox and a separate trusted extension worker."
  [f]
  (with-loaded
    {"watchdog_probe.py"
     (slurp "e2e/extension-watchdog/environment/workspace/.vis/extensions/watchdog_probe.py")}
    (fn [loaded _]
      (expect (zero? (:failed loaded)) (pr-str (pyx/load-failures)))
      (let [sandbox-root
            (temp-dir)

            ctx
            (:python-context (ep/create-python-context {}
                                                       (fn []
                                                         [(.getCanonicalPath sandbox-root)])
                                                       {:worker? true
                                                        :jail-enabled? true
                                                        :enabled? false
                                                        :allowed-domains []
                                                        :denied-domains []
                                                        :exclude-domains []}
                                                       nil))

            ext
            (registered "watchdog-probe")

            env
            {:python-context ctx
             :session-id (str "watchdog-" (random-uuid))
             :extensions (atom [ext])
             :active-extensions (atom [])}]

        (try (loop-env/sync-active-extension-symbols! env [ext])
             ;; Worker startup is not what these deliberately short budgets measure.
             (let [warm (ep/run-python-block ctx "await watchdog_probe.poll(0)")]
               (expect (nil? (:error warm)) (pr-str warm)))
             (f ctx env)
             (finally (ep/dispose-python-context! ctx)))))))

(defdescribe extension-task-cancellation-test
  (it "cancels only the requested extension call and leaves its sibling running"
      (with-watchdog-extension
        (fn [ctx _]
          (let [started (ep/run-python-block
                          ctx
                          (str "import asyncio\n"
                               "slow = watchdog_probe.poll_cooperative(20)\n"
                               "other = watchdog_probe.poll_cooperative(1)\n"
                               "print(slow.done(), other.done())"))
                answer (ep/run-python-block
                         ctx
                         (str "assert slow.cancel()\n"
                              "try:\n"
                              "    await asyncio.wait_for(slow, 3)\n"
                              "except asyncio.CancelledError:\n"
                              "    print('cancelled')\n"
                              "print((await other).count)"))]
            (expect (nil? (:error started)) (pr-str started))
            (expect (= "False False\n" (:stdout started)))
            (expect (nil? (:error answer)) (pr-str answer))
            (expect (= "cancelled\n2\n" (:stdout answer))))))))

(def ^:private task-watch-py
  (str "from dataclasses import dataclass\n"
       "from blockether import vis\n"
       "\n"
       "@dataclass\n"
       "class WatchOutcome:\n"
       "    is_stopped_by_human: bool\n"
       "\n"
       "def task_watch() -> WatchOutcome:\n"
       "    \"\"\"Watch a fake run until the person stops it.\"\"\"\n"
       "    from concurrent.futures import wait\n"
       "    with vis.View.open('Task watch', [vis.ui.status('count', '0')], flush_ms=0) as view:\n"
       "        n = 0\n"
       "        late = None\n"
       "        while not view.is_interrupted:\n"
       "            watch = view.changed()\n"
       "            if wait([watch], timeout=0.05).done:\n"
       "                view.state()\n"
       "                continue\n"
       "            watch.cancel()\n"
       "            n += 1\n"
       "            try:\n"
       "                view['count'].set(str(n))\n"
       "                if late is None and vis.context.is_detached():\n"
       "                    late = vis.View.open('Late task view', [vis.ui.status('late', 'Ready')])\n"
       "            except vis.errors.ViewClosed:\n"
       "                break\n"
       "        return WatchOutcome(view.is_from_human)\n"
       "\n"
       "def task_locked_watch() -> WatchOutcome:\n"
       "    \"\"\"Watch without letting the caller detach.\"\"\"\n"
       "    return task_watch()\n"
       "\n"
       "def task_ask() -> bool:\n"
       "    \"\"\"Ask the person from a Task that has detached.\"\"\"\n"
       "    import time\n"
       "    while not vis.context.is_detached():\n"
       "        time.sleep(0.01)\n"
       "    return bool(vis.hitl.ask('Detached question', {'name': 'ok', 'type': 'checkbox'},\n"
       "                        timeout_ms=5000))\n"
       "\n"
       "ext = vis.Extension(name='task-watch', alias='probe', description='Fake watch.')\next.tool(task_watch, activity=vis.activity.Activity(label='Watch run'))\next.tool(task_locked_watch, detachable=False, activity=vis.activity.Activity(label='Watch run'))\next.tool(task_ask, activity=vis.activity.Activity(label='Ask'))\n"))

(defn- wait-for-task-watch [f]
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (or (f)
          (when (< (System/nanoTime) deadline)
            (Thread/sleep 10)
            (recur))))))

(defn- with-task-watch
  [f]
  (with-loaded
    {"task_watch.py" task-watch-py}
    (fn [loaded _]
      (expect (zero? (:failed loaded)) (pr-str (pyx/load-failures)))
      (let [sid (str (random-uuid))
            home (atom {})
            ctx (:python-context (ep/create-python-context {}
                                                           (constantly [(.getCanonicalPath (temp-dir))])
                                                           {:worker? true :session-id sid}
                                                           nil))
            ext (registered "task-watch")
            env {:python-context ctx :session-id sid :extensions (atom [ext])
                 :active-extensions (atom []) :task-view-home home}
            block (fn [code] (#'direct-exec/run-python-code ctx code :env env))
            pictures (fn [] (filter #(= sid (:session-id %)) (human-input/live-views)))]
        (try
          (loop-env/sync-active-extension-symbols! env [ext])
          (f {:sid sid :ctx ctx :home home :block block :pictures pictures})
          (finally
            (doseq [open (pictures)] (human-input/interrupt-live! (:id open)))
            (ep/dispose-python-context! ctx)))))))

(defn- awaiting-watch? [sid ctx]
  (some->> (get @@#'ep/block-calls ctx) (task/awaited-ids sid) seq))

(defdescribe detached-live-task-test
  (it "releases the parent on a child question while the human can still stop the live run"
      (with-task-watch
        (fn [{:keys [sid ctx home block pictures]}]
          (let [picture (fn [title] (some #(when (= title (:title %)) %) (pictures)))
                watch (future (block (str "t = task_watch()\n"
                                           "print((await t) is t)\n")))
               open (wait-for-task-watch #(picture "Task watch"))]
            (expect (some? open) (pr-str (deref watch 0 nil)))
            (expect (wait-for-task-watch #(awaiting-watch? sid ctx)))
            (with-redefs-fn {#'session-agents/info (constantly {:parent_id sid :leader_id sid
                                                               :id "a2"})
                            #'session-agents/runtime (atom {:live? (constantly true)
                                                            :publish (constantly {:entry_id 42})})
                            #'ps/db-council-get (constantly {:replies [{:reply_entry_id 43}]
                                                             :content "Keep watching."})
                            #'ps/db-council-delivered! (constantly nil)}
              #(session-agents/ask {:session-id "child"} "Ready?"))
            (let [answer (deref watch 2000 ::parked)]
              (expect (nil? (:error answer)) (pr-str answer))
              (expect (str/includes? (str (:stdout answer)) "True"))
              (expect (= 1 (get-in answer [:activity :counts :running])))
               (expect (= 0 (get-in answer [:activity :counts :cancelled])))
               (expect (str/includes? (str (:stdout answer)) "Ready?")))
            (let [late (wait-for-task-watch #(picture "Late task view"))
                  before (:seq (picture "Task watch"))]
              (expect (some? late))
              (expect (= ["t1" "t1"] (mapv :task-id [open late])))
               (expect (nil? (:owner late)))
              (expect (some? (:owner open)))
              (expect (integer? before))
               (expect (wait-for-task-watch #(some-> (picture "Task watch") :seq (> before))))
               (expect (= #{(:id open) (:id late)} (set (:view-ids (task/state sid "t1"))))))
             (human-input/interrupt-live! (:id open) "Done watching.")
             (expect (= :done (:state (task/await! sid "t1" {:timeout-ms 5000}))))
             (expect (empty? (pictures)))
             (let [filed (atom [])]
               (with-redefs-fn {#'human-input/late-artifact-filer
                               (atom (fn [id attachment]
                                       (swap! filed conj [id (:view-id attachment)])))}
                #(human-input/set-task-view-home! home "iteration"))
              (expect (= 2 (count @filed)))
              (expect (every? #(= "iteration" (first %)) @filed)))
            (let [answer (block "print((await t).is_stopped_by_human)")]
              (expect (nil? (:error answer)) (pr-str answer))
              (expect (str/includes? (str (:stdout answer)) "True"))
              (expect (str/includes? (str (:stdout answer)) "find Task t1 in asyncio.all_tasks()")))))))
  (it "leaves an observation pending and lets a detached tool request input after a foreground wait"
      (with-task-watch
        (fn [{:keys [sid block]}]
          (let [prompt (promise)
                listener (fn [event]
                           (when (and (= sid (:session-id event)) (= :input (:kind event))
                                      (= :view/open (:op event)))
                             (deliver prompt (:view-id event))))]
            (channel-events/add-channel-event-listener! :tui ::task-ask listener)
            (try
              (let [waiter (future (block (str "import asyncio\n"
                                              "t = task_ask()\n"
                                              "done, pending = await asyncio.wait({t}, timeout=0.5)\n"
                                              "print(not done and pending == {t})\n")))
                    waiters #(vals (get-in @@#'task/sessions [sid :entries "t1" :waiters]))]
                (expect (wait-for-task-watch #(some :observation? (waiters))))
                (expect (empty? (task/detach-awaits! sid {:question "Ready?"})))
                (let [answer (deref waiter 5000 nil)]
                  (expect (nil? (:error answer)) (pr-str answer))
                  (expect (str/includes? (str (:stdout answer)) "True")))
                (let [foreground (future (block "print((await t) is t)"))]
                  (expect (wait-for-task-watch #(some (comp not :observation?) (waiters))))
                  (expect (= ["t1"] (mapv :id (task/detach-awaits! sid {:question "Ready?"}))))
                  (let [answer (deref foreground 5000 nil)]
                    (expect (nil? (:error answer)) (pr-str answer))
                    (expect (str/includes? (str (:stdout answer)) "True"))))
                (let [id (deref prompt 5000 nil)]
                  (expect (string? id))
                  (expect (= {:is-accepted true} (human-input/submit! id {"ok" true}))))
                (let [answer (block "print(await t)")]
                  (expect (nil? (:error answer)) (pr-str answer))
                  (expect (str/includes? (str (:stdout answer)) "True"))))
              (finally (channel-events/remove-channel-event-listener! :tui ::task-ask)))))))
  (it "does not detach a protected tool and closes its view on Task cancellation"
      (with-task-watch
        (fn [{:keys [sid ctx block pictures]}]
          (let [closed (promise)
                listener (fn [event]
                           (when (and (= sid (:session-id event)) (= :view/close (:op event)))
                             (deliver closed (:result event))))]
            (channel-events/add-channel-event-listener! :tui ::cancel-watch listener)
            (try
              (let [watch (future (block (str "import asyncio\n"
                                             "t = task_locked_watch()\n"
                                             "try:\n"
                                             "    await t\n"
                                             "except asyncio.CancelledError:\n"
                                             "    print('cancelled')\n")))]
                (expect (wait-for-task-watch #(seq (pictures))))
                (expect (wait-for-task-watch #(awaiting-watch? sid ctx)))
                (expect (empty? (task/detach-awaits! sid {:question "Ready?"})))
                (expect (not (realized? watch)))
                (expect (task/cancel! sid "t1" :agent))
                (expect (= :cancelled (:reason (deref closed 5000 nil))))
                (let [answer (deref watch 5000 nil)]
                  (expect (= "cancelled\n" (:stdout answer)) (pr-str answer))
                   (expect (= ["cancelled"] (mapv :state (get-in answer [:activity :rows])))
                           (pr-str (:activity answer))))
                (expect (empty? (pictures))))
              (finally (channel-events/remove-channel-event-listener! :tui ::cancel-watch))))))))

(def ^:private ^:dynamic *watchdog*
  "The `{:ctx :env}` that the tests of one watchdog describe share."
  nil)

(def ^:private shared-watchdog
  "One sandbox and extension worker for a whole describe. A test that retires the
   sandbox or stops the worker makes its own with `with-watchdog-extension`."
  (around [f]
          (binding [*test-dirs* (atom [])]
            (try (with-watchdog-extension (fn [ctx env]
                                            (binding [*watchdog* {:ctx ctx :env env}]
                                              (f))))
                 (finally (doseq [dir @*test-dirs*]
                            (fs/delete-tree dir)))))))

(def ^:private watchdog-budget-ms
  "The execution budget of a watchdog block. Each sleep in a block stays below it,
   and two sleeps together, or one extension call, go above it."
  600)

(defn- watchdog-block
  [ctx env code & {:keys [tool-event-fn]}]
  (with-redefs [rt/MIN_EVAL_TIMEOUT_MS watchdog-budget-ms]
    (binding [rt/*eval-timeout-ms* watchdog-budget-ms]
      ;; A source-code timeout heuristic must not hide this regression.
      (expect (= watchdog-budget-ms (rt/eval-timeout-ms-for-code watchdog-budget-ms code)))
      (#'direct-exec/run-python-code ctx code :env env :tool-event-fn tool-event-fn))))

(defn- probe-count
  "The number of observations that the shared probe has returned until now."
  [ctx env]
  (let [result (watchdog-block ctx env "print((await watchdog_probe.poll(0)).count)\n")]
    (expect (nil? (:error result)) (pr-str result))
    (parse-long (str/trim (:stdout result)))))

(defdescribe
  python-extension-execution-budget-test
  ;; Issue #187 and session 633cdc58-89fe-4b3d-88ec-caa624d118ed:
  ;; reproduce silent calls and helpers, never replay historical deployments.
  {:context [shared-watchdog]}
  (doseq [[method label]
          [["poll" "lets a silent extension outlive execution and grants a full budget on return"]
           ["poll_async" "parks an asynchronous extension method through its await"]]]
    (it label
        (let [{:keys [ctx env]} *watchdog*
              base (probe-count ctx env)
              result (watchdog-block ctx
                                     env
                                     (str "import time\n"
                                          "time.sleep(0.35)\n"
                                          "answer = await watchdog_probe."
                                          method
                                          "(0.8)\n"
                                          "time.sleep(0.35)\n"
                                          "print(answer.count, answer.timed_out, 'resumed')\n"))]

          (expect (nil? (:error result)) (pr-str result))
          (expect (not (:timeout? result)))
          (expect (= (str (inc base) " False resumed") (str/trim (or (:stdout result) ""))))
          (expect (not (worker/retired? ctx))))))
  (it "resolves a previous-block helper and computed duration without replaying calls"
      (let [{:keys [ctx env]}
            *watchdog*

            base
            (probe-count ctx env)

            defined
            (watchdog-block ctx
                            env
                            (str "async def wait_release_progress():\n"
                                 "    duration = sum([0.4, 0.4])\n"
                                 "    return await watchdog_probe.poll(duration)\n"))

            result
            (watchdog-block ctx
                            env
                            (str "import time\n" "for _ in range(3):\n"
                                 "    time.sleep(0.35)\n"
                                 "    observation = await wait_release_progress()\n"
                                 "    print(observation.count)\n" "time.sleep(0.35)\n"))]

        (expect (nil? (:error defined)) (pr-str defined))
        (expect (nil? (:error result)) (pr-str result))
        (expect (= (str/join "\n" (map #(+ base %) [1 2 3])) (str/trim (or (:stdout result) ""))))))
  (doseq [[method label] [["poll" "keeps overlapping calls parked until the last one finishes"]
                          ["poll_async" "keeps concurrent async calls parked until both complete"]]]
    (it label
        (let [{:keys [ctx env]} *watchdog*
              base (probe-count ctx env)
              result (watchdog-block ctx
                                     env
                                     (str "import time\n"
                                          "time.sleep(0.35)\n"
                                          "answers = await gather(watchdog_probe."
                                          method
                                          "(0.1), watchdog_probe."
                                          method
                                          "(0.9))\n"
                                          "time.sleep(0.35)\n"
                                          "print(sorted(answer.count for answer in answers))\n"))]

          (expect (nil? (:error result)) (pr-str result))
          (expect (= (str "[" (+ base 1) ", " (+ base 2) "]")
                     (str/trim (or (:stdout result) "")))))))
  (doseq [[method label] [["fail" "restores the budget after a handled extension exception"]
                          ["fail_async"
                           "restores execution after an asynchronous extension raises"]]]
    (it label
        (let [{:keys [ctx env]} *watchdog*
              result (watchdog-block ctx
                                     env
                                     (str "import time\n"
                                          "time.sleep(0.35)\n" "try:\n"
                                          "    await watchdog_probe." method
                                          "(0.8)\n" "except Exception as exc:\n"
                                          "    assert 'extension observation failed' in str(exc)\n"
                                          "    print('handled')\n"
                                          "time.sleep(0.35)\n" "print('continued')\n"))]

          (expect (nil? (:error result)) (pr-str result))
          (expect (= "handled\ncontinued" (str/trim (or (:stdout result) "")))))))
  ;; Regression, user report: a blocking wait on a Task, such as a Council child, left the
  ;; block clock running. The block stopped at its budget while the Task still ran.
  (it "holds the budget while concurrent.futures.wait blocks on a Task"
      (let [{:keys [ctx env]} *watchdog*
            result (watchdog-block ctx
                                   env
                                   (str "from concurrent.futures import wait\n"
                                        "timed = watchdog_probe.poll(0.9)\n"
                                        "done, pending = wait([timed])\n"
                                        "print(len(done), len(pending), timed.result().timed_out)\n"))]

        (expect (nil? (:error result)) (pr-str result))
        (expect (not (:timeout? result)))
        (expect (= "1 0 False" (str/trim (or (:stdout result) ""))))))
  (it "preserves an extension-owned timeout as data and continues the same block"
      (let [{:keys [ctx env]}
            *watchdog*

            result
            (watchdog-block ctx
                            env
                            (str "import time\n" "time.sleep(0.35)\n"
                                 "observation = await watchdog_probe.deadline(0.8)\n"
                                 "assert observation.timed_out\n"
                                 "time.sleep(0.35)\n"
                                 "print('operation timed out; execution resumed')\n"))]

        (expect (nil? (:error result)) (pr-str result))
        (expect (not (:timeout? result)))
        (expect (str/includes? (or (:stdout result) "") "execution resumed"))))
  ;; Session 3bcf13c4-499f-4033-9523-684d466bbcfa: a regex that never ended ran
  ;; for 20 minutes, because a `bash(` later in the same block raised its limit
  ;; to 30 minutes. A shell call parks the wall, so its text must not widen it.
  (it "stops a CPU-bound block at the base limit when the block also calls shell"
      (let [{:keys [ctx env]}
            *watchdog*

            result
            (watchdog-block ctx
                            env
                            "while True:\n    pass\nsh = await bash('true', wait=30)\n")]

        (expect (true? (:timeout? result)))
        (expect (not (worker/retired? ctx)))))
  (it "names a CPU-bound block busy while it runs and ends the notice with the block"
      (let [{:keys [ctx env]}
            *watchdog*

            notices
            (atom [])

            result
            (with-redefs-fn {#'lifecycle/BUSY_NOTICE_MS 200 #'lifecycle/BUSY_POLL_MS 100}
              #(watchdog-block ctx
                               (assoc env
                                 :runtime/on-busy (fn [n]
                                                   (swap! notices conj n)))
                               (str "import time\n"
                                    "t = time.time()\n" "while time.time() - t < 0.4:\n"
                                    "    pass\n" "print('done')\n")))

            busy
            (filterv seq @notices)]

        (expect (nil? (:error result)) (pr-str result))
        (expect (seq busy) (pr-str @notices))
        (expect (every? #(<= 200 (long (:busy-ms %)) watchdog-budget-ms) busy) (pr-str busy))
        (expect (every? #(<= 0 (long (:deadline-in-ms %)) (- watchdog-budget-ms 200)) busy)
                (pr-str busy))
        ;; The share of one core depends on the load of the machine (35% during a native
        ;; build), so only a missing or zero measurement is a defect.
        (expect (some #(pos? (long (:cpu-percent % 0))) busy) (pr-str busy))
        (expect (= {} (peek @notices)))))
  (it "stops runaway Python after a returned extension and preserves the context"
      (let [{:keys [ctx env]}
            *watchdog*

            base
            (probe-count ctx env)

            result
            (watchdog-block ctx env "await watchdog_probe.poll(0.8)\nwhile True:\n    pass\n")

            next-result
            (watchdog-block ctx env "print((await watchdog_probe.poll(0)).count)\n")]

        (expect (true? (:timeout? result)))
        (expect (not (worker/retired? ctx)))
        (expect (nil? (:error next-result)) (pr-str next-result))
        (expect (= (str (+ base 2)) (str/trim (or (:stdout next-result) ""))))))
  ;; Issue #187: parking the execution clock must not look like a stalled turn.
  (it "does not classify a silent real extension as a stalled turn"
      (let [{:keys [ctx env]}
            *watchdog*

            started
            (promise)

            checked
            (promise)

            inspector
            (future (when (= true (deref started 5000 :timeout))
                      (Thread/sleep 700)
                      (deliver checked
                               (#'gateway-state/turn-stall-decision
                                (#'gateway-state/advance-turn-stall-state
                                 {:started? true :first-output-timeout-ms 10 :stall-timeout-ms 10}
                                 {:phase :tool-start}
                                 0)
                                900000))))]

        (try (let [result (watchdog-block ctx
                                          env
                                          "print((await watchdog_probe.poll(0.9)).count)\n"
                                          :tool-event-fn
                                          #(when (= :start (:phase %)) (deliver started true)))]
               (expect (nil? (:error result)) (pr-str result))
               (expect (= false (:tripped? (deref checked 3000 nil)))))
             (finally (deref inspector 5000 nil))))))

(defdescribe
  python-extension-watchdog-lifecycle-test
  ;; Issue #187: parking the execution clock must not hide cancellation or death.
  ;; Each test here retires its sandbox or stops its worker, so each makes its own.
  (it "still lets the user cancel an in-flight extension"
      (with-watchdog-extension
        (fn [ctx env]
          (let [token
                (cancellation/cancellation-token)

                started
                (promise)

                stopper
                (future (when (= true (deref started 5000 :timeout))
                          (Thread/sleep 200)
                          (cancellation/cancel! token :client-cancel-turn)))]

            (try (let [result (watchdog-block
                                ctx
                                (assoc env :cancel-token token)
                                "await watchdog_probe.poll(30)\nprint('must not resume')\n"
                                :tool-event-fn
                                #(when (= :start (:phase %)) (deliver started true)))]
                   (expect (cancellation/cancelled? token))
                   (expect (some? (:error result)))
                   (expect (not (:timeout? result)))
                   (expect (not (str/includes? (or (:stdout result) "") "must not resume"))))
                 (finally (cancellation/cancel! token :test-cleanup) (deref stopper 5000 nil)))))))
  (it
    "refuses the next turn while the extension worker holds its GIL (#472)"
    (with-watchdog-extension
      (fn [ctx _]
        (let [extension-key
              (worker/extension-worker-key ctx)

              local-ctx
              (some (fn [[[k _] row]]
                      (when (= ctx k) (:context row)))
                    @@#'pyx/session-contexts)]

          (expect (true? (ep/context-enterable? {:python-context ctx})))
          ;; The thread waits until exec replies, then holds the GIL in one C call.
          (worker/exec! extension-key
                        local-ctx
                        (str
                          "import threading, time\n"
                          "threading.Thread(target=lambda: (time.sleep(0.2), sum(range(10**12))),"
                          " daemon=True).start()"))
          ;; The thread takes the GIL 0.2 s after the reply, so ask until the answer is no.
          ;; The C call does not end during the test; a short reply limit makes the refusal fast.
          (with-redefs-fn {#'worker/READY_REPLY_MS 1000}
            (fn []
              (let [deadline
                    (+ (System/nanoTime) 10000000000)

                    enterable?
                    (loop []

                      (let [answer (ep/context-enterable? {:python-context ctx})]
                        (if (and answer (< (System/nanoTime) deadline))
                          (do (Thread/sleep 50) (recur))
                          answer)))]

                (expect (worker/worker-live? extension-key))
                (expect (false? enterable?)))))))))
  (it "surfaces a terminated extension worker instead of waiting forever"
      (with-watchdog-extension
        (fn [ctx env]
          (let [started
                (promise)

                stopper
                (future (when (= true (deref started 5000 :timeout))
                          (Thread/sleep 200)
                          (worker/stop-worker! (worker/extension-worker-key ctx))))]

            (try (let [result (watchdog-block ctx
                                              env
                                              "await watchdog_probe.poll(30)\n"
                                              :tool-event-fn
                                              #(when (= :start (:phase %)) (deliver started true)))]
                   (expect (some? (:error result)))
                   (expect (not (:timeout? result)))
                   (expect (not (worker/worker-live? (worker/extension-worker-key ctx)))))
                 (finally (deref stopper 5000 nil))))))))

(defdescribe
  python-extension-watchdog-cross-validation-test
  ;; Issue #187: exercise different worker paths and verify a disabled fix is detected.
  {:context [shared-watchdog]}
  (it "detects the original timeout when dispatch parking is deliberately disabled"
      (let [{:keys [ctx env]} *watchdog*
            wall rt/parkable-wall]
        (with-redefs [rt/parkable-wall (fn [start timeout]
                                        (assoc (wall start timeout) :hold nil))]
          (let [result (watchdog-block ctx env "timed = watchdog_probe.poll(0.9)\nawait timed\n")]
            (expect (true? (:timeout? result)) (pr-str result))
            (expect (some? (:error result)))))
        (let [drained (watchdog-block ctx env "await timed\n")]
          (expect (nil? (:error drained)) (pr-str drained)))))
  (it "keeps a sibling call parked when a concurrent operation fails"
      (let [{:keys [ctx env]}
            *watchdog*

            base
            (probe-count ctx env)

            events
            (atom [])

            result
            (watchdog-block
              ctx
              env
              (str "async def recover():\n" "    try:\n        await watchdog_probe.fail(0.1)\n"
                   "    except Exception:\n        return 'handled'\n"
                   "answers = await gather(recover(), watchdog_probe.poll(0.9))\n"
                   "import time\ntime.sleep(0.35)\n" "print(answers[0], answers[1].count)\n")
              :tool-event-fn
              #(swap! events conj %))

            starts
            (filter #(= :start (:phase %)) @events)

            terminals
            (filter #(= :terminal (:phase %)) @events)]

        (expect (nil? (:error result)) (pr-str result))
        (expect (= (str "handled " (inc base)) (str/trim (or (:stdout result) ""))))
        (expect (= 2 (count starts)))
        (expect (= (set (map :invocation-id starts)) (set (map :invocation-id terminals))))))
  (it "restores execution after an operation-owned TimeoutError"
      (let [{:keys [ctx env]}
            *watchdog*

            result
            (watchdog-block
              ctx
              env
              (str "import time\ntime.sleep(0.35)\n" "try:\n    await watchdog_probe.expire(0.9)\n"
                   "except Exception as exc:\n"
                   "    assert 'extension observation expired' in str(exc)\n"
                   "    print('operation expired')\n" "time.sleep(0.35)\nprint('resumed')\n"))

            runaway
            (watchdog-block ctx env "while True:\n    pass\n")]

        (expect (nil? (:error result)) (pr-str result))
        (expect (not (:timeout? result)))
        (expect (= "operation expired\nresumed" (str/trim (or (:stdout result) ""))))
        (expect (true? (:timeout? runaway)))
        (expect (not (worker/retired? ctx)))))
  (it "stops waiting for an uncooperative Task without retiring the sandbox"
      ;; A native wait can outlive the block stop. The sandbox must stay usable.
      (with-watchdog-extension
        (fn [ctx env]
          (let [token
                (cancellation/cancellation-token)

                retired
                (atom false)

                started
                (promise)

                stopper
                (future (when (= true (deref started 5000 :timeout))
                          (Thread/sleep 200)
                          (cancellation/cancel! token :client-cancel-turn)))]

            (try (let [cancelled (watchdog-block ctx
                                                 (assoc env
                                                   :cancel-token token
                                                   :python-context-retired-atom retired)
                                                 "pending = watchdog_probe.poll(30)\nawait pending\n"
                                                 :tool-event-fn
                                                 #(when (= :start (:phase %))
                                                    (deliver started true)))]
                   (expect (some? (:error cancelled)))
                   (expect (not (:timeout? cancelled)))
                   (expect (not @retired))
                   (expect (not (worker/retired? ctx)))
                   (let [after (watchdog-block ctx env "print(pending.done())\nprint(42)")]
                     (expect (nil? (:error after)) (pr-str after))
                     (expect (= "False\n42\n" (:stdout after)))))
                 (finally (cancellation/cancel! token :test-cleanup) (deref stopper 5000 nil)))))))
  (it
    "restores the watchdog and context after cancelling a cooperative extension"
    (let [{:keys [ctx env]}
          *watchdog*

          token
          (cancellation/cancellation-token)

          started
          (promise)

          stopper
          (future (when (= true (deref started 5000 :timeout))
                    (Thread/sleep 200)
                    (cancellation/cancel! token :client-cancel-turn)))]

      (try (let [cancelled
                 (watchdog-block ctx
                                 (assoc env :cancel-token token)
                                 "await watchdog_probe.poll_cooperative(30)\n"
                                 :tool-event-fn
                                 #(when (= :start (:phase %)) (deliver started true)))

                 runaway
                 (watchdog-block ctx env "while True:\n    pass\n")

                 resumed
                 (watchdog-block ctx env "print('context reusable')\n")]

             (expect (some? (:error cancelled)))
             (expect (not (:timeout? cancelled)))
             (expect (true? (:timeout? runaway)) (pr-str runaway))
             (expect (nil? (:error resumed)) (pr-str resumed))
             (expect (= "context reusable" (str/trim (or (:stdout resumed) "")))))
           (finally (cancellation/cancel! token :test-cleanup) (deref stopper 5000 nil))))))

(defdescribe
  python-keyword-transport-test
  ;; #197: exercise the sandbox, host wire and trusted namespace worker together.
  (it
    "preserves Python argument binding without reinterpreting positional maps"
    (with-fresh-loaded
      {"keyword_transport.py"
       (str
         "from __future__ import annotations\n"
         "from blockether import vis\n" "ext = vis.Extension(name='keyword-transport', description='Keyword transport fixture.', alias='probe')\nclass Probe:\n"
         "    @ext.method()\n"
         "    def echo(self, value: str='default', *, suffix: str='!') -> str:\n"
         "        \"Echo a string with a suffix.\"\n"
         "        if not isinstance(value, str): raise TypeError('expected str')\n"
         "        return value + suffix\n" "    @ext.method()\n"
         "    def mapping(self, payload):\n" "        \"Echo a positional mapping unchanged.\"\n"
         "        return payload\n"
         "ext.expose(Probe(), name='probe')\n")}
      (fn [result _]
        (expect (= 1 (:loaded result)) (pr-str result))
        (let [ctx
              (:python-context (ep/create-python-context {} nil {:worker? true} nil))

              ext
              (registered "keyword-transport")

              env
              {:python-context ctx :extensions (atom [ext]) :active-extensions (atom [])}]

          (try
            (loop-env/sync-active-extension-symbols! env [ext])
            (let
              [answer
               (ep/run-python-block
                 ctx
                 (str
                   "print(await probe.echo('positional'))\n" "print(await probe.echo(value='keyword'))\n"
                   "assert await probe.echo(value='hello') == 'hello!'\n"
                   "assert await probe.echo('hello', suffix='?') == 'hello?'\n"
                   "assert await probe.echo(value='hello', suffix='.') == 'hello.'\n"
                   "assert await probe.echo() == 'default!'\n"
                   "mapping = await probe.mapping({'payload': 'untouched'})\n"
                   "assert mapping['payload'] == 'untouched', repr(mapping)\n"
                   "assert (await probe.mapping(payload={'x': 1}))['x'] == 1\n"
                   "assert await gather(probe.echo(value='a'), probe.echo(value='b')) == ['a!', 'b!']\n"
                   "assert await asyncio.to_thread(probe.echo, value='thread', suffix='?') == 'thread?'\n"
                   "assert await asyncio.to_thread(lambda *, value: value, value=42) == 42\n"
                   "print('ok')"))]
              (expect (nil? (:error answer)) (pr-str answer))
              (expect (= "positional!\nkeyword!\nok\n" (:stdout answer))))
            (finally (ep/dispose-python-context! ctx))))))))

(defdescribe
  scoped-setting-callback-test
  (it
    "registers portable settings and reads the bound response snapshot across Python host calls"
    (with-loaded
      {"settings.py"
       (str
         "from blockether import vis
"
         "ext = vis.Extension(name='setting-fixture', alias='setting_fixture', description='Settings fixture')\nenabled = ext.setting('python_scoped_feature', label='Feature', default=True, scopes=['global', 'session'])
"
         "def read_feature() -> bool:
    \"Read this response's setting.\"
    return enabled.get()
"
         "ext.tool(read_feature, activity=vis.activity.Activity(label='Read feature', show_start=False))
")}
      (fn [_ _]
        (expect (= [] (pyx/load-failures nil)))
        (let [ext
              (registered "setting-fixture")

              read-value
              (symbol-fn ext 'read_feature)]

          (expect (= ["global" "session"] (:scopes (toggles/toggle-spec "python_scoped_feature"))))
          (binding [toggles/*overrides* {"python_scoped_feature" false}]
            (let [answer (read-value)]
              (expect (false? (:result answer)) (pr-str answer))))
          (binding [toggles/*overrides* {"python_scoped_feature" true}]
            (let [answer (read-value)]
              (expect (true? (:result answer)) (pr-str answer)))))))))

(defdescribe
  bundled-sdk-coexists-with-installed-blockether-package-test
  (it
    "keeps dotted SDK imports working after refreshing an installed sibling package"
    (with-shared-packages
      (fn [packages]
        (let [module (io/file packages "blockether/decision_fixture/__init__.py")]
          (.mkdirs (.getParentFile module))
          (spit module
                "def identity():\n    \"Read the installed identity.\"\n    return 'coexists'\n")
          (with-fresh-loaded
            {"decision_fixture.py"
             (str "from blockether import vis\n"
                  "from blockether.decision_fixture import identity\n"
                  "ext = vis.Extension(name='decision-fixture', alias='fixture', description='Installed sibling package')\next.tool(identity, activity=vis.activity.Activity(label='Read identity', show_start=False))\n")}
            (fn [loaded _]
              (expect (= 1 (:loaded loaded)) (pr-str (pyx/load-failures)))
              (expect (= "coexists"
                         (:result ((symbol-fn (registered "decision-fixture") 'identity))))))))))))

(defdescribe
  bundled-sdk-wins-over-installed-vis-agent-test
  ;; User report (2026-10-31): an old installed SDK hid the SDK that Vis bundles.
  (it
    "uses the bundled SDK when extension packages hold an old vis-agent"
    (with-shared-packages
      (fn [packages]
        (let [file (io/file packages "blockether/vis/__init__.py")]
          (.mkdirs (.getParentFile file))
          (spit file "STALE = True\n"))
        (with-fresh-loaded
          {"stale_sdk_fixture.py"
           (str "from blockether import vis\n"
                "ext = vis.Extension(name='stale-sdk-fixture', alias='stale', "
                "description='Old vis-agent beside the bundled SDK')\n"
                "@ext.tool\n"
                "def layer():\n    \"Report which SDK the worker loaded.\"\n"
                "    return 'stale' if hasattr(vis, 'STALE') else 'bundled'\n")}
          (fn [loaded _]
            (expect (= 1 (:loaded loaded)) (pr-str (pyx/load-failures)))
            (let [answer ((symbol-fn (registered "stale-sdk-fixture") 'layer))]
              (expect (= "bundled" (:result answer)) (pr-str answer)))))))))

(defdescribe
  editor-sdk-version-doctor-test
  ;; #375: the project `.venv` locked an old vis-agent, so editors showed old SDK types
  ;; while Vis ran its bundled SDK. Doctor now names each wheel that differs.
  (let [project-with-wheel
        (fn [version]
          (let [root (temp-dir)]
            (.mkdirs (io/file root
                              ".venv/lib/python3.12/site-packages"
                              (str "vis_agent-" version ".dist-info")))
            (.mkdirs (io/file root ".venv/lib/python3.12/site-packages/other-1.0.dist-info"))
            root))

        project-messages
        (fn [bundled root]
          (vec (#'pyx/sdk-version-messages bundled (butlast (#'pyx/editor-sdk-dirs root)))))]

    (it "lists the project site-packages first and the shared packages last"
        (let [root
              (project-with-wheel "0.2.29")

              dirs
              (#'pyx/editor-sdk-dirs root)]

          (expect (= 2 (count dirs)))
          (expect (= (io/file root ".venv/lib/python3.12/site-packages") (first dirs)))
          (expect (= 1 (count (#'pyx/editor-sdk-dirs (temp-dir)))))))
    (it "reports an older wheel as info with the exact version to install"
        (let [[message :as messages] (project-messages "0.2.42" (project-with-wheel "0.2.29"))]
          (expect (= 1 (count messages)) (pr-str messages))
          (expect (= :info (:level message)))
          (expect (= ::pyx/editor-sdk (:check-id message)))
          (expect (str/includes? (:remediation message) "vis-agent==0.2.42"))))
    (it "warns about a newer wheel, because editors accept missing APIs"
        (let [[message] (project-messages "0.2.42" (project-with-wheel "0.2.50"))]
          (expect (= :warn (:level message)))))
    (it "reports a development version that has no order as info"
        (expect (= [:info]
                   (mapv :level
                         (project-messages "0.2.31.dev7292" (project-with-wheel "0.2.29"))))))
    (it "stays silent for the same version and for builds without a published SDK"
        (let [root (project-with-wheel "0.2.42")]
          (expect (= [] (project-messages "0.2.42" root)))
          (expect (= [] (project-messages "dev" root)))
          (expect (= [] (project-messages "0.2.42+dirty" (project-with-wheel "0.2.29"))))
          (expect (= [] (project-messages "0.2.42" (temp-dir))))))
    (it "adds no SDK message to doctor in a source run"
        (expect (not-any? #(= ::pyx/editor-sdk (:check-id %))
                          (#'pyx/doctor-fn
                           {:workspace/root (str (project-with-wheel "0.2.29"))}))))))

(defdescribe
  import-root-skips-installed-extensions-test
  (it "copies sibling modules but not installed extensions below the root"
      (let [root
            (.toFile (java.nio.file.Files/createTempDirectory
                       "vis-import-root-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))

            write!
            (fn [rel]
              (let [f (io/file root rel)]
                (io/make-parents f)
                (spit f "x = 1\n")))]

        (try (doseq [rel ["gh.py" "mypkg/__init__.py" "vis-x/current/extension.py"
                          "vis-x/0.1.0/extension.py" "vis-x/0.1.0/src/vis_x/core.py"]]
               (write! rel))
             (expect (= ["gh.py" "mypkg/__init__.py"] (mapv first (#'pyx/import-root-files root))))
             (expect (= ["extension.py"]
                        (mapv first (#'pyx/import-root-files (io/file root "vis-x" "current")))))
             (finally (doseq [^java.io.File f (reverse (file-seq root))]
                        (.delete f)))))))

(defdescribe spare-workers-follow-loaded-packages-test
             ;; Perf pass 2026-10-31: the gateway kept a 48 MB shared-package spare worker that no
             ;; loaded extension could use, because every loaded extension declared its packages.
             (it "keeps one spare for the shared extension worker only while an extension is loaded"
                 (let [spares-for (fn [loaded]
                                    (let [seen (atom nil)]
                                      (with-redefs-fn {#'pyx/loaded (atom loaded)
                                                       #'worker/keep-spares! (fn [_ packages]
                                                                               (reset! seen
                                                                                 (set packages)))}
                                        #(pyx/keep-spare-workers!))
                                      @seen))]
                   (expect (= #{nil} (spares-for {"a" {:packages "/pkgs/a"} "b" {}})))
                   (expect (= #{} (spares-for {}))))))

(defdescribe failed-context-open-test
             ;; Report 2026-11-02: a trusted namespace that failed to open left its started worker
             ;; running until the gateway stopped.
             (it "stops the worker of a namespace that failed to open"
                 (let [key (worker/extension-worker-key (str (java.util.UUID/randomUUID)))]
                   (worker/keep-spares! nil nil)
                   (try (with-redefs [worker/install-runtime! (fn [& _]
                                                                (throw (ex-info "install failed"
                                                                                {})))]
                          (expect (= "install failed"
                                     (try (pyx/build-context key "failed-open")
                                          (catch Exception e (ex-message e))))))
                        (expect (not (worker/worker-live? key)))
                        (finally (worker/stop-worker! key))))))

(defdescribe slim-env-session-root-test
             ;; Defect: a ctx callback that took `workspace_root` as the session root scanned the
             ;; process cwd in a session without a workspace, where `vis.context.workspace_root()` fails.
             (let [slim-env
                   #'pyx/slim-env

                   env-root
                   #'services/env-root

                   root
                   (workspace/normalize-root (System/getProperty "user.dir"))]

               (it "gives the vis.context.workspace_root() value of a session workspace"
                   (let [env {:session-id "s1" :workspace-atom (atom {:root root})}]
                     (expect (= (env-root env) (get (slim-env env nil) "session_root")))))
               (it "leaves session_root out where vis.context.workspace_root() fails"
                   (expect (not (contains? (slim-env {:session-id "s1"} nil) "session_root")))
                   (expect (not (contains? (slim-env {:workspace/root root} nil)
                                           "session_root"))))))
