(ns com.blockether.vis.internal.main-test
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.compat.standalone-cli :as standalone-cli]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.commandline :as commandline]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.decisions.assets :as decisions-assets]
            [com.blockether.vis.internal.gateway.cli :as gateway-cli]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.gateway.state :as gateway-state]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.loop.trajectory :as trajectory]
            [com.blockether.vis.internal.main :as main]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.extension.install :as extension-install]
            [com.blockether.vis.internal.extension.loose-access :as loose-access]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [com.blockether.vis.internal.foundation.mcp.cli :as mcp-cli]
            [com.blockether.vis.internal.speech.cli :as speech-cli]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.runtime.activation :as runtime-activation]
            [com.blockether.vis.internal.runtime.cli :as runtime-cli]
            [com.blockether.vis.internal.runtime.packages :as runtime-packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [defdescribe describe expect it throws?]]))

(toggles/register-toggle!
  {:id "main_test_flag" :label "CLI toggle test flag" :default false :settings? false})

(defdescribe
  extension-list-github-identity-test
  (it "shows GitHub identity while retaining the package name used by lifecycle commands"
      (with-redefs [extension/registered-extensions
                    (constantly [{:ext/name "vis-greeter"
                                  :ext/description "Greeting tools"
                                  :ext/repository "example/extensions"
                                  :ext/owner "unverified"}
                                 {:ext/name "local-tools" :ext/description "Local tools"}
                                 {:ext/name "bundled-tools"
                                  :ext/description "Bundled tools"
                                  :ext/owner "vis"}])]
        (expect (= [{:namespace "example/extensions (vis-greeter)" :owner "example"}
                    {:namespace "local-tools" :owner "-"} {:namespace "bundled-tools" :owner "vis"}]
                   (mapv #(select-keys % [:namespace :owner]) (main/list-extensions)))))))

;; Regression, Vis session ae259fdd-2712-4591-8f12-e1cdff30b208: a client
;; synchronously initialized CPython before dispatch, then its gateway did it again.
(defdescribe
  dispatch-extension-initialization-test
  (it "skips extension catalogs for host-only commands (#300)"
      (doseq [args
              [["gateway"] ["gateway" "start"] ["gateway" "tui"] ["gateway" "stop"]
               ["gateway" "stop" "--if-idle"] ["gateway" "stop" "--db" "unused.sqlite" "--if-idle"]
               ["gateway" "status"] ["gateway" "pair"] ["gateway" "mcp" "list"] ["sessions" "list"]
               ["sessions" "export" "session-id" "--md"] ["projects" "list"]
               ["speech" "models" "status"] ["speech" "models" "download"]
               ["decisions" "models" "status"] ["decisions" "models" "download"]
               ["extension" "sync" "--dry-run"] ["extension" "sync" "--trust"]
               ["extension" "list"] ["extension" "remove" "vis-greeter"]
               ["extension" "install" "./vis-greeter"] ["extension" "versions" "example/greeting"]
               ["extension" "update" "example/greeting"] ["extension" "rollback" "example/greeting"]
               ["python" "-c" "print(1)"] ["stdio"] ["web"]]]
        (let [calls (atom [])]
          (with-redefs [manifest/initialize! #(swap! calls conj :clojure)
                        python-extensions/load-python-extensions! #(swap! calls conj :python)]

            (#'main/initialize-for-dispatch! false args)
            (expect (= [:clojure] @calls) (pr-str args))))))
  (it "loads extension catalogs for commands that use registered extension surfaces"
      (doseq [args [["extension" "vis-greeter" "greet"] ["channels" "tui"]
                    ["providers" "list"] ["doctor"] ["--json" "Summarize this project"]]]
        (let [calls (atom [])]
          (with-redefs [manifest/initialize! #(swap! calls conj :clojure)
                        python-extensions/load-python-extensions! #(swap! calls conj :python)]

            (#'main/initialize-for-dispatch! false args)
            (expect (= [:clojure :python] @calls) (pr-str args))))))
  ;; Issue #395: a built-in provider status check imported every Python extension first.
  (it "skips extension catalogs for state checks of a built-in provider (#395)"
      (doseq [[args expected] [[["providers" "status" "github-copilot" "--quiet"] [:clojure]]
                               [["providers" "status" "--json" "github-copilot"] [:clojure]]
                               [["providers" "limits" "github-copilot"] [:clojure]]
                               [["providers" "status"] [:clojure :python]]
                               [["providers" "status" "custom-python-provider"] [:clojure :python]]
                               [["providers" "auth" "github-copilot"] [:clojure :python]]
                               [["providers" "logout" "github-copilot"] [:clojure :python]]]]
        (let [calls (atom [])]
          (with-redefs [manifest/initialize! #(swap! calls conj :clojure)
                        python-extensions/load-python-extensions! #(swap! calls conj :python)
                        registry/provider-by-id #(when (= :github-copilot %)
                                                   {:provider/id :github-copilot})]

            (#'main/initialize-for-dispatch! false args)
            (expect (= expected @calls) (pr-str args))))))
  (describe "gateway shutdown with unavailable extensions"
            ;; #300: shutdown must reach its handler without importing or preparing extensions.
            (it
              "dispatches stop and idle-stop for running and already-stopped gateways"
              (doseq [{:keys [args response idle-response expected-call expected-output]}
                      [{:args ["gateway" "stop"]
                        :response {:stopping true :pid 42 :clients 2 :running-turns 0}
                        :expected-call :stop
                        :expected-output "gateway stopping (pid 42) - releasing 2 clients\n"}
                       {:args ["gateway" "stop"]
                        :response {:status "stopped"}
                        :expected-call :stop
                        :expected-output "gateway stopped\n"}
                       {:args ["gateway" "stop" "--if-idle"]
                        :idle-response {:stopped? true}
                        :expected-call :stop-if-idle
                        :expected-output "gateway stopped - next session starts on 0.2.29\n"}
                       {:args ["gateway" "stop" "--if-idle"]
                        :idle-response {:reason :not-running}
                        :expected-call :stop-if-idle
                        :expected-output ""}]

                      measure?
                      [false true]]

                (let [calls
                      (atom [])

                      lines
                      (atom [])]

                  (with-redefs-fn {#'manifest/initialize! #(swap! calls conj :clojure)
                                   #'python-extensions/load-python-extensions!
                                   (fn [& _]
                                     (swap! calls conj :python)
                                     (throw (ex-info "Configured extension cannot be loaded" {})))
                                   #'python-runtime/ensure-project!
                                   (fn [_]
                                     (swap! calls conj :prepare)
                                     (throw (ex-info "Configured extension cannot be prepared" {})))
                                   #'config/init-cli! (constantly nil)
                                   #'commandline/stdout! #(swap! lines conj %)
                                   #'gateway-client/stop-daemon! (fn []
                                                                   (swap! calls conj :stop)
                                                                   response)
                                   #'gateway-client/stop-daemon-if-idle! (fn []
                                                                           (swap! calls conj
                                                                             :stop-if-idle)
                                                                           idle-response)
                                   #'gateway-cli/this-handshake (constantly {:version "0.2.29"})}
                    (fn []
                      (binding [*err* (java.io.StringWriter.)]
                        (#'main/initialize-for-dispatch! measure? args)
                        (expect (= :ok
                                   (:status (commandline/dispatch! (#'main/root-command)
                                                                   (into ["vis-agent"] args))))))
                      (expect (= [:clojure expected-call] @calls))
                      (expect (= expected-output (apply str (map #(str % "\n") @lines)))))))))))

(defdescribe one-shot-router-boundary-test
             (it "reads a newly created gateway session id from canonical wire data"
                 (let [submitted
                       (atom nil)

                       config
                       {:providers [{:id :lmstudio :models [{:name "meta/muse-glimmer"}]}]}]

                   (with-redefs [config/load-config
                                 (constantly nil)

                                 loop-router/rebuild-router!
                                 (constantly nil)

                                 gateway-state/create-session!
                                 (fn [_]
                                   {"id" "wire-session"})

                                 gateway-state/submit-turn-sync!
                                 (fn [sid _]
                                   (reset! submitted sid)
                                   {"content" []})]

                     (expect (= "wire-session"
                                (:session-id (main/run! {} "hi" {:config config :persist? true}))))
                     (expect (= "wire-session" @submitted))))))

(defdescribe
  persistent-one-shot-route-test
  (it "forwards explicit provider and model selection to gateway turn submission"
      (doseq [[opts expected] [[{:provider "github-copilot" :model "gpt-6-astra"}
                                {:provider :github-copilot :model "gpt-6-astra"}]
                               [{:provider "github-copilot"} {:provider :github-copilot}]
                               [{:model "gpt-6-astra"} {:model "gpt-6-astra"}]
                               [{:model "github-copilot/gpt-6-astra"}
                                {:provider :github-copilot :model "gpt-6-astra"}]]]
        (let [submitted (atom nil)
              config {:providers [{:id :openai-codex :models [{:name "gpt-6-astra"}]}
                                  {:id :github-copilot :models [{:name "gpt-6-astra"}]}]}]

          (with-redefs [loop-router/rebuild-router! (constantly nil)
                        gateway-state/create-session! (constantly {"id" "wire-session"})
                        gateway-state/submit-turn-sync! (fn [_ request]
                                                          (reset! submitted request)
                                                          {"content" []})]

            (main/run! {} "hi" (merge {:config config :persist? true :reasoning-effort "low"} opts))
            (expect (= expected (select-keys @submitted [:provider :model])) (pr-str opts))
            (expect (= "low" (get-in @submitted [:engine-opts :reasoning-effort])))
            (when (:model expected)
              (expect (= (:model expected) (get-in @submitted [:engine-opts :model]))))))))
  (it "opens the --db store that the CLI gives as a spec map"
      (let [before
            (System/getProperty "vis.db.path")

            seen
            (atom nil)]

        (try (with-redefs [loop-router/rebuild-router!
                           (constantly nil)

                           gateway-state/create-session!
                           (fn [_]
                             (reset! seen (System/getProperty "vis.db.path"))
                             {"id" "wire-session"})

                           gateway-state/submit-turn-sync!
                           (constantly {"content" []})]

               (main/run! {}
                          "hi"
                          {:config {:providers []}
                           :persist? true
                           :db {:backend :sqlite :path "/tmp/vis-main-test-store"}})
               (expect (= "/tmp/vis-main-test-store" @seen)))
             (finally (if before
                        (System/setProperty "vis.db.path" before)
                        (System/clearProperty "vis.db.path")))))))

(defdescribe
  fast-help-test
  (it "does not swallow unknown root commands that also ask for help"
      (expect (nil? (#'main/fast-help-dispatched? false ["missing" "--help"]))))
  (it "still handles known built-in help without initializing the distribution"
      (let [out (java.io.StringWriter.)]
        (binding [*out* out]
          (expect (true? (#'main/fast-help-dispatched? false ["providers" "--help"]))))
        (expect (.contains (str out) "vis-agent providers"))))
  (it "documents transparent bundled uv invocation through Python help (#183)"
      (let [out (java.io.StringWriter.)]
        (binding [*out* out]
          (expect (= :help
                     (:status (commandline/dispatch! (#'main/root-command)
                                                     ["vis-agent" "python" "--help"])))))))
  (it "loads channels before rendering channels parent help"
      (let [out
            (java.io.StringWriter.)

            initialized?
            (atom false)

            fake-channel
            {:channel/id ::fast-help-test
             :channel/cmd "zzz-test"
             :channel/doc "Test channel for help."
             :channel/main-fn (fn [_args])}]

        (try (with-redefs [main/initialize-all! (fn []
                                                  (reset! initialized? true)
                                                  (registry/register-channel! fake-channel))]
               (binding [*out* out]
                 (expect (true? (#'main/fast-help-dispatched? false ["channels" "--help"]))))
               (expect (true? @initialized?))
               (expect (.contains (str out) "zzz-test"))
               (expect (.contains (str out) "Test channel for help.")))
             (finally (registry/deregister-channel! (:channel/id fake-channel))))))
  ;; #300: asking for package-management help must not prepare or import packages.
  (it "renders package-management help without loading Python extensions"
      (doseq [command ["install" "sync" "versions" "update" "rollback" "list" "remove"]]
        (let [calls (atom [])]
          (with-redefs [manifest/initialize! #(swap! calls conj :clojure)
                        python-extensions/load-python-extensions!
                        (fn [& _]
                          (swap! calls conj :python)
                          (throw (ex-info "Configured extension cannot be loaded" {})))]

            (with-out-str
              (expect (true? (#'main/fast-help-dispatched? false ["extension" command "--help"]))))
            (expect (= [:clojure] @calls) command)))))
  (it "still loads extension catalogs for parent and contributed command help"
      (doseq [args [["extension" "--help"]
                    ["extension" "vis-greeter" "--help"]]]
        (let [calls (atom [])]
          (with-redefs [main/initialize-all! #(swap! calls conj :all)]
            (#'main/initialize-fast-help-deps! args)
            (expect (= [:all] @calls) (pr-str args))))))
  (it "strips launcher-owned flags when they leak into JVM args"
      (expect (= ["channels" "--help"] (#'main/strip-global-args ["channels" "--jfr" "--help"]))))
  (it "strips --stream-trace, which the wrapper consumes as a system property"
      (expect (= ["channels" "tui"]
                 (#'main/strip-global-args ["channels" "--stream-trace" "tui"]))))
  (it "keeps a debug flag out of the command tree, wherever it is"
      (expect (= {:debug? true :args ["gateway" "status"]}
                 (#'main/split-debug-flags ["gateway" "status" "--debug"])))
      (expect (= {:debug? true :args ["sessions" "list"]}
                 (#'main/split-debug-flags ["-v" "sessions" "--verbose" "list"]))))
  (it "leaves the words of a child program, of Python and of the prompt alone"
      (expect (= {:debug? false :args ["gateway" "tui" "--" "vis-tui" "--debug"]}
                 (#'main/split-debug-flags ["gateway" "tui" "--" "vis-tui" "--debug"])))
      (expect (= {:debug? false :args ["python" "-m" "pytest" "-v"]}
                 (#'main/split-debug-flags ["python" "-m" "pytest" "-v"])))
      (expect (= {:debug? true :args ["--" "fix" "-v"]}
                 (#'main/split-debug-flags ["--debug" "--" "fix" "-v"])))))

(defdescribe stdio-command-help-test
             (it "explains the SDK stdio mode without starting it"
                 (let [out (java.io.StringWriter.)]
                   (binding [*out* out]
                     (expect (true? (#'main/fast-help-dispatched? false ["stdio" "--help"]))))))
             (it "defers Python extension loading for stdio"
                 (expect (true? (#'main/deferred-python-dispatch? ["stdio"])))))

(defdescribe
  root-value-flags-test
  (it "splits --gateway and --gateway-token out of the args, in either order"
      (expect (= {:options {:url "10.0.0.5:7890" :token "t"} :args ["tui"]}
                 (#'main/split-root-value-flags
                  ["--gateway" "10.0.0.5:7890" "tui" "--gateway-token" "t"]))))
  (it "accepts the =-joined form and stops at a bare --"
      (expect (= {:options {:url "gateway.example.com"} :args ["--" "--gateway" "prompt text"]}
                 (#'main/split-root-value-flags
                  ["--gateway=gateway.example.com" "--" "--gateway" "prompt text"]))))
  (it "refuses a token with no address instead of silently using the local daemon"
      (expect (throws? clojure.lang.ExceptionInfo #(#'main/connect-gateway! {:token "t"})))))

(defdescribe runtime-selection-test
  (it "reads the default, writes the machine store and applies the root override"
      (let [home (str (test-temp/temp-dir "vis-runtime-config"))
            previous (System/getProperty "vis.runtime")
            output (atom [])
            run! (fn [& args]
                   (commandline/dispatch! (main/root-command) (cons "vis-agent" args)))]
        (try
          (System/clearProperty "vis.runtime")
          (with-redefs [config/config-dir (constantly home)
                        config/load-project-root-config-raw (constantly nil)
                        config/load-project-config-raw (constantly nil)
                        commandline/stdout! #(swap! output conj %)]
            (run! "set" "runtime")
            (run! "set" "runtime" "local-runtime")
            (expect (= "local-runtime" (get (config/load-global-config-raw) "runtime")))
            (expect (= "local-runtime" (config/effective-runtime)))
            (run! "set" "runtime")
            (System/setProperty "vis.runtime" "python")
            (expect (= "python" (config/effective-runtime)))
            (run! "set" "runtime")
            (expect (= ["python (default)" "local-runtime" "local-runtime (config)" "python (flag)"] @output))
            (try
              (run! "set" "runtime" "Local_runtime")
              (expect false "set runtime must reject an invalid ID")
              (catch clojure.lang.ExceptionInfo e
                (expect (= :config/invalid-runtime (:type (ex-data e))))
                (expect (str/includes? (ex-message e) "Start with a letter."))))
            (expect (= "local-runtime" (get (config/load-global-config-raw) "runtime"))))
          (finally
            (if previous (System/setProperty "vis.runtime" previous) (System/clearProperty "vis.runtime"))
            (config/invalidate-config-cache!)))))
  (it "uses the selected runtime when a one-shot turn does not persist"
      (let [created (atom nil)]
        (with-redefs [config/effective-runtime (constantly "local-runtime")
                      loop-router/build-router identity
                      loop-env/create-environment (fn [_ opts] (reset! created opts) {})
                      loop-env/dispose-environment! (constantly nil)
                      turn/turn! (fn [& _] {:answer "done"})]
          (main/run! {} "task" {:config {:providers []}})
          (expect (= "local-runtime" (:runtime-id @created))))))
  (it "keeps the root runtime out of one-shot prompt text and honors --"
      (expect (= {:options {:runtime "local-runtime"} :args ["-p" "--" "--runtime" "python"]}
                 (#'main/split-root-value-flags ["--runtime" "local-runtime" "-p" "--" "--runtime" "python"])))
      (expect (= {:options {:runtime "python"} :args ["gateway" "start"]}
                 (#'main/split-root-value-flags ["--runtime=python" "gateway" "start"])))))

(defdescribe log-role-for-args-test
             (it "labels only the long-lived gateway server process"
                 (expect (= "gateway" (#'main/log-role-for-args ["gateway" "start"])))
                 (expect (= "vis" (#'main/log-role-for-args ["gateway" "status"])))
                 (expect (= "vis" (#'main/log-role-for-args ["python" "-c" "print(1)"])))))

(defdescribe extension-command-surface-test
             (it "keeps listing, installation and contributed commands under `vis-agent extension`"
                 (let [names (set (map :cmd/name (registry/registered-under ["extension"])))]
                   (expect (every? names ["list" "install" "sync" "remove" "update"]))
                   (expect (every? #(not (contains? names %)) ["scaffold" "check" "test"])))))

(defdescribe
  extension-install-command-test
  (it "explains how to select a local checkout instead of a GitHub slug"
      (let [help (with-out-str (#'main/fast-help-dispatched? false ["extension" "install" "--help"]))]
        (expect (str/includes? help "owner/repository"))
        (expect (str/includes? help "Start a local relative path with ./"))))
  (it
    "passes string-keyed CLI arguments to the package installer"
    ;; Native installation rejected --trust because keyword destructuring discarded parsed flags.
    (doseq [[flags scope trusted folder revision]
            [[[] :global false nil nil] [["--global"] :global false nil nil]
             [["--trust" "--project" "--subdirectory" "plugins/greeting" "--revision"
               (apply str (repeat 40 "a"))] :project true "plugins/greeting"
              (apply str (repeat 40 "a"))]]]
      (let [calls (atom [])]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/install!
                      (fn [opts]
                        (swap! calls conj opts)
                        {"name" "vis-greeter" "version" "1.0.0" "mode" "source" "next" "/reload"})]
          (with-out-str (commandline/dispatch!
                          (#'main/root-command)
                          (into ["vis-agent" "extension" "install" "./vis-greeter"] flags))))
        (let [args (first @calls)]
          (expect (= 1 (count @calls)))
          (expect (= "./vis-greeter" (:source args)))
          (expect (= "toy-extension" (:runtime args)))
          (expect (= trusted (boolean (:trust args))))
          (expect (= folder (:subdirectory args)))
          (expect (= revision (:revision args)))
          (expect (= scope (:scope args)))))))
  (it "rejects conflicting scopes before installing"
      (let [calls (atom [])]
        (with-redefs [extension-install/install! (fn [& args]
                                                           (swap! calls conj args))]
          (expect (throws? clojure.lang.ExceptionInfo
                           #(commandline/dispatch! (#'main/root-command)
                                                   ["vis-agent" "extension" "install"
                                                    "example/greeting" "--trust" "--project"
                                                    "--global"]))))
        (expect (empty? @calls)))))

(defdescribe
  extension-install-save-command-test
  (it
    "passes explicit save intent and scope without changing ordinary installation"
    (doseq [scope [nil "--project" "--global"]]
      (let [calls (atom [])]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/install!
                      (fn [opts]
                        (swap! calls conj opts)
                        {"name" "vis-greeter" "version" "1.0.0" "mode" "source" "next" "/reload"})]
          (with-out-str (commandline/dispatch! (#'main/root-command)
                                               (cond-> ["vis-agent" "extension" "install"
                                                        "./vis-greeter" "--trust" "--save"]
                                                 scope
                                                 (conj scope)))))
        (let [opts (first @calls)]
          (expect (= 1 (count @calls)))
          (expect (true? (:save opts)))
          (expect (= (if (= scope "--project") :project :global) (:scope opts))))))))

(defdescribe
  extension-version-commands-test
  (it "prints the repository slug rather than the Python distribution name"
      (let [lines (atom [])]
        (with-redefs [commandline/stdout! #(swap! lines conj %)]
          (#'main/print-package-result
           "Installed"
           {"name" "vis-greeter"
            "repository" "example/extensions"
            "version" "1.2.0"
            "mode" "github"
            "next" "/reload"}))
        (expect (= ["Installed example/extensions@1.2.0 (github). /reload"] @lines))))
  (it "passes version selection to install without losing the project scope"
      (let [calls (atom [])]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/install!
                      (fn [opts]
                        (swap! calls conj opts)
                        {"name" "vis-greeter" "version" "1.2.0" "mode" "github" "next" "/reload"})]
          (with-out-str (commandline/dispatch! (#'main/root-command)
                                               ["vis-agent" "extension" "install" "example/greeting"
                                                "--version" "1.2.0" "--trust" "--project"])))
        (expect (= "example/greeting" (get-in @calls [0 :source])))
        (expect (= "1.2.0" (get-in @calls [0 :version])))
        (expect (= :project (get-in @calls [0 :scope])))))
  (it "dispatches approved version discovery with installed and update information"
      (let [lines (atom [])]
        (with-redefs [commandline/stdout! #(swap! lines conj %)
                      config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/versions
                      (fn [id source options]
                        (expect (= "toy-extension" id))
                        (expect (= "example/extensions" source))
                        (expect (= "plugins/greeting" (:subdirectory options)))
                        {"installed" "1.0.0"
                         "latest" "1.2.0"
                         "update_available" true
                         "releases" [{"version" "1.2.0" "revision" (apply str (repeat 40 "a"))}]})]

          (commandline/dispatch! (#'main/root-command)
                                 ["vis-agent" "extension" "versions" "example/extensions"
                                  "--subdirectory" "plugins/greeting"]))
        (expect (some #(str/includes? % "Update available") @lines))
        (expect (some #(str/includes? % "1.2.0") @lines))))
  (it "passes explicit trust, version and project to lifecycle operations"
      (doseq [command ["update" "rollback"]]
        (let [calls (atom [])
              directory (fs/file "fixture-extensions")
              operation (fn [id action source options]
                          (swap! calls conj [id action source options])
                          {"name" source "version" "1.2.0" "mode" "github" "next" "/reload"})]
          (with-redefs [config/effective-runtime (constantly "toy-extension")
                        runtime-packages/discover-installed! (constantly nil)
                        extension-install/check-runtime! (constantly nil)
                        extension-install/directory (fn [scope]
                                                      (expect (= :project scope))
                                                      directory)
                        extension-install/change! operation]
            (with-out-str (commandline/dispatch!
                            (#'main/root-command)
                            ["vis-agent" "extension" command "example/extensions" "--trust"
                             "--version" "1.2.0" "--project" "--subdirectory" "plugins/greeting"])))
          (expect (= [["toy-extension" (keyword command) "example/extensions"
                       {:trust true
                        :version "1.2.0"
                        :subdirectory "plugins/greeting"
                        :scope :project
                        :directory directory
                        :review-artifact! @#'main/print-artifact-review}]]
                     @calls))))))

(defdescribe extension-remove-command-test
  (it "removes the selected runtime's project pointer"
      (let [calls (atom [])
            directory (fs/file "fixture-extensions")]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/directory (fn [scope]
                                                    (expect (= :project scope))
                                                    directory)
                      extension-install/remove! (fn [id name target]
                                                  (swap! calls conj [id name target])
                                                  {"name" name "version" "1.0.0" "mode" "source"})]
          (with-out-str (commandline/dispatch! (#'main/root-command)
                                               ["vis-agent" "extension" "remove" "vis-greeter" "--project"])))
        (expect (= [["toy-extension" "vis-greeter" directory]] @calls)))))

(defdescribe extension-access-commands-test
  (it "shows direct scope and passes explicit trust for the selected review"
      (let [calls (atom [])
            lines (atom [])
            row {"id" "review-id"
                 "identity" {"extension" "greeting" "path" "/test/greet.toy"}
                 "requests" [["network" "example.test:22"]]}
            invoke #(commandline/dispatch! (#'main/root-command)
                                            (into ["vis-agent" "extension"] %))]
        (with-redefs [runtime-packages/discover-installed! (constantly nil)
                      commandline/stdout! #(swap! lines conj (str %))
                      loose-access/stage-direct! (fn [& args] (swap! calls conj args))
                      loose-access/pending (constantly [row])
                      loose-access/approve! (fn [& args] (swap! calls conj args) row)]
          (invoke ["requests" "greeting" "--direct-network" "example.test:22"
                   "--source" "/test/greet.toy"])
          (expect (some #(str/includes? % "Direct network to all hosts") @lines))
          (expect (some #(str/includes? % "approve review-id --trust --direct-network") @lines))
          (invoke ["approve" "review-id" "--trust" "--direct-network"])
          (expect (= [["greeting" "example.test:22" "/test/greet.toy"] ["review-id" true]] @calls))))))

(defdescribe extension-package-commands-test
  (it "lists both scopes without activating the session catalog"
      (let [lines (atom [])
            args ["vis-agent" "extension" "list"]]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      config/extension-package-scopes (constantly [{:scope "global" :directory "global"}
                                                                  {:scope "project" :directory "project"}])
                      runtime-packages/discover-installed! (constantly nil)
                      runtime-activation/activate-boot-catalog! (fn [] (throw (AssertionError. "Session boot")))
                      extension-install/check-runtime! (fn [id] (expect (= "toy-extension" id)))
                      extension-install/installed (fn [_ directory]
                                                    (let [version (if (= "global" (str directory)) "1.0.0" "2.0.0")]
                                                      [{"name" "greeter" "version" version}]))
                      commandline/stdout! #(swap! lines conj %)]
          (expect (= :ok (:status (commandline/dispatch! (#'main/root-command) args))))
          (expect (= ["global  greeter  1.0.0" "project  greeter  2.0.0"] @lines))
          (reset! lines [])
          (with-redefs [extension-install/installed (constantly [])]
            (expect (= :ok (:status (commandline/dispatch! (#'main/root-command) args))))
            (expect (= ["No packages installed for toy-extension."] @lines))))))
  (it "routes every package command to the selected runtime without invoking Python"
      (let [calls (atom [])
            record! (fn [id result] (fn [& args] (swap! calls conj [id args]) result))
            result {"name" "vis-greeter" "version" "1.0.0" "mode" "source"}
            unexpected (fn [& _] (throw (AssertionError. "Unexpected catalog startup")))
            run! (fn [& args] (expect (= :ok (:status (commandline/dispatch!
                                                      (#'main/root-command)
                                                      (into ["vis-agent" "extension"] args))))))]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      config/extension-package-scopes (constantly [{:scope "global" :directory ".vis/extensions"}])
                      runtime-packages/discover-installed! (constantly nil)
                      runtime-activation/activate-boot-catalog! unexpected
                      extension-install/check-runtime! (fn [id] (expect (= "toy-extension" id)))
                      extension-install/install! (record! :install result)
                      extension-install/installed (record! :list [result])
                      extension-install/change! (record! :change result)
                      extension-install/versions (record! :versions {})
                      extension-install/remove! (record! :remove result)
                      extension-install/sync! (record! :sync [])
                      python-extensions/load-python-extensions! unexpected
                      python-extensions/sync-packages! unexpected]
          (run! "install" "./vis-greeter" "--trust" "--save" "--project")
          (run! "list")
          (run! "versions" "example/greeter")
          (run! "update" "example/greeter" "--trust")
          (run! "rollback" "example/greeter" "--trust" "--version" "1.0.0")
          (run! "remove" "vis-greeter" "--project")
          (run! "sync" "--dry-run"))
        (expect (= [:install :list :versions :change :change :remove :sync] (mapv first @calls)))
        (expect (= {:runtime "toy-extension" :scope :project :save true}
                   (select-keys (first (second (first @calls))) [:runtime :scope :save])))
        (expect (= "toy-extension" (first (second (nth @calls 1)))))
        (expect (= [:update :rollback] (mapv (comp second second) (subvec @calls 3 5))))))
  (it "rejects a session-only runtime before any package operation"
      (with-redefs [config/effective-runtime (constantly "toy-session")
                    runtime-packages/discover-installed! (constantly nil)
                    runtime-packages/descriptor (constantly {"roles" ["session"]})
                    extension-install/install! (fn [& _] (throw (AssertionError. "Installer must not run")))]
        (let [failure (try (commandline/dispatch! (#'main/root-command)
                                                 ["vis-agent" "extension" "install" "./vis-greeter" "--trust"])
                           (catch clojure.lang.ExceptionInfo e e))]
          (expect (= {:runtime-id "toy-session" :vis/user-error true} (ex-data failure)))
          (expect (= "Runtime \"toy-session\" is not available for extensions." (ex-message failure)))))))

(defdescribe
  extension-sync-command-test
  (it "preserves explicit trust, scope, cache refresh and removal intent"
      (let [calls (atom [])]
        (with-redefs [config/effective-runtime (constantly "toy-extension")
                      runtime-packages/discover-installed! (constantly nil)
                      extension-install/check-runtime! (constantly nil)
                      extension-install/sync! (fn [id options]
                                                (swap! calls conj [id options])
                                                [])]

          (with-out-str (commandline/dispatch! (#'main/root-command)
                                               ["vis-agent" "extension" "sync" "--trust" "--project"
                                                "--refresh" "--prune" "--dry-run"])))
        (expect (= [["toy-extension"
                     {:trust true
                      :project true
                      :global nil
                      :refresh true
                      :prune true
                      :dry-run true
                      :review-artifact! @#'main/print-artifact-review}]]
                   @calls))))
  (it
    "prints the dry-run inventory for saved projects without opening a writable store"
    (let [work
          (.getCanonicalFile (test-temp/temp-dir "vis-legacy-inventory"))

          path
          (str (io/file work "projects #1.sqlite"))

          db-spec
          {:backend :sqlite :path path}

          project-root
          (str (io/file work "archived"))

          db
          (ps/db-create-connection! db-spec)]

      (try (let [project (ps/db-create-project! db {:name "Archived" :workspace-root project-root})]
             (ps/db-update-project! db (:id project) {:archived? true}))
           (finally (ps/db-dispose-connection! db)))
      (expect (= [project-root] (ps/known-project-roots db-spec)))
      (with-redefs [config/resolve-db-spec
                    (constantly db-spec)

                    commandline/stdout! println
                    commandline/stderr! (fn [text] (throw (AssertionError. text)))

                    config/effective-runtime
                    (constantly "toy-extension")

                    runtime-packages/discover-installed!
                    (constantly nil)

                    extension-install/check-runtime!
                    (constantly nil)

                    ps/db-create-connection!
                    (fn [& _]
                      (throw (AssertionError. "No writable store")))

                    extension-install/sync!
                    (constantly [])]

        (let [printed (with-out-str (expect (= :ok
                                               (:status (commandline/dispatch! (#'main/root-command)
                                                                               ["vis-agent"
                                                                                "extension" "sync"
                                                                                "--dry-run"])))))]
          (expect (str/includes? printed
                                 "Legacy extension inventory. A candidate is not an approval."))
          (expect (str/includes? printed (wire/json-str project-root)))
          (expect (str/includes? printed "Restore the project directory"))
          (expect (nil? (ps/known-project-roots {:path (str (io/file work "missing.sqlite"))})))
          (expect (not (.exists (io/file work "missing.sqlite"))))))))
  (it "does not report a partially failed sync as success"
      (with-redefs [config/effective-runtime
                    (constantly "toy-extension")

                    runtime-packages/discover-installed!
                    (constantly nil)

                    extension-install/check-runtime!
                    (constantly nil)

                    extension-install/sync!
                    (constantly [{"scope" "project"
                                  "name" "fixture"
                                  "status" "failed"
                                  "error" "Fixture failure"}])]

        (expect (try (with-out-str (commandline/dispatch! (#'main/root-command)
                                                          ["vis-agent" "extension" "sync"
                                                           "--trust"]))
                     false
                     (catch clojure.lang.ExceptionInfo error
                       (= {:vis/user-error true :failed 1} (ex-data error))))))))

(defdescribe
  parse-run-args-test
  (it "keeps -p and --print out of the prompt text, but not after --"
      (expect (= {:print? true :json? true :prompt "fix tests"}
                 (#'main/parse-run-args ["-p" "--json" "fix" "tests"])))
      (expect (= {:print? true :prompt "--print me"}
                 (#'main/parse-run-args ["--print" "--" "--print" "me"]))))
  (it "parses --toggles as a run-scoped override list"
      (expect (= {:toggles "main_test_flag=true,reasoning_level=deep" :prompt "run tests"}
                 (#'main/parse-run-args
                  ["--toggles" "main_test_flag=true,reasoning_level=deep" "run" "tests"]))))
  (it "parses --session-id as persistent continuation"
      (expect (= {:session-id "abc123"
                  :persist? true
                  :provider "anthropic-coding-plan"
                  :model "claude-sonnet-4-6"
                  :prompt "what do I like?"}
                 (#'main/parse-run-args
                  ["--provider" "anthropic-coding-plan" "--model" "claude-sonnet-4-6" "--session-id"
                   "abc123" "what" "do" "I" "like?"]))))
  (it "refuses a flag typo instead of smuggling it into the prompt"
      (expect (= ["unknown flag --modle"]
                 (:flag-errors (#'main/parse-run-args ["--modle" "gpt" "fix" "tests"])))))
  (it "refuses a value flag left without a value"
      (expect (= ["--model needs a value"] (:flag-errors (#'main/parse-run-args ["--model"])))))
  (it "consumes --verbose / -v as debug rather than prompt text"
      (expect (= {:debug? true :prompt "fix"} (#'main/parse-run-args ["--verbose" "fix"])))
      (expect (= {:debug? true :prompt "fix"} (#'main/parse-run-args ["-v" "fix"]))))
  (it "treats everything after -- as prompt text"
      (expect (= {:prompt "--modle is a typo"}
                 (#'main/parse-run-args ["--" "--modle" "is" "a" "typo"]))))
  (it "keeps quoted prose that merely starts with dashes"
      (expect (= {:prompt "--json output is broken"}
                 (#'main/parse-run-args ["--json output is broken"]))))
  (it "refuses a value flag whose value is blank or another flag"
      (expect (= ["--model needs a value"]
                 (:flag-errors (#'main/parse-run-args ["--model" "" "hi"]))))
      (expect (= ["--model needs a value (got --json)"]
                 (:flag-errors (#'main/parse-run-args ["--model" "--json" "task"]))))
      (expect (= ["--toggles needs a value"]
                 (:flag-errors (#'main/parse-run-args ["--toggles" "" "hi"]))))
      (expect (= ["--model needs a value"]
                 (:flag-errors (#'main/parse-run-args ["--model" "--" "hi"]))))))

(defdescribe run-output-mode-conflict-test
             (it "refuses two output modes instead of silently picking one"
                 (expect (= ["name one output mode, not --code and --json"]
                            (:flag-errors (#'main/check-run-conflicts
                                           (#'main/parse-run-args ["--json" "--code" "hi"])))))
                 (expect (= ["name one output mode, not --full-trace-stream and --json"]
                            (:flag-errors (#'main/check-run-conflicts
                                           (#'main/parse-run-args ["--trace" "--json" "hi"]))))))
             (it "leaves a single output mode alone"
                 (expect (nil? (:flag-errors (#'main/check-run-conflicts
                                              (#'main/parse-run-args ["--json" "hi"])))))
                 (expect (nil? (:flag-errors (#'main/check-run-conflicts
                                              (#'main/parse-run-args ["--json" "--raw" "hi"])))))))

(defdescribe
  run-db-target-test
  (it
    "names the unusable --db path instead of failing inside the pool"
    (expect
      (=
        ["--db /nonexistent-dir-xyz/vis.mdb needs an existing directory; /nonexistent-dir-xyz does not exist"]
        (:flag-errors (#'main/check-db-target {:db "/nonexistent-dir-xyz/vis.mdb"}))))
    (let [file (java.io.File/createTempFile "vis-check-db-target" ".db")]
      (try (expect (= [(str "--db " file " is a file; give the store directory, such as vis.mdb")]
                      (:flag-errors (#'main/check-db-target {:db (str file)}))))
           (finally (.delete file)))))
  (it "accepts an existing store directory, as a second run with the same --db gives"
      (expect (nil? (:flag-errors (#'main/check-db-target
                                   {:db (System/getProperty "java.io.tmpdir")})))))
  (it "accepts :memory and a writable path"
      (expect (nil? (:flag-errors (#'main/check-db-target {:db ":memory"}))))
      (expect (nil? (:flag-errors (#'main/check-db-target
                                   {:db (str (System/getProperty "java.io.tmpdir")
                                             "/vis-check-db-target.mdb")}))))
      (expect (nil? (:flag-errors (#'main/check-db-target {}))))))

(defdescribe reasoning-effort-cli-parse-test
             (it "parses exact provider-native reasoning effort separately"
                 (expect (= {:provider "zai-coding-plan"
                             :model "glm-5.3"
                             :reasoning-effort "max"
                             :json? true
                             :prompt "task"}
                            (#'main/parse-run-args
                             ["--provider" "zai-coding-plan" "--model" "glm-5.3"
                              "--reasoning-effort" "max" "--json" "task"])))))

(defdescribe
  eval-exit-code-test
  (it "uses 0 for valid eval evidence"
      (expect (= 0 (#'main/cli-result-exit-code {:eval {:valid? true}}))))
  (it "uses 2 for a completed run invalidated by fallback"
      (expect (= 2
                 (#'main/cli-result-exit-code
                  {:answer {:answer "done"}
                   :eval {:valid? false :invalid-reasons [{:type :provider-model-fallback}]}}))))
  (it "uses 2 for unsupported preflight even though the result carries an error"
      (expect (= 2
                 (#'main/cli-result-exit-code
                  {:error "unsupported"
                   :eval {:valid? false
                          :invalid-reasons [{:type :unsupported-reasoning-effort}]}}))))
  (it "uses 1 for execution failure"
      (expect (= 1 (#'main/cli-result-exit-code {:status :error})))
      (expect (= 1 (#'main/cli-result-exit-code {:error "boom"}))))
  (it "uses 1 when the turn ends with a provider error block"
      (expect (= 1
                 (#'main/cli-result-exit-code
                  {:content [{"type" "error" "code" "provider_quota_exhausted" "status" 429}]})))
      (expect (= 0 (#'main/cli-result-exit-code {:content [{"type" "text" "text" "done"}]})))))

(defdescribe toggle-overrides-test
             (it "parses NAME=VALUE pairs against the registry"
                 (expect (= {"main_test_flag" true "reasoning_level" "deep"}
                            (#'main/parse-toggle-overrides
                             "main_test_flag=true,reasoning_level=deep"))))
             (it "rejects unknown toggles as user error"
                 (try (#'main/parse-toggle-overrides "nope-missing=true")
                      (expect false)
                      (catch clojure.lang.ExceptionInfo e
                        (expect (= :vis.cli/unknown-toggle (:type (ex-data e))))
                        (expect (true? (:vis/user-error (ex-data e)))))))
             (it "rejects enum values outside the registered choices"
                 (try (#'main/parse-toggle-overrides "reasoning_level=bogus")
                      (expect false)
                      (catch clojure.lang.ExceptionInfo e
                        (expect (= :vis.cli/invalid-toggle (:type (ex-data e)))))))
             (it "rejects non-boolean values on boolean toggles"
                 (try (#'main/parse-toggle-overrides "main_test_flag=maybe")
                      (expect false)
                      (catch clojure.lang.ExceptionInfo e
                        (expect (= :vis.cli/invalid-toggle (:type (ex-data e)))))))
             (it "applies overrides only while the one-shot body runs"
                 (toggles/set-enabled! "main_test_flag" false)
                 (try (expect (= [true "deep" true]
                                 (#'main/call-with-toggle-overrides
                                  {"main_test_flag" true "reasoning_level" "deep"}
                                  #(vector (toggles/enabled? "main_test_flag")
                                           (toggles/value-of "reasoning_level")
                                           ;; Every session started here merges the
                                           ;; flag over its scoped settings.
                                           (get toggles/*invocation-overrides* "main_test_flag")))))
                      (expect (false? (toggles/enabled? "main_test_flag")))
                      (expect (= "balanced" (toggles/value-of "reasoning_level")))
                      (finally (toggles/reset-to-default! "main_test_flag")
                               (toggles/reset-to-default! "reasoning_level")))))

(defdescribe
  cli-merged-toggle-config-test
  (it "hydrates merged configuration before running and restores CLI overrides without saving"
      ;; #241: one-shot native runs ignored a toggle value set in YAML.
      (manifest/initialize!)
      (let [previous
            @#'toggles/state

            saved-state
            @previous]

        (try
          (doseq [[configured override expected] [[nil nil "low"] ["low" nil "low"]
                                                  ["high" nil "high"] ["low" "high" "high"]
                                                  ["high" "low" "low"]]]
            (let [seen (atom [])
                  writes (atom [])
                  merged (if configured {"toggles" {"verbosity" configured}} {})]

              (toggles/reset-to-default! "verbosity")
              (with-redefs-fn {#'config/init-cli! (fn []
                                                    nil)
                               #'config/load-global-yaml-config-raw (fn []
                                                                      {})
                               #'config/load-global-config-raw (fn []
                                                                 {})
                               #'config/load-project-tiers-raw (fn []
                                                                 merged)
                               #'config/load-config-raw (fn []
                                                          merged)
                               #'config/save-config! (fn [& _]
                                                       (swap! writes conj :config))
                               #'config/save-toggles! (fn [& _]
                                                        (swap! writes conj :toggles))
                               #'commandline/stdout! (fn [& _]
                                                       nil)
                               #'clojure.core/shutdown-agents (fn []
                                                                nil)
                               #'main/run! (fn [& _]
                                             (swap! seen conj (toggles/value-of "verbosity"))
                                             {:content []})}
                #(#'main/cli-run!
                   {}
                   (cond-> ["--raw"]
                     override
                     (into ["--toggles" (str "verbosity=" override)])

                     true
                     (conj "fixture"))))
              (expect (empty? @writes))
              (expect (= [expected] @seen))
              (expect (= (or configured "low") (toggles/value-of "verbosity")))))
          (finally (reset! previous saved-state))))))

(defdescribe
  root-run-shortcut-test
  (it "runs a prompt only with -p or --print"
      (let [root (#'main/root-command)]
        (expect (true? (#'main/root-run-shortcut? root ["-p" "fix tests"])))
        (expect (true? (#'main/root-run-shortcut? root ["--json" "--print" "summarize"])))
        (expect (true? (#'main/root-run-shortcut? root ["-p" "update" "the" "readme"])))))
  ;; A bare word or a run flag without -p used to become a PROMPT: a typo such as
  ;; `vis-agent upgrade` spent a whole model turn on that word.
  (it "turns words and run flags without -p into an unknown command"
      (let [root (#'main/root-command)]
        (doseq [args [["fix tests"] ["--json" "summarize"] ["update" "the" "readme"] ["upgrade"]
                      ["--" "-p" "text"]]]
          (expect (false? (#'main/root-run-shortcut? root args)) (pr-str args)))))
  (it "keeps known commands out of root run shortcut"
      (let [root (#'main/root-command)]
        (expect (false? (#'main/root-run-shortcut? root ["providers" "list"])))
        (expect (false? (#'main/root-run-shortcut? root ["sessions" "export" "42d580bb" "--md"])))
        (expect (false? (#'main/root-run-shortcut? root ["sessions" "--help"])))
        (expect (false? (#'main/root-run-shortcut? root ["--help"])))))
  (it "recognizes exactly the words the launcher implements"
      (expect (true? (#'main/wrapper-owned-invocation? ["upgrade"])))
      (expect (false? (#'main/wrapper-owned-invocation? ["upgrades"])))
      (expect (false? (#'main/wrapper-owned-invocation? ["update" "--track" "beta"])))))

(defdescribe provider-override-error-test
             (it "marks unknown --provider as user error"
                 (try (#'main/config-with-provider-override {:providers []} :definitely-nope)
                      (expect false)
                      (catch clojure.lang.ExceptionInfo e
                        (expect (= :vis.cli/unknown-provider (:type (ex-data e))))
                        (expect (true? (:vis/user-error (ex-data e)))))))
             (it "marks unknown provider/model as user error"
                 (try (#'main/config-with-model-override {:providers []} "definitely-nope/model")
                      (expect false)
                      (catch clojure.lang.ExceptionInfo e
                        (expect (= :vis.cli/unknown-model-provider (:type (ex-data e))))
                        (expect (true? (:vis/user-error (ex-data e))))))))

(defdescribe
  model-override-slash-test
  "Model ids may contain a slash (`z-ai/glm-4.6v`). `--model` must not read that
   prefix as a provider tag when a configured provider lists the WHOLE name."
  (it "promotes the provider whose catalog owns the slash-containing model"
      (let [config
            {:providers [{:id :anthropic :models [{:name "claude-opus-5"}]}
                         {:id :openrouter
                          :models [{:name "gpt-oss-120b"} {:name "z-ai/glm-4.6v"}]}]}

            out
            (#'main/config-with-model-override config "z-ai/glm-4.6v")

            [active]
            (:providers out)]

        (expect (= :openrouter (:id active)))
        (expect (= "z-ai/glm-4.6v" (:name (first (:models active)))))
        (expect (= [:openrouter :anthropic] (mapv :id (:providers out))))))
  (it "still tags a real provider prefix"
      (let [config
            {:providers [{:id :anthropic :models [{:name "claude-opus-5"}]}
                         {:id :openrouter :models [{:name "gpt-oss-120b"}]}]}

            out
            (#'main/config-with-model-override config "openrouter/gpt-oss-120b")

            [active]
            (:providers out)]

        (expect (= :openrouter (:id active)))
        (expect (= "gpt-oss-120b" (:name (first (:models active))))))))

(defdescribe toggle-name-parsing-test
             (it "rejects leading-colon, kebab-case, and namespaced aliases"
                 (doseq [input [":main_test_flag=true" "main-test-flag=true"
                                "vis/reasoning_level=deep"]]
                   (try (#'main/parse-toggle-overrides input)
                        (expect false)
                        (catch clojure.lang.ExceptionInfo e
                          (expect (= :vis.cli/unknown-toggle (:type (ex-data e))))
                          (expect (true? (:vis/user-error (ex-data e)))))))))

(defdescribe
  decision-models-command-test
  (it "routes the model name, precision, and training flag through the built-in CLI"
      (let [seen (atom [])]
        (with-redefs [config/init-cli! (constantly nil)
                      decisions-assets/download-model! (fn [model training? precision]
                                                         (swap! seen conj [model training? precision])
                                                         {:inference "/tmp/test-model"
                                                          :training "/tmp/test-training"
                                                          :wheels "/tmp/test-wheels"})]

          (commandline/dispatch! (#'main/root-command)
                                 ["vis-agent" "decisions" "models" "download" "--model"
                                  "laya-typed-decisions"])
          (commandline/dispatch! (#'main/root-command)
                                 ["vis-agent" "decisions" "models" "download" "--model"
                                  "laya-typed-decisions" "--training"])
          (commandline/dispatch! (#'main/root-command)
                                 ["vis-agent" "decisions" "models" "download" "--model"
                                  "laya-typed-decisions" "--precision" "int8"])
          (expect (= [["laya-typed-decisions" false nil]
                      ["laya-typed-decisions" true nil]
                      ["laya-typed-decisions" false "int8"]] @seen))))))

(defdescribe launcher-owned-commands-test
             (it "keeps launcher-owned commands out of the binary command tree"
                 ;; The `vis-agent` wrapper runs these itself and never forwards them,
                 ;; so registering them here only advertised commands this runtime
                 ;; cannot execute.
                 (let [by-name
                       (into {} (map (juxt :cmd/name identity)) (registry/registered-under []))]
                   (doseq [nm ["runtime" "update" "desktop"]]
                     (expect (nil? (get by-name nm)))))))

(defdescribe pretty-trace-form-output-test
             (it "prints a completed Python form's stdout"
                 (let [lines (atom [])]
                   (with-redefs [commandline/stdout! #(swap! lines conj %)]
                     (#'main/print-pretty-trace-chunk!
                      {:phase :form-result :form-idx 0 :form-of 1 :stdout "hello\n"}))
                   (let [text (str/join "\n" @lines)]
                     (expect (str/includes? text "stdout"))
                     (expect (str/includes? text "hello"))
                     (expect (not (str/includes? text "nil"))))))
             (it "prints structured trace data as JSON"
                 (let [lines (atom [])]
                   (with-redefs [commandline/stdout! #(swap! lines conj %)]
                     (#'main/print-pretty-trace-chunk!
                      {:phase :tool-start :tool-event {:status :running}}))
                   (expect (str/includes? (str/join "\n" @lines) "{\"status\":\"running\"}")))))

(def ^:private city-schema
  {"type" "object"
   "required" ["city" "population_millions"]
   "properties" {"city" {"type" "string"} "population_millions" {"type" "number"}}
   "additionalProperties" false})

(defn- temp-json-file
  [text]
  (let [f (java.io.File/createTempFile "vis-json-schema" ".json")]
    (.deleteOnExit f)
    (spit f text)
    (.getPath f)))

;; Issue #344: one-shot runs need a schema-checked JSON answer for scripts.
(defdescribe
  json-schema-flag-parse-test
  (it "reads --json-schema as a value flag"
      (expect (= {:json-schema "{}" :json? true :prompt "task"}
                 (#'main/parse-run-args ["--json-schema" "{}" "--json" "task"])))
      (expect (= {:json-schema "@s.json" :prompt "task"}
                 (#'main/parse-run-args ["--json-schema" "@s.json" "task"]))))
  (it "refuses a missing schema value"
      (expect (= ["--json-schema needs a value (got --json)"]
                 (:flag-errors (#'main/parse-run-args ["--json-schema" "--json" "task"])))))
  (it "refuses --json-schema with --code"
      (expect (= ["--json-schema does not work with --code; use --json"]
                 (:flag-errors (#'main/check-run-conflicts
                                (#'main/parse-run-args ["--json-schema" "{}" "--code" "hi"])))))))

(defdescribe
  launch-options-test
  (let [launch (fn [args env]
                 (#'main/check-launch-options (#'main/parse-run-args args) env))]
    (it "turns --no-global, --no-project and --vanilla into source lists"
        (expect (= ["project"] (:sources (launch ["--no-global" "task"] {}))))
        (expect (= ["global"] (:sources (launch ["--no-project" "task"] {}))))
        (expect (= {:sources [] :json-schema "{}" :prompt "task"}
                   (launch ["--vanilla" "--json-schema" "{}" "task"] {}))))
    (it "splits --extensions and reads none as an empty list"
        (expect (= ["gh" "clj"] (:extensions (launch ["--extensions" "gh, clj" "task"] {}))))
        (expect (= ["-spel"] (:extensions (launch ["--extensions" "-spel" "task"] {}))))
        (expect (= [] (:extensions (launch ["--extensions" "none" "task"] {})))))
    (it "still refuses --extensions followed by a long flag"
        (expect (= ["--extensions needs a value (got --json)"]
                   (:flag-errors (launch ["--extensions" "--json" "task"] {})))))
    (it "splits --tools, takes a leading-dash list and reads VIS_TOOLS without a flag"
        (expect (= ["py.lint_code" "py.repl_*"]
                   (:tools (launch ["--tools" "py.lint_code, py.repl_*" "task"] {}))))
        (expect (= ["-py.repl_stop"] (:tools (launch ["--tools" "-py.repl_stop" "task"] {}))))
        (expect (= ["py.repl_eval"] (:tools (launch ["task"] {"VIS_TOOLS" "py.repl_eval"}))))
        (expect (= ["py.lint_code"]
                   (:tools (launch ["--tools" "py.lint_code" "task"]
                                   {"VIS_TOOLS" "py.repl_eval"})))))
    (it "refuses --tools followed by a long flag"
        (expect (= ["--tools needs a value (got --json)"]
                   (:flag-errors (launch ["--tools" "--json" "task"] {}))))
        (expect (nil? (:tools (launch ["--session-id" "abc" "task"]
                                      {"VIS_TOOLS" "py.lint_code"})))))
    (it "reads VIS_SOURCES and VIS_EXTENSIONS without a flag, and a flag wins"
        (expect (= {:sources ["project"] :extensions ["gh"] :prompt "task"}
                   (launch ["task"] {"VIS_SOURCES" "project" "VIS_EXTENSIONS" "gh"})))
        (expect (= ["global"]
                   (:sources (launch ["--no-project" "task"] {"VIS_SOURCES" "project"})))))
    (it "refuses an unknown tier"
        (expect (= ["Unknown configuration source: home. Use global or project."]
                   (:flag-errors (launch ["task"] {"VIS_SOURCES" "home"})))))
    (it "refuses the flags with --session-id and ignores the variables there"
        (expect (= 1 (count (:flag-errors (launch ["--session-id" "abc" "--vanilla" "task"] {})))))
        (expect (= {:session-id "abc" :persist? true :prompt "task"}
                   (launch ["--session-id" "abc" "task"]
                           {"VIS_SOURCES" "project" "VIS_TOOLS" "x.y"}))))
    (it "takes --tools with --session-id to replace the saved tool list"
        (expect (= {:session-id "abc" :persist? true :tools ["-py.repl_stop"] :prompt "task"}
                   (launch ["--session-id" "abc" "--tools" "-py.repl_stop" "task"] {}))))))

(defdescribe
  json-schema-arg-test
  (it "reads an inline schema and a schema file"
      (expect (= city-schema
                 (:schema (#'main/read-json-schema-arg (json/write-json-str city-schema)))))
      (expect (= city-schema
                 (:schema (#'main/read-json-schema-arg
                           (str "@" (temp-json-file (json/write-json-str city-schema)))))))
      (expect (some? (:compiled (#'main/read-json-schema-arg "{}")))))
  (it "refuses text that is not exactly one JSON document"
      (doseq [text ["{" "" "nul" "{} {}" "{} trailing" "null 1"]]
        (expect (str/starts-with? (str (:error (#'main/read-json-schema-arg text)))
                                  "--json-schema is not valid JSON: ")
                text)))
  (it "refuses a schema that breaks the 2020-12 meta-schema"
      (let [{:keys [error schema-errors]} (#'main/read-json-schema-arg "{\"type\": 5}")]
        (expect (= "--json-schema is not a usable JSON Schema" error))
        (expect (some #(str/starts-with? % "/type: ") schema-errors)))
      (expect (= ["/: expected object or boolean, got array"]
                 (:schema-errors (#'main/read-json-schema-arg "[]"))))
      (expect (= ["/maxProperties: -1 is less than the minimum 0"]
                 (:schema-errors (#'main/read-json-schema-arg "{\"maxProperties\": -1}")))))
  (it "refuses the false schema, a bad pattern and a reference that cannot resolve"
      (expect (= ["/: the schema false accepts no answer"]
                 (:schema-errors (#'main/read-json-schema-arg "false"))))
      (expect (str/starts-with? (first (:schema-errors (#'main/read-json-schema-arg
                                                        "{\"pattern\": \"([\"}")))
                                "invalid regular expression"))
      (expect (= ["cannot resolve $ref \"#\\/$defs\\/x\" (only references inside the schema resolve)"]
                 (:schema-errors (#'main/read-json-schema-arg "{\"$ref\": \"#/$defs/x\"}"))))
      (expect (= 1
                 (count (:schema-errors (#'main/read-json-schema-arg
                                         "{\"$ref\": \"https://example.com/s.json\"}"))))))
  (it "resolves local references and ignores $ref text inside data"
      (expect (some? (:compiled
                       (#'main/read-json-schema-arg
                        "{\"$defs\": {\"x\": {\"type\": \"string\"}}, \"$ref\": \"#/$defs/x\"}"))))
      (expect (some? (:compiled
                       (#'main/read-json-schema-arg
                        (str "{\"$id\": \"https://x.test/root.json\","
                             " \"$defs\": {\"a\": {\"$id\": \"a.json\", \"type\": \"string\"}},"
                             " \"properties\": {\"p\": {\"$ref\": \"a.json\"}}}")))))
      (expect (some? (:compiled (#'main/read-json-schema-arg
                                 "{\"enum\": [{\"$ref\": \"#/nope\"}]}"))))))

(defdescribe
  structured-answer-test
  (let [compiled (:compiled (main/compile-json-schema city-schema))]
    (it "finds the JSON document in bare, fenced and surrounded answers"
        (doseq [text
                ["{\"city\":\"Warsaw\",\"population_millions\":1.86}"
                 "Here:\n```json\n{\"city\":\"Warsaw\",\"population_millions\":1.86}\n```\nDone."
                 "Sure: {\"city\":\"Warsaw\",\"population_millions\":1.86} - done"]]
          (expect (= {:value {"city" "Warsaw" "population_millions" 1.86}}
                     (main/structured-answer compiled text))
                  text)))
    (it
      "takes the first document that validates"
      (expect
        (=
          {:value {"city" "Warsaw" "population_millions" 2}}
          (main/structured-answer
            compiled
            "Example: {\"city\":1}\n```json\n{\"city\":\"Warsaw\",\"population_millions\":2}\n```"))))
    (it "names the validation errors of an answer that does not validate"
        (expect (= {:errors ["/: additional property \"x\" is not allowed"
                             "/population_millions: expected number, got string"]}
                   (main/structured-answer
                     compiled
                     "{\"city\":\"Warsaw\",\"population_millions\":\"1.86\",\"x\":1}"))))
    (it "reports an answer without JSON"
        (doseq [text ["no json here" "" "{\"city\":\"W\",\"population_millions\":NaN}"]]
          (expect (= {:errors ["the answer holds no JSON document"]}
                     (main/structured-answer compiled text))
                  text))))
  (it "accepts null and false as answer documents"
      (expect (= {:value nil}
                 (main/structured-answer (:compiled (main/compile-json-schema {"type" "null"}))
                                         "null")))
      (expect (= {:value false}
                 (main/structured-answer (:compiled (main/compile-json-schema {"type" "boolean"}))
                                         "false"))))
  (it "asserts format"
      (let [compiled (:compiled (main/compile-json-schema {"type" "string" "format" "date"}))]
        (expect (= {:value "2024-01-31"} (main/structured-answer compiled "\"2024-01-31\"")))
        (expect (= {:errors ["/: the string is not a valid date"]}
                   (main/structured-answer compiled "\"31.01.2024\""))))))

(defn- run-with-answers!
  "Run `main/run!` on a stubbed ephemeral engine. Each turn answers the next
   text of `answers`; returns the result and the messages of each turn."
  [answers opts]
  (let [turns
        (atom [])

        remaining
        (atom answers)]

    (with-redefs [loop-router/build-router
                  identity

                  loop-env/create-environment
                  (constantly {:stub true})

                  loop-env/dispose-environment!
                  (constantly nil)

                  turn/turn!
                  (fn [_env messages _opts]
                    (swap! turns conj messages)
                    (let [answer (first @remaining)]
                      (swap! remaining rest)
                      (if (map? answer)
                        answer
                        {:answer answer
                         :iteration-count 1
                         :duration-ms 10
                         :tokens {:input 100 :output 5}
                         :cost {"total_cost" 0.5 "model" "m"}
                         :trace [{:turn (count @turns)}]})))]

      {:result (main/run! {} "Name the capital of Poland." (merge {:config {:providers []}} opts))
       :turns @turns})))

(defdescribe
  json-schema-run-test
  (it "puts the schema into the one request message and returns the validated value"
      (let [{:keys [result turns]}
            (run-with-answers! ["{\"city\":\"Warsaw\",\"population_millions\":1.86}"]
                               {:json-schema city-schema})

            request
            (:content (last (first turns)))]

        (expect (= 1 (count turns)))
        (expect (= 1 (count (first turns))))
        (expect (str/starts-with? request "Name the capital of Poland."))
        (expect (str/includes? request (json/write-json-str city-schema)))
        (expect (= {"city" "Warsaw" "population_millions" 1.86} (:structured result)))
        (expect (= 1 (:structured-attempts result)))
        (expect (= 0 (#'main/cli-result-exit-code result)))))
  (it "asks again with the validation errors and adds up the spend"
      (let [{:keys [result turns]}
            (run-with-answers! ["The capital is Warsaw."
                                "{\"city\":\"Warsaw\",\"population_millions\":1.86}"]
                               {:json-schema city-schema})

            correction
            (:content (first (second turns)))]

        (expect (= 2 (count turns)))
        (expect (str/includes? correction "the answer holds no JSON document"))
        (expect (str/includes? correction (json/write-json-str city-schema)))
        (expect (= {"city" "Warsaw" "population_millions" 1.86} (:structured result)))
        (expect (= 2 (:structured-attempts result)))
        (expect (= 2 (:iteration-count result)))
        (expect (= {:input 200 :output 10} (:tokens result)))
        (expect (= {"total_cost" 1.0 "model" "m"} (:cost result)))
        (expect (= [{:turn 1} {:turn 2}] (:trace result)))))
  (it "fails with the schema errors after the last attempt"
      (let [{:keys [result turns]} (run-with-answers! ["{\"city\":1}" "{\"city\":2}" "{\"city\":3}"]
                                                      {:json-schema city-schema})]
        (expect (= 3 (count turns)))
        (expect (= :error (:status result)))
        (expect (= ["/city: expected string, got integer"
                    "/: missing required property \"population_millions\""]
                   (:schema-errors result)))
        (expect (not (contains? result :structured)))
        (expect (= 1 (#'main/cli-result-exit-code result)))
        (let [envelope (json/read-json (main/result->json result))]
          (expect (= ["/city: expected string, got integer"
                      "/: missing required property \"population_millions\""]
                     (get envelope "schema-errors")))
          (expect (= 3 (get envelope "structured-attempts"))))))
  (it "stops without a retry when the turn itself fails"
      (let [{:keys [result turns]} (run-with-answers! [{:answer "Cancelled." :status :cancelled}]
                                                      {:json-schema city-schema})]
        (expect (= 1 (count turns)))
        (expect (= :cancelled (:status result)))
        (expect (not (contains? result :schema-errors)))))
  (it "keeps a valid null answer in the envelope"
      (let [{:keys [result]} (run-with-answers! ["null"] {:json-schema {"type" "null"}})]
        (expect (contains? result :structured))
        (expect (= {"structured" nil}
                   (select-keys (json/read-json (main/result->json result)) ["structured"])))))
  (it "refuses an unusable schema before any turn"
      (let [turns (atom 0)]
        (with-redefs [turn/turn! (fn [& _]
                                   (swap! turns inc)
                                   {:answer "x"})]
          (expect (throws? clojure.lang.ExceptionInfo
                           #(main/run! {} "hi" {:config {:providers []} :json-schema {"type" 5}}))))
        (expect (= 0 @turns)))))

(defdescribe
  json-schema-persistent-run-test
  (it
    "sends the schema request first and the correction as the next request"
    (let [requests
          (atom [])

          answers
          (atom [[{"type" "prose" "markdown" "Warsaw"}]
                 [{"type" "prose"
                   "markdown" "{\"city\":\"Warsaw\",\"population_millions\":1.86}"}]])]

      (with-redefs [loop-router/rebuild-router!
                    (constantly nil)

                    gateway-state/create-session!
                    (constantly {"id" "wire-session"})

                    gateway-state/submit-turn-sync!
                    (fn [_ request]
                      (swap! requests conj request)
                      (let [content (first @answers)]
                        (swap! answers rest)
                        {"content" content "status" "success"}))]

        (let [result (main/run! {}
                                "Name the capital of Poland."
                                {:config {:providers []} :persist? true :json-schema city-schema})]
          (expect (= {"city" "Warsaw" "population_millions" 1.86} (:structured result)))
          (expect (= "wire-session" (:session-id result)))
          (expect (= 2 (count @requests)))
          (expect (str/includes? (:request (first @requests)) (json/write-json-str city-schema)))
          (expect (str/starts-with? (:request (second @requests))
                                    "Your final answer does not validate"))
          (expect (= (:request (second @requests))
                     (:content (first (:messages (second @requests)))))))))))

(defdescribe
  json-schema-output-test
  (it "prints only the validated JSON document on stdout"
      (let [out
            (atom [])

            err
            (atom [])]

        (with-redefs [commandline/stdout!
                      #(swap! out conj %)

                      commandline/stderr!
                      #(swap! err conj %)]

          (#'main/print-structured-result! {:structured {"city" "Warsaw"} :content []}))
        (expect (= ["{\"city\":\"Warsaw\"}"] @out))
        (expect (= [] @err))))
  (it "sends a failed run to stderr and leaves stdout empty"
      (let [out
            (atom [])

            err
            (atom [])]

        (with-redefs [commandline/stdout!
                      #(swap! out conj %)

                      commandline/stderr!
                      #(swap! err conj %)]

          (#'main/print-structured-result!
           {:error "The answer does not match --json-schema after 3 attempts."
            :schema-errors ["/city: expected string, got integer"]}))
        (expect (= [] @out))
        (expect (= "  /city: expected string, got integer" (last @err)))))
  (it "reports an unusable schema as a JSON envelope with --json"
      (let [out (atom [])]
        (with-redefs [commandline/stdout! #(swap! out conj %)]
          (#'main/print-json-schema-error! true (#'main/read-json-schema-arg "{\"type\": 5}")))
        (let [envelope (json/read-json (first @out))]
          (expect (= "error" (get envelope "status")))
          (expect (seq (get envelope "schema-errors"))))))
  (it "reports an unusable schema on stderr without --json"
      (let [out
            (atom [])

            err
            (atom [])]

        (with-redefs [commandline/stdout!
                      #(swap! out conj %)

                      commandline/stderr!
                      #(swap! err conj %)]

          (#'main/print-json-schema-error! false (#'main/read-json-schema-arg "{")))
        (expect (= [] @out))
        (expect (str/starts-with? (first @err) "vis-agent: --json-schema is not valid JSON"))))
  ;; Issue #351: a failed turn has `:status :error` and error blocks, but no
  ;; `:error`. Stdout got only `null` and the reason was lost.
  (it "sends the error blocks of a failed turn to stderr, not null to stdout"
      (let [out
            (atom [])

            err
            (atom [])]

        (with-redefs [commandline/stdout!
                      #(swap! out conj %)

                      commandline/stderr!
                      #(swap! err conj %)]

          (#'main/print-structured-result!
           {:status :error
            :content [{"id" "block_1"
                       "type" "error"
                       "code" "model_not_found"
                       "message" "Model no-such-model-x is not available."
                       "retryable" false}]
            :structured-attempts 1}))
        (expect (= [] @out))
        (expect (= ["ERROR: Model no-such-model-x is not available."] @err))))
  (it "prints a valid JSON null answer on stdout"
      (let [out (atom [])]
        (with-redefs [commandline/stdout! #(swap! out conj %)]
          (#'main/print-structured-result! {:structured nil :content []}))
        (expect (= ["null"] @out)))))

(defn- run-cli
  "Run the one-shot CLI on `args`, with `result` as the turn result. Returns the
   stdout lines, the stderr lines and the exit code (nil for exit 0)."
  [args result]
  (let [out
        (atom [])

        err
        (atom [])

        exit
        (atom nil)]

    (with-redefs-fn {#'config/init-cli! (fn []
                                          nil)
                     #'config/load-config-raw (fn []
                                                {})
                     #'commandline/stdout! #(swap! out conj %)
                     #'commandline/stderr! #(swap! err conj %)
                     #'clojure.core/shutdown-agents (fn []
                                                      nil)
                     #'main/run! (fn [& _]
                                   result)
                     #'main/exit-process! (fn [code]
                                            (throw (ex-info "exit" {::exit code})))}
      #(try (#'main/cli-run! {} args)
            (catch clojure.lang.ExceptionInfo e
              (if (contains? (ex-data e) ::exit) (reset! exit (::exit (ex-data e))) (throw e)))))
    {:out @out :err @err :exit @exit}))

(def ^:private answer-schema
  "{\"type\":\"object\",\"properties\":{\"answer\":{\"type\":\"string\"}},\"required\":[\"answer\"]}")

(defdescribe
  one-shot-error-stream-test
  ;; Issue #355: output-mode conflicts printed the usage error on stdout.
  (it "writes every output-mode conflict to stderr with exit 2"
      (doseq [args [["--code" "--json-schema" answer-schema "--" "Say hi."] ["--code" "--json" "hi"]
                    ["--json" "--full-trace-stream" "hi"] ["--json" "--full-trace-json-stream" "hi"]
                    ["--code" "--trace" "hi"]
                    ["--full-trace-stream" "--full-trace-json-stream-raw" "hi"]
                    ["--modle" "x" "hi"]]]
        (let [{:keys [out err exit]} (run-cli args {:content []})]
          (expect (= [] out) (pr-str args))
          (expect (= 2 exit) (pr-str args))
          (expect (str/starts-with? (first err) "vis-agent: ") (pr-str args)))))
  ;; Issue #351: `--json-schema` alone printed `null` and exit 1 for a failed turn.
  (it "sends a failed --json-schema turn to stderr with exit 1"
      (let [{:keys [out err exit]}
            (run-cli ["--json-schema" answer-schema "--model" "no-such-model-x" "--" "hi"]
                     {:status :error
                      :content [{"id" "block_1"
                                 "type" "error"
                                 "code" "model_not_found"
                                 "message" "Model no-such-model-x is not available."
                                 "retryable" false}]})]
        (expect (= [] out))
        (expect (= 1 exit))
        (expect (= ["ERROR: Model no-such-model-x is not available."] err))))
  (it "fails a --json-schema turn that ends without a structured answer"
      (let [{:keys [out err exit]}
            (run-cli ["--json-schema" answer-schema "hi"]
                     {:status :needs-input
                      :content [{"id" "block_1" "type" "prose" "markdown" "Which city?"}]})]
        (expect (= [] out))
        (expect (= 1 exit))
        (expect (= ["Which city?"] err))))
  (it "keeps stdout for the structured answer only"
      (let [{:keys [out err exit]} (run-cli ["--json-schema" answer-schema "hi"]
                                            {:structured {"answer" "hi"} :content []})]
        (expect (= ["{\"answer\":\"hi\"}"] out))
        (expect (= [] err))
        (expect (nil? exit))))
  (it "sends a --code run without code blocks to stderr"
      (let [{:keys [out err exit]}
            (run-cli ["--code" "hi"]
                     {:content [{"id" "block_1" "type" "prose" "markdown" "No code."}]})]
        (expect (= [] out))
        (expect (= 1 exit))
        (expect (str/starts-with? (first err) "Error: --code expects"))))
  (it "sends a user error to stderr with exit 2"
      (let [err
            (atom [])

            out
            (atom [])

            exit
            (atom nil)]

        (with-redefs [commandline/stdout!
                      #(swap! out conj %)

                      commandline/stderr!
                      #(swap! err conj %)

                      shutdown-agents
                      (fn []
                        nil)

                      main/exit-process!
                      (fn [code]
                        (reset! exit code))]

          (#'main/exit-with-user-error!
           (ex-info "Invalid value for --toggles verbosity: x" {:vis/user-error true})))
        (expect (= [] @out))
        (expect (= 2 @exit))
        (expect (= ["vis-agent: Invalid value for --toggles verbosity: x"] @err)))))

(defdescribe
  one-shot-trajectory-test
  (it "writes the run as an ATIF trajectory without the known credentials"
      (let [path
            (str (java.nio.file.Files/createTempDirectory
                   "vis-trajectory"
                   (make-array java.nio.file.attribute.FileAttribute 0))
                 "/run.json")

            result
            {:session-id "session-1"
             :content [{"id" "block_1" "type" "prose" "markdown" "Done: secret-value-1."}]
             :trace [{:iteration 0 :final? true :blocks []}]
             :tokens {"input" 10 "output" 2 "cached" 0 "cache_created" 0 "total" 12}}

            {:keys [err exit]}
            (with-redefs-fn {#'trajectory/run-secrets (fn []
                                                        ["secret-value-1"])}
              #(run-cli ["--trajectory" path "--" "Say done."] result))

            document
            (json/read-json (slurp path))]

        (expect (= [] err))
        (expect (nil? exit))
        (expect (= "ATIF-v1.8" (get document "schema_version")))
        (expect (= ["user" "agent"] (mapv #(get % "source") (get document "steps"))))
        (expect (= "Say done." (get-in document ["steps" 0 "message"])))
        (expect (= "Done: [REDACTED]." (get-in document ["steps" 1 "message"])))
        (expect (= 10 (get-in document ["final_metrics" "total_prompt_tokens"])))))
  (it "refuses --trajectory without a path"
      (let [{:keys [out err exit]} (run-cli ["--trajectory" "--json" "hi"] {:content []})]
        (expect (= [] out))
        (expect (= 2 exit))
        (expect (some #(str/includes? % "--trajectory") err))))
  (it "fails the run when it cannot write the trajectory"
      (let [file
            (java.io.File/createTempFile "vis-trajectory" ".txt")

            {:keys [err exit]}
            (with-redefs-fn {#'trajectory/run-secrets (fn []
                                                        [])}
              #(run-cli ["--trajectory" (str file "/run.json") "--" "hi"] {:content []}))]

        (expect (= 1 exit))
        (expect (some #(str/starts-with? % "vis-agent: cannot write the trajectory: ") err))))
  ;; The trajectory asked Council for a :list operation that it does not have, so each persisted
  ;; run lost its children with a warning.
  (it
    "embeds each persisted Council child of the session"
    (let [db (ps/db-create-connection! :memory)]
      (try
        (let [leader (str (h/store-session! db {:channel :api}))
              turn (ps/db-store-session-turn! db {:parent-session-id leader :user-request "Parent"})
              child (str (h/fork-session-at-turn! db
                                                  leader
                                                  {:through-turn-id turn
                                                   :agent {:parent_id leader
                                                           :leader_id leader
                                                           :team_id (str turn)
                                                           :task "Check evidence"
                                                           :status "completed"
                                                           :iteration_budget 4
                                                           :spawn_key (str (random-uuid))
                                                           :spawn_fingerprint "f"
                                                           :checkpoint [{:role :user
                                                                         :content "Context"}]}}))
              path (str (java.nio.file.Files/createTempDirectory
                          "vis-trajectory"
                          (make-array java.nio.file.attribute.FileAttribute 0))
                        "/run.json")
              {:keys [err exit]} (with-redefs-fn {#'lp/db-info (constantly db)
                                                  #'trajectory/run-secrets (fn []
                                                                             [])}
                                   #(run-cli ["--persist" "--trajectory" path "--" "Delegate."]
                                             {:session-id leader
                                              :content
                                              [{"id" "block_1" "type" "prose" "markdown" "Done."}]
                                              :trace [{:iteration 0 :final? true :blocks []}]}))]

          (expect (= [] err))
          (expect (nil? exit))
          (expect (= [child]
                     (mapv #(get % "session_id")
                           (get (json/read-json (slurp path)) "subagent_trajectories")))))
        (finally (ps/db-dispose-connection! db)))))
  (it "reads the usage and the saved goal of a persisted session"
      (with-redefs [gateway-state/session-usage-info
                    (fn [sid]
                      {"session_id" sid "turns" 1})

                    gateway-state/soul
                    (fn [_]
                      {"goal" {"status" "complete"}})]

        (expect (= {:session-usage {"session_id" "session-1" "turns" 1} :goal {"status" "complete"}}
                   (#'main/persisted-session "session-1")))
        (expect (nil? (#'main/persisted-session nil)))))
  (it "warns and gives nil when it cannot read the persisted session"
      (let [err (atom [])]
        (with-redefs [gateway-state/session-usage-info (fn [_]
                                                         (throw (ex-info "no db" {})))
                      commandline/stderr! #(swap! err conj %)]

          (expect (nil? (#'main/persisted-session "session-1")))
          (expect (= ["vis-agent: the trajectory has no session usage: no db"] @err))))))

(defn- rebuild-streamed-text
  "Rebuild each text with the consumer rule of `--full-trace-json-stream`: replace
   the text when the frame has it, else append the delta."
  [frames]
  (:seen (reduce (fn [{:keys [texts] :as acc} {:strs [phase iteration delta] :as f}]
                   (let [k
                         ({"reasoning" "thinking" "content" "content"} phase)

                         text
                         (if (contains? f k) (get f k) (str (get texts [phase iteration]) delta))]

                     (-> acc
                         (assoc-in [:texts [phase iteration]] text)
                         (update :seen conj text))))
                 {:texts {} :seen []}
                 frames)))

(defdescribe full-trace-json-stream-test
             ;; Each reasoning frame held the whole text so far: a two-hour trace reached 70 MB.
             (it
               "sends only deltas while they rebuild the text and loses no text"
               (let [chunks
                     [{:phase :reasoning :iteration 1 :thinking "I" :delta "I" :done? false}
                      {:phase :reasoning :iteration 1 :thinking "I am" :delta " am" :done? false}
                      {:phase :reasoning :iteration 1 :thinking "I am" :delta "" :done? false}
                      {:phase :content :iteration 1 :content "ok" :delta "ok" :done? false}
                      ;; A provider retry replays the text from the start.
                      {:phase :reasoning :iteration 1 :thinking "I am" :delta "I am" :done? false}
                      ;; A rewrite that is not a prefix sends an empty delta.
                      {:phase :reasoning :iteration 1 :thinking "We are" :delta "" :done? false}
                      {:phase :reasoning :iteration 2 :thinking "Go" :delta "Go" :done? false}
                      {:phase :reasoning :iteration 2 :thinking nil :delta nil :done? true}
                      {:phase :form-start :iteration 2 :code "x"}]

                     out
                     (atom [])

                     _
                     (with-redefs [commandline/stdout! #(swap! out conj %)]
                       (run! (#'main/make-full-trace-json-printer) chunks))

                     frames
                     (mapv #(get (json/read-json %) "payload") @out)

                     text-frames
                     (filterv #(#{"reasoning" "content"} (get % "phase")) (butlast frames))]

                 (expect (every? #(= "trace-chunk" (get (json/read-json %) "event")) @out))
                 (expect (= [false false false false true true false true]
                            (mapv
                              #(contains? % (if (= "content" (get % "phase")) "content" "thinking"))
                              text-frames)))
                 (expect (= ["I" "I am" "I am" "ok" "I am" "We are" "Go" nil]
                            (rebuild-streamed-text text-frames)))
                 (expect (= "x" (get (last frames) "code"))))))

(defdescribe
  string-toggle-overrides-test
  (it "takes one line of text for a string toggle"
      (try (toggles/register-toggle! {:id "main_test_text" :label "Text" :type :string :default ""})
           (expect (= {"main_test_text" "https://kb.example.com"}
                      (#'main/parse-toggle-overrides "main_test_text=https://kb.example.com")))
           (finally (toggles/unregister-toggle! "main_test_text"))))
  (it "refuses a secret string, because other processes can read a command line"
      (try (toggles/register-toggle!
             {:id "main_test_secret" :label "Token" :type :string :default "" :secret? true})
           (try (#'main/parse-toggle-overrides "main_test_secret=kb-token-12345678")
                (expect false)
                (catch clojure.lang.ExceptionInfo e
                  (expect (= :vis.cli/invalid-toggle (:type (ex-data e))))
                  (expect (not (re-find #"kb-token" (str (ex-message e) (pr-str (ex-data e))))))))
           (finally (toggles/unregister-toggle! "main_test_secret")))))

;; A refusal reaches the person as one sentence (exit 2). A fault prints sentences
;; too, never a Java class name: `vis-agent extension versions` printed
;; `caused by: clojure.lang.ExceptionInfo: ...`, `speech forget` a ClassCastException.
(defn- cli-error
  "Run `thunk` and print its failure the way `-main` does; answer what the person sees."
  [thunk]
  (let [err
        (atom [])

        exit
        (atom nil)]

    (with-redefs [commandline/stderr!
                  #(swap! err conj %)

                  shutdown-agents
                  (fn []
                    nil)

                  main/exit-process!
                  (fn [code]
                    (reset! exit code))]

      (try (thunk)
           (catch Throwable t
             (if-let [user (#'main/user-error-ex t)]
               (#'main/exit-with-user-error! user)
               (#'main/exit-with-fatal-error! t)))))
    {:err @err :exit @exit}))

(defdescribe
  cli-error-text-test
  (it "names the flag of a value that is not a whole number"
      (expect (= {:err ["vis-agent: --days expects a whole number, got: abc"] :exit 2}
                 (cli-error #(commandline/parse-args [{:name "days" :kind :flag :type :int}]
                                                     ["--days" "abc"])))))
  (it "gives the reason of an extension package refusal"
      (expect (= {:err ["vis-agent: Use a GitHub owner/repository or Extension Center listing."] :exit 2}
                 (cli-error #(with-redefs [runtime-packages/descriptor (constantly {"roles" ["extension"]})]
                               (extension-install/versions "toy-extension" "fixture"
                                                           {:directory (fs/file ".")}))))))
  (it
    "gives the gateway's reason for a refused speech request"
    (expect
      (=
        {:err ["vis-agent: Voice not found: nope"] :exit 2}
        (cli-error
          #(with-redefs
             [config/init-cli! (fn []) gateway-client/request!
              (fn [& _]
                {:status 404
                 :body
                 "{\"error\":{\"type\":\"voice-not-found\",\"message\":\"Voice not found: nope\"}}"})]
             (#'speech-cli/voice-forget-command {"name" "nope"} []))))))
  (it "names a missing audio file before any upload"
      (expect (= {:err ["vis-agent: No audio file at /nonexistent/recording.wav"] :exit 2}
                 (cli-error #(with-redefs [config/init-cli! (fn [])]
                               (#'speech-cli/speech-transcribe-command
                                {"file" "/nonexistent/recording.wav"}
                                []))))))
  (it "gives the gateway's reason for a refused request"
      (expect (= {:err ["vis-agent: Unknown MCP server: nope"] :exit 2}
                 (cli-error #(with-redefs-fn
                               {#'gateway-client/gw-send!
                                (fn [& _]
                                  {:status 404
                                   :body "{\"error\":{\"message\":\"Unknown MCP server: nope\"}}"})}
                               (fn []
                                 (#'gateway-client/send-json-with-entry!
                                  {}
                                  "POST"
                                  "/v1/mcp/servers/actions/kill"
                                  {:name "nope"})))))))
  (it "asks for a transport before an MCP server reaches the gateway"
      (expect (= 2 (:exit (cli-error #(mcp-cli/add-spec {:options {} :positionals ["nope"]}))))))
  (it "prints a fault without Java class names"
      (let [{:keys [err exit]} (cli-error #(throw (RuntimeException. "outer step failed"
                                                                     (ClassCastException.
                                                                       "inner step failed"))))]
        (expect (= 1 exit))
        (expect (= ["vis-agent: fatal error - outer step failed" "  caused by: inner step failed"]
                   (butlast err))
                err)
        (expect (not-any? #(re-find #"java\.|clojure\.lang" %) err) err))))

(defdescribe
  runtime-alias-selector-test
  (it
    "routes only the selected invocation forms to a package CLI"
    (let [calls
          (atom [])

          descriptor
          (atom {"cli" {"operation" "cli"}})

          distribution
          {"id" "toy"
           "legacy" {"dispatch" "test"
                     "switches" ["--shared"]
                     "value_options" ["--env"]
                     "package_selectors" ["--version"]}}]

      (with-redefs [runtime-cli/alias
                    (fn [_]
                      distribution)

                    paths/vis-home
                    (constantly "")

                    runtime-packages/discover!
                    (constantly nil)

                    runtime-packages/descriptor
                    (fn [_]
                      @descriptor)

                    runtime-packages/cli!
                    (fn [d args _out _err]
                      (expect (= @descriptor d))
                      (swap! calls conj [:package args])
                      17)

                    standalone-cli/entries
                    {"test" (fn [args]
                              (swap! calls conj [:legacy args])
                              23)}]

        (doseq [[expected route args]
                [[17 :package ["--shared" "--env" "--version" "--env=K=V" "--version" "ignored"]]
                 [23 :legacy ["--env" "--version"]] [23 :legacy ["--" "--version"]]
                 [23 :legacy ["-c" "--version"]] [23 :legacy []]]]
          (expect (= expected (runtime-cli/run! (cons "example" args))))
          (expect (= [route args] (peek @calls))))
        (reset! descriptor {"id" "toy"})
        (expect (= 23 (runtime-cli/run! ["example" "--version"])))
        (expect (= [:legacy ["--version"]] (peek @calls)))))))

(defdescribe
  runtime-command-test
  (it "runs an installed Toy package without consuming any of its arguments"
      {:skip (when (and (fs/windows?) (not (System/getenv "VIS_TOY_WORKER_EXE")))
               "The Toy executable is not built on Windows.")}
      (let [dir
            (fs/create-temp-dir {:prefix "vis-runtime-cli-"})

            out
            (java.io.ByteArrayOutputStream.)

            err
            (java.io.ByteArrayOutputStream.)

            exits
            (atom [])]

        (try (toy/install-cli! (str (fs/path dir "runtimes" "toy" "1.0.0")))
             (with-bindings {#'runtime-packages/*registry* (atom {})}
               (with-redefs [paths/vis-home
                             (constantly (str dir))

                             config/original-stdout
                             (java.io.PrintStream. out)

                             config/original-stderr
                             (java.io.PrintStream. err)

                             main/exit-process!
                             #(swap! exits conj %)]

                 (expect (str/includes? (commandline/render-tree (main/root-command))
                                        "Print Toy arguments."))
                 (expect (= {:own ["runtime"]
                             :program ["toy" "--help" "--measure" "--gateway=" "a b" ""]}
                            (#'main/runtime-program-split
                             ["runtime" "toy" "--help" "--measure" "--gateway=" "a b" ""])))
                 (main/-main "runtime" "toy" "--help" "--measure" "--gateway=" "a b" "")
                 (expect (= [17] @exits))
                 (expect (= "[--help][--measure][--gateway=][a b][]" (str out)))
                 (expect (= "Toy command diagnostic" (str err)))
                 (.reset out)
                 (commandline/dispatch! (main/root-command) ["vis-agent" "runtime" "list"])
                 (expect (= [17 0] @exits))
                 (expect (= ["toy\t1.0.0\tToy"] (str/split-lines (str out))))))
             (finally (fs/delete-tree dir))))))
