(ns com.blockether.vis.internal.extension.babashka-worker-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.channel.events :as events]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.babashka-declaration :as babashka-declaration]
            [com.blockether.vis.internal.extension.babashka-worker :as worker]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Arrays]))

(def ^:private greeter (io/file "test/resources/extensions/babashka-v1"))

(defn- test-binary
  []
  (let [os
        ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))

        arch
        ({"aarch64" "arm64" "amd64" "x64" "x86_64" "x64"} (System/getProperty "os.arch"))

        archive
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))

        name
        (if (str/starts-with? (System/getProperty "os.name") "Windows") "bb.exe" "bb")]

    (if (.isFile archive)
      (let [adapter (runtime/new-variant babashka/adapter nil)]
        (runtime/install! adapter {:archive archive})
        (worker/installed-executable {:runtime-id "babashka" :runtime/adapter adapter}))
      (some (fn [dir]
              (let [file (io/file dir name)]
                (when (and (.isAbsolute file) (.canExecute file)) file)))
            (str/split (or (System/getenv "PATH") "")
                       (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)))))))

(def ^:private binary (delay (test-binary)))

(def ^:dynamic *pool* nil)

(def ^:dynamic *package* nil)

(defn- register!
  [& [opts]]
  (worker/register! *pool*
                    (merge {:executable @binary
                            :scope :test
                            :package-root *package*
                            :path-env ""
                            :state-dir (io/file *package* "state")}
                           opts)))

(defn- set-tool!
  [change source]
  (let [manifest
        (io/file *package* "vis-extension.json")

        contract
        (json/read-json (slurp manifest))]

    (spit manifest (json/write-json-str (change contract)))
    (spit (io/file *package* "babashka/src/vis_greeter/core.clj") source)))

(defn- error-of [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defdescribe
  babashka-worker
  (when (= "1" (System/getenv "VIS_REQUIRE_BABASHKA_E2E"))
    (it "has the staged Babashka binary" (expect (some? @binary))))
  (when @binary
    (around-each [f]
                 (let [tmp (.toFile (Files/createTempDirectory "vis-test-bb-ext-"
                                                               (make-array FileAttribute 0)))]
                   (binding [*pool* (worker/pool)
                             *package* tmp]

                     (try (doseq [path ["vis-extension.json" "babashka/bb.edn"
                                        "babashka/src/vis_greeter/core.clj"]]
                            (let [file (io/file tmp path)]
                              (io/make-parents file)
                              (io/copy (io/file greeter path) file)))
                          (f)
                          (finally (worker/close! *pool*) (checkpoint/delete-tree! tmp))))))
    (it "loads Greeter with no Python on PATH and derives registry tools from the contract"
        (let [{:keys [spec] :as entry}
              (register!)

              tool
              (first (extension/ext-symbols spec))]

          (expect (identical? entry (register!)))
          (expect (= 'greeter (extension/ext-alias-symbol spec)))
          (expect (= 'greet (:ext.symbol/symbol tool)))
          (expect (= "Return a greeting for a name." (:ext.symbol/doc tool)))
          (expect (= {"type" "string"} (:extension/result-schema tool)))
          (expect (= "Hello, Ada!" (worker/invoke! entry {} "greet" ["Ada"])))
          (expect (= "Hello, Ada!" (extension/invoke-symbol-wrapper spec tool ["Ada"] {})))))
    (it "loads a prepared package through the installer current link"
        (let [store (io/file *package* "extensions")
              current (io/file store ".runtimes/babashka/vis-greeter/current")]
          ;; Babashka reports no source paths if :paths is absent.
          (spit (io/file *package* "babashka/bb.edn") "{}")
          (with-redefs-fn {#'runtime/descriptors (constantly [{:id "babashka" :available true}])
                           #'install/babashka-executable! (constantly @binary)
                           #'python-extensions/install-package!
                           (fn [& _] (throw (AssertionError. "Unexpected Python call")))}
            (fn []
              (with-bindings {#'install/*child-path* ""}
                (install/install! {:source (str *package*) :directory store :scope :project
                                   :runtime "babashka" :trust true}))))
          (expect (Files/isSymbolicLink (.toPath current)))
          (expect (= [(.getCanonicalPath (io/file current "babashka/src"))]
                     (json/read-json (slurp (io/file current "classpath.json")))))
          (let [entry (register! {:package-root current})]
            (expect (str/includes? (:classpath entry) "babashka/src"))
            (expect (= "Hello, Ada!" (worker/invoke! entry {} "greet" ["Ada"]))))))
    (it
      "installs a Babashka-only declaration and binds a private grouped method"
      (let [source
            (io/file "test/resources/extensions/babashka-v2")

            store
            (io/file *package* "extensions")

            current
            (io/file store ".runtimes/babashka/vis-fixture/current")]

        (with-redefs-fn {#'runtime/descriptors (constantly [{:id "babashka" :available true}])
                         #'install/babashka-executable! (constantly @binary)}
          (fn []
            (with-bindings {#'install/*child-path* ""}
              (install/install! {:source (str (.getCanonicalFile source))
                                 :directory store
                                 :scope :project
                                 :runtime "babashka"
                                 :trust true}))))
        (let [{:keys [spec] :as entry}
              (register! {:package-root current})

              [plain grouped]
              (extension/ext-symbols spec)]

          (expect (= "Return a greeting." (:ext.symbol/doc grouped)))
          (expect (= 'hello/greet (:ext.symbol/symbol grouped)))
          (expect (= 'fixture/echo (:ext.symbol/symbol plain)))
          (expect (= :generic (:ext.symbol/presenter grouped)))
          (expect (= {:headline "Greet a person" :show-start false} (:ext.symbol/activity grouped)))
          (expect (= "Hello, Ada!" (extension/invoke-symbol-wrapper spec grouped ["Ada"] {})))
          (expect (= "Hello, Ada?" (worker/invoke! entry {} "hello.greet" ["Ada" {:mark "?"}])))
          (expect (= "Ada" (worker/invoke! entry {} "echo" ["Ada"])))
          (expect (= ::worker/unknown-tool
                     (:type (ex-data (error-of #(worker/invoke! entry {} "public-helper" [])))))))))
    (it "refuses a loaded declaration that changed its metadata or holds a macro"
        (let [source
              (io/file "test/resources/extensions/babashka-v2/babashka/extension.bb")

              entry
              (io/file *package* "babashka/extension.bb")

              contract
              (babashka-declaration/read-file! source)]

          (spit (io/file *package* "vis-extension.json") (wire/json-str contract))
          (doseq [[from to message] [["Greet a person" "Greet a visitor" "does not match"]
                                     ["(defn- greeting" "(defmacro greeting" "non-macro function"]]]
            (spit entry (str/replace (slurp source) from to))
            (let [e (error-of register!)]
              (expect (= ::worker/registration (:type (ex-data e))))
              (expect (str/includes? (ex-message e) message))
              (expect (empty? @*pool*))))))
    (it "reports a missing var before registration"
        (set-tool! identity "(ns vis-greeter.core) (defn- greet [name] name)")
        (let [e (error-of register!)]
          (expect (= ::worker/registration (:type (ex-data e))))
          (expect (str/includes? (ex-message e)
                                 "Missing public tool function vis-greeter.core/greet"))
          (expect (empty? @*pool*))))
    (it "reports the exception message as a tool error without replacing the worker"
        (set-tool! identity
                   "(ns vis-greeter.core) (defn greet [_] (throw (ex-info \"No greeting.\" {})))")
        (let [{:keys [worker] :as entry}
              (register!)

              process
              (:process @worker)

              e
              (error-of #(worker/invoke! entry {} "greet" ["Ada"]))]

          (expect (= ::worker/tool-error (:type (ex-data e))))
          (expect (= "No greeting." (ex-message e)))
          (expect (identical? process (:process @worker)))))
    (it "rejects a result outside the schema"
        (set-tool! identity "(ns vis-greeter.core) (defn greet [_] 42)")
        (let [entry
              (register!)

              e
              (error-of #(worker/invoke! entry {} "greet" ["Ada"]))]

          (expect (= ::worker/invalid-result (:type (ex-data e))))
          (expect (str/includes? (ex-message e) "result schema"))))
    (it
      "uses positional order and one keyword map, then validates a shared result schema"
      (set-tool!
        #(->
           %
           (assoc-in ["tools" 0 "id"] "format_source")
           (assoc-in
             ["tools" 0 "parameters"]
             [{"name" "language" "type" "string" "required" true}
              {"name" "run_count" "type" "integer" "required" false "default" 2 "aliases" ["runs"]}
              {"name" "source" "type" "string" "required" true}])
           (assoc-in
             ["tools" 0 "result"]
             {"$ref"
              "https://vis.blockether.com/schema/language-result.json#/$defs/format_result"}))
        (str
          "(ns vis-greeter.core) (defn format-source [lang source {:keys [run-count]}]"
          " (println \"not protocol\") {:language lang :source (apply str (repeat run-count source))"
          " :changed [] :unchanged []})"))
      (let [entry (register!)]
        (expect (= "abcabc"
                   (get (worker/invoke! entry {} "format_source" ["Clojure" "abc"]) "source")))
        (expect (= "abcabcabcabc"
                   (get (worker/invoke! entry {} "format_source" ["Clojure" "abc" {:runs 4}])
                        "source")))))
    (it "starts a replacement for the next call after a worker exits"
        (let [{:keys [worker] :as entry}
              (register!)

              ^Process process
              (:process @worker)]

          (.destroyForcibly process)
          (.waitFor process)
          (expect (= "Hello, Ada!" (worker/invoke! entry {} "greet" ["Ada"])))
          (expect (not (identical? process (:process @worker))))
          (let [^Process replacement (:process @worker)]
            (worker/stop-scope! *pool* :test)
            (expect (not (.isAlive replacement)))
            (expect (= ::worker/closed
                       (:type (ex-data (error-of #(worker/invoke! entry {} "greet" ["Ada"])))))))))
    (it "kills a worker that exceeds its call time limit without retrying that call"
        (set-tool! identity
                   (str "(ns vis-greeter.core) (defn greet [name]"
                        " (if (= name \"slow\") (Thread/sleep 60000) name))"))
        (let [{:keys [worker] :as entry}
              (register! {:timeout-ms 300})

              ^Process process
              (:process @worker)]

          (expect (= ::worker/timeout
                     (:type (ex-data (error-of #(worker/invoke! entry {} "greet" ["slow"]))))))
          (expect (not (.isAlive process)))
          (expect (= "Ada" (worker/invoke! entry {} "greet" ["Ada"])))))
    (it "resolves project and session values like the Python setting door"
        (let [id "bb_project_setting_fixture"
              root (.getCanonicalPath ^File *package*)
              default "declared"
              setting {"id" id "label" "Project setting" "type" "string"
                       "default" default "scopes" ["project" "session"]}
              env {:workspace/root root :config/toggles (atom {})}]
          (set-tool! #(assoc % "settings" [setting])
                     (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                          " (defn greet [_] (vis/setting :" id "))"))
          (spit (io/file root "vis.yml") (str "toggles:\n  " id ": project\n"))
          (toggles/set-project-toggles! root #{'vis-greeter}
                                        [(assoc (wire/->engine setting) :type :string
                                                :owner 'vis-greeter)])
          (try (let [entry (register!)
                     python (get (python-extensions/host-doors nil "vis-greeter" env)
                                 "__vis_host_setting__")]
                 (doseq [[overrides expected] [[{} "project"] [{id "session"} "session"]]]
                   (reset! (:config/toggles env) overrides)
                   (expect (= expected
                              (extension/with-context {:env env} (python id default))))
                   (expect (= expected (worker/invoke! entry env "greet" ["Ada"])))))
               (finally (toggles/set-project-toggles! root #{} [])))))
    (it "uses the registration root when a call has no workspace"
        (let [id "bb_registration_setting_fixture"
              root (.getCanonicalPath ^File *package*)
              default "declared"
              setting {"id" id "label" "Registration setting" "type" "string"
                       "default" default "scopes" ["project"]}]
          (set-tool! #(assoc % "settings" [setting])
                     (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                          " (defn greet [_] (vis/setting :" id "))"))
          (let [entry (register!)
                python (get (python-extensions/host-doors nil "vis-greeter" {})
                            "__vis_host_setting__")]
            (spit (io/file root "vis.yml") (str "toggles:\n  " id ": project\n"))
            (toggles/set-project-toggles! root #{'vis-greeter}
                                          [(assoc (wire/->engine setting) :type :string
                                                  :owner 'vis-greeter)])
            (try (with-redefs [workspace/cwd (constantly *package*)]
                   (expect (= default (python id default)))
                   (expect (= default (worker/invoke! entry {} "greet" ["Ada"]))))
                 (finally (toggles/set-project-toggles! root #{} []))))))
    (it "reads only declared settings and env"
        (set-tool!
          #(-> %
               (assoc "settings" [{"id" "hello" "label" "Hello" "type" "string" "default" "Hi"}]
                      "env" ["VIS_GREETER_TOKEN"])
               (assoc-in ["tools" 0 "result"] {"type" "object"}))
          (str "(ns vis-greeter.core (:require [vis.extension :as vis])) (defn greet [_]"
               " {:path (System/getenv \"PATH\") :hello (vis/setting :hello)"
               " :token (vis/getenv \"VIS_GREETER_TOKEN\") :other (vis/getenv \"VIS_OTHER\")"
               " :state (vis/state-dir)})"))
        (let [result (with-redefs [config/extension-env-value #(str "test-" %)]
                       (worker/invoke! (register!) {} "greet" ["Ada"]))]
          (expect (= "" (get result "path")))
          (expect (= "Hi" (get result "hello")))
          (expect (= "test-VIS_GREETER_TOKEN" (get result "token")))
          (expect (nil? (get result "other")))
          (expect (.isDirectory (io/file (get result "state"))))))
    (it "reads only declared host environment names without dotenv or configured sources"
        (set-tool! #(assoc % "env" ["VIS_AMBIENT" "VIS_UNSET"])
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [key] (str (vis/host-env key) \"/\" (vis/getenv key)))"))
        (let [entry
              (register!)

              lookups
              (atom [])

              invoke
              #(worker/invoke! entry {} "greet" [%])]

          (binding [config/*extension-getenv* (fn [key]
                                                (swap! lookups conj key)
                                                (when (= key "VIS_AMBIENT") "from-host"))]
            (with-redefs [config/extension-env-value #(when (= % "VIS_AMBIENT") "from-workspace")]
              (expect (= "from-host/from-workspace" (invoke "VIS_AMBIENT")))
              (expect (= "/" (invoke "VIS_UNSET")))
              (expect (= "Declare the environment name in the extension contract."
                         (ex-message (error-of #(invoke "VIS_UNDECLARED")))))
              (expect (= ["VIS_AMBIENT" "VIS_UNSET"] @lookups))))))
    (it "reads only the effective Python language configuration"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [key] (vis/config key))"))
        (let [entry
              (register!)

              env
              {:workspace/root (str *package*)}

              invoke
              #(worker/invoke! entry env "greet" [%])]

          (with-redefs [config/load-config-raw (constantly {})]
            (expect (= "project" (invoke "python.environment")))
            (expect (= "auto" (invoke "python.dependency_sync"))))
          (with-redefs [config/load-config-raw (constantly {"python" {"environment" "shared"
                                                                      "dependency_sync" "never"}})]
            (expect (= "shared" (invoke "python.environment")))
            (expect (= "never" (invoke "python.dependency_sync")))
            (expect (= "This Vis config key is not available to the extension SDK."
                       (ex-message (error-of #(invoke "python.tls_strict"))))))
          (with-redefs [config/load-config-raw (constantly {"python" {"environment" "other"}})]
            (expect (= "python.environment must be project or shared"
                       (ex-message (error-of #(invoke "python.environment"))))))))
    (it "gives Babashka tools the same call environment delta and scratch variables as Python"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [_] (vis/hook-env))"))
        (let [entry
              (register!)

              env
              {:session/scratch (str (io/file *package* "scratch"))}

              invoke
              #(worker/invoke! entry % "greet" ["Ada"])]

          (expect (= {} (invoke {})))
          (binding [python-extensions/*call-env*
                    {"PATH" "/test/bin" "UNSET_ME" nil "TMPDIR" "/not-session-scratch"}]
            (expect (= (python-extensions/sdk-call-env env) (invoke env)))
            (expect (= {"PATH" "/test/bin"
                        "UNSET_ME" nil
                        "TMPDIR" (:session/scratch env)
                        "VIS_SESSION_TMPDIR" (:session/scratch env)}
                       (invoke env))))
          (expect (= {} (invoke {})))))
    (it "uses Python Grant validation and read-only jail policy for toolchain paths"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [path] (vis/shell! \"unused\""
                        "  {:read-only [path] :read-write [(vis/workspace-root)]}))"))
        (let [seen
              (atom [])

              entry
              (register!)

              root
              (.getCanonicalPath ^File *package*)

              path
              (str (io/file root "toolchain"))

              declared
              (str (io/file root "declared"))

              env
              {:session-id "read-only-test"
               :workspace/root root
               :jail-policy-fn (constantly {})
               :shell/extension-grants [{:path declared :mode :read :reason "Declared."}]}

              invoke
              #(worker/invoke! entry env "greet" [%])]

          (with-redefs [shell/latest-jail-policy
                        (constantly {})

                        shell/public-shell-dispatch
                        (fn [child-env _]
                          (swap! seen conj ((:jail-policy-fn child-env)))
                          {:success? true
                           :result {"__vis_shell_task__" {"id" "task"
                                                          "token" "test-generation"
                                                          "snapshot" {"id" "shell"
                                                                      "status" "running"}}}})]

            (expect (= "running" (get (invoke path) "status")))
            (expect (str/includes? (ex-message (error-of #(invoke "relative"))) "absolute paths"))
            (expect (str/includes? (ex-message (error-of #(invoke (System/getProperty
                                                                    "user.home"))))
                                   "covers the filesystem root"))
            (expect (= [{:allow-read [declared path] :allow-read-write [root]}] @seen)))))
    (it "attaches file data and bytes to the calling block"
        (let [file
              (io/file *package* "report.txt")

              env
              {:workspace/root (str *package*)}

              attachments
              (atom [])]

          (spit file "File")
          (set-tool!
            #(assoc-in % ["tools" 0 "result"] {"type" "array"})
            (str
              "(ns vis-greeter.core (:require [vis.extension :as vis])) (defn greet [file]"
              " [(vis/attach-file! file)"
              "  (vis/attach-bytes! (.getBytes \"Bytes\" \"UTF-8\") {:filename \"bytes.txt\"})])"))
          (binding [capture/*attachment-sink* attachments]
            (let [result (worker/invoke! (register!) env "greet" [(str file)])]
              (expect (= ["report.txt" "bytes.txt"] (mapv #(get % "filename") result)))
              (expect (= ["RmlsZQ==" "Qnl0ZXM="] (mapv :base64 @attachments)))))))
    (it "loads custom source paths without running the package startup config"
        (let [source (io/file *package* "babashka/src/vis_greeter/core.clj")
              target (io/file *package* "babashka/custom/nested/vis_greeter/core.clj")]
          (io/make-parents target)
          (io/copy source target)
          (io/delete-file source)
          (spit (io/file *package* "bb.edn") "This is not valid Babashka config")
          (spit (io/file *package* "babashka/bb.edn")
                "{:paths [\"custom/nested\"] :init (throw (ex-info \"Do not run init\" {}))}")
          (expect (= "Hello, Ada!" (worker/invoke! (register!) {} "greet" ["Ada"])))
          (spit (io/file *package* "babashka/bb.edn") "{:paths [\"../..\"]}")
          (expect (str/includes? (ex-message (error-of register!)) "leaves its package"))))
    (it "refuses a package with unprepared dependencies"
        (spit (io/file *package* "babashka/bb.edn")
              "{:paths [\"src\"] :deps {example/libs {:local/root \"missing\"}}}")
        (let [e (error-of register!)]
          (expect (= ::worker/registration (:type (ex-data e))))
          (expect (str/includes? (ex-message e) "Prepare the Babashka extension dependencies"))))
    (it "loads a prepared dependency from the JSON marker and rejects an external path"
        (let [dep-root
              (io/file *package* "prepared")

              lib
              (io/file dep-root "extdep.clj")

              marker
              (io/file *package* "classpath.json")]

          (io/make-parents lib)
          (spit lib "(ns extdep) (defn prefix [] \"Greetings\")")
          (spit (io/file *package* "babashka/bb.edn")
                "{:paths [\"src\"] :deps {example/libs {:local/root \"unused\"}}}")
          (set-tool! identity
                     (str "(ns vis-greeter.core (:require [extdep :as dep]))"
                          " (defn greet [name] (str (dep/prefix) \", \" name \"!\"))"))
          (spit marker (wire/json-str [(.getCanonicalPath dep-root)
                                      (.getCanonicalPath (io/file *package* "babashka/src"))]))
          (io/delete-file (io/file *package* "babashka/bb.edn"))
          (expect (= "Greetings, Ada!" (worker/invoke! (register!) {} "greet" ["Ada"])))
          (spit marker (json/write-json-str [(.getCanonicalPath (io/file *package* ".."))]))
          (expect (str/includes? (ex-message (error-of register!)) "leaves its package"))))
    (it "uses live caller identity and the session workspace"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [_] (assoc (vis/caller) :root (vis/workspace-root)))"))
        (let [entry
              (register!)

              id
              (str (random-uuid))

              env
              {:session-id id
               :db-info :fixture
               :turn-state-atom (atom {:turn-position 4})
               :workspace-atom (atom {:root (str *package*)})}]

          (with-redefs [db/db-agent-info (fn [store session]
                                           (when (= [store session] [:fixture id])
                                             {:parent_id "parent"}))]
            (expect (= {"session_id" id "turn" 4 "is_child" true "root" (.getCanonicalPath ^File *package*)}
                       (worker/invoke! entry env "greet" ["Ada"]))))))
    (it "uses a different writable directory in the session scratch for each call"
        (set-tool! identity
                   (str
                     "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                     " (defn greet [_] (let [dir (vis/temp-dir)]"
                     " (assert (= dir (vis/temp-dir))) (spit (str dir \"/file\") \"yes\") dir))"))
        (let [entry
              (register!)

              scratch
              (io/file *package* "scratch")

              _
              (.mkdir scratch)

              env
              {:session/scratch (str scratch)
               :jail-policy-fn (constantly {:session/scratch (str scratch)})}

              paths
              (mapv (fn [_]
                      (io/file (worker/invoke! entry env "greet" ["Ada"])))
                    (range 2))]

          (expect (apply not= paths))
          (expect (every? #(= (.getCanonicalFile scratch) (.getParentFile ^File %)) paths))
          (expect (not-any? #(.exists ^File %) paths))
          (expect (= :vis/unsupported
                     (:type (ex-data (error-of #(worker/invoke! entry {} "greet" ["Ada"]))))))))
    (it "fails closed without a session jail and does not expose raw process services"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [op] (case op"
                        " \"run\" (:out (vis/run-process! [\"unused\"]))"
                        " \"shell\" (:out (vis/shell! \"unused\"))"
                        " (str (resolve (symbol \"vis.extension\" op)))))"))
        (let [entry (register!)]
          (doseq [op ["spawn-process!" "write-stdin!" "read-line" "alive?" "kill!"]]
            (expect (= "" (worker/invoke! entry {} "greet" [op]))))
          (doseq [op ["shell" "run"]]
            (expect (= :vis/unsupported
                       (:type (ex-data (error-of #(worker/invoke! entry {} "greet" [op])))))))))
    (it
      "uses the host jail and owns shell generations across calls until scope close"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {"type" ["object" "boolean" "null"]})
        (str "(ns vis-greeter.core (:require [vis.extension :as vis]))" " (defn greet [op] (case op"
             " \"start\" (vis/shell! \"printf hello; sleep 6\""
             "                      {:shell-id \"owned\" :timeout-secs 0.01"
             "                       :read-write [(vis/workspace-root)]})"
             " \"cancel\" (vis/shell-cancel! \"owned\")"
             " \"attach\" (vis/shell-attach \"owned\")" " \"wait\" (vis/shell-wait \"owned\" 2)"
             " \"short\" (vis/shell! \"printf bye\" {:timeout-secs 2})"
             " \"argv\" (vis/run-process! [\"/bin/echo\" \"argv\"])))"))
      (let [env
            {:session-id (str (random-uuid))
             :workspace/root (str *package*)
             :jail-policy-fn (constantly {:disabled? true})}

            invoke
            #(worker/invoke! %1 env "greet" [%2])

            entry
            (register!)

            other
            (register! {:scope :other})

            seen
            (atom nil)]

        (with-redefs [shell/latest-jail-policy #(do (reset! seen (:session-id %))
                                                    {:disabled? true})]
          (expect (= {"id" "owned" "status" "running" "exit" nil}
                     (select-keys (invoke entry "start") ["id" "exit" "status"])))
          (expect (= (:session-id env) @seen))
          (expect (nil? (invoke other "attach")))
          (expect (false? (invoke other "cancel")))
          (expect (= "running" (get (invoke entry "attach") "status")))
          (expect (true? (invoke entry "cancel")))
          (expect (= "stopped" (get (invoke entry "wait") "status")))
          (expect (= 0 (get (invoke entry "short") "exit")))
          (expect (= "argv" (str/trim (get (invoke entry "argv") "out"))))
          (invoke entry "start")
          (let [capability (get @(:shells entry) [(:session-id env) "owned"])]
            (worker/stop-scope! *pool* :test)
            (expect (= "cancelled"
                       (get (shell/sdk-task-op capability "await" {"timeout_ms" 250}) "state")))))))
    (it "interrupts an unbounded worker call and cancels its jailed shell on Stop"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [mode] (if (= mode \"slow\")"
                        " (let [{:keys [id]} (vis/shell! \"sleep 120\" {:shell-id \"stop-me\"})]"
                        "   (vis/shell-wait id 120) mode) mode))"))
        (let [{:keys [worker shells] :as entry}
              (register!)

              token
              (cancellation/cancellation-token)

              env
              {:session-id (str (random-uuid))
               :workspace/root (str *package*)
               :jail-policy-fn (constantly {:disabled? true})
               :cancel-token token}

              ^Process process
              (:process @worker)

              awaiting
              (promise)

              sdk-op
              shell/sdk-task-op]

          (with-redefs [shell/latest-jail-policy
                        (constantly {:disabled? true})

                        shell/sdk-task-op
                        (fn [cap op opts]
                          (when (= op "await") (deliver awaiting cap))
                          (sdk-op cap op opts))]

            (let [call (future (try (worker/invoke! entry env "greet" ["slow"])
                                    (catch InterruptedException _ :interrupted)))]
              (try (let [cap (deref awaiting 5000 nil)]
                     (expect (some? cap))
                     (cancellation/cancel! token)
                     (expect (= :interrupted (deref call 5000 nil)))
                     (expect (not (.isAlive process)))
                     (expect (empty? @shells))
                     (expect (= "cancelled" (get (sdk-op cap "await" {"timeout_ms" 250}) "state")))
                     (expect (= "next" (worker/invoke! entry {} "greet" ["next"]))))
                   (finally (future-cancel call)))))))
    (it "sends byte arguments as the guest protocol marker"
        (set-tool! identity
                   "(ns vis-greeter.core) (defn greet [audio] (get audio \"__vis_bytes__\"))")
        (expect (= "VkVX" (worker/invoke! (register!) {} "greet" [(.getBytes "VEW" "UTF-8")]))))
    (it
      "uses the canonical gateway client for all six speech operations"
      (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" ["object" "array" "boolean"]})
                 (str
                   "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                   " (defn greet [op]"
                   " (vis/speech! (keyword op) {:text \"say\" :voice \"v\" :engine \"test engine\""
                   "    :seed 5 :timeout 5 :base64 \"VkVX\" :name \"A & B\" :language nil"
                   "    :transcript \"a b\" :voice-id \"a/b\"}))"))
      (let [seen
            (atom {})

            entry
            (register!)

            audio
            (.getBytes "VEW" "UTF-8")

            ok
            (fn [body]
              {:status 200 :body (json/write-json-str body)})

            requests
            (fn [method path opts]
              (swap! seen assoc [method path] opts)
              (cond (str/includes? path "/model?") (ok {"status" "ready"})
                    (str/ends-with? path "/audio") {:status 200 :body audio}
                    (= path "/v1/speech/jobs/s") (ok {"is_done" true})
                    (= path "/v1/voice/jobs/t") (ok {"is_done" true "text" "words"})
                    (str/starts-with? path "/v1/speech?")
                    {:status 202 :body (.getBytes "{\"id\":\"s\"}" "UTF-8")}
                    (str/starts-with? path "/v1/voice?") (ok {"id" "t"})
                    (= :delete method) (ok {"is_forgotten" true})
                    (= :get method) (ok {"voices" [{"id" "v" "is_imported" true}]})
                    :else (ok {"voice" {"id" "v"}})))]

        (with-redefs [gateway-client/request! requests]
          (expect (= [{"id" "v" "is_imported" true}] (worker/invoke! entry {} "greet" ["voices"])))
          (doseq [op ["add-voice" "update-voice"]]
            (expect (= {"id" "v"} (worker/invoke! entry {} "greet" [op]))))
          (expect (true? (worker/invoke! entry {} "greet" ["remove-voice"])))
          (expect (= {"base64" "VkVX"} (worker/invoke! entry {} "greet" ["speak"])))
          (expect (= {"text" "words"} (worker/invoke! entry {} "greet" ["transcribe"]))))
        (let [post-voice
              [:post "/v1/voice?engine=test+engine"]

              post-speech
              [:post "/v1/speech?engine=test+engine"]

              upload
              [:post "/v1/speech/voices?engine=test+engine&name=A+%26+B&text=a+b"]

              patch
              [:patch "/v1/speech/voices/a%2Fb?engine=test+engine"]]

          (doseq [call [post-voice upload]]
            (expect (true? (get-in @seen [call :raw-body?])))
            (expect (Arrays/equals ^bytes audio ^bytes (get-in @seen [call :body]))))
          (expect (= {:text "say" :voice "v" :seed 5} (get-in @seen [post-speech :body])))
          (expect (= {"name" "A & B" "language" nil "text" "a b"} (get-in @seen [patch :body])))
          (expect (every? #(contains? @seen %)
                          [[:delete "/v1/voice/jobs/t"] [:delete "/v1/speech/jobs/s"]])))))
    (it "asks for a confirmation without an input field and applies the timeout"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [prompt]"
                        " (vis/ask! {:prompt prompt :is-confirmation true :timeout-ms 37}))"))
        (let [entry
              (register!)

              env
              {:session-id (str (random-uuid))}

              seen
              (atom nil)]

          (with-redefs [view/request! (fn [request]
                                        (reset! seen request)
                                        {:is-submitted true})]
            (expect (= {"status" "answered" "value" true}
                       (worker/invoke! entry env "greet" ["Go?"])))
            (expect (= {:nodes [{:id "prompt" :type :paragraph :text "Go?"}]
                        :submit-label "Continue"
                        :cancel-label "Stop"
                        :timeout-ms 37}
                       (select-keys @seen [:nodes :submit-label :cancel-label :timeout-ms]))))))
    (it "uses human input and does not publish or return a masked answer"
        (set-tool!
          identity
          (str
            "(ns vis-greeter.core (:require [vis.extension :as vis]))"
            " (defn greet [mode] (let [{:keys [status value]}"
            " (vis/ask! {:prompt \"Enter text\" :title \"Test\" :is-masked (not= mode \"plain\")})]"
            " (cond (= status :cancelled) \"cancelled\" (= mode \"echo\") value"
            "       (= mode \"plain\") value :else (str status \"/\" (count value)))))"))
        (let [entry
              (register!)

              env
              {:session-id (str (random-uuid))}

              event-log
              (atom [])

              opened
              (atom nil)

              fixture-value
              "fixture-answer"]

          (with-redefs [events/publish-channel-event! (fn [_ event]
                                                        (swap! event-log conj event)
                                                        (when (= :view/open (:op event))
                                                          (deliver @opened (:view event)))
                                                        1)]
            (doseq [[mode action expected]
                    [["masked" :submit ":answered/14"] ["masked" :cancel "cancelled"]
                     ["echo" :submit "A masked answer cannot leave the extension."]
                     ["plain" :submit fixture-value]]]
              (reset! opened (promise))
              (let [call (future (try (worker/invoke! entry env "greet" [mode])
                                      (catch clojure.lang.ExceptionInfo e (ex-message e))))]
                (try (let [form (deref @opened 5000 nil)]
                       (expect (= (if (= mode "plain") :plaintext :password)
                                  (get-in form [:nodes 0 :type])))
                       (if (= action :submit)
                         (view/submit! (:id form) {"value" fixture-value})
                         (view/cancel! (:id form)))
                       (expect (= expected (deref call 5000 nil))))
                     (finally (future-cancel call)))))
            (expect (not (str/includes? (pr-str @event-log) fixture-value))))))
    (it "cancels a human-input request when the owner scope stops"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [name] (vis/ask! {:prompt name}) name)"))
        (let [entry
              (register!)

              env
              {:session-id (str (random-uuid))}

              opened
              (promise)

              closed
              (promise)]

          (with-redefs [events/publish-channel-event! (fn [_ event]
                                                        (case (:op event)
                                                          :view/open
                                                          (deliver opened true)

                                                          :view/close
                                                          (deliver closed true)

                                                          nil)
                                                        1)]
            (let [call (future (error-of #(worker/invoke! entry env "greet" ["Ada"])))]
              (try (expect (true? (deref opened 5000 nil)))
                   (worker/stop-scope! *pool* :test)
                   (expect (true? (deref closed 5000 nil)))
                   (expect (= ::worker/closed (:type (ex-data (deref call 5000 nil)))))
                   (finally (future-cancel call)))))))))
