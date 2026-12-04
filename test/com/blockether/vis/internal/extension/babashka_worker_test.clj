(ns com.blockether.vis.internal.extension.babashka-worker-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.channel.events :as events]
            [com.blockether.vis.internal.channel.slash :as slash]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.babashka-declaration :as babashka-declaration]
            [com.blockether.vis.internal.extension.babashka-worker :as worker]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.loop.iteration :as iteration]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.gateway.client :as gateway-client]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Arrays Base64]))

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

(defn- register-fixture!
  [fixture {:keys [json-source?] :as opts}]
  (let [entry (io/file *package* "babashka/extension.bb")
        manifest (io/file *package* "vis-extension.json")
        source (io/file "test/resources/extensions" fixture)]
    (if json-source?
      (do (spit entry (first (str/split (slurp source) #"\n\{:vis/extension" 2)))
          (spit manifest
                (wire/json-str (cond-> (babashka-declaration/read-file! source)
                                 (= fixture "babashka-contributions.bb")
                                 (update-in ["tools" 0] dissoc "handler")))))
      (do (io/delete-file manifest)
          (io/copy source entry)))
    (register! (dissoc opts :json-source?))))

(defn- error-of [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defdescribe
  extension-host-contract
  (it "validates the shared worker fixtures"
      (let [read-json
            #(json/read-json (slurp (io/resource %)))

            {:strs [valid_frames invalid_frames]}
            (read-json "vis-contract/fixtures/extension-host.json")]

        (doseq [{:strs [definition value]} valid_frames]
          (expect (document/valid-json? "extension-host" definition value)))
        (doseq [{:strs [definition value]} invalid_frames]
          (expect (not (document/valid-json? "extension-host" definition value))))))
  (it "specifies the phase and owner for each service without a runtime mapping"
      (let [rows (get (document/schema-document "extension-host") "x-vis-services")]
        (expect (seq rows))
        (doseq [[_ {:strs [payload result phase owner] :as row}] rows]
          (expect (every? #{"payload" "result" "phase" "owner" "description"} (keys row)))
          (expect (contains? #{"host" "extension" "session" "call"} owner))
          (expect (contains? #{"bind" "service" "provider-auth"} phase))
          (expect (str/starts-with? (get payload "$ref") "#/$defs/"))
          (expect (str/starts-with? (get result "$ref") "#/$defs/")))))
  (it
    "maps each service to the installed SDK and host implementation"
    (let [rows
          (get (document/schema-document "extension-host") "x-vis-services")

          {:strs [bind services]}
          (json/read-json (slurp "packages/vis-runtime-babashka/extension-services.json"))

          sdk
          (slurp (io/resource "vis-guest/babashka-extension/sdk.bb"))

          actual
          (into #{} (map second) (re-seq #"\(call! :([a-z-]+)\b" sdk))

          implemented
          (fn [id]
            (try (#'worker/run-service {} {} nil nil (atom []) id nil)
                 true
                 (catch Exception e (not= "Unknown Vis extension service." (ex-message e)))))]

      (expect (= (count services) (count actual)))
      (expect (= (set services) actual))
      (expect (= ["grant"] bind))
      (doseq [id bind]
        (expect (= "bind" (get-in rows [id "phase"]))))
      (doseq [id services]
        (expect (contains? #{"service" "provider-auth"} (get-in rows [id "phase"])))
        (expect (implemented id)))
      (expect (not (implemented "other-service"))))))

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
    (it
      "binds JSON provider callbacks, automations, settings and network filters"
      (let [{:keys [spec] :as entry}
            (register-fixture! "babashka-contributions.bb" {:json-source? true})

            [provider]
            (:ext/providers spec)

            [automation]
            (:ext/automations spec)

            [filter!]
            (:ext/network-filters spec)

            [setting preference]
            (:ext/toggles spec)

            lines
            (atom [])

            root
            (.getCanonicalPath ^File *package*)

            env
            {:workspace/root root :db-info (db/db-create-connection! :memory)}]

        (expect (= :bb_test (:provider/id provider)))
        (expect (= {:token "test-token" :api-style :openai-compatible-responses}
                   ((:provider/get-token-fn provider))))
        (expect (= :ok ((:provider/auth-fn provider) #(swap! lines conj %))))
        (expect (= ["Sign in."] @lines))
        (expect (= (str "Example in " root) ((:run automation) env {"request" "Example"})))
        (expect (= {:allow? true} (filter! {:phase :request :path "/ok"})))
        (expect (= {:allow? false :reason "Blocked response."}
                   (filter! {:phase :response :status 418 :path "/ok"})))
        (expect (false? (:allow? (filter! {:phase :request :path "/fail"}))))
        (extension/with-context {:env env}
          (expect (nil? ((:read-fn setting) root)))
          ((:write-fn setting) root "Saved")
          ((:on-change-fn preference) {:scope "project" :old "Default" :new "Saved"})
          (expect (= "Saved" ((:read-fn setting) root))))
        (expect (= ["Saved" ["project" "Default" "Saved"]]
                   (worker/invoke! entry env "setting_state" [])))))
    (it "hydrates and writes a declared machine setting"
        (let [{:keys [spec]} (register-fixture! "babashka-contributions.bb" nil)
              id "preference"]
          (binding [toggles/*persist-writes* false]
            (try
              (toggles/set-babashka-toggles! nil [spec])
              (toggles/hydrate-from-config! {"toggles" {id "Restored"}})
              (expect (= "Restored" (toggles/value-of id)))
              (expect (= "Changed" (toggles/set-value! id "Changed")))
              (expect (= "Changed" (get (toggles/snapshot) id)))
              (finally (toggles/reset-to-default! id)
                       (toggles/set-babashka-toggles! nil []))))))
    (it "drives real live app actions and releases both session and global views"
        (let [{:keys [spec]}
              (register-fixture! "babashka-contributions.bb" nil)

              sid
              (str (random-uuid))

              env
              {:session-id sid :extensions (atom [spec])}

              [app]
              (extension/session-apps env)]

          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (io/file *package* "views"))}
            (fn []
              (expect (= "review" (:key app)))
              (expect (true? (extension/run-app-hook env "bb-contributions" app)))
              (expect (true? (extension/run-app-hook (assoc env :session-id nil)
                                                     "bb-contributions" (:ext/global-app spec))))
              (let [id (:id (first (view/session-apps sid)))
                    global-id (:id (first (filter #(= "global-review" (:key %)) (view/global-apps))))]
                (try (expect (:is-accepted (view/action! id {:action "activate" :node-id "go"})))
                     (expect (loop [tries 100]
                               (cond (= "done" (get-in (view/app-view sid id) [:nodes 0 :id])) true
                                     (pos? tries) (do (Thread/sleep 20) (recur (dec tries)))
                                     :else false)))
                     (worker/stop-scope! *pool* :test)
                     (expect (:is-reconnectable (view/app-view sid id)))
                     (expect (:is-reconnectable (view/app-view nil global-id)))
                     (finally (view/close-live! id {:reason :completed})
                              (when global-id (view/close-live! global-id {:reason :completed})))))))))
    (it "binds JSON prompt, activation, context and slash handlers and keeps keybinding data"
        (let [{:keys [spec]}
              (register-fixture! "babashka-callbacks.bb" {:json-source? true})

              sid
              (random-uuid)

              env
              {:channel "tui" :session-id sid :extensions (atom [spec])}

              ctx
              {:channel/id :tui :session/id sid}

              dispatch
              #(extension/with-context {:env env} (slash/dispatch env ctx %))]

          (expect ((:ext/activation-fn spec) env))
          (expect (not ((:ext/activation-fn spec) (assoc env :channel "other"))))
          (expect (str/starts-with? ((:ext/leader-prompt-fn spec) env) "Use this workspace: "))
          (expect (nil? (:ext/prompt-fn spec)))
          (expect (= {"sdk_context" {"seen_session" (str sid)}}
                     (extension/ctx-contributions env [spec])))
          (expect (true? (:slash/saveable? (first (:ext/slash-commands spec)))))
          (with-redefs [extension/registered-extensions (constantly [spec])]
            (let [[binding] (extension/keybindings)]
              (expect (= "Extensions" (:group binding)))
              (expect (= {:slash/status :ok
                          :slash/title "Hello, Ada!"
                          :slash/data {"raw" "/bbsdk-greet Ada" "channel" "tui"}}
                         (:result (dispatch (:command binding)))))))
          (expect (= :run-failed (:reason (dispatch "/bbsdk-greet fail"))))))
    (it
      "runs guards, asynchronous observers and lifecycle hooks through the engine"
      (let [{:keys [spec] :as entry}
            (register-fixture! "babashka-callbacks.bb" nil)

            env
            {:extensions (atom [spec]) :session-id (random-uuid)}

            invoke
            #(extension/invoke-operation :py3
                                         env
                                         (fn [_]
                                           (extension/success
                                             {:result (callbacks/call-env env)}))
                                         [%])

            last-run
            #(worker/invoke! entry env "last_run" [])]

        (expect (= "Invalid syntax." (get-in (invoke "block") [:error :message])))
        (expect (:success? (invoke "error")))
        (expect (= {"VIS_SYNTAX_CHECKED" "yes"} (:result (invoke "allow"))))
        (let [event (loop [left 100]
                      (let [event (last-run)]
                        (if (or (zero? left) (= ["allow"] (get event "args")))
                          event
                          (do (Thread/sleep 20) (recur (dec left))))))]
          (expect (= "py3" (get event "op")))
          (expect (= {"VIS_SYNTAX_CHECKED" "yes"} (get event "result")))
          (expect (= (str (:session-id env)) (get event "session_id")))
          (expect (string? (get event "call_id")))
          (expect (number? (get event "ended_at"))))
        (expect (re-find #"Add the requested result"
                         (iteration/final-answer-gate-error env 1 [] {:answer "missing"} [spec])))
        (expect (nil? (iteration/final-answer-gate-error env 1 [] {:answer "done"} [spec])))
        (expect (= {"X-Vis-Test" "test"}
                   (extension/session-provider-kickoff-llm-headers env [spec] {:id "test"})))
        (let [gate #(extension/run-gate-hooks :fs/access env {:operation :read :path %})]
          (expect (nil? (gate "/allowed")))
          (expect (= "Path is blocked." (:reason (gate "/blocked"))))
          (expect (str/includes? (:reason (gate "/broken")) "boundary fails closed")))))
    (it "bounds a worker callback and starts a fresh worker on the next call"
        (let [{:keys [spec worker]}
              (register-fixture! "babashka-callbacks.bb" {:timeout-ms 300})

              env
              {:channel "tui" :session-id (random-uuid) :extensions (atom [spec])}

              ctx
              {:channel/id :tui :session/id (:session-id env)}

              old
              @worker]

          (expect (= :run-failed (:reason (slash/dispatch env ctx "/bbsdk-greet slow"))))
          (expect (nil? @worker))
          (expect (= "Hello, Ada!"
                     (get-in (slash/dispatch env ctx "/bbsdk-greet Ada") [:result :slash/title])))
          (expect (not (identical? old @worker)))))
    (it "loads a prepared package through the installer current link"
        (let [store
              (io/file *package* "extensions")

              current
              (io/file store ".runtimes/babashka/vis-greeter/current")]

          ;; Babashka reports no source paths if :paths is absent.
          (spit (io/file *package* "babashka/bb.edn") "{}")
          (with-redefs-fn {#'runtime/descriptors (constantly [{:id "babashka" :available true}])
                           #'install/babashka-executable! (constantly @binary)
                           #'python-extensions/install-package!
                           (fn [& _]
                             (throw (AssertionError. "Unexpected Python call")))}
            (fn []
              (with-bindings {#'install/*child-path* ""}
                (install/install! {:source (str *package*)
                                   :directory store
                                   :scope :project
                                   :runtime "babashka"
                                   :trust true}))))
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
        (expect (not (.exists (io/file current "vis-extension.json"))))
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
    (it "refuses a loaded terminal declaration that changed its metadata or holds a macro"
        (let [source
              (slurp "test/resources/extensions/babashka-v2/babashka/extension.bb")

              entry
              (io/file *package* "babashka/extension.bb")

              changed-doc
              (str/replace source "{:vis/extension"
                           "(alter-meta! #'greeting assoc :doc \"Changed at load.\")\n{:vis/extension")

              macro-source
              (-> source
                  (str/replace "(defn- greeting" "(defmacro greeting")
                  (str/replace ":fn #'greeting" ":fn #'greeting :doc \"Return a greeting.\""))]

          (io/delete-file (io/file *package* "vis-extension.json"))
          (doseq [[script message] [[changed-doc "does not match"]
                                    [macro-source "non-macro function"]]]
            (spit entry script)
            (let [e (error-of register!)]
              (expect (= ::worker/registration (:type (ex-data e))))
              (expect (str/includes? (ex-message e) message) (ex-message e))
              (expect (empty? @*pool*))))))
    (it "reports an invalid handler by name before it registers a JSON declaration"
        (let [manifest (io/file *package* "vis-extension.json")
              entry (io/file *package* "babashka/extension.bb")
              contract (json/read-json (slurp "apps/vis-docs/examples/vis-greeter/vis-extension.json"))]
          (doseq [[handler code] [["missing" ""]
                                  ["greet" "(defmacro greet [_] nil)"]
                                  ["greet" "(def greet 1)"]
                                  ["identity" ""]
                                  ["greet" "(require '[vis-greeter.core])"]]]
            (spit manifest (wire/json-str (assoc-in contract ["tools" 0 "handler"] handler)))
            (spit entry (str (when-not (str/starts-with? code "(require") "(ns vis-greeter.core) ")
                             code))
            (let [e (error-of register!)]
              (expect (= ::worker/registration (:type (ex-data e))))
              (expect (str/includes? (ex-message e) (str "Cannot bind handler vis-greeter.core/" handler)))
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
    (it "checks a result against the definitions in its package"
        (let [fixture (json/read-json (slurp (io/resource "vis-contract/fixtures/extension-definitions.json")))]
          (set-tool! #(-> %
                          (assoc "$defs" (get fixture "$defs"))
                          (assoc-in ["tools" 0 "result"] (get-in fixture ["tools" 0 "result"])))
                     (str "(ns vis-greeter.core) (defn greet [name]"
                          " {:user_name name :next {:user_name (if (= name \"Ada\") name 42)}})"))
          (let [entry (register!)]
            (expect (= {"user_name" "Ada" "next" {"user_name" "Ada"}}
                       (worker/invoke! entry {} "greet" ["Ada"])))
            (let [e (error-of #(worker/invoke! entry {} "greet" ["Bob"]))]
              (expect (= ::worker/invalid-result (:type (ex-data e))))))))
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
             [{"name" "language" "type" "string" "required" true "keyword_only" true}
              {"name" "run_count" "type" "integer" "required" false "keyword_only" true
               "default" 2 "aliases" ["runs"]}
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
    (it
      "resolves project and session values like the Python setting door"
      (let [id
            "bb_project_setting_fixture"

            root
            (.getCanonicalPath ^File *package*)

            default
            "declared"

            setting
            {"id" id
             "label" "Project setting"
             "type" "string"
             "default" default
             "scopes" ["project" "session"]}

            env
            {:workspace/root root :config/toggles (atom {})}]

        (set-tool! #(assoc % "settings" [setting])
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [_] (vis/setting :"
                        id
                        "))"))
        (spit (io/file root "vis.yml") (str "toggles:\n  " id ": project\n"))
        (toggles/set-project-toggles! root
                                      #{'vis-greeter}
                                      [(assoc (wire/->engine setting)
                                         :type :string
                                         :owner 'vis-greeter)])
        (try (let [entry
                   (register!)

                   python
                   (get (python-extensions/host-doors nil "vis-greeter" env)
                        "__vis_host_setting__")]

               (doseq [[overrides expected] [[{} "project"] [{id "session"} "session"]]]
                 (reset! (:config/toggles env) overrides)
                 (expect (= expected (extension/with-context {:env env} (python id default))))
                 (expect (= expected (worker/invoke! entry env "greet" ["Ada"])))))
             (finally (toggles/set-project-toggles! root #{} [])))))
    (it
      "uses the registration root when a call has no workspace"
      (let [id
            "bb_registration_setting_fixture"

            root
            (.getCanonicalPath ^File *package*)

            default
            "declared"

            setting
            {"id" id
             "label" "Registration setting"
             "type" "string"
             "default" default
             "scopes" ["project"]}]

        (set-tool! #(assoc % "settings" [setting])
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [_] (vis/setting :"
                        id
                        "))"))
        (let [entry
              (register!)

              python
              (get (python-extensions/host-doors nil "vis-greeter" {}) "__vis_host_setting__")]

          (spit (io/file root "vis.yml") (str "toggles:\n  " id ": project\n"))
          (toggles/set-project-toggles! root
                                        #{'vis-greeter}
                                        [(assoc (wire/->engine setting)
                                           :type :string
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
          (binding [callbacks/*call-env*
                    {"PATH" "/test/bin" "UNSET_ME" nil "TMPDIR" "/not-session-scratch"}]
            (expect (= (callbacks/call-env env) (invoke env)))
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
    (it
      "gives the jailed shell the declared read and write grant modes"
      (let [root
            (.getCanonicalPath ^File *package*)

            read-path
            (str (io/file root "reader"))

            write-path
            (str (io/file root "writer"))

            seen
            (atom nil)]

        (let [source (io/file *package* "babashka/extension.bb")]
          (spit source
                (str "(ns fixture.core (:require [vis.extension :as vis]))\n"
                     "(defn- greet [command] (vis/shell! command))\n"
                     "{:vis/extension {:name \"vis-fixture\" :version \"1\" :category :tools"
                     " :description \"Test declared grants.\" :grants "
                     (pr-str [{:path read-path :mode :read :reason "Read the toolchain."}
                              {:path write-path :mode :read-write :reason "Write the cache."}])
                     " :tools [{:id :greet :fn #'greet :doc \"Start the shell.\""
                     " :parameters [{:name :command :type :string :required true}]"
                     " :result {:type :object}}]}}"))
          (io/delete-file (io/file *package* "vis-extension.json")))
        (with-redefs [shell/latest-jail-policy
                      (constantly {})

                      shell/public-shell-dispatch
                      (fn [env _]
                        (reset! seen ((:jail-policy-fn env)))
                        {:success? true
                         :result {"__vis_shell_task__" {"id" "task"
                                                        "token" "test-generation"
                                                        "snapshot" {"id" "shell"
                                                                    "status" "running"}}}})]

          (expect (= "running"
                     (get (worker/invoke! (register!)
                                          {:jail-policy-fn (constantly {}) :session-id "grant-test"}
                                          "greet"
                                          ["unused"])
                          "status")))
          (expect (= {:allow-read [read-path] :allow-read-write [write-path]} @seen)))))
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
        (let [source
              (io/file *package* "babashka/src/vis_greeter/core.clj")

              target
              (io/file *package* "babashka/custom/nested/vis_greeter/core.clj")]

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
          (spit marker
                (wire/json-str [(.getCanonicalPath dep-root)
                                (.getCanonicalPath (io/file *package* "babashka/src"))]))
          (io/delete-file (io/file *package* "babashka/bb.edn"))
          (expect (= "Greetings, Ada!" (worker/invoke! (register!) {} "greet" ["Ada"])))
          (spit marker (json/write-json-str [(.getCanonicalPath (io/file *package* ".."))]))
          (expect (str/includes? (ex-message (error-of register!)) "leaves its package"))))
    (it
      "uses live caller identity and the session workspace"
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
          (expect
            (= {"session_id" id "turn" 4 "is_child" true "root" (.getCanonicalPath ^File *package*)}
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
    (it "lists an owned shell, sends input, and reads its finished log by offset"
        (set-tool!
          #(assoc-in % ["tools" 0 "result"] {"type" ["object" "array"]})
          (str
            "(ns vis-greeter.core (:require [vis.extension :as vis]))"
            " (defn greet [op]" "   (case op"
            "     \"start\" (vis/shell! \"IFS= read -r line; printf 'answer: %s\\n' \\\"$line\\\"\""
            "                           {:shell-id \"interactive\" :stdin \"tty\"})"
            "     \"list\" (mapv :id (vis/shell-list))"
            "     \"send\" (vis/shell-send! \"interactive\" \"Ada\\n\")"
            "     \"wait\" (vis/shell-wait \"interactive\" 5)"
            "     \"logs\" (vis/shell-logs \"interactive\" {:offset 0 :lines 10})))"))
        (let [entry
              (register!)

              other
              (register! {:scope :other})

              env
              {:session-id (str (random-uuid))
               :workspace/root (str *package*)
               :jail-policy-fn (constantly {:disabled? true})}

              call
              #(worker/invoke! %1 env "greet" [%2])]

          (with-redefs [shell/latest-jail-policy (constantly {:disabled? true})]
            (expect (= "interactive" (get (call entry "start") "id")))
            (expect (= ["interactive"] (call entry "list")))
            (expect (= [] (call other "list")))
            (expect (str/includes? (ex-message (error-of #(call other "logs"))) "does not own"))
            (expect (= "send" (get (call entry "send") "stage")))
            (expect (= 0 (get (call entry "wait") "exit")))
            (expect (str/includes? (get (call entry "logs") "out") "answer: Ada")))))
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
    (it "stores JSON state by extension name across worker replacement"
        (set-tool!
          #(assoc-in % ["tools" 0 "result"] {"type" "object"})
          (str
            "(ns vis-greeter.core (:require [vis.extension :as vis]))"
            " (defn greet [op]" "   (case op"
            "     \"put\" (do (vis/state-set! :visited false) (vis/state-update! {:count 2})"
            "                {:keys (vis/state-keys) :items (vis/state-items)})"
            "     \"read\" {:count (vis/state-get :count) :visited (vis/state-get :visited true)}"
            "     \"remove\" (let [n (vis/state-pop! :count)] (vis/state-delete! :visited)"
            "                   (vis/state-set! :extra 3) (vis/state-clear!)"
            "                   {:count n :keys (vis/state-keys)})))"))
        (let [env {:db-info (db/db-create-connection! :memory)}]
          (expect (= {"keys" ["count" "visited"] "items" [["count" 2] ["visited" false]]}
                     (worker/invoke! (register!) env "greet" ["put"])))
          (extension/with-context {:env env}
                                  (let [doors (python-extensions/host-doors nil "vis-greeter" nil)]
                                    (expect (= 2 ((get doors "__vis_host_state_get__") "count")))))
          (worker/stop-scope! *pool* :test)
          (let [entry (register!)]
            (expect (= {"count" 2 "visited" false} (worker/invoke! entry env "greet" ["read"])))
            (expect (= {"count" 2 "keys" []} (worker/invoke! entry env "greet" ["remove"]))))))
    (it "dispatches active tools, including nested calls into the same worker"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [name] (case name" "   \"Ada\" name"
                        "   \"recurse\" (vis/call-tool! \"greeter/greet\" [\"recurse\"])"
                        "   (str \"Nested: \" (vis/call-tool! name [\"Ada\"]))))"))
        (let [entry
              (register!)

              _
              (set-tool! #(assoc %
                            "name" "vis-helper"
                            "alias" "local")
                         "(ns vis-greeter.core) (defn greet [name] (str \"Hello, \" name))")

              local
              (:spec (register! {:scope :other}))

              env
              {:extensions (atom [local (:spec entry)])
               :active-extensions (atom [local (:spec entry)])}

              invoke
              #(worker/invoke! entry env "greet" [%])]

          (expect (= "Nested: Hello, Ada" (invoke "local/greet")))
          (expect (str/includes? (ex-message (error-of #(invoke "local/absent"))) "no active tool"))
          (expect (str/includes? (ex-message (error-of #(invoke "recurse"))) "call depth limit"))
          (expect (= "Nested: Ada" (invoke "greeter/greet")))))
    (it
      "publishes directly into the active Activity and reads provider and detached context"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {"type" "object"})
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis]))" " (defn greet [name]"
          "   {:published (vis/publish-activity! {:headline name :summary \"Working\" :content []})"
          "    :provider (vis/calling-provider) :detached (vis/detached?)})"))
      (let [entry
            (register!)

            updates
            (atom [])

            env
            {}]

        (expect (= {"published" false "provider" nil "detached" false}
                   (worker/invoke! entry env "greet" ["Ada"])))
        (binding [extension/*activity-content-sink*
                  #(swap! updates conj %)

                  extension/*tool-call-provider*
                  "fixture-provider"

                  task/*task*
                  ["session" "task"]]

          (with-redefs [task/state (fn [sid id]
                                     (expect (= ["session" "task"] [sid id]))
                                     {:detached true})]
            (expect (= {"published" true "provider" "fixture-provider" "detached" true}
                       (worker/invoke! entry env "greet" ["Ada"])))))
        (expect (= [{"headline" "Ada" "summary" "Working" "content" []}] @updates))))
    (it "delivers bus signals to a pollable stream and closes streams when the worker stops"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (def current (atom nil))"
                        " (defn greet [op] (case op"
                        "   \"open\" (reset! current (vis/bus-subscribe! \"greeter.#\"))"
                        "   \"send\" (vis/bus-publish! \"greeter.message\" {\"key_name\" 42})"
                        "   \"poll\" (vis/bus-poll! @current 1000)"
                        "   \"close\" (vis/bus-close! @current)"
                        "   \"reserved\" (vis/bus-publish! \"vis.blocked\" nil)))"))
        (let [entry
              (register!)

              env
              {:session-id (str (random-uuid))}

              invoke
              #(worker/invoke! entry env "greet" [%])

              handle
              (invoke "open")]

          (expect (bus/open? handle))
          (expect (= 1 (invoke "send")))
          (expect (= {"topic" "greeter.message" "data" {"key_name" 42} "scope" "session"}
                     (select-keys (invoke "poll") ["topic" "data" "scope"])))
          (expect (str/includes?
                    (ex-message (error-of
                                  #(worker/invoke! entry {:session-id "other"} "greet" ["poll"])))
                    "does not own"))
          (expect (str/includes? (ex-message (error-of #(invoke "reserved"))) "only Vis publishes"))
          (expect (true? (invoke "close")))
          (expect (not (bus/open? handle)))
          (let [next (invoke "open")]
            (worker/stop-scope! *pool* :test)
            (expect (not (bus/open? next))))))
    (it
      "starts, polls and cancels input handles only in the owning session"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {})
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis]))" " (def current (atom nil))"
          " (defn greet [op] (case op" "   (\"open\" \"fixed\")"
          "   (reset! current (vis/start-input! {:title \"Question\" :nodes [{:id \"name\" :type :plaintext}]"
          "                                     :is-cancellable (= op \"open\") :timeout-ms 0}))"
          "   \"poll\" (vis/poll-input! @current)" "   \"cancel\" (vis/cancel-input! @current)))"))
      (let [entry
            (register!)

            env
            {:session-id (str (random-uuid))}

            invoke
            #(worker/invoke! entry env "greet" [%])

            seen
            (atom [])]

        (with-redefs [events/publish-channel-event! (fn [_ event]
                                                      (swap! seen conj (:op event))
                                                      1)]
          (let [id (invoke "open")]
            (expect (some? (view/pending-request id)))
            (expect (nil? (invoke "poll")))
            (expect (str/includes?
                      (ex-message
                        (error-of #(worker/invoke! entry {:session-id "other"} "greet" ["cancel"])))
                      "does not own"))
            (expect (true? (invoke "cancel")))
            (expect (= {"is_submitted" false "reason" "cancelled" "request_id" id "values" {}}
                       (invoke "poll")))
            (expect (nil? (view/pending-request id))))
          (let [fixed (invoke "fixed")]
            (expect (false? (invoke "cancel")))
            (expect (some? (view/pending-request fixed)))
            (worker/stop-scope! *pool* :test)
            (expect (nil? (view/pending-request fixed)))
            (expect (= [:view/open :view/close :view/open :view/close]
                       (map first (partition-by identity @seen))))))))
    (it
      "uses the Python SDK gateway permissions and model catalog route"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {})
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis]))"
          " (defn greet [op] (case op"
          "   \"models\" (mapv :name (vis/list-models! {:provider \"fixture\" :is-available true}))"
          "   \"models-denied\" (:status (vis/gateway-request! :get \"/v1/providers/fixture/limits\"))"
          "   \"turn\" (let [{:keys [status content]}"
          "           (vis/gateway-request! :post \"/v1/sessions/owned/turns\" {:body {:request \"Hello\"}})]"
          "           [status (String. ^bytes content \"UTF-8\")])"
          "   \"foreign\" (:status (vis/gateway-request! :post \"/v1/sessions/foreign/turns\"))"
          "   \"other\" (:status (vis/gateway-request! :get \"/not-an-sdk-route\"))))"))
      (let [entry
            (register!)

            calls
            (atom [])

            model
            {:provider "fixture"
             :name "ready"
             :label "Ready"
             :pricing nil
             :billing "local"
             :is-reasoning false
             :reasoning-options []
             :is-tool-call false
             :is-image-input false
             :modalities {:input ["text"] :output ["text"]}
             :is-available true
             :is-default false
             :limits {:provider-id "fixture"
                      :status "unsupported"
                      :fetched-at-ms 0
                      :static {}
                      :dynamic {:limits []}}}

            env
            {:session-id "owned"
             :db-info :fixture-db
             :host-exchange (fn [_ method path frame _]
                              (swap! calls conj [method path (get frame "body")])
                              (let [models [(assoc model
                                              :name "off"
                                              :is-available false) model
                                            (assoc model
                                              :name "other"
                                              :provider "other")]]
                                {:status (if (= :post method) 201 200)
                                 :headers {"content-type" "application/json"}
                                 :content (.encodeToString (Base64/getEncoder)
                                                           (.getBytes ^String
                                                                      (if (= :post method)
                                                                        "{\"id\":\"turn\"}"
                                                                        (wire/json-str {:models
                                                                                        models}))
                                                                      "UTF-8"))}))}

            invoke
            #(worker/invoke! entry env "greet" [%])]

        (with-redefs [db/db-agent-info
                      (constantly nil)

                      db/db-get-session
                      (constantly nil)]

          (expect (= ["ready"] (invoke "models")))
          (expect (= [201 "{\"id\":\"turn\"}"] (invoke "turn")))
          (doseq [op ["models-denied" "foreign" "other"]]
            (expect (= 403 (invoke op))))
          (expect (= [[:get "/v1/models" nil] [:post "/v1/sessions/:sid/turns" {"request" "Hello"}]]
                     @calls)))))
    (it
      "polls synthesis and transcription through the SDK gateway path"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {})
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis]))" " (defn greet [op] (case op"
          "   \"speech\" (mapv :phase (vis/speech-events \"s\"))"
          "   \"transcribe\" (mapv :phase (vis/transcription-events \"t\"))"
          "   \"model\" (vis/speech-model! {:engine \"fixture engine\" :prepare true})"
          "   \"sample\" (String. ^bytes (vis/voice-sample! \"v/1\" \"fixture engine\") \"UTF-8\")))"))
      (let [entry
            (register!)

            counts
            (atom {})

            env
            {:session-id "owned"
             :host-exchange
             (fn [_ method path frame _]
               (let [n
                     (get (swap! counts update path (fnil inc 0)) path)

                     actual
                     (get frame "route")

                     body
                     (case path
                       "/v1/speech/model"
                       (do (expect (= [:post "engine=fixture+engine"] [method (get frame "query")]))
                           (wire/json-str {:engine "fixture engine" :status "downloading"}))

                       "/v1/speech/voices/:voice-id/sample"
                       (do (expect (= "/v1/speech/voices/v%2F1/sample" actual)) "wave")

                       (wire/json-str {:id (last (str/split actual #"/"))
                                       :phase (if (= n 3) "done" "running")
                                       :is-done (= n 3)}))]

                 {:status 200
                  :headers {}
                  :content (.encodeToString (Base64/getEncoder)
                                            (.getBytes ^String body "UTF-8"))}))}

            invoke
            #(worker/invoke! entry env "greet" [%])]

        (expect (= ["running" "done"] (invoke "speech")))
        (expect (= ["running" "done"] (invoke "transcribe")))
        (expect (= {"engine" "fixture engine" "status" "downloading"} (invoke "model")))
        (expect (= "wave" (invoke "sample")))
        (expect (= 3 (get @counts "/v1/speech/jobs/:job-id")))
        (expect (= 3 (get @counts "/v1/voice/jobs/:job-id")))))
    (it "publishes a typed attachment then reads and lists it in the same call"
        (set-tool!
          #(assoc-in % ["tools" 0 "result"] {"type" "object"})
          (str "(ns vis-greeter.core (:require [vis.extension :as vis]))" " (defn greet [text]"
               "  (let [row (vis/publish-attachment! (.getBytes text \"UTF-8\")"
               "                                  {:filename \"note.txt\" :audience :user})"
               "        id (:id row)]"
               "    {:matches (= row (dissoc (vis/get-attachment id) :position))"
               "     :text (String. (vis/read-attachment id) \"UTF-8\")"
               "     :names (mapv :filename (vis/list-attachments \"note.txt\")) :audience (:audience row)}))"))
        (binding [capture/*attachment-sink* (atom [])]
          (expect
            (= {"matches" true "text" "Ada" "names" ["note.txt"] "audience" "user"}
               (worker/invoke! (register!) {:workspace/root (str *package*)} "greet" ["Ada"])))))
    (it "shows an image that was published for the user"
        (set-tool!
          #(assoc-in % ["tools" 0 "result"] {"type" "object"})
          (str
            "(ns vis-greeter.core (:require [vis.extension :as vis]))"
            " (defn greet [base64]" "   (let [data (.decode (java.util.Base64/getDecoder) base64)"
            "         row (vis/publish-attachment! data {:filename \"pixel.png\" :audience :user})]"
            "     (vis/show-attachment! (:id row))))"))
        (let [inspections
              (atom [])

              png
              (str "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8"
                   "/x8AAwMCAO+jf2kAAAAASUVORK5CYII=")]

          (binding [capture/*attachment-sink*
                    (atom [])

                    capture/*attachment-reinspection-sink*
                    inspections]

            (let [row (worker/invoke! (register!) {} "greet" [png])]
              (expect (= "pixel.png" (get row "filename")))
              (expect (= "image/png" (get row "media_type")))
              (expect (= (get row "id") (str (:id (first @inspections)))))))))
    (it "uploads typed attachment bytes only to the caller's session"
        (set-tool!
          #(assoc-in % ["tools" 0 "result"] {"type" "object"})
          (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
               " (defn greet [text] (vis/upload-attachment! (.getBytes text \"UTF-8\")"
               "                         {:filename \"a b.txt\" :media-type \"text/plain\"}))"))
        (let [sid
              (random-uuid)

              seen
              (atom nil)]

          (with-redefs [gateway-client/request!
                        (fn [method path opts]
                          (reset! seen [method path
                                        (assoc opts :body (String. ^bytes (:body opts) "UTF-8"))])
                          {:status 201 :body "{\"upload_id\":\"upload\",\"size\":3}"})]
            (expect (= {"upload_id" "upload" "size" 3}
                       (worker/invoke! (register!) {:session-id sid} "greet" ["Ada"])))
            (expect
              (= [:post
                  (str "/v1/sessions/" sid "/attachments?filename=a+b.txt&media_type=text%2Fplain")
                  {:body "Ada" :as :string :raw-body? true}]
                 @seen)))))
    (it "reads workspace listings and the project root through the host"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str
                     "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                     " (defn greet [_] {:root (vis/project-root) :files (vis/workspace-files)} )"))
        (let [root (.getCanonicalPath ^File *package*)]
          (with-redefs [workspace/workspace-files (fn [root]
                                                    [(str root "/README.md")])]
            (expect (= {"root" root "files" [(str root "/README.md")]}
                       (worker/invoke! (register!) {:workspace/root root} "greet" ["unused"]))))))
    (it "refuses unknown and malformed service requests without restarting Babashka"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [op] (vis/*host-call* (keyword op) (when (= op \"log\") [\"info\" \"Hi\"])))"))
        (let [entry
              (register!)

              process
              @(:worker entry)

              invoke
              #(worker/invoke! entry {} "greet" [%])]

          (doseq [op ["other" "log" "grant"]]
            (expect (= "Unknown Vis extension service." (ex-message (error-of #(invoke op))))))
          (expect (= "Invalid payload for Vis extension service state-set."
                     (ex-message (error-of #(invoke "state-set")))))
          (expect (identical? process @(:worker entry)))))
    (it
      "reopens and forgets a vault handle and replaces a private file"
      (set-tool!
        #(assoc-in % ["tools" 0 "result"] {"type" "object"})
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis]))"
          " (defn greet [path]"
          "   (let [answer (vis/ask-form! {:title \"Input\" :nodes [{:id \"pin\" :type :password}]})"
          "         handle (get-in answer [:values \"pin\"])"
          "         value (vis/reveal-secret handle)]"
          "     (vis/write-secret-file! path value)"
          "     {:forgot (vis/forget-secret! handle) :gone (nil? (vis/reveal-secret handle))} ))"))
      (let [entry
            (register!)

            env
            {:session-id (str (random-uuid))}

            opened
            (promise)

            target
            (io/file *package* "private" "answer.txt")]

        (with-redefs [events/publish-channel-event! (fn [_ event]
                                                      (when (= :view/open (:op event))
                                                        (deliver opened (:view event)))
                                                      1)]
          (let [call (future (worker/invoke! entry env "greet" [(str target)]))]
            (try (let [form (deref opened 5000 nil)]
                   (expect (= :password (get-in form [:nodes 0 :type])))
                   (view/submit! (:id form) {"pin" "fixture-answer"})
                   (expect (= {"forgot" true "gone" true} (deref call 5000 nil)))
                   (expect (= "fixture-answer" (slurp target)))
                   (expect (= "rw-------"
                              (java.nio.file.attribute.PosixFilePermissions/toString
                                (Files/getPosixFilePermissions (.toPath target)
                                                               (make-array java.nio.file.LinkOption
                                                                           0))))))
                 (finally (future-cancel call)))))))
    (it "uses the shared structured input service with opaque masked values"
        (set-tool! #(assoc-in % ["tools" 0 "result"] {"type" "object"})
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [title]"
                        "   (vis/ask-form! {:title title :nodes"
                        "     [{:id \"name\" :type :plaintext} {:id \"pin\" :type :password}]}))"))
        (let [sid
              (random-uuid)

              seen
              (atom nil)]

          (with-redefs [view/request! (fn [req]
                                        (reset! seen req)
                                        {:is-submitted true
                                         :request-id "request"
                                         :reason "submitted"
                                         :values {"name" "Ada" "pin" "vis-secret:fixture"}})]
            (expect (= {"is_submitted" true
                        "reason" "submitted"
                        "request_id" "request"
                        "values" {"name" "Ada" "pin" "vis-secret:fixture"}}
                       (worker/invoke! (register!) {:session-id sid} "greet" ["Details"])))
            (expect (= (str sid) (:session-id @seen)))
            (expect (= ["plaintext" "password"] (mapv :type (:nodes @seen)))))))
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
