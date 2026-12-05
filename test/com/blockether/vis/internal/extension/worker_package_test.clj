(ns com.blockether.vis.internal.extension.worker-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.bus :as bus]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.gateway.stdio :as stdio]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as sessions]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process-package-test :as fixture]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.policy :as security]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File IOException]
           [java.net InetAddress ServerSocket]
           [java.nio.file Files Path]))

(set! *warn-on-reflection* true)

(def ^:private runtime-id "python")

(defn- stage-runtime!
  [store]
  (let [manifest
        (wire/parse-json (slurp (io/resource "vis-session-package/vis-runtime.json")))

        root
        (io/file store runtime-id (get manifest "version"))]

    (if-let [bundled (System/getenv "VIS_TEST_BUNDLED_RUNTIME")]
      (packages/register! bundled)
      (do (fs/create-dirs root)
          (fixture/stage! root)
          (spit (io/file root "vis-runtime.json") (wire/json-str (assoc manifest "id" runtime-id)))
          (packages/discover! store)))))

(defn with-sdk-view-package
  "Run `f` with a pool and a function that starts the installed SDK test package."
  [environment f]
  (when-not (fs/windows?)
    (let [root
          (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-view-"})))

          pool
          (worker/pool)]

      (try (binding [packages/*registry* (atom {})]
             (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                   "receipts")))]
               (stage-runtime! (io/file root "runtimes"))
               (let [source (.getParentFile (runtime-fixture/source-file
                                              runtime-id
                                              "test/fixtures/sdk-view/vis-extension.json"))
                     row (install/install! {:source (str source)
                                            :directory (io/file root "extensions")
                                            :scope :project
                                            :runtime runtime-id
                                            :trust true})
                     start! #(worker/register! pool
                                               {:scope :sdk-view
                                                :package-root (get row "path")
                                                :environment environment
                                                :runtime-id runtime-id
                                                :state-dir (io/file root "state")
                                                :approved-install? true})]

                 (f pool start!))))
           (finally (worker/close! pool) (fs/delete-tree root))))))

(defn- stage-extension!
  [root]
  (fs/create-dirs root)
  (doseq [name ["vis-extension.json" "greeter.py"]]
    (io/copy (io/file "test/resources/fixtures/runtime/package-greeter" name) (io/file root name)))
  (let [file (io/file root "vis-extension.json")]
    (spit file
          (wire/json-str (assoc (wire/parse-json (slurp file))
                           "implementations" {runtime-id "greeter.py"}))))
  root)

(defn- install!
  [root id source version]
  (let [destination
        (io/file root "extensions")

        pointer
        (.toPath (io/file destination ".runtimes" id "package-greeter" "current"))

        seen
        (atom [])

        prior
        (when (Files/isSymbolicLink pointer) (str (Files/readSymbolicLink pointer)))

        tool!
        packages/tool!

        result
        (with-redefs [packages/tool! (fn [id op data options]
                                       (expect (= prior
                                                  (when (Files/isSymbolicLink pointer)
                                                    (str (Files/readSymbolicLink pointer)))))
                                       (swap! seen conj op)
                                       (tool! id op data options))]
          (install/install!
            {:source (str source) :directory destination :scope :project :runtime id :trust true}))]

    (expect (= [:inspect :files :prepare] @seen))
    (expect (= version (str (Files/readSymbolicLink pointer))))
    (expect (true? (get (install/approved-install id (first (install/installed id destination)))
                        "trust")))
    result))

(declare copy-program!)

(defdescribe
  extension-worker-package
  (it
    "calls an approved program from a confined extension and reaps the worker"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-runtime-"})))

            pool
            (worker/pool)

            env
            {:runtime-id runtime-id}]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                  "receipts")))]
              (stage-runtime! (io/file root "runtimes"))
              (let [package (stage-extension! (io/file root "source"))
                    manifest (io/file package "vis-extension.json")
                    program (io/file root "bin/echo")
                    _ (io/make-parents program)
                    _ (copy-program! "/bin/echo" program)
                    _ (spit manifest (wire/json-str (assoc (wire/parse-json (slurp manifest))
                                                      "executables" [{"name" "echo" "reason" "Print a label."}])))
                    installed (with-redefs [approval/host-path (constantly (str (.getParentFile program)))]
                                (install! root runtime-id package "1.0.0"))
                    receipt (install/approved-install runtime-id installed)
                    entry (worker/register! pool
                                            {:scope :test
                                             :package-root (get installed "path")
                                             :environment env
                                             :approved-install? (boolean receipt)
                                             :timeout-ms 5000})
                    ^Process process (:process @(:worker entry))
                    [tool] (get-in entry [:spec :ext/engine :ext.engine/symbols])
                    call! (partial (:ext.symbol/fn tool) env)]

                (expect (= 'greet (:ext.symbol/symbol tool)))
                (expect (= (str program) (get-in receipt ["executables" 0 "path"])))
                (expect (= "Approved program" (:result (call! "run-program"))))
                (expect (= "Hello, Ada!" (:result (call! "Ada"))))
                (expect (= "Hello, Ada." (:result (call! "Ada" {"suffix" "."}))))
                (expect (= ::worker/invalid-result
                           (try (call! "bad-result")
                                (catch clojure.lang.ExceptionInfo error (:type (ex-data error))))))
                (expect (= ::worker/unknown-tool
                           (try (worker/invoke! entry env "hidden" [])
                                (catch clojure.lang.ExceptionInfo error (:type (ex-data error))))))
                (with-open [listener (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
                  (expect (= "Hello, Ada!"
                             (:result (call! "Ada" {"probe_port" (.getLocalPort listener)})))))
                (expect (.isAlive process))
                (worker/stop-scope! pool :test)
                (expect (not (.isAlive process)))
                (expect (empty? @pool)))))
          (finally (worker/close! pool) (fs/delete-tree root)))))))

(defdescribe
  workspace-grant
  (it
    "admits workspace files only with a matching installer grant"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-workspace-"})))

            primary
            (doto (io/file root "project") .mkdir)

            other
            (doto (io/file root "extra") .mkdir)

            next-root
            (doto (io/file root "next") .mkdir)

            outside
            (io/file root "outside.txt")

            denied
            (io/file primary "closed.txt")

            workspace
            (atom {:root (str primary)})

            pool
            (worker/pool)

            session-id
            (str (random-uuid))

            owner
            (Object.)

            security-policy
            (security/snapshot
              {"workspace" {"filesystem" [{"id" "extra" "path" (str other) "access" "read-only"}]}
               "jail" {"enabled" true "filesystem" {"allow" ["extra"] "deny_read" [(str denied)]}}}
              {:base-dir (str primary)})

            grant
            {"path" "${workspace}" "mode" "read" "reason" "Read the project input."}

            register!
            (fn [scope path & [host?]]
              (let [env
                    {:runtime-id runtime-id
                     :extension/package-scope (when-not host? scope)
                     :session-id session-id
                     :workspace-atom workspace
                     :workspace/root (str primary)
                     :security-policy security-policy}

                    entry
                    (worker/register!
                      pool
                      {:scope scope :package-root path :environment env :approved-install? true})]

                (fn [op file]
                  (worker/invoke! entry env "greet" [op {"suffix" file}]))))]

        (try (jail/own-grants! session-id owner)
             (let [file (io/file primary ".vis/managed.txt")]
               (io/make-parents file)
               (spit file "Managed data"))
             (spit (io/file primary "input.txt") "Project data")
             (spit (io/file next-root "input.txt") "Next project")
             (spit (io/file other "input.txt") "Extra data")
             (spit denied "Closed data")
             (spit outside "Outside data")
             (binding [packages/*registry* (atom {})]
               (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                     "receipts")))]
                 (stage-runtime! (io/file root "runtimes"))
                 (let [source (stage-extension! (io/file root "source"))
                       manifest (io/file source "vis-extension.json")
                       contract (wire/parse-json (slurp manifest))
                       install-version! (fn [version grants]
                                          (spit manifest
                                                (wire/json-str (assoc contract
                                                                 "version" version
                                                                 "grants" grants)))
                                          (install! root runtime-id source version))
                       installed (install-version! "1.0.0" [])
                       no-grant (register! :none (get installed "path"))]

                   (expect (= "Denied"
                              (no-grant "workspace-read" (str (io/file primary "input.txt")))))
                   (let [installed (install-version! "1.0.1" [grant])
                         receipt (install/approved-install runtime-id installed)
                         read-tool (register! :read (get installed "path"))]

                     (expect (= grant (get receipt "workspace_grant")))
                     (let [host-tool (register! :host (get installed "path") true)]
                       (expect (= "Denied" (host-tool "workspace-read" (str (io/file primary "input.txt"))))))
                     (expect (= "Project data" (read-tool "workspace-read" "input.txt")))
                     (expect (= "Extra data"
                                (read-tool "workspace-read" (str (io/file other "input.txt")))))
                     (expect (= "Denied" (read-tool "workspace-read" (str outside))))
                     (expect (= "Denied" (read-tool "workspace-read" (str denied))))
                     (expect (= "Denied" (read-tool "workspace-write" "input.txt")))
                     (reset! workspace {:root (str next-root)})
                     (expect (= "Next project" (read-tool "workspace-read" "input.txt")))
                     (expect (= "Denied"
                                (read-tool "workspace-read" (str (io/file primary "input.txt")))))
                     (reset! workspace {:root (str primary)})
                     (approval/record! (dissoc receipt "workspace_grant")
                                       (get receipt "snapshot_digest"))
                     (let [unapproved (register! :unapproved (get installed "path"))]
                       (expect (= "Denied"
                                  (unapproved "workspace-read"
                                              (str (io/file primary "input.txt"))))))
                     (install/install! {:source (str source) :directory (io/file root "extensions")
                                        :scope :project :runtime runtime-id :trust true})
                     (expect (= grant (get (install/approved-install runtime-id installed) "workspace_grant")))
                     (let [installed (install-version! "1.0.2" [(assoc grant "mode" "read_write")])
                           write-tool (register! :write (get installed "path"))]

                       (expect (= "Denied" (read-tool "workspace-read" (str (io/file primary "input.txt")))))
                       (expect (= "Changed" (write-tool "workspace-write" "input.txt")))
                       (expect (= "Changed" (slurp (io/file primary "input.txt"))))
                       (expect (= "Denied" (write-tool "workspace-write" ".vis/managed.txt")))
                       (expect (= "Denied" (write-tool "workspace-write" (str (io/file other "input.txt")))))
                       (jail/grant-jail! session-id (assoc (:process-jail security-policy) :write-limited? true))
                       (expect (= "Changed" (write-tool "workspace-read" "input.txt")))
                       (expect (= "Denied" (write-tool "workspace-write" "input.txt"))))))))
             (finally
               (jail/release-grants! session-id owner)
               (worker/close! pool)
               (fs/delete-tree root)))))))

(defdescribe
  sdk-extension-package
  (it
    "installs Greeter and calls an async group method from a staged source directory"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-sdk-"})))

            destination
            (io/file root "extensions")

            pool
            (worker/pool)

            env
            {:runtime-id runtime-id}

            install!
            (fn [source]
              (install/install! {:source source
                                 :directory destination
                                 :scope :project
                                 :runtime runtime-id
                                 :trust true}))

            register!
            (fn [scope row]
              (worker/register! pool
                                {:scope scope
                                 :package-root (get row "path")
                                 :environment env
                                 :approved-install? true}))]

        (try (binding [packages/*registry* (atom {})]
               (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                     "receipts")))]
                 (stage-runtime! (io/file root "runtimes"))
                 (let [greeter (register! :greeter (install! "apps/vis-docs/examples/vis-greeter"))
                       [tool] (get-in greeter [:spec :ext/engine :ext.engine/symbols])]

                   (expect (= "Hello, Ada!" (:result ((:ext.symbol/fn tool) env "Ada")))))
                 (let [entry (register! :group
                                        (install!
                                           (str (.getParentFile
                                                  (runtime-fixture/source-file
                                                    runtime-id
                                                    "test/fixtures/sdk-greeter/vis-extension.json")))))
                       [tool] (get-in entry [:spec :ext/engine :ext.engine/symbols])
                       call! (partial worker/invoke-object! entry env "greetings.greet")]

                   (expect (= ["greetings.greet"] (get @(:binding entry) "bound")))
                   (expect (= 'greetings/greet (:ext.symbol/symbol tool)))
                   (expect (= {"text" "Hello, Ada!" "length" 11} (call! {"name" "Ada"})))
                   (expect (= {"text" "Ada" "length" 3}
                              (call! {"prefix" nil "name" "Ada" "suffix" []})))
                   (expect (= {"text" "Hello, Ada." "length" 11}
                              (:result ((:ext.symbol/fn tool) env "Ada" {"ending" ["."]}))))
                   (doseq [arguments [{"suffix" []} {"name" "Ada" "ending" []}]]
                     (expect (= ::worker/arguments
                                (try (call! arguments)
                                     (catch clojure.lang.ExceptionInfo error
                                       (:type (ex-data error)))))))
                   (expect (= ::worker/invalid-result
                              (try (call! {"name" "bad-result"})
                                   (catch clojure.lang.ExceptionInfo error
                                     (:type (ex-data error)))))))))
             (finally (worker/close! pool) (fs/delete-tree root)))))))

(defn- stage-contributing-example!
  [root]
  (let [example
        (io/file "apps/vis-docs/examples/vis-greeter")

        contributions
        (runtime-fixture/source-file runtime-id "test/fixtures/sdk-contributions/contributions.json")

        declaration
        (merge (wire/parse-json (slurp (io/file example "vis-extension.json")))
               (wire/parse-json (slurp contributions))
               {"implementations" {runtime-id "extension.py"}})]

    (fs/copy-tree (.getParentFile contributions) root)
    (fs/create-dirs (io/file root "src"))
    (io/copy (io/file example "extension.py") (io/file root "src/greeter.py"))
    (spit (io/file root "vis-extension.json") (wire/json-str declaration))
    root))

(defdescribe
  sdk-extension-contributions
  (it
    "binds the Greeter SDK example with reviewed grants and calls its contributions"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix
                                                             "vis-extension-contributions-"})))

            env
            {:runtime-id runtime-id :workspace/root (str root)}

            pool
            (worker/pool)]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                  "receipts")))]
              (stage-runtime! (io/file root "runtimes"))
              (let [source (stage-contributing-example! (io/file root "source"))
                    installed (install/install! {:source (str source)
                                                 :directory (io/file root "extensions")
                                                 :scope :project
                                                 :runtime runtime-id
                                                 :trust true})
                    register! (fn [approved?]
                                (worker/register! pool
                                                  {:scope :example
                                                   :package-root (get installed "path")
                                                   :environment env
                                                   :approved-install? approved?}))]

                (expect (re-find #"requested read"
                                 (try (register! false)
                                      (catch clojure.lang.ExceptionInfo e (ex-message e)))))
                (expect (empty? @pool))
                (let [{:keys [spec] :as entry}
                      (register! (boolean (install/approved-install runtime-id installed)))
                      [tool] (extension/ext-symbols spec)
                      [provider] (:ext/providers spec)
                      [setting preference] (:ext/toggles spec)
                      [automation] (:ext/automations spec)
                      [slash-command] (:ext/slash-commands spec)
                      grant-path (str (io/file (get installed "path") "src/greeter.py"))
                      output (atom [])
                      common "Use the greeting tool to return a greeting."]

                  (expect (= "Hello, Ada!" (:result ((:ext.symbol/fn tool) env "Ada"))))
                  (expect (some #(and (= grant-path (:path %)) (= :read (:mode %)))
                                (:ext/grants spec)))
                  (expect (= (str common "\n\nUse names as strings.") ((:ext/prompt-fn spec) env)))
                  (expect (= common ((:ext/prompt-fn spec) (assoc env :runtime-id "other"))))
                  (expect (= "Hello, Ada!"
                             (:slash/title ((:slash/run-fn slash-command)
                                             {:command/argv ["Ada"] :environment env}))))
                  (expect (= {:token "test-token" :api-style :openai-compatible-responses}
                             ((:provider/get-token-fn provider))))
                  (expect (= :ok ((:provider/auth-fn provider) #(swap! output conj %))))
                  (expect (= ["Sign in to the test provider."] @output))
                  (expect
                    (re-find
                      #"active sign-in call"
                      (try (worker/dispatch-callback! entry env "slash_commands/stale-printer" {})
                           (catch clojure.lang.ExceptionInfo e (ex-message e)))))
                  (expect (= ["Sign in to the test provider."] @output))
                  (expect (= {"X-Greeting-Provider" "greeting_test"}
                             (extension/session-provider-kickoff-llm-headers env
                                                                             [spec]
                                                                             {:id "greeting_test"})))
                  (expect (nil? ((:read-fn setting) (str root))))
                  ((:write-fn setting) (str root) "Hi")
                  ((:on-change-fn preference) {:old "Hello" :new "Hi" :scope "project"})
                  (expect (= "Hi" ((:read-fn setting) (str root))))
                  (expect (= {"change" ["Hello" "Hi" "project"] "request" "Ada" "root" (str root)}
                             ((:run automation) env {"request" "Ada"})))))))
          (finally (worker/close! pool) (fs/delete-tree root)))))))

(defdescribe
  sdk-extension-services
  (it
    "uses host state, settings and pending attachments from a package tool"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-services-"})))

            pool
            (worker/pool)

            store
            (db/db-create-connection! :memory)

            sid
            (sessions/store-session! store {:title "Service caller"})

            env
            {:runtime-id runtime-id :db-info store :session-id sid :workspace/root (str root)}

            sink
            (atom [])]

        (try (spit (io/file root "notes.txt") "Read by the host.")
             (binding [packages/*registry*
                       (atom {})

                       capture/*attachment-sink*
                       sink

                       config/*extension-getenv*
                       {"VIS_PACKAGE_LABEL" "public" "VIS_PACKAGE_HIDDEN" "private"}]

               (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                     "receipts")))]
                 (stage-runtime! (io/file root "runtimes"))
                 (let [source (.getParentFile (runtime-fixture/source-file
                                                runtime-id
                                                "test/fixtures/sdk-services/vis-extension.json"))
                       row (install/install! {:source (str source)
                                              :directory (io/file root "extensions")
                                              :scope :project
                                              :runtime runtime-id
                                              :trust true})
                       register! #(worker/register! pool
                                                    {:scope :services
                                                     :package-root (get row "path")
                                                     :environment env
                                                     :approved-install? true})
                       entry (register!)]

                   (expect (= {"enabled" false
                               "label" "public"
                               "private" "hidden"
                               "bytes" "hello"
                               "files" ["message.txt" "notes.txt"]
                               "source" "Read by the host."
                               "session" (str sid)}
                              (worker/invoke-object! entry env "save" {"message" "hello"})))
                   (expect (= ["message.txt" "notes.txt"] (mapv :filename @sink)))
                   (worker/stop-scope! pool :services)
                   (let [entry (register!)]
                     (expect (= {"message" "hello" "items" [["count" 0]] "keys" []}
                                (worker/invoke-object! entry env "load" {})))
                     (expect (= {"message" "absent" "items" [] "keys" []}
                                (worker/invoke-object! entry env "load" {})))))))
             (finally (worker/close! pool)
                      (db/db-dispose-connection! store)
                      (fs/delete-tree root)))))))

(defdescribe
  third-runtime-install
  (it
    "installs and loads a third runtime and rejects changes without a new approval"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-toy-install-"})))

            source
            (io/file root "source")

            store
            (io/file root "runtimes")

            destination
            (io/file root "extensions")

            scope
            (io/file destination ".runtimes/toy/package-greeter")

            pointer
            (.toPath (io/file scope "current"))

            manifest
            (io/file source "vis-extension.json")

            code
            (io/file source "greet.txt")

            env
            {:runtime-id "toy" :extension/package-scope :toy-test}]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                          config/extension-package-scopes (constantly [{:scope "project"
                                                                        :directory destination}])]

              (toy/install-extension! (io/file store "toy/1.0.0"))
              (packages/discover! store)
              (io/make-parents manifest)
              (let [contract
                    (-> (wire/parse-json
                          (slurp
                            "test/resources/fixtures/runtime/package-greeter/vis-extension.json"))
                        (assoc "implementations" {"toy" "greet.txt"}))
                    opts {:source (str source)
                          :directory destination
                          :scope :project
                          :runtime "toy"
                          :trust true}]

                (spit manifest (wire/json-str contract))
                (spit code "Hello, Ada!")
                (let [installed (install! root "toy" source "1.0.0")
                      snapshot (io/file (get installed "path"))
                      receipt (install/approved-install "toy" installed)
                      [spec] (catalog/session-extensions env)
                      [tool] (get-in spec [:ext/engine :ext.engine/symbols])]

                  (expect (string? (get receipt "approved_by")))
                  (expect (= [] (get receipt "grants")))
                  (expect (= [(str snapshot)] (mapv :path (:ext/grants spec))))
                  (expect (= "Hello, Ada!" (:result ((:ext.symbol/fn tool) env "Ada"))))
                  (spit (io/file snapshot "greet.txt") "Not the approved bytes.")
                  (expect (nil? (install/approved-install "toy" installed)))
                  (expect (empty? (catalog/session-extensions env)))
                  (spit (io/file snapshot "greet.txt") "Hello, Ada!")
                  ;; A copy of the receipt next to the files is not installer approval.
                  (fs/delete-tree (paths/extension-approvals-dir))
                  (spit (io/file snapshot "receipt-copy.json") (wire/json-str receipt))
                  (expect (empty? (catalog/session-extensions env)))
                  (Files/delete (.toPath (io/file snapshot "receipt-copy.json")))
                  ;; Explicitly approve an old, unsigned snapshot only after rechecking it.
                  (expect (= "1.0.0" (get (install/install! opts) "version")))
                  (expect (install/approved-install "toy" installed)))
                (spit manifest (wire/json-str (assoc contract "version" "1.0.1")))
                (spit code "refuse")
                (expect (try (install/install! opts)
                             false
                             (catch clojure.lang.ExceptionInfo e (:vis/user-error (ex-data e)))))
                (expect (= "1.0.0" (str (Files/readSymbolicLink pointer))))
                (expect (not (.exists (io/file scope "1.0.1")))))))
          (finally (catalog/stop! env) (fs/delete-tree root)))))))

(defn- release-fixture!
  [id ^File source version]
  (stage-extension! source)
  (let [manifest
        (io/file source "vis-extension.json")

        declaration
        (wire/parse-json (slurp manifest))]

    (spit manifest
          (wire/json-str (assoc declaration
                           "version" version
                           "implementations" {id (if (= id "toy") "greet.txt" "greeter.py")}))))
  (when (= id "toy") (spit (io/file source "greet.txt") (str "Release " version))))

(defn- check-lifecycle!
  [id]
  (let [root
        (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-lifecycle-"})))

        store
        (io/file root "runtimes")

        destination
        (io/file root "extensions")

        container
        (io/file destination ".runtimes" id "package-greeter")

        snapshot
        #(.toPath (io/file container %))

        old
        (snapshot "1.0.0")

        new
        (snapshot "1.1.0")

        repository
        "https://github.com/example/package-greeter"

        old-revision
        (apply str (repeat 40 "a"))

        new-revision
        (apply str (repeat 40 "b"))

        release
        (fn [version revision]
          {"repository_url" repository
           "subdirectory" ""
           "revision" revision
           "version" version
           "name" "package-greeter"
           "prerelease" false})

        opts
        {:scope :global :directory destination :trust true :runtime id}

        installed
        #(first (install/installed id destination))]

    (try
      (binding [packages/*registry* (atom {})]
        (with-redefs-fn
          {#'paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
           #'install/catalog-releases! (fn [_ _]
                                         [(release "1.1.0" new-revision)
                                          (release "1.0.0" old-revision)])
           #'install/checkout!
           (fn [_ revision source]
             (release-fixture! id source (if (= revision old-revision) "1.0.0" "1.1.0")))}
          (fn []
            (if (= id "toy")
              (do (toy/install-extension! (io/file store "toy/1.0.0")) (packages/discover! store))
              (stage-runtime! store))
            (let [descriptor (packages/descriptor id)
                  receipt #(approval/receipt id descriptor %)
                  record-exists? #(fs/exists? (approval/receipt-path id descriptor %))
                  old-row (install/install! (assoc opts
                                              :source repository
                                              :revision old-revision))
                  old-digest (approval/digest! old)
                  old-approval (receipt old)
                  update! #(install/change! id :update repository opts)]

              (expect (some? old-approval))
              (expect (true? (get (install/versions id "package-greeter" opts) "update_available")))
              (let [point! @#'install/point!]
                (with-redefs-fn {#'install/point!
                                 (fn [stage ^Path pointer ^Path version]
                                   (if (= "1.1.0" (str version))
                                     (do (expect (record-exists? new))
                                         (expect (nil? (receipt new)))
                                         (throw (IOException. "Could not replace the pointer.")))
                                     (point! stage pointer version)))}
                  #(expect (= "Could not replace the pointer."
                              (try (update!) (catch IOException e (ex-message e)))))))
              (expect (= "1.0.0" (get (installed) "version")))
              (expect (= old-approval (receipt old)))
              (expect (= old-digest (approval/digest! old)))
              (expect (nil? (receipt new)))
              ;; Stop after the receipt write, before the pointer write or rollback can run.
              (let [record! approval/record!
                    delete! @#'install/delete-tree!]

                (with-redefs-fn {#'approval/record! (fn [review digest]
                                                      (record! review digest)
                                                      (throw (IOException.
                                                               "Stopped after approval.")))
                                 #'install/delete-tree!
                                 (fn [path]
                                   (if (= new path)
                                     (throw (IOException. "Process stopped before cleanup."))
                                     (delete! path)))}
                  #(let [error (try (update!) (catch IOException e e))]
                      (expect (= "Stopped after approval." (ex-message error)))
                      (expect (= ["Process stopped before cleanup."]
                                 (mapv ex-message (.getSuppressed ^Throwable error)))))))
              (expect (record-exists? new))
              (expect (nil? (install/approved-install id {"path" (str new)})))
              (expect (= old-approval (install/approved-install id old-row)))
              (spit (.toFile (.resolve ^Path new "vis-extension.json")) "An incomplete snapshot.")
              (expect (= "1.1.0" (get (update!) "version")))
              (expect (not (record-exists? old)))
              (expect (some? (receipt new)))
              (expect (= "1.0.0"
                         (get
                           (install/change! id :rollback repository (assoc opts :version "1.0.0"))
                           "version")))
              (expect (= old-digest (approval/digest! old)))
              (expect (not (record-exists? new)))
              (expect (some? (receipt old)))
              ;; A runtime upgrade must not leave the old receipt on disk.
              (with-redefs [packages/descriptor (constantly (assoc descriptor "version" "9.0.0"))]
                (expect (= "1.0.0"
                           (get (install/remove! id "package-greeter" destination) "version"))))
              (expect (not (record-exists? old)))
              (expect (nil? (installed)))
              (expect (= old-digest (approval/digest! old)))
              (expect (fs/directory? new))))))
      (finally (fs/delete-tree root)))))

(defdescribe
  package-lifecycle
  (it "updates, rolls back, removes, and recovers a stopped publication with the toy runtime"
      (when-not (fs/windows?) (check-lifecycle! "toy")))
  (it "updates, rolls back, removes, and recovers a stopped publication with the real interpreter"
      (when-not (fs/windows?) (check-lifecycle! runtime-id))))

(defn- refusal
  [f]
  (try (f)
       nil
       (catch clojure.lang.ExceptionInfo error (select-keys (ex-data error) [:type :executable]))))

(defn- copy-program!
  [source destination]
  (io/copy (io/file source) destination)
  ;; An Apple platform signature is not valid on a copy outside the system volume.
  (when (= "Mac OS X" (System/getProperty "os.name"))
    (let [argv (into-array String ["/usr/bin/codesign" "--force" "--sign" "-" (str destination)])
          process (.start (ProcessBuilder. ^"[Ljava.lang.String;" argv))]
      (when-not (zero? (.waitFor process))
        (throw (ex-info "Cannot sign the executable fixture." {})))))
  (fs/set-posix-file-permissions destination "r-x------"))

(defdescribe
  declared-executables
  (it
    "grants only reviewed files and refuses missing approval or changed bytes"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-exec-install-"})))

            bin
            (doto (io/file root "bin") .mkdir)

            probe
            (io/file bin "echo")

            undeclared
            (io/file bin "other/echo")

            manifest
            (io/file root "source/vis-extension.json")

            source
            (.getParentFile manifest)

            destination
            (io/file root "extensions")

            runtime-root
            (io/file root "runtime")

            pool
            (worker/pool)

            env
            {:runtime-id "toy"}

            contract
            (-> (wire/parse-json
                  (slurp "test/resources/fixtures/runtime/package-greeter/vis-extension.json"))
                (assoc "implementations" {"toy" "greet.txt"}
                       "executables" [{"name" "echo" "reason" "Check the input file."}]))

            opts
            {:source (str source) :directory destination :scope :project :runtime "toy" :trust true}

            denied
            {:type ::approval/executable-refused :executable "echo"}

            register!
            (fn [scope path]
              (worker/register! pool
                                {:scope scope
                                 :package-root path
                                 :environment env
                                 :approved-install? true
                                 :startup-timeout-ms 10000}))]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                          approval/host-path (constantly (str bin))]

              (toy/install-extension! runtime-root)
              (packages/register! runtime-root)
              (io/make-parents manifest)
              (spit manifest (wire/json-str contract))
              (spit (io/file source "greet.txt") "probe-executables")
              (expect (= denied (refusal #(install/install! opts))))
              (io/make-parents undeclared)
              (doseq [file [probe undeclared]] (copy-program! "/bin/echo" file))
              (let [installed (install/install! opts)
                    path (get installed "path")
                    receipt (install/approved-install "toy" installed)
                    entry (register! :approved path)
                    [row] (get receipt "executables")]

                (expect (= [row] (get installed "executables")))
                (expect (= (assoc (first (get contract "executables")) "path" (str probe))
                           (dissoc row "sha256")))
                (expect (re-matches #"[0-9a-f]{64}" (get row "sha256")))
                (expect (= "approved:denied:denied:"
                           (worker/invoke! entry env "greet" [(str undeclared)])))
                (worker/stop-scope! pool :approved)
                (Files/delete (.toPath probe))
                (expect (= denied (refusal #(register! :missing path))))
                (copy-program! "/bin/bash" probe)
                (expect (= denied (refusal #(register! :changed path))))
                (let [renewed (install/install! opts)
                      renewed-entry (register! :renewed path)]

                  (expect (not= (get installed "executables") (get renewed "executables")))
                  (expect (= "denied:denied:denied:"
                             (worker/invoke! renewed-entry env "greet" [(str undeclared)]))))
                (worker/stop-scope! pool :renewed)
                (approval/record! (dissoc receipt "executables") (get receipt "snapshot_digest"))
                (expect (= denied (refusal #(register! :no-executable-approval path))))
                ;; The pointer and a copy of the receipt are not installer approval.
                (fs/delete-tree (paths/extension-approvals-dir))
                (spit (io/file path "receipt-copy.json") (wire/json-str receipt))
                (expect (= path (get (first (install/installed "toy" destination)) "path")))
                (expect (= denied (refusal #(register! :no-receipt path)))))))
          (finally (worker/close! pool) (fs/delete-tree root)))))))

(defdescribe
  sdk-extension-async
  (it
    "routes nested async tools, deferred input and Task cancellation through one worker"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-async-"})))

            pool
            (worker/pool)

            store
            (db/db-create-connection! :memory)

            sid
            (sessions/store-session! store {:title "Async caller"})

            handler
            (#'gateway/app nil [])

            env
            {:runtime-id runtime-id
             :db-info store
             :session-id sid
             :workspace/root (str root)
             :host-exchange (fn [env _method _path frame extra]
                              (binding [loop/*local-host-environment* env]
                                (stdio/dispatch #(handler (merge % extra {:vis.host/exchange true}))
                                                frame)))}

            opened
            (atom nil)

            stopped
            (atom [])

            cancelled
            (atom [])]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                          ;; Keep the real Task in flight without starting a subagent.
                          agents/settle-idle-watches! (constantly nil)
                          view/start-input! (fn [request]
                                              (let [receipt {:id (str (random-uuid))
                                                             :promise (promise)}]
                                                (expect (= (str sid) (get request "session_id")))
                                                (deliver @opened receipt)
                                                receipt))
                          view/cancel-input! (fn [{:keys [id]}]
                                               (swap! cancelled conj id)
                                               true)
                          view/stop-input! (fn [{:keys [id]}]
                                             (swap! stopped conj id))]

              (stage-runtime! (io/file root "runtimes"))
              (let [source (.getParentFile (runtime-fixture/source-file
                                             runtime-id
                                             "test/fixtures/sdk-async/vis-extension.json"))
                    row (install/install! {:source (str source)
                                           :directory (io/file root "extensions")
                                           :scope :project
                                           :runtime runtime-id
                                           :trust true})
                    entry (worker/register! pool
                                            {:scope :async
                                             :package-root (get row "path")
                                             :environment env
                                             :approved-install? true
                                             :timeout-ms 6000})
                    specs (atom [(:spec entry)])
                    env (assoc env
                          :extensions specs
                          :active-extensions specs)
                    invoke (partial worker/invoke-object! entry env)]

                (expect (= {"nested" "before" "after" "after"} (invoke "outer" {})))
                (reset! opened (promise))
                (let [job (future (invoke "deferred" {"cancel" false}))]
                  (try (let [{:keys [id promise]} (deref @opened 3000 nil)]
                         (expect (some? id))
                         (expect (not (realized? job)))
                         (deliver promise
                                  {:is-submitted true
                                   :reason "submitted"
                                   :request-id id
                                   :values {"name" "Ada"}})
                         (expect (= {"reason" "submitted" "name" "Ada"}
                                    (deref job 3000 ::timeout))))
                       (finally (future-cancel job))))
                (reset! opened (promise))
                (expect (= {"reason" "cancelled"} (invoke "deferred" {"cancel" true})))
                (expect (= [(:id @@opened)] @cancelled @stopped))
                (expect (= {"requested" true "cancelled" true} (invoke "task" {})))
                (reset! opened (promise))
                (let [token (cancellation/cancellation-token)
                      ^Process process (:process @(:worker entry))
                      job (future (try (worker/invoke-object! entry
                                                              (assoc env :cancel-token token)
                                                              "deferred"
                                                              {"cancel" false})
                                       (catch InterruptedException _ ::cancelled)))]

                  (try (expect (some? (deref @opened 3000 nil)))
                       (cancellation/cancel! token :person)
                       (expect (= ::cancelled (deref job 3000 ::timeout)))
                       (expect (not (.isAlive process)))
                       (expect (= [(:id @@opened)] (subvec @stopped 1)))
                       (expect (= {"nested" "before" "after" "after"} (invoke "outer" {})))
                       (finally (future-cancel job)))))))
          (finally (worker/close! pool)
                   (task/sweep! sid :session-close)
                   (sqlite/db-close! store)
                   (fs/delete-tree root)))))))


(defdescribe call-owned-bus-worker
  (it "closes an open bus receipt on return, cancellation and pool shutdown"
      (when-not (fs/windows?)
        (let [root (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-ext-bus-"})))
              runtime-root (io/file root "runtime")
              source (io/file root "source")
              env {:runtime-id "toy"}
              pool (worker/pool)
              receipt (atom (promise))
              subscribe! bus/subscribe!]
          (try
            (binding [packages/*registry* (atom {})]
              (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                            bus/subscribe! (fn [caller pattern receive]
                                             (let [id (subscribe! caller pattern receive)]
                                               (when (= "test.bus" pattern) (deliver @receipt id))
                                               id))]
                (toy/install-extension! runtime-root)
                (packages/register! runtime-root)
                (io/make-parents (io/file source "greet.txt"))
                (spit (io/file source "greet.txt") "bus-receipt")
                (spit (io/file source "vis-extension.json")
                      (wire/json-str (assoc (wire/parse-json
                                              (slurp "test/resources/fixtures/runtime/package-greeter/vis-extension.json"))
                                      "implementations" {"toy" "greet.txt"})))
                (let [installed (install! root "toy" source "1.0.0")
                      entry (worker/register! pool {:scope :bus-test :package-root (get installed "path")
                                                    :environment env :approved-install? true})
                      invoke! #(worker/invoke! entry %1 "greet" [%2])]
                  (let [id (invoke! env "return")]
                    (expect (string? id))
                    (expect (= id (deref @receipt 1000 ::timeout)))
                    (expect (not (bus/open? id))))
                  (doseq [close! [:cancel :shutdown]]
                    ;; Cancellation replaces the worker. Do not count its startup as call latency.
                    (when (= close! :shutdown)
                      (expect (string? (invoke! env "return"))))
                    (reset! receipt (promise))
                    (let [token (cancellation/cancellation-token)
                          job (future (try (invoke! (assoc env :cancel-token token) "wait")
                                           (catch Exception _ ::ended)))]
                      (try (let [id (deref @receipt 5000 ::timeout)]
                             (expect (string? id) (str "No receipt before " (name close!)))
                             (expect (bus/open? id))
                             (if (= close! :cancel)
                               (cancellation/cancel! token :person)
                               (worker/close! pool))
                             (expect (= ::ended (deref job 5000 ::timeout)))
                             (expect (not (bus/open? id))))
                           (finally (future-cancel job))))))))
            (finally (worker/close! pool) (fs/delete-tree root)))))))
