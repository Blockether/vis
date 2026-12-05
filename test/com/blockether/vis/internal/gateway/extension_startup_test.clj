(ns com.blockether.vis.internal.gateway.extension-startup-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.compat.legacy-entry-files :as legacy-files]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.legacy-store :as legacy-store]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.services :as services]
            [com.blockether.vis.internal.extension.worker-package-test :as worker-test]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.client :as client]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [com.blockether.vis.internal.python.runtime :as runtime]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.runtime-fixture :as fixture]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import [java.io File]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute]))

(set-ns-context! [(around-each [run]
                               (with-redefs-fn {#'server/extension-startup (atom {:stage "idle"})
                                                #'pyx/change-listeners (atom {})
                                                #'pyx/load-failures (constantly [])
                                                #'pyx/loaded-python-extensions (constantly {})
                                                #'runtime/preparation-status (constantly [])
                                                #'state/list-projects (constantly [])
                                                ;; Startup turns these on for the whole process.
                                                #'pyx/use-registration-manifests! (constantly nil)
                                                #'lp/set-project-root-listener! (constantly nil)
                                                #'pyx/keep-spare-workers! (constantly nil)}
                                 run))])

(def ^:private legacy-loader #'pyx/ensure-python-extensions-loaded!)

(defdescribe startup-prepares-before-announcing-completion
  (it "startup prepares before announcing completion"
      (let [stages (atom [])]
        (with-redefs-fn {legacy-loader (fn [_]
                                         (swap! stages conj :prepared)
                                         {:loaded 2 :failed 1})}
          (fn []
            (#'server/prepare-startup-extensions!)
            (expect (= [:prepared] @stages))
            (expect (= {:stage "ready"} @@#'server/extension-startup)))))))

(defdescribe startup-admits-only-the-global-catalog
             ;; Regression: the gateway admitted the directory it started in as a project, so
             ;; the first session there prepared that catalog again and every package printed twice.
             (it "startup admits only the global catalog"
                 (let [requests (atom [])]
                   (with-redefs [pyx/ensure-python-extensions-loaded! (fn [opts]
                                                                        (swap! requests conj opts)
                                                                        {:loaded 1 :failed 0})]
                     (#'server/prepare-startup-extensions!)
                     (expect (= [{:global-only? true}] @requests))
                     (expect (= {:stage "ready"} @@#'server/extension-startup))))))

(defdescribe
  startup-prepares-known-projects-after-the-global-catalog
  ;; Issue #396: the first session in a project after a gateway start waited for
  ;; that project's whole extension catalog to load.
  (it
    "prepares each existing known project after the global catalog"
    (let [calls
          (atom [])

          first-root
          (str (System/getProperty "java.io.tmpdir"))

          second-root
          (System/getProperty "user.dir")]

      (with-redefs [pyx/ensure-python-extensions-loaded!
                    (fn [opts]
                      (swap! calls conj [:global opts])
                      {:loaded 1 :failed 0})

                    state/list-projects
                    (constantly [{"workspace_root" first-root}
                                 {"workspace_root" "/missing/vis-project"}
                                 {"workspace_root" second-root}])

                    pyx/prepare-project!
                    #(swap! calls conj [:project % @#'pyx/*background-load?*])

                    pyx/use-registration-manifests!
                    #(swap! calls conj [:manifests %])

                    pyx/keep-spare-workers!
                    #(swap! calls conj [:spares])]

        (#'server/prepare-startup-extensions!)
        ;; #407: manifests before the first load; known projects yield to sessions.
        (expect (= [[:manifests true] [:global {:global-only? true}] [:project first-root true]
                    [:project second-root true] [:spares]]
                   @calls))
        (expect (= {:stage "ready"} @@#'server/extension-startup)))))
  (it "keeps preparing the other projects after one project fails"
      (let [prepared
            (atom [])

            failing-root
            (str (System/getProperty "java.io.tmpdir"))

            next-root
            (System/getProperty "user.dir")]

        (with-redefs [pyx/ensure-python-extensions-loaded!
                      (constantly {:loaded 0 :failed 0})

                      state/list-projects
                      (constantly [{"workspace_root" failing-root} {"workspace_root" next-root}])

                      pyx/prepare-project!
                      (fn [root]
                        (when (= failing-root root) (throw (ex-info "Project catalog failed" {})))
                        (swap! prepared conj root))]

          (#'server/prepare-startup-extensions!)
          (expect (= [next-root] @prepared))
          (expect (= {:stage "ready"} @@#'server/extension-startup))))))

(defdescribe
  startup-failure-is-safe-and-does-not-stop-the-server
  (it "startup failure is safe and does not stop the server"
      (with-redefs [pyx/ensure-python-extensions-loaded!
                    (fn [_]
                      (throw (ex-info "Extension discovery failed: api_key=fixture-secret" {})))]
        (#'server/prepare-startup-extensions!)
        (expect (= {:stage "failed" :error "Extension discovery failed: api_key=[REDACTED]"}
                   @@#'server/extension-startup)))))

(defdescribe startup-failure-without-a-message-still-identifies-the-error
             (it "startup failure without a message still identifies the error"
                 (with-redefs [pyx/ensure-python-extensions-loaded! (fn [_]
                                                                      (throw
                                                                        (IllegalStateException.)))]
                   (#'server/prepare-startup-extensions!)
                   (expect (= {:stage "failed" :error "java.lang.IllegalStateException"}
                              @@#'server/extension-startup)))))

(defdescribe startup-status-recovers-after-reload
             (it "clears a startup error after a later global scan, including an empty catalog"
                 (with-redefs [pyx/ensure-python-extensions-loaded!
                               (fn [_]
                                 (throw (ex-info "Fixture startup failure" {})))]
                   (#'server/prepare-startup-extensions!))
                 (expect (= "failed" (:stage (#'server/extension-startup-status))))
                 (#'pyx/notify-change-listeners!
                  {:project-root "/other" :extensions [] :removed []})
                 (expect (= "failed" (:stage (#'server/extension-startup-status))))
                 (#'pyx/notify-change-listeners! {:project-root nil :extensions [] :removed []})
                 (let [status (#'server/extension-startup-status)]
                   (expect (= "ready" (:stage status)))
                   (expect (zero? (:failed status)))
                   (expect (nil? (:error status))))))

(defdescribe client-keeps-healthy-cold-preparation-quiet
             (it "client keeps healthy cold preparation quiet"
                 (let [polls
                       (atom 0)

                       output
                       (java.io.StringWriter.)]

                   (with-redefs-fn {#'client/send-json-with-entry!
                                    (fn [& _]
                                      (swap! polls inc)
                                      {"extensions" {"stage" "ready" "loaded" 1 "failed" 0}})}
                     (fn []
                       (binding [*err* output]
                         (#'client/await-extension-startup!
                          {}
                          {"extensions" {"stage" "initializing"
                                         "packages" [{"name" "greeter" "stage" "installing"}]}}))
                       (expect (= 1 @polls))
                       (expect (= "" (str output))
                               "a cached, installing or ready package is not news"))))))

(defdescribe
  client-reports-each-extension-failure-from-cold-and-ready-gateways
  (it "client reports each extension failure from cold and ready gateways"
      ;; Regression: the terminal printed only the loaded/failed counts, losing the cause.
      (let [failures [{:file "/extensions/missing.py"
                       :error "ModuleNotFoundError: No module named 'missing_dependency'"}
                      {:file "/extensions/greeter.py"
                       :extension "greeter"
                       :stale? true
                       :error (str "Traceback (most recent call last):\n"
                                   "  File \"/extensions/greeter.py\", line 3\n"
                                   "RuntimeError: api_key=fixture-secret")
                       :requested-fingerprint "internal-fingerprint"
                       :context "internal-context"}]]
        (with-redefs [pyx/ensure-python-extensions-loaded! (constantly {:loaded 1 :failed 2})
                      pyx/loaded-python-extensions (constantly {"/extensions/greeter.py" {}})
                      pyx/load-failures (constantly failures)]

          (#'server/prepare-startup-extensions!)
          (let [status (#'server/extension-startup-status)
                response (wire/->wire {:extensions status})
                encoded (wire/json-str response)]

            (expect (= {:stage "ready" :loaded 1 :failed 2}
                       (select-keys status [:stage :loaded :failed])))
            (expect (= ["/extensions/missing.py" "/extensions/greeter.py"]
                       (mapv :file (:failures status))))
            (expect (= [false true] (mapv :stale (:failures status))))
            (doseq [hidden ["fixture-secret" "internal-fingerprint" "internal-context"]]
              (expect (not (str/includes? encoded hidden))))
            (doseq [cold? [true false]]
              (let [polls (atom 0)
                    output (java.io.StringWriter.)
                    stdout (java.io.StringWriter.)]

                (with-redefs-fn {#'client/send-json-with-entry! (fn [& _]
                                                                  (swap! polls inc)
                                                                  response)}
                  #(binding [*out* stdout *err* output] (#'client/await-extension-startup!
                                                         {}
                                                         (if cold?
                                                           {"extensions" {"stage" "initializing"}}
                                                           response))))
                (expect (= (if cold? 1 0) @polls))
                (expect (= "" (str stdout)))
                (expect (not (str/includes? (str output) "preparing gateway extensions")))
                (doseq
                  [detail
                   ["1 loaded, 2 failed" "Vis remains available." "run /reload to retry"
                    "/extensions/missing.py: not loaded"
                    "ModuleNotFoundError: No module named 'missing_dependency'"
                    "/extensions/greeter.py (greeter): reload failed; using last-known-good version"
                    "  Traceback (most recent call last):\n"
                    "    File \"/extensions/greeter.py\", line 3\n"
                    "  RuntimeError: api_key=[REDACTED]"]]
                  (expect (str/includes? (str output) detail)))
                (expect (not (str/includes? (str output) "fixture-secret"))))))))))

(defdescribe
  client-reports-fatal-preparation-errors-without-polling-a-finished-gateway
  (it
    "client reports fatal preparation errors without polling a finished gateway"
    (with-redefs [pyx/ensure-python-extensions-loaded!
                  (fn [_]
                    (throw (ex-info "Cannot scan extensions: Permission denied" {})))]
      (#'server/prepare-startup-extensions!)
      (doseq [cold? [true false]]
        (let [output (java.io.StringWriter.)
              polls (atom 0)
              response (wire/->wire {:extensions (#'server/extension-startup-status)})]

          (with-redefs-fn {#'client/send-json-with-entry! (fn [& _]
                                                            (swap! polls inc)
                                                            response)}
            #(binding [*err* output] (#'client/await-extension-startup!
                                      {}
                                      (if cold? {"extensions" {"stage" "initializing"}} response))))
          (expect (= (if cold? 1 0) @polls))
          (expect (str/includes? (str output) "Cannot scan extensions: Permission denied")))))))

(defdescribe
  client-keeps-healthy-ready-gateways-quiet
  (it "client keeps healthy ready gateways quiet"
      (let [output
            (java.io.StringWriter.)

            polls
            (atom 0)]

        (with-redefs-fn {#'client/send-json-with-entry! (fn [& _]
                                                          (swap! polls inc))}
          #(binding [*err* output] (#'client/await-extension-startup!
                                    {}
                                    {"extensions"
                                     {"stage" "ready" "loaded" 2 "failed" 0 "failures" []}})))
        (expect (= 0 @polls))
        (expect (= "" (str output))))))

(defdescribe extension-status-follows-the-latest-scan
             (it "extension status follows the latest scan"
                 (let [failures
                       (atom [{:file "/extensions/greeter.py" :error "NameError: missing_name"}])

                       loaded
                       (atom {})]

                   (with-redefs [pyx/ensure-python-extensions-loaded!
                                 (constantly {:loaded 0 :failed 1})

                                 pyx/load-failures
                                 (fn [& _] @failures)

                                 pyx/loaded-python-extensions
                                 #(deref loaded)]

                     (#'server/prepare-startup-extensions!)
                     (expect (= 1 (:failed (#'server/extension-startup-status))))
                     (reset! failures [])
                     (reset! loaded {"/extensions/greeter.py" {}})
                     (expect (= {:loaded 1 :failed 0 :failures []}
                                (select-keys (#'server/extension-startup-status)
                                             [:loaded :failed :failures])))))))

(defdescribe
  extension-diagnostics-redact-credentials-and-terminal-control-codes
  (it
    "extension diagnostics redact credentials and terminal control codes"
    (let [error (str "\u001b[31mCannot load extension\u001b[0m\r\n"
                     "https://user:fixture-password@gateway.example.com/simple\n"
                     "Authorization: Bearer fixture-token\n"
                     "api_key=fixture-key\n"
                     "-----BEGIN PRIVATE KEY-----\nfixture-private-key\n-----END PRIVATE KEY-----")]
      (with-redefs [pyx/ensure-python-extensions-loaded! (constantly {:loaded 0 :failed 1})
                    pyx/load-failures (constantly [{:file "/extensions/greeter.py" :error error}])]

        (#'server/prepare-startup-extensions!)
        (let [encoded (wire/json-str (#'server/extension-startup-status))]
          (expect (str/includes? encoded "Cannot load extension"))
          (expect (str/includes? encoded "[REDACTED]"))
          (doseq [hidden ["fixture-password" "fixture-token" "fixture-key" "fixture-private-key"
                          "\\u001b" "\\r"]]
            (expect (not (str/includes? encoded hidden)))))))))

(defdescribe
  extension-diagnostics-name-home-paths-with-tilde
  ;; #306: startup output printed the user's home directory in every failed entry path.
  (it
    "extension diagnostics name home paths with tilde"
    (let [home
          (System/getProperty "user.home")

          entry
          (str home "/clone/.vis/extensions/repro.py")

          output
          (java.io.StringWriter.)]

      (with-redefs [pyx/ensure-python-extensions-loaded!
                    (constantly {:loaded 0 :failed 1})

                    pyx/load-failures
                    (constantly [{:file entry
                                  :error (str "tool.vis.project "
                                              home
                                              "/clone has no uv.lock.\n"
                                              "File \""
                                              entry
                                              "\", line 1\n"
                                              "Sibling "
                                              home
                                              "-other/x")}])]

        (#'server/prepare-startup-extensions!)
        (let [response (wire/->wire {:extensions (#'server/extension-startup-status)})]
          (with-redefs-fn {#'client/send-json-with-entry! (fn [& _]
                                                            response)}
            #(binding [*err* output] (#'client/await-extension-startup! {} response)))))
      (let [printed (str output)]
        (expect (str/includes? printed
                               "[vis extensions] ~/clone/.vis/extensions/repro.py: not loaded")
                printed)
        (expect (str/includes? printed "  tool.vis.project ~/clone has no uv.lock.") printed)
        (expect (str/includes? printed "  File \"~/clone/.vis/extensions/repro.py\", line 1")
                printed)
        (expect (str/includes? printed (str home "-other/x")) printed)
        (expect (not (str/includes? printed (str home "/"))) printed)))))


(def ^:private no-attributes (make-array FileAttribute 0))

(def ^:private old-revision (apply str (repeat 40 "a")))

(defn- old-source!
  [^File base id name revision]
  (let [repository
        (str "https://github.com/example/" name)

        project
        (io/file base "extensions" name "1.0.0")

        entry
        (io/file project "extension.py")

        receipt
        {"name" name
         "version" "1.0.0"
         "repository_url" repository
         "subdirectory" ""
         "revision" revision}

        setting
        (str (str/replace name "-" "_") "_label")]

    (.mkdirs project)
    (spit entry
          (str "from blockether import vis\n" "ext = vis.Extension()\n"
               "label = ext.setting(" (pr-str setting)
               ")\n" "@ext.tool\n"
               "def read_saved():\n"
               "    return {'state': vis.state.get('count'), 'setting': label.get()}\n"
               "@ext.slash(" (pr-str (str "show-" name)) ")\n"
               "def show_saved(ctx):\n"
               "    return vis.slash.ok('Saved data')\n"))
    (spit (io/file project "vis-extension.json")
          (wire/json-str {"contract_version" 2
                          "name" name
                          "version" "1.0.0"
                          "description" "Read saved data."
                          "category" "tools"
                          "implementations" {id (.getName entry)}
                          "settings" [{"id" setting
                                       "label" "Saved label"
                                       "type" "string"
                                       "default" "Default"
                                       "scopes" ["global"]}]
                          "slash_commands" [{"name" (str "show-" name) "handler" "show_saved"}]
                          "tools" [{"id" "read_saved"
                                    "doc" "Read saved data."
                                    "parameters" []
                                    "result" {"type" "object"}}]}))
    (spit (io/file project "receipt.json") (wire/json-str receipt))
    (Files/createSymbolicLink (.toPath (io/file (.getParentFile project) "current"))
                              (.getFileName (.toPath project))
                              no-attributes)
    {:name name
     :project project
     :entry entry
     :receipt receipt
     :setting setting
     :spec {"source" repository "revision" revision}
     :record {"target" (.getPath project)
              "spec" {"source" repository "revision" revision "subdirectory" "" "version" nil}
              "result" {"name" name
                        "mode" "github"
                        "version" "1.0.0"
                        "revision" revision
                        "subdirectory" ""
                        "repository" (str "example/" name)}}}))

(defn- with-old-store
  [f]
  (let [root
        (.toFile (.toRealPath (Files/createTempDirectory "vis-old-store-" no-attributes)
                              (make-array LinkOption 0)))

        home
        (io/file root "home")

        db
        (db/db-create-connection! :memory)]

    (try (binding [packages/*registry* (atom {})]
           (with-redefs [config/global-extensions-dir (constantly (io/file root "extensions"))
                         paths/extension-approvals-dir (constantly (str (io/file home "approvals")))
                         config/state-path (constantly (str (io/file home "state.yml")))
                         maintenance/invoke-if-installed! (fn [service value]
                                                             (case service
                                                               :legacy-runtime? (= value @#'worker-test/runtime-id)
                                                               :legacy-loose-files (legacy-files/loose-files value)
                                                               :legacy-glob-files (legacy-files/glob-files value)))
                         maintenance/invoke! (fn [service & args]
                                               (when (= service :legacy-entry)
                                                 (apply pyx/legacy-entry args)))]

             (f root db)))
         (finally (catalog/close!)
                  (registry/set-package-providers! nil [])
                  (toggles/set-package-toggles! nil [])
                  (db/db-dispose-connection! db)
                  (#'install/delete-tree! (.toPath root))))))

(defdescribe
  legacy-loose-scan
  (it "does not prepare loose files or globs in the compiled loader when a runtime owns them"
      (with-old-store
        (fn [root _]
          (let [directory (config/global-extensions-dir)
                loose (io/file directory "loose.py")
                extra (io/file root "extra" "from_glob.py")
                scope {:dirs [directory] :global true :entries [{:source (str (io/file root "extra" "*.py"))}]}]
            (doseq [file [loose extra]]
              (io/make-parents file)
              (spit file ""))
            (with-redefs-fn {#'packages/descriptor (constantly {"discovery" {"include" ["*.py"]}})
                             #'pyx/extension-plan (fn [_] (throw (ex-info "Unplanned fixture." {})))}
              (fn []
                (expect (empty? (:files (#'pyx/prepare-scope-scan! scope))))
                (expect (= [loose extra] (:files (#'pyx/prepare-scope-scan!
                                                  (assoc scope :unmanaged? true))))))))))))

(defdescribe
  legacy-receipt-cutover
  (it
    "migrates two exact receipts once and keeps state, settings, approval and one tool"
    (when-not (.startsWith (System/getProperty "os.name") "Windows")
      (with-old-store
        (fn [root db]
          (let [id
                @#'worker-test/runtime-id

                store
                (config/global-extensions-dir)

                rows
                (mapv #(old-source! root id % old-revision) ["first-fixture" "second-fixture"])

                config-rows
                (into {} (map (juxt :name :spec)) rows)

                records
                (into {} (map (juxt :name :record)) rows)

                sources
                (into {} (map (juxt #(get-in % [:receipt "repository_url"]) :project)) rows)

                receipts
                (io/file store ".sync.json")

                fetches
                (atom [])

                legacy
                (atom nil)

                legacy-code
                (atom nil)

                env
                {:db-info db :runtime-id id :extension/package-scope ::migration-session}

                start!
                (fn []
                  (#'server/prepare-startup-extensions!)
                  (catalog/session-extensions env))]

            (spit receipts (wire/json-str records))
            (paths/spit-private! (config/state-path)
                                 "toggles:\n  first_fixture_label: User choice\n")
            (extension/with-context {:env env :ext {:ext/name "first-fixture"}}
                                    (services/dispatch! "state-set" {"key" "count" "value" 12} {}))
            (if-let [archive (fixture/archive id)]
              (packages/register! (fixture/unpack! archive (io/file root "runtime")))
              (#'worker-test/stage-runtime! (io/file root "runtimes")))
            (with-redefs-fn
              {#'install/checkout! (fn [repository revision ^File checkout]
                                     (swap! fetches conj [repository revision])
                                     (let [^File project (get sources repository)]
                                       (doseq [f ["vis-extension.json" "extension.py"]]
                                         (io/copy (io/file project f) (io/file checkout f)))))
               #'install/catalog-releases! (fn [& _]
                                             (throw (AssertionError.
                                                      "Migration must not select a release.")))
               #'config/extension-package-scopes
               (constantly [{:scope "global" :directory (str store) :packages config-rows}])
               #'pyx/package-operation (fn [& args]
                                         (reset! legacy-code args)
                                         [])
               legacy-loader (fn [_]
                               (reset! legacy (#'pyx/scan [store]))
                               (pyx/sync-packages! {:global true :trust true :frozen true}))}
              (fn []
                (expect (= 2 (count (#'pyx/scan [store]))))
                (expect (= ["would-migrate" "would-migrate"]
                           (mapv #(get % "status") (install/sync! id {:dry-run true}))))
                (expect (empty? @fetches))
                (let [results (install/sync! id {:trust true})]
                  (expect (= ["migrated" "migrated"] (mapv #(get % "status") results))
                          (pr-str results)))
                (let [installed
                      (install/installed id store)

                      approvals
                      (mapv #(install/approved-install id %) installed)]

                  (expect (= [old-revision old-revision] (mapv #(get % "revision") approvals)))
                  (expect (every? #(true? (get % "trust")) approvals))
                  (expect (every? #(get % "managed") installed))
                  (expect (= records (wire/parse-json (slurp receipts))))
                  (dotimes [_ 2]
                    (let [specs (start!)
                          tool (get-in (first specs)
                                       [:ext/engine :ext.engine/symbols 0 :ext.symbol/fn])]

                      (expect (= ["first-fixture" "second-fixture"] (mapv :ext/name specs)))
                      (expect (= [1 1]
                                 (mapv #(count (get-in % [:ext/engine :ext.engine/symbols]))
                                       specs)))
                      (expect (empty? @legacy))
                      (expect (nil? @legacy-code))
                      (expect (= {"state" 12 "setting" "User choice"} (:result (tool env))))
                      (expect (= ["show-first-fixture" "show-second-fixture"]
                                 (mapv #(get-in % [:ext/slash-commands 0 :slash/name]) specs)))
                      (catalog/close!)))
                  (expect (= ["current" "current"]
                             (mapv #(get % "status") (install/sync! id {:trust true}))))
                  (expect (= 2 (count @fetches)))
                  (expect (= approvals (mapv #(install/approved-install id %) installed)))
                  (install/remove! id "first-fixture" store)
                  (expect (empty? (#'pyx/scan [store])))))))))))
  (it "keeps an unmappable pin in the legacy catalog with a clear notice"
      (with-old-store
        (fn [root _]
          (let [id
                @#'worker-test/runtime-id

                store
                (config/global-extensions-dir)

                {:keys [name spec entry]}
                (old-source! root id "unmappable" old-revision)

                configured
                (assoc spec "revision" (apply str (repeat 40 "b")))]

            (with-redefs-fn
              {#'packages/descriptor (constantly {"roles" ["extension"]})
               #'install/checkout! (fn [& _]
                                     (throw (AssertionError. "Do not fetch a different pin.")))
               #'config/extension-package-scopes
               (constantly [{:scope "global" :directory (str store) :packages {name configured}}])}
              (fn []
                (let [[result] (install/sync! id {:trust true})]
                  (expect (= "legacy" (get result "status")))
                  (expect (str/includes? (get result "error")
                                         "does not match the configured source or pin"))
                  (expect (empty? (install/installed id store)))
                  (expect (nil? (legacy-store/migration store name)))
                  (expect (= [entry]
                             (mapv #(.getCanonicalFile ^File %) (#'pyx/scan [store]))))))))))))


(defdescribe
  legacy-inventory-test
  (it
    "reads scoped entries and exact local receipts without staging or running code"
    (when-not (.startsWith (System/getProperty "os.name") "Windows")
      (with-old-store
        (fn [^File root _]
          (let [id
                @#'worker-test/runtime-id

                cwd
                (io/file root "current-project")

                known
                (io/file root "known-project")

                cwd-dir
                (io/file cwd ".vis" "extensions")

                known-root
                (io/file known ".vis")

                known-dir
                (io/file known-root "extensions")

                shared
                (old-source! root id "same-id" old-revision)

                missing
                (old-source! known-root id "same-id" old-revision)

                source
                (io/file cwd "source" "extension.py")

                loose
                (io/file cwd-dir "loose.py")

                alias
                (io/file cwd-dir "alias.py")

                forbidden
                (fn [& _]
                  (throw (AssertionError. "Inventory must only read metadata.")))]

            (.mkdirs cwd-dir)
            (.mkdirs (.getParentFile source))
            (spit loose "raise AssertionError('Do not run this file')")
            (spit source "raise AssertionError('Do not run this file')")
            (spit (io/file cwd-dir "test_unused.py") "raise AssertionError()")
            (spit (io/file cwd-dir ".hidden.py") "raise AssertionError()")
            (Files/createSymbolicLink (.toPath alias) (.toPath loose) no-attributes)
            (Files/createSymbolicLink (.toPath (io/file known-dir "linked-store"))
                                      (.toPath (io/file known-dir "same-id"))
                                      no-attributes)
            (Files/delete (.toPath (io/file ^File (:project missing) "receipt.json")))
            (spit (io/file cwd "vis.yml") "extensions:\n  declared:\n    source: 'other/*.py'\n")
            (spit
              (io/file cwd ".vis" "config.yml")
              "extensions:\n  declared:\n    source: '../source/extensio?.py'\n  bad-glob:\n    source: '../**/extension.py'\n")
            (binding [workspace/*workspace-root* (str cwd)]
              (with-redefs-fn {#'config/config-dir (constantly (str (io/file root "home")))
                               #'install/checkout! forbidden
                               #'install/catalog-releases! forbidden
                               #'install/install-runtime-package! forbidden
                               legacy-loader forbidden}
                (fn []
                  (let [inventory (install/legacy-inventory id [(str known) (str cwd)] {})
                        [global-scope current-scope known-scope] inventory
                        [[candidate] current-rows [linked blocked]] (map :rows inventory)]

                    (expect (= [nil (str cwd) (str known)] (mapv :project-root inventory)))
                    (expect (= "global" (:scope global-scope)))
                    (expect (= "project" (:scope current-scope) (:scope known-scope)))
                    (expect (= "same-id" (:name candidate) (:name blocked)))
                    (expect (= "candidate" (:status candidate)))
                    (expect (str/includes? (:remedy candidate)
                                           "vis extension sync --trust --global"))
                    (expect (= "blocked" (:status linked) (:status blocked)))
                    (expect (str/includes? (:error linked) "not a legacy version link"))
                    (expect (str/includes? (:error blocked) "link or receipt is not valid"))
                    (expect (= [["loose file" "symbolic link"] ["loose file" "loose"]
                                ["configured glob" "blocked"] ["configured glob" "loose"]]
                               (mapv (juxt :kind :status) current-rows)))
                    (expect (= (str source) (:path (last current-rows))))
                    (expect (not (.exists (io/file root "extensions" ".runtimes"))))
                    (expect (= [(str cwd)]
                               (mapv :project-root
                                     (install/legacy-inventory id [(str known)] {:project true}))))
                    (Files/delete (.toPath (io/file ^File (:project shared) "vis-extension.json")))
                    (let [row (first (:rows (first
                                              (install/legacy-inventory id [] {:global true}))))]
                      (expect (= "blocked" (:status row)))
                      (expect (str/includes? (:error row) "vis-extension.json")))))))))))))
