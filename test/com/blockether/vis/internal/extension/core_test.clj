(ns com.blockether.vis.internal.extension.core-test
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.config.runtime-settings :as rt]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.activity.event :as activity-event]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.document :as contract-document]
            [com.blockether.vis.internal.loop.iteration :as iteration]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]]
            [taoensso.telemere :as tel]))

(defn- sample-channel-fn [& _] nil)

(defdescribe
  project-extension-catalog-test
  (it
    "isolates overrides, providers, metadata and callbacks between projects"
    (with-redefs-fn {#'extension/extension-registry (atom {})
                     #'extension/extension-order (atom [])
                     #'extension/project-extensions (atom {})
                     #'registry/provider-registry (atom {})
                     #'registry/project-providers (atom {})}
      (fn []
        (let [root-a
              (workspace/normalize-root "target/project-catalog-a")

              root-b
              (workspace/normalize-root "target/project-catalog-b")

              catalog
              (fn [label provider-id tag]
                {:ext/name "test.project-catalog"
                 :ext/description "Project catalog fixture"
                 :ext/engine {:ext.engine/alias 'fixture
                              :ext.engine/symbols [{:ext.symbol/symbol 'read
                                                    :ext.symbol/tag tag
                                                    :ext.symbol/doc "Read the fixture value."
                                                    :ext.symbol/arglists '[[]]
                                                    :ext.symbol/activity (presenter/for-tool :cat)
                                                    :ext.symbol/fn (fn []
                                                                     label)}]}
                 :ext/providers [{:provider/id provider-id :provider/label label}]
                 :ext/op-hooks [{:op :project-catalog-read
                                 :fn (fn [_ _ _ result]
                                       (update result :result conj label))}]
                 :ext/network-filters [(fn [_]
                                         {:label label :root (str (workspace/cwd))})]
                 :ext/slash-commands [{:slash/name "fixture"
                                       :slash/doc "Read the fixture value."
                                       :slash/run-fn (fn [_]
                                                       {:slash/status :ok :slash/body label})}]})

              global
              (catalog "Global" :global-only :observation)

              a
              (catalog "A" :only-a :observation)

              b
              (catalog "B" :only-b :mutation)]

          (try (extension/register-extension! global)
               (registry/register-provider! {:provider/id :inherited :provider/label "Inherited"})
               (extension/set-project-extensions! root-a [a])
               (extension/set-project-extensions! root-b [b])
               (doseq [[root ext label provider-id tag] [[root-a a "A" :only-a :observation]
                                                         [root-b b "B" :only-b :mutation]]]
                 (let [env {:workspace/root root :extensions (atom [ext])}]
                   (extension/with-context
                     {:env env}
                     (expect (= [(:ext/providers ext)]
                                (mapv :ext/providers (extension/registered-extensions))))
                     (expect (= #{:inherited provider-id}
                                (set (map :provider/id (registry/registered-providers)))))
                     (expect (= label (:provider/label (registry/provider-by-id provider-id))))
                     (expect (nil? (registry/provider-by-id :global-only)))
                     (let [op (keyword (#'extension/tool-call-name ext 'read))]
                       (expect (= tag (extension/op-tag op)))
                       (expect (= tag (get (extension/op-tag-index) op))))
                     (expect (= {:slash/status :ok :slash/body label}
                                ((get-in ext [:ext/slash-commands 0 :slash/run-fn]) {}))))
                   (expect (= [label]
                              (:result (#'extension/run-op-after-hooks
                                        :project-catalog-read
                                        env
                                        []
                                        (extension/success {:result []})))))
                   (expect (= {:label label :root root}
                              ((last (extension/network-filters env)) {})))))
               (extension/set-project-extensions! root-a [])
               (binding [workspace/*workspace-root* root-a]
                 (expect (= [(:ext/providers global)]
                            (mapv :ext/providers (extension/registered-extensions))))
                 (expect (= "Global" (:provider/label (registry/provider-by-id :global-only)))))
               (binding [workspace/*workspace-root* root-b]
                 (expect (= [(:ext/providers b)]
                            (mapv :ext/providers (extension/registered-extensions)))))
               (finally (extension/deregister-extension! "test.project-catalog")))))))
  (it "rejects project slash collisions without replacing its last valid catalog"
      (let [root
            (workspace/normalize-root "target/project-collision")

            slash
            {:slash/name "project-collision"
             :slash/doc "Read the fixture."
             :slash/run-fn (fn [_]
                             {:slash/status :ok})}

            a
            {:ext/name "test.project-a" :ext/description "A" :ext/slash-commands [slash]}

            b
            (assoc a :ext/name "test.project-b")]

        (try (extension/set-project-extensions! root [a])
             (expect (= :extension/slash-path-collision
                        (try (extension/set-project-extensions! root [a b])
                             nil
                             (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
             (binding [workspace/*workspace-root* root]
               (expect (= ["test.project-a"]
                          (filterv #{"test.project-a" "test.project-b"}
                            (mapv :ext/name (extension/registered-extensions))))))
             (finally (extension/set-project-extensions! root []))))))

(defdescribe
  project-extension-settings-test
  ;; #302: project extension settings reach only their project's settings.
  (it
    "keeps project settings in their project and rejects an id another owner holds"
    (let [root
          (workspace/normalize-root "target/project-settings")

          setting
          (fn [id]
            {:id id :label "Fixture" :default false :scopes ["global" "project" "session"]})

          a
          {:ext/name "test.project-settings-a"
           :ext/description "A"
           :ext/toggles [(setting "project_settings_fixture")]}

          failure
          (fn [extensions]
            (try (extension/set-project-extensions! root extensions)
                 nil
                 (catch clojure.lang.ExceptionInfo e
                   [(ex-message e) (select-keys (ex-data e) [:type :owner])])))]

      (try (extension/set-project-extensions! root [a])
           (expect (nil? (toggles/toggle-spec "project_settings_fixture")))
           (expect (= {:owner "test.project-settings-a" :scopes ["project" "session"]}
                      (select-keys (toggles/target-toggle-spec root "project_settings_fixture")
                                   [:owner :scopes])))
           (expect
             (= ["Setting id 'project_settings_fixture' already belongs to test.project-settings-b"
                 {:type :extension/setting-collision :owner "test.project-settings-b"}]
                (failure [a (assoc a :ext/name "test.project-settings-b")])))
           (expect (= ["Setting id 'provider_fallback' already belongs to Vis"
                       {:type :extension/setting-collision :owner "Vis"}]
                      (failure [(assoc a :ext/toggles [(setting "provider_fallback")])])))
           (expect (= "test.project-settings-a"
                      (:owner (toggles/target-toggle-spec root "project_settings_fixture"))))
           (finally (extension/set-project-extensions! root [])))))
  (it
    "replaces a global extension's settings with those of its project version"
    (let [root
          (workspace/normalize-root "target/project-settings-override")

          global
          {:ext/name "test.project-settings-override"
           :ext/description "Global"
           :ext/toggles [{:id "override_fixture_kept" :label "Global kept" :default true}
                         {:id "override_fixture_dropped" :label "Dropped" :default true}]}

          ids
          (fn [root]
            (set (keep #{"override_fixture_kept" "override_fixture_dropped"}
                       (map :id (toggles/target-toggles root)))))]

      (try
        (extension/register-extension! global)
        (extension/set-project-extensions!
          root
          [(assoc global
             :ext/description "Project"
             :ext/toggles [{:id "override_fixture_kept" :label "Project kept" :default false}])])
        (expect (= #{"override_fixture_kept" "override_fixture_dropped"} (ids nil)))
        (expect (= #{"override_fixture_kept"} (ids root)))
        (expect (= "Project kept"
                   (:label (toggles/target-toggle-spec root "override_fixture_kept"))))
        (expect
          (= "Setting id 'override_fixture_kept' already belongs to test.project-settings-override"
             (try (extension/register-extension! (assoc global
                                                   :ext/name "test.project-settings-other"))
                  nil
                  (catch clojure.lang.ExceptionInfo e (ex-message e)))))
        (finally (extension/set-project-extensions! root [])
                 (extension/deregister-extension! "test.project-settings-override")
                 (extension/deregister-extension! "test.project-settings-other")
                 (toggles/unregister-owner! "test.project-settings-override"))))))

(defdescribe
  summary-only-activity-registration-test
  (it
    "validates the policy and omits read bodies only from Activity, not the call result"
    (let [result
          "12:abc│ retained only for the caller"

          entry
          {:ext.symbol/symbol 'cat
           :ext.symbol/tag :observation
           :ext.symbol/doc "Read a file."
           :ext.symbol/arglists '[[path]]
           :ext.symbol/activity (presenter/for-tool :cat)
           :ext.symbol/fn (fn [_]
                            (extension/success {:result result}))}

          events
          (atom [])]

      (expect (#'extension/fn-symbol-entry? entry))
      (expect (not (#'extension/fn-symbol-entry?
                    (assoc-in entry [:ext.symbol/activity :summary-only] "yes"))))
      (binding [extension/*tool-event-sink*
                #(swap! events conj %)

                extension/*tool-event-context*
                (activity-event/context)]

        (expect (= result
                   ((get (extension/wrap-extension {:ext/name "test.summary-only"
                                                    :ext/engine {:ext.engine/symbols [entry]}}
                                                   {})
                         'cat)
                     "src/example.clj"))))
      (let [projection
            (-> @events
                activity/replay
                activity/presentation)

            row
            (first (:rows projection))]

        (expect (= 2 (count @events)))
        (expect (= "succeeded" (:state row)))
        (expect (empty? (:evidence row)))
        (expect (empty? (get-in row [:presentation :content])))
        (expect (not (contains? row :result-summary)))
        (expect (not (str/includes? (pr-str @events) "retained only for the caller")))))))

(defdescribe prompt-normalization-test
             (it "normalizes string and fn extension prompts"
                 (let [prompt-text
                       "\n\n    First line\n\n\n\n      Nested line\n"

                       string-ext
                       (extension/build-extension {:ext/name "test.prompt-string"
                                                   :ext/description "Test prompt string."
                                                   :ext/prompt-fn prompt-text})

                       fn-ext
                       (extension/build-extension {:ext/name "test.prompt-fn"
                                                   :ext/description "Test prompt fn."
                                                   :ext/prompt-fn (fn [_]
                                                                    prompt-text)})]

                   (expect (= "First line\n\n  Nested line" ((:ext/prompt-fn string-ext) {})))
                   (expect (= "First line\n\n  Nested line" ((:ext/prompt-fn fn-ext) {}))))))

(defdescribe ctx-contributions-test
             (it "binds active workspace root while building extension ctx"
                 (let [root
                       (.getCanonicalPath (java.io.File. "target/test-workspace-ctx"))

                       ext
                       {:ext/name "test.ctx-workspace"
                        :ext/ctx-fn (fn [_]
                                      {:project {:ctx-root workspace/*workspace-root*
                                                 :cwd (.getCanonicalPath (workspace/cwd))}})}

                       ctx
                       (extension/ctx-contributions {:workspace/root root} [ext])]

                   (expect (= root (get-in ctx [:project :ctx-root])))
                   (expect (= root (get-in ctx [:project :cwd])))))
             (it "reuses platform workers across context builds"
                 (let [ext {:ext/name "test.ctx-worker"
                            :ext/ctx-fn (fn [_]
                                          (let [thread (Thread/currentThread)]
                                            {"thread" (.threadId thread)
                                             "virtual" (.isVirtual thread)}))}
                       results (repeatedly 30 #(extension/ctx-contributions {} [ext]))]
                   (expect (every? #(false? (get % "virtual")) results))
                   (expect (< (count (set (map #(get % "thread") results))) 15))))
             ;; #396: the first callback of a Python extension starts its worker.
             (it "runs the callbacks in parallel and merges them in extension order"
                 (let [root
                       (.getCanonicalPath (java.io.File. "target/test-workspace-ctx"))

                       both
                       (java.util.concurrent.CountDownLatch. 2)

                       meet
                       (fn [_]
                         (.countDown both)
                         (.await both 5 java.util.concurrent.TimeUnit/SECONDS))

                       ext
                       (fn [n]
                         {:ext/name (str "test.ctx-parallel-" n)
                          :ext/ctx-fn
                          (fn [env]
                            {:met {n (meet env)} :root workspace/*workspace-root* :last n})})

                       ctx
                       (extension/ctx-contributions {:workspace/root root} [(ext 1) (ext 2)])]

                   (expect (= {1 true 2 true} (:met ctx)))
                   (expect (= root (:root ctx)))
                   (expect (= 2 (:last ctx)))))
             ;; One callback that started a Python worker never answered, and each
             ;; turn of the session waited on it without a limit.
             (it "drops a callback that exceeds the limit and keeps the other contributions"
                 (let [release
                       (java.util.concurrent.CountDownLatch. 1)

                       stuck
                       {:ext/name "test.ctx-stuck"
                        :ext/ctx-fn (fn [_]
                                      (.await release)
                                      {:stuck true})}

                       quick
                       {:ext/name "test.ctx-quick"
                        :ext/ctx-fn (fn [_]
                                      {:quick true})}

                       call
                       (fn [exts]
                         (deref (future (with-redefs [extension/ctx-contribution-limit-ms 100]
                                          (extension/ctx-contributions {} exts)))
                                3000
                                :blocked))]

                   (try (expect (= {} (call [stuck])))
                        (expect (= {:quick true} (call [stuck quick])))
                        (finally (.countDown release))))))

(defdescribe
  session-provider-kickoff-hooks-test
  (it
    "merges provider headers in registry order under extension context"
    (let [root
          (.getCanonicalPath (java.io.File. "target/test-session-hook-workspace"))

          environment
          {:session-id "session-1"
           :workspace/root root
           :router {:providers [{:id :alpha} {:id :beta}]}}

          provider
          {:id :alpha}

          observed
          (atom [])

          hook-ext
          (fn [ext-name headers]
            {:ext/name ext-name
             :ext/hooks [{:id :test/session-headers
                          :doc "Contribute test session headers."
                          :phase :session_provider_kickoff
                          :fn (fn [ctx]
                                (swap! observed conj
                                  [(extension/current-extension-id)
                                   (= environment extension/*current-environment*)
                                   workspace/*workspace-root* (:phase ctx)
                                   (= environment (:environment ctx)) (= provider (:provider ctx))])
                                {:llm-headers headers})}]})

          headers
          (extension/session-provider-kickoff-llm-headers
            environment
            [(hook-ext "test.session-first" {"first" "one" "shared" "first"})
             (hook-ext "test.session-second" {"second" "two" "shared" "second"})]
            provider)]

      (expect (= {"first" "one" "second" "two" "shared" "second"} headers))
      (expect (= [["test.session-first" true root :session_provider_kickoff true true]
                  ["test.session-second" true root :session_provider_kickoff true true]]
                 @observed))))
  (it "rejects malformed provider kickoff header contributions"
      (let [failure (try (extension/session-provider-kickoff-llm-headers
                           {:router {:providers [{:id :alpha}]}}
                           [{:ext/name "test.session-invalid"
                             :ext/hooks [{:id :test/session-headers
                                          :doc "Return malformed test session headers."
                                          :phase :session_provider_kickoff
                                          :fn (fn [_]
                                                {:llm-headers {"empty" ""}})}]}]
                           {:id :alpha})
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (expect (= :extension/invalid-session-provider-kickoff-hook-return (:type failure)))))
  (it "adds hook and provider identity when a provider kickoff callback throws"
      (let [failure (try (extension/session-provider-kickoff-llm-headers
                           {:router {:providers [{:id :alpha}]}}
                           [{:ext/name "test.session-throws"
                             :ext/hooks [{:id :test/session-headers
                                          :doc "Throw while building test session headers."
                                          :phase :session_provider_kickoff
                                          :fn (fn [_]
                                                (throw (ex-info "callback failed" {})))}]}]
                           {:id :alpha})
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
        (expect (= {:type :extension/session-provider-kickoff-hook-failed
                    :extension "test.session-throws"
                    :hook :test/session-headers
                    :phase :session_provider_kickoff
                    :provider-id :alpha}
                   failure)))))

(defdescribe
  channel-contributions-test
  (it "extension accepts channel contributions and derives channel kind"
      (let [ext (extension/build-extension {:ext/name "test.channel-contribution"
                                            :ext/description "Test channel contribution."
                                            :ext/channel-contributions
                                            {:tui.slot/commands [{:id :test/command
                                                                  :fn #'sample-channel-fn}]}})]
        (expect (= "channels" (:ext/kind ext)))
        (expect (= {:tui.slot/commands [{:id :test/command :fn #'sample-channel-fn}]}
                   (:ext/channel-contributions ext)))))
  (it "normalizes slot keys into channel-id and slot fields"
      (with-redefs [extension/registered-extensions
                    (fn []
                      [{:ext/channel-contributions
                        {:tui.slot/commands [{:id :voice/input :fn #'sample-channel-fn}]
                         :api.slot/preamble [{:id :api/preamble :fn #'sample-channel-fn}]}}])]
        (expect
          (= [{:id :voice/input :fn #'sample-channel-fn :channel-id :tui :slot :tui.slot/commands}]
             (extension/channel-contributions-for :tui :tui.slot/commands)))
        (expect (= [:tui.slot/commands] (mapv :slot (extension/channel-contributions-for :tui)))))))

(defdescribe
  slash-command-registration-test
  (it "slash path collisions across extensions are rejected at register-extension! time"
      ;; The union of `:ext/slash-commands` across all registered
      ;; extensions must contain unique `[parent name]`
      ;; paths. A second extension that declares the same path as an
      ;; already-registered extension is refused. Hot reload of the
      ;; SAME extension id is still allowed because its prior entry is
      ;; excluded from the conflict scan.
      (try (extension/register-extension! {:ext/name "test.slash-collide-a"
                                           :ext/description "first owner of /probe"
                                           :ext/slash-commands [{:slash/name "probe"
                                                                 :slash/doc "probe original"
                                                                 :slash/run-fn (fn [_]
                                                                                 {:slash/status
                                                                                  :ok})}]})
           (let [thrown (try (extension/register-extension!
                               {:ext/name "test.slash-collide-b"
                                :ext/description "duplicate owner of /probe"
                                :ext/slash-commands [{:slash/name "probe"
                                                      :slash/doc "probe dup"
                                                      :slash/run-fn (fn [_]
                                                                      {:slash/status :ok})}]})
                             nil
                             (catch clojure.lang.ExceptionInfo e (ex-data e)))]
             (expect (= :extension/slash-path-collision (:type thrown)))
             (expect (= ["probe"]
                        (-> thrown
                            :collisions
                            first
                            :path))))
           ;; Hot-reload of the SAME id with the SAME path = allowed.
           (expect (some? (extension/register-extension!
                            {:ext/name "test.slash-collide-a"
                             :ext/description "reload owner of /probe"
                             :ext/slash-commands [{:slash/name "probe"
                                                   :slash/doc "probe reloaded"
                                                   :slash/run-fn (fn [_]
                                                                   {:slash/status :ok})}]})))
           (finally (extension/deregister-extension! "test.slash-collide-a")
                    (extension/deregister-extension! "test.slash-collide-b")))))

(defdescribe
  op-hook-test
  "Generic cross-cutting operation hooks: any extension may decorate an op it
   does NOT own, wired once at the invoke-symbol-wrapper chokepoint."
  (let [run-after
        @#'extension/run-op-after-hooks

        run-before
        @#'extension/run-op-before-hooks]

    (it "after-hooks compose: the result threads through each registered hook"
        (extension/register-op-hook! {:op :ophtest1
                                      :owner :a
                                      :fn (fn [_ _ _ r]
                                            (update-in r [:result :n] (fnil inc 0)))})
        (extension/register-op-hook! {:op :ophtest1
                                      :owner :b
                                      :fn (fn [_ _ _ r]
                                            (update-in r [:result :n] (fnil inc 0)))})
        (let [out (run-after :ophtest1 {} [] (extension/success {:result {:n 0}}))]
          (expect (= 2 (get-in out [:result :n])))))
    (it "registration is idempotent per owner+phase — re-register REPLACES, no dup"
        (extension/register-op-hook! {:op :ophtest2
                                      :owner :a
                                      :fn (fn [_ _ _ r]
                                            (assoc-in r [:result :v] 1))})
        (extension/register-op-hook! {:op :ophtest2
                                      :owner :a
                                      :fn (fn [_ _ _ r]
                                            (assoc-in r [:result :v] 9))})
        (let [out (run-after :ophtest2 {} [] (extension/success {:result {}}))]
          (expect (= 9 (get-in out [:result :v])))
          (expect (= 1 (count (get (deref @#'extension/op-hooks) :ophtest2))))))
    (it "a throwing after-hook is SKIPPED (best-effort) and the result is unchanged"
        (extension/register-op-hook! {:op :ophtest3
                                      :owner :a
                                      :fn (fn [_ _ _ _]
                                            (throw (ex-info "boom" {})))})
        (let [base (extension/success {:result {:ok true}})]
          (expect (= base (run-after :ophtest3 {} [] base)))))
    (it "before-hooks can rewrite the args vector"
        (extension/register-op-hook! {:op :ophtest4
                                      :phase :before
                                      :owner :a
                                      :fn (fn [_ _ args]
                                            (conj (vec args) :extra))})
        (expect (= [:x :extra] (run-before :ophtest4 {} [:x]))))
    (it "around middleware wraps the call, catches a throw, and recovers"
        (extension/register-op-hook! {:op :ophtest5
                                      :phase :around
                                      :owner :a
                                      :fn (fn [_ _ args nxt]
                                            (try (nxt args) (catch Throwable _ :recovered)))})
        (expect (= :recovered
                   (extension/invoke-operation :ophtest5
                                               {}
                                               (fn [& _]
                                                 (throw (ex-info "boom" {})))
                                               [:x]))))
    (it "around middleware can RETRY with rewritten args (the don't-fail pattern)"
        (let [attempts (atom 0)]
          (extension/register-op-hook! {:op :ophtest6
                                        :phase :around
                                        :owner :a
                                        :fn (fn [_ _ args nxt]
                                              (try (nxt args) (catch Throwable _ (nxt [:fixed]))))})
          (let [f (fn [a]
                    (swap! attempts inc)
                    (if (= a :fixed) :ok (throw (ex-info "nope" {}))))]
            (expect (= :ok (extension/invoke-operation :ophtest6 {} f [:bad])))
            (expect (= 2 @attempts)))))
    ;; Performance report: each phase of one operation read the session settings
    ;; again, a store read per phase on every Python extension call.
    (it "reads the session settings once for all phases of one operation"
        (let [reads
              (atom 0)

              ext
              {:ext/name "test.op-settings"
               :ext/engine {:ext.engine/symbols ['probe]}
               :ext/op-hooks [{:op :ophtest-settings
                               :phase :around
                               :fn (fn [_ _ args nxt]
                                     (nxt args))}
                              {:op :ophtest-settings
                               :phase :after
                               :fn (fn [_ _ _ r]
                                     (assoc-in r [:result :after] true))}]}

              env
              {:extensions (atom [ext]) :db-info ::db :session-id "s1"}

              id
              (scoped/resource-id :engines "test.op-settings")]

          (with-redefs [scoped/values (fn [_ _]
                                        (swap! reads inc)
                                        {id "on"})]
            (expect (true? (get-in (extension/invoke-operation :ophtest-settings
                                                               env
                                                               (fn [& _]
                                                                 (extension/success {:result {}}))
                                                               [])
                                   [:result :after]))))
          (expect (= 1 @reads))))
    (it "routes declared hooks once and reads the current settings for each tool call"
        (let [seen (atom [])
              visits (atom [])
              enabled? (atom true)
              ext {:ext/name "test.hook-routing" :ext/engine {:ext.engine/alias 'routing}}
              entry {:ext.symbol/symbol 'probe
                     :ext.symbol/tag :observation
                     :ext.symbol/fn #(extension/success {:result :done})}
              names (#'extension/tool-op-keywords ext entry)
              hook (fn [op]
                     {:op op :phase :before
                      :fn (fn [_ _ args] (swap! seen conj op) args)})
              hooks (assoc ext :ext/op-hooks (mapv hook (concat [:other.* :*] (reverse names))))
              extensions (atom [hooks])
              env {:extensions extensions}
              hook-op @#'extension/hook-op]
          (with-redefs [scoped/engine-mode (fn ([_ _] "on") ([_ _ _] (if @enabled? "on" "off")))]
            (with-redefs-fn {#'extension/hook-op (fn [op] (when op (swap! visits conj op)) (hook-op op))}
              #(dotimes [_ 2]
                  (expect (= :done (extension/invoke-symbol-wrapper ext entry [] env)))))
            (expect (= (mapv :op (:ext/op-hooks hooks)) @visits))
            (expect (= (into [] cat (repeat 2 (conj (vec names) :*))) @seen))
            (reset! seen [])
            (reset! enabled? false)
            (extension/invoke-symbol-wrapper ext entry [] env)
            (expect (empty? @seen))
            (reset! enabled? true)
            (reset! extensions [(assoc ext :ext/op-hooks [(hook :*)])])
            (extension/invoke-symbol-wrapper ext entry [] env)
            (expect (= [:*] @seen)))))
    ;; Regression: `invoke-operation` and the tool wrapper both ran the :after
    ;; hooks, so a guard re-parsed every patched file twice.
    (it "runs each after hook once for a tool call"
        (let [calls
              (atom 0)

              ext
              {:ext/name "test.after-once"}

              entry
              {:ext.symbol/symbol 'probe
               :ext.symbol/tag :observation
               :ext.symbol/fn (fn []
                                (extension/success {:result :done}))}]

          (extension/register-op-hook! {:op (keyword (#'extension/tool-call-name ext 'probe))
                                        :owner :after-once
                                        :fn (fn [_ _ _ r]
                                              (swap! calls inc)
                                              r)})
          (try (expect (= :done (extension/invoke-symbol-wrapper ext entry [] {})))
               (finally (extension/unregister-op-hooks-for-owner! :after-once)))
          (expect (= 1 @calls))))
    (it
      "a gate hook on a tool refuses the call, and neither the tool nor an after hook runs"
      (let [ran
            (atom [])

            ext
            {:ext/name "test.gate-tool"}

            entry
            {:ext.symbol/symbol 'guarded
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn [& _]
                              (swap! ran conj :tool)
                              (extension/success {:result :done}))}

            op
            (keyword (#'extension/tool-call-name ext 'guarded))]

        (extension/register-op-hook! {:op op
                                      :owner :gate-tool
                                      :phase :gate
                                      :fn (fn [_ op-kw ctx]
                                            (swap! ran conj [:gate op-kw ctx])
                                            "Secrets stay private.")})
        (extension/register-op-hook! {:op op
                                      :owner :gate-tool
                                      :fn (fn [_ _ _ r]
                                            (swap! ran conj :after)
                                            r)})
        (try (let [failure (try (extension/invoke-symbol-wrapper ext entry ["secret"] {})
                                (catch clojure.lang.ExceptionInfo e (ex-message e)))]
               (expect (= (str (name op) " blocked: Secrets stay private.") failure)))
             (finally (extension/unregister-op-hooks-for-owner! :gate-tool)))
        (expect (= [[:gate op {:op (name op) :args ["secret"]}]] @ran))))
    (it
      "runs a pattern hook once and gives it the name that a block calls"
      (let [seen
            (atom [])

            entry
            {:ext.symbol/symbol 'ptn.watch
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn []
                              (extension/success {:result :done}))}

            ext
            {:ext/name "test.pattern"
             :ext/engine {:ext.engine/alias 'ptn
                          :ext.engine/exact-symbol-names? true
                          :ext.engine/symbols [entry]}
             :ext/op-hooks (for [pattern [:ptn.* :other.*]]
                             {:op pattern
                              :phase :after
                              :fn (fn [_ op _ r]
                                    (swap! seen conj [:declared pattern op])
                                    r)})}]

        (doseq [pattern [:ptn.* :*.watch :other.*]]
          (extension/register-op-hook! {:op pattern
                                        :owner :pattern
                                        :phase :before
                                        :fn (fn [_ op args]
                                              (swap! seen conj [:registered pattern op])
                                              args)}))
        (try (with-redefs [scoped/values (fn [_ _]
                                           {})]
               (expect (= :done
                          (extension/invoke-symbol-wrapper
                            ext
                            entry
                            []
                            {:extensions (atom [ext]) :db-info ::db :session-id "s1"}))))
             (finally (extension/unregister-op-hooks-for-owner! :pattern)))
        (expect (= [[:registered :*.watch :ptn.watch] [:registered :ptn.* :ptn.watch]
                    [:declared :ptn.* :ptn.watch]]
                   @seen))))
    (it "sees registered pattern changes on the next call"
        (let [ext {:ext/name "test.pattern-changes" :ext/engine {:ext.engine/alias 'changes}}
              entry {:ext.symbol/symbol 'probe
                     :ext.symbol/tag :observation
                     :ext.symbol/fn #(extension/success {:result :initial})}
              call #(extension/invoke-symbol-wrapper ext entry [] {})
              add! (fn [value]
                     (extension/register-op-hook! {:op :changes_* :owner ::pattern-changes
                                                   :fn (fn [_ _ _ result] (assoc result :result value))}))]
          (try
            (expect (= :initial (call)))
            (add! :first)
            (expect (= :first (call)))
            (add! :second)
            (expect (= :second (call)))
            (finally (extension/unregister-op-hooks-for-owner! ::pattern-changes)))
          (expect (= :initial (call)))))
    (it
      "gives the hooks of a door the call of its handle, and never the door"
      (let [seen
            (atom [])

            got
            (atom nil)

            ext
            {:ext/name "test.door" :ext/engine {:ext.engine/alias 'door}}

            entry
            {:ext.symbol/symbol 'call
             :ext.symbol/tag :observation
             :ext.symbol/binding '__door__
             :ext.symbol/inject-env? true
             :ext.symbol/handles {:names (fn []
                                           ["srv"])
                                  :argv (fn [_]
                                          nil)
                                  :call (fn [_ [server tool arguments]]
                                          {:name (str server "." tool)
                                           :args [arguments]
                                           :argv (fn [[arguments]]
                                                   [server tool arguments])})}
             :ext.symbol/fn (fn [_env server tool arguments]
                              (reset! got [server tool arguments])
                              (extension/success {:result :done}))}]

        (doseq [op [:door/call :door_call :__door__]]
          (extension/register-op-hook! {:op op
                                        :owner :door
                                        :fn (fn [_ op _ r]
                                              (swap! seen conj [:door op])
                                              r)}))
        (extension/register-op-hook! {:op :srv.*
                                      :owner :door
                                      :phase :before
                                      :fn (fn [_ op [arguments]]
                                            (swap! seen conj [op arguments])
                                            [(assoc arguments "extra" 1)])})
        (extension/register-op-hook! {:op :srv.read
                                      :owner :door
                                      :fn (fn [_ op args r]
                                            (swap! seen conj [op args])
                                            r)})
        (try (expect (= :done
                        (extension/invoke-symbol-wrapper ext entry ["srv" "read" {"id" 1}] {})))
             (finally (extension/unregister-op-hooks-for-owner! :door)))
        (expect (= [[:srv.read {"id" 1}] [:srv.read [{"id" 1 "extra" 1}]]] @seen))
        (expect (= ["srv" "read" {"id" 1 "extra" 1}] @got))))
    (it "reports a hook on a door, and no hook on a handle or on a pattern of a tool"
        (let [hook
              (fn [op]
                {:op op
                 :phase :after
                 :fn (fn [_ _ _ r]
                       r)})

              ext
              {:ext/name "test.unmatched"
               :ext/engine {:ext.engine/alias 'door
                            :ext.engine/symbols [{:ext.symbol/symbol 'call
                                                  :ext.symbol/binding '__door__
                                                  :ext.symbol/handles {:names (fn []
                                                                                ["srv"])}}
                                                 {:ext.symbol/symbol 'look}]}
               :ext/op-hooks (map hook
                                  [:srv :srv.read :srv.* :s*.read :*.read :door_look :door_*
                                   :door/call :door_call :__door__ :srvx.read :other.* :door_lok
                                   :door.look])}]

          ;; A dotted name under a first name that no tool has can be a handle of
          ;; another session. A name under `door`, which has tools, is a mistake.
          (expect (= [["door/call" :door] ["door_call" :door] ["__door__" :door]
                      ["srvx.read" :scoped] ["other.*" :scoped] ["door_lok" nil] ["door.look" nil]]
                     (mapv (juxt :op :kind) (extension/unmatched-op-hooks [ext]))))))
    (it "runs a hook that names a handle with the hyphens of its server"
        ;; A block calls the tool `get-issue` of the MCP server `figma-dev` as
        ;; `figma_dev.get_issue`. A hook author writes the name of the configuration.
        (let [seen
              (atom [])

              ext
              {:ext/name "test.hyphen" :ext/engine {:ext.engine/alias 'door}}

              entry
              {:ext.symbol/symbol 'call
               :ext.symbol/tag :observation
               :ext.symbol/binding '__door__
               :ext.symbol/handles {:names (fn []
                                             ["figma_dev"])
                                    :argv (fn [_]
                                            nil)
                                    :call (fn [_ [server tool arguments]]
                                            {:name (str server "." tool)
                                             :args [arguments]
                                             :argv (fn [[arguments]]
                                                     [server tool arguments])})}
               :ext.symbol/fn (fn [_ _ _]
                                (extension/success {:result :done}))}

              hook
              (fn [op]
                {:op op
                 :owner :hyphen
                 :phase :before
                 :fn (fn [_ call args]
                       (swap! seen conj [op call])
                       args)})

              ops
              ["figma-dev.get-issue" "figma-dev.*"]]

          (run! (comp extension/register-op-hook! hook) ops)
          (try (extension/invoke-symbol-wrapper ext entry ["figma_dev" "get_issue" {"id" 1}] {})
               (finally (extension/unregister-op-hooks-for-owner! :hyphen)))
          (expect (= [["figma-dev.get-issue" :figma_dev.get_issue]
                      ["figma-dev.*" :figma_dev.get_issue]]
                     @seen))
          (expect (= []
                     (vec (extension/unmatched-op-hooks
                            [(assoc-in ext [:ext/engine :ext.engine/symbols] [entry])
                             {:ext/name "test.hyphen-hooks" :ext/op-hooks (map hook ops)}]))))))
    (it "runs a hook that names the Python block by the name of an older Vis"
        ;; Released language extensions hook `python_execution`, the old name of `py3`.
        (let [hook
              {:op "python_execution" :owner :legacy :phase :before :fn (fn [_ _ args] args)}]

          (try (expect (= :py3 (extension/register-op-hook! hook)))
               (finally (extension/unregister-op-hooks-for-owner! :legacy)))
          (expect (= [] (vec (extension/unmatched-op-hooks [{:ext/name "test.legacy" :ext/op-hooks [hook]}]))))))
    (it
      "asks the tool lists about the handle of a door, and never about the door"
      (let [asked
            (atom [])

            calls
            (atom 0)

            ext
            {:ext/name "test.door-list" :ext/engine {:ext.engine/alias 'door}}

            entry
            {:ext.symbol/symbol 'call
             :ext.symbol/tag :observation
             :ext.symbol/binding '__door__
             :ext.symbol/handles {:names (fn []
                                           ["srv"])
                                  :argv (fn [_]
                                          nil)
                                  :call (fn [_ [server tool]]
                                          {:name (str server "." tool)
                                           :args []
                                           :argv (fn [_]
                                                   [server tool])})}
             :ext.symbol/fn (fn [_ _]
                              (swap! calls inc)
                              (extension/success {:result :done}))}

            env
            {:config/tool-on? (fn [_ _ tool]
                                (swap! asked conj tool)
                                (not= "srv.write" tool))}

            call
            (fn [tool]
              (try (extension/invoke-symbol-wrapper ext entry ["srv" tool] env)
                   (catch clojure.lang.ExceptionInfo e [(:type (ex-data e)) (ex-message e)])))]

        (expect (= :done (call "read")))
        (expect (= [:tool/disabled "Tool is turned off in this session: srv.write."]
                   (call "write")))
        (expect (= 1 @calls))
        (expect (= ['call "srv.read" 'call "srv.write"] @asked))))
    (it "declarative :ext/op-hooks install on register and tear down on deregister"
        (try (extension/register-extension! {:ext/name "test.ophooks-ext"
                                             :ext/description "declarative op-hooks lifecycle"
                                             :ext/op-hooks [{:op :ophtest-decl
                                                             :phase :after
                                                             :fn (fn [_ _ _ r]
                                                                   r)}]})
             (let [hooks (get (deref @#'extension/op-hooks) :ophtest-decl)]
               (expect (= 1 (count hooks)))
               ;; owner derived from the ext name, no explicit :owner in the manifest
               (expect (= :ext/test.ophooks-ext (:owner (first hooks)))))
             (extension/deregister-extension! "test.ophooks-ext")
             (expect (nil? (get (deref @#'extension/op-hooks) :ophtest-decl)))
             (finally (extension/deregister-extension! "test.ophooks-ext"))))
    (it "drops a global hook when the replacement declares none"
        (let [ext {:ext/name "test.empty-hook-replacement" :ext/description "Hook replacement"}
              op ::empty-hook-replacement
              hook {:op op :phase :after :fn (fn [_ _ _ r] (assoc r :result :old-hook))}
              call #(:result (extension/invoke-operation op {} (fn [] (extension/success {:result :base})) []))]
          (try
            (extension/register-extension! (assoc ext :ext/op-hooks [hook]))
            (expect (= :old-hook (call)))
            (extension/register-op-hook! {:op op :owner :test.external-hook
                                          :phase :before :fn (fn [_ _ args] args)})
            (extension/register-extension! (assoc ext :ext/op-hooks []))
            (expect (= :base (call)))
            (expect (= [:test.external-hook] (mapv :owner (get @@#'extension/op-hooks op))))
            (finally
              (extension/unregister-op-hooks-for-owner! :test.external-hook)
              (extension/deregister-extension! (:ext/name ext))))))
    (it "uses only the current global hooks in registered patterns and in catalog revisions"
        (let [ext {:ext/name "test.hook-replacement" :ext/description "Hook replacement"}
              entry {:ext.symbol/symbol 'replacement.test
                     :ext.symbol/tag :observation
                     :ext.symbol/fn #(extension/success {:result [:base]})}
              tool {:ext/name "test.replacement-tool"}
              exact {:op :replacement.test :fn (fn [_ _ _ r] (update r :result conj :exact))}
              pattern {:op :replacement.* :fn (fn [_ _ _ r] (update r :result conj :pattern))}
              other {:op :*.test :fn (fn [_ _ _ r] (update r :result conj :other))}
              catalog (atom [])
              refresh! #(reset! catalog (extension/registered-extensions nil))
              call (fn [env] (extension/invoke-symbol-wrapper tool entry [] env))
              check! (fn [expected]
                       (refresh!)
                       (expect (= expected (call {})))
                       (expect (= expected (call {:extensions catalog}))))]
          (try
            (extension/register-extension! (assoc ext :ext/op-hooks [exact pattern]))
            (check! [:base :exact :pattern])
            (extension/register-extension! (assoc ext :ext/op-hooks [pattern]))
            (check! [:base :pattern])
            (extension/register-extension! (assoc ext :ext/op-hooks [other]))
            (check! [:base :other])
            (extension/deregister-extension! (:ext/name ext))
            (check! [:base])
            (finally (extension/deregister-extension! (:ext/name ext))))))
    (it "unregister-op-hooks-for-owner! dynamically tears down ALL of an owner's hooks"
        (extension/register-op-hook! {:op :ophtest-o1
                                      :owner :ext/zz
                                      :fn (fn [_ _ _ r]
                                            r)})
        (extension/register-op-hook! {:op :ophtest-o2
                                      :owner :ext/zz
                                      :fn (fn [_ _ _ r]
                                            r)})
        (extension/unregister-op-hooks-for-owner! :ext/zz)
        (expect (nil? (get (deref @#'extension/op-hooks) :ophtest-o1)))
        (expect (nil? (get (deref @#'extension/op-hooks) :ophtest-o2))))))

(defdescribe reload-hooks-test
             (it "runs every hook and isolates failures per id"
                 (let [ran (atom [])]
                   (extension/register-reload-hook! ::rh-ok
                                                    (fn []
                                                      (swap! ran conj :ok)))
                   (extension/register-reload-hook! ::rh-boom
                                                    (fn []
                                                      (throw (ex-info "boom" {}))))
                   (try (let [results (extension/run-reload-hooks!)]
                          (expect (= [:ok] @ran))
                          (expect (true? (:ok? (get results ::rh-ok))))
                          (expect (false? (:ok? (get results ::rh-boom))))
                          (expect (= "boom" (:error (get results ::rh-boom)))))
                        (finally
                          ;; neutralize the fixtures so other tests' /reload paths stay clean
                          (extension/register-reload-hook! ::rh-ok
                                                           (fn []
                                                             nil))
                          (extension/register-reload-hook! ::rh-boom
                                                           (fn []
                                                             nil))))))
             (it "re-registering an id replaces the hook (idempotent)"
                 (let [n (atom 0)]
                   (extension/register-reload-hook! ::rh-idem
                                                    (fn []
                                                      (swap! n inc)))
                   (extension/register-reload-hook! ::rh-idem
                                                    (fn []
                                                      (swap! n + 10)))
                   (try (extension/run-reload-hooks!)
                        (expect (= 10 @n))
                        (finally (extension/register-reload-hook! ::rh-idem
                                                                  (fn []
                                                                    nil)))))))

(def ^:private folded->pos #'com.blockether.vis.internal.extension.core/folded-kwargs->positional)

(defdescribe
  folded-kwargs->positional-test
  (it "all-kwargs on a shaped tool bind IDENTICALLY to positional"
      ;; a :call {:pos ["id"] :opt-pos ["n"]} tool — the reported defect:
      ;; `tool(id=…, n=…)` folded to one dict must expand to [id n].
      (expect (= ["lint" 100] (folded->pos {:pos ["id"] :opt-pos ["n"]} [{"id" "lint" "n" 100}])))
      (expect (= ["lint"] (folded->pos {:pos ["id"] :opt-pos ["n"]} [{"id" "lint"}])))
      ;; shell/{:opt-pos [cmd] :rest :opt}: leftover keys ride a trailing opts dict.
      (expect (= ["ls"] (folded->pos {:pos ["cmd"] :rest :opt} [{"cmd" "ls"}])))
      (expect (= ["ls" {"cwd" "/tmp"}]
                 (folded->pos {:pos ["cmd"] :rest :opt} [{"cmd" "ls" "cwd" "/tmp"}])))
      ;; an id+cmd shape folds to [id cmd], an op-only call folds to [id {op …}],
      ;; and a {:pos [id text] :rest :opt} shape folds to [id text].
      (expect (= ["x" "sleep 1"]
                 (folded->pos {:pos ["id"] :opt-pos ["cmd"] :rest :opt}
                              [{"id" "x" "cmd" "sleep 1"}])))
      (expect (= ["x" {"op" "stop"}]
                 (folded->pos {:pos ["id"] :opt-pos ["cmd"] :rest :opt} [{"id" "x" "op" "stop"}])))
      (expect (= ["x" "hi"]
                 (folded->pos {:pos ["id" "text"] :rest :opt} [{"id" "x" "text" "hi"}]))))
  (it "leaves everything ambiguous or already-correct untouched"
      ;; already positional — pass through verbatim.
      (expect (= ["lint" 100] (folded->pos {:pos ["id"] :opt-pos ["n"]} ["lint" 100])))
      ;; no :call shape — the generic single-dict tools keep their lone map.
      (expect (= [{"id" "lint"}] (folded->pos nil [{"id" "lint"}])))
      ;; a required :pos key missing — a genuine single-map positional, not kwargs.
      (expect (= [{"id" "x"}] (folded->pos {:pos ["id" "cmd"]} [{"id" "x"}])))
      ;; undeclared key with no :rest — do not silently drop it.
      (expect (= [{"id" "x" "bogus" 1}] (folded->pos {:pos ["id"]} [{"id" "x" "bogus" 1}])))
      ;; function-valued shape — cannot key-spread, leave as-is.
      (expect (= [{"id" "x"}]
                 (folded->pos (fn [_]
                                "src")
                              [{"id" "x"}])))
      ;; empty / multi-arg / non-map — never touched.
      (expect (= [] (folded->pos {:pos ["id"]} [])))
      (expect (= ["x" {"n" 1}] (folded->pos {:pos ["id"]} ["x" {"n" 1}]))))
  (it "keyword args bind after the leading positionals — issue #274"
      ;; `cat(path, start=…, end=…)`: the door appends the MARKED kwargs dict, and
      ;; the parameters the leading args did not fill take it — the same slots an
      ;; all-keyword or all-positional call reaches.
      (let [kw #(with-meta % {:com.blockether.vis.internal.extension.callbacks/keyword-arguments true})]
        (expect (= ["data.yml" 1 35]
                   (folded->pos {:pos ["path"] :opt-pos ["start" "end"]}
                                ["data.yml" (kw {"start" 1 "end" 35})])))
        (expect (= ["data.yml" 1]
                   (folded->pos {:pos ["path"] :opt-pos ["start" "end"]}
                                ["data.yml" (kw {"start" 1})])))
        ;; an UNMARKED trailing dict is a genuine positional — an MCP tool's own args.
        (expect (= ["linear" "get_issue" {"args" {"id" 7}}]
                   (folded->pos {:pos ["server"] :opt-pos ["tool" "args"]}
                                ["linear" "get_issue" {"args" {"id" 7}}])))
        ;; a :rest shape keeps the trailing opts dict its impl already expects.
        (expect (= ["fast" {"cwd" "/tmp"}]
                   (folded->pos {:lead-opt "mode" :rest :always} ["fast" (kw {"cwd" "/tmp"})])))
        ;; a SKIPPED optional cannot be spread positionally, exactly as in the
        ;; all-keyword case: the map passes through and the tool refuses it.
        (expect (= ["data.yml" {"end" 35}]
                   (folded->pos {:pos ["path"] :opt-pos ["start" "end"]}
                                ["data.yml" (kw {"end" 35})]))))))

;; ── ONE context for the extension and the session (issue #104) ────────────────
;;
;; Regression, issue #104: each callback site installed its OWN SUBSET of the
;; context. The turn hooks, the ctx contribution and the prompt/activation
;; callbacks bound the extension identity but NOT the session env, so anything
;; those callbacks raised — `vis.views.ask` above all — was session-less: the gateway
;; bridge had no session to append the request to and no surface ever drew it.
(defdescribe
  one-extension-context-test
  (it
    "every extension callback site runs inside the session's own context"
    (let [seen
          (atom [])

          snap
          (fn [site]
            (swap! seen conj
              {:site site
               :session-id (:session-id extension/*current-environment*)
               :root workspace/*workspace-root*
               :ext (extension/current-extension-id)})
            nil)

          phase-hook
          (fn [phase]
            {:id (keyword "one-context" (name phase))
             :phase phase
             :fn (fn [_ctx]
                   (snap phase))})

          ext
          {:ext/name "one-context-probe"
           :ext/hooks [(phase-hook :turn.answer/validate)]
           :ext/ctx-fn (fn [_env]
                         (snap :ext/ctx-fn)
                         {})
           :ext/prompt-fn (fn [_env]
                            (snap :ext/prompt-fn))
           :ext/activation-fn (fn [_env]
                                (snap :ext/activation-fn)
                                true)}

          root
          (workspace/normalize-root (System/getProperty "user.dir"))

          env
          {:session-id "sid-one-context" :workspace/root root :extensions (atom [ext])}]

      (iteration/final-answer-gate-error env 1 [] "an answer" [ext])
      (extension/ctx-contributions env [ext])
      (prompt/active-extensions env)
      (#'prompt/extensions-prompt-block env [ext] false)
      (expect (= #{:turn.answer/validate :ext/ctx-fn :ext/prompt-fn :ext/activation-fn}
                 (set (map :site @seen))))
      ;; ONE context: same session, same workspace, same identity, every site.
      (expect (every? (fn [s]
                        (= {:session-id "sid-one-context" :root root :ext "one-context-probe"}
                           (dissoc s :site)))
                      @seen))))
  (it "a callback handed no environment of its own keeps the caller's session"
      ;; Regression, issue #104: a caller with nothing to say about the session
      ;; passes an EMPTY env — `(prompt-fn {})`. That used to REPLACE the live
      ;; context with an empty map, so `vis.state` fell through to the
      ;; process-wide DB and `vis.views.ask` raised a session-less request. An empty
      ;; env is not a context: it inherits the ambient one, and only a real env
      ;; replaces it.
      (extension/with-context
        {:env {:session-id "sid-ambient" :db-info ::probe-db}}
        (expect (= "sid-ambient"
                   (extension/with-context {:env {}}
                                           (:session-id extension/*current-environment*))))
        (expect (= ::probe-db
                   (extension/with-context {:env nil} (:db-info extension/*current-environment*))))
        (expect (= "sid-inner"
                   (extension/with-context {:env {:session-id "sid-inner"}}
                                           (:session-id extension/*current-environment*))))))
  ;; Perf pass 2026-11: each extension callback of one render derived the
  ;; filesystem roots again.
  (it "derives the workspace view once for many callbacks of one environment"
      (let [calls
            (atom 0)

            roots
            workspace/env-filesystem-roots

            env
            {:session-id "sid-derived" :workspace/root "target/derived-a"}

            other
            {:session-id "sid-other" :workspace/root "target/derived-b"}]

        (with-redefs [workspace/env-filesystem-roots (fn [e]
                                                       (swap! calls inc)
                                                       (roots e))]
          (util/with-memo-scope
            (dotimes [_ 3]
              (extension/with-context {:env env} workspace/*filesystem-roots*))
            (expect (= (workspace/normalize-root "target/derived-b")
                       (extension/with-context {:env other} (str workspace/*workspace-root*))))))
        (expect (= 2 @calls)))))

;; ── plain :inject-env? symbols share invoke-symbol-wrapper with the session cwd ──
;;
;; Turn 10-13's bug (`shell` bypassing `with-context`) lived in
;; `run-native-handler`, the seam ONLY for symbols carrying an explicit
;; `:ext.symbol/handler`. Every plain `:inject-env? true` engine symbol
;; without a `:handler` never went through that seam at all: they dispatch
;; through `invoke-symbol-wrapper`, which has wrapped every call in
;; `with-context` since before this investigation started. This pins that the
;; SAME generic path resolves `workspace/*workspace-root*` from the call's own
;; `:workspace/root`, so a session's tools run against its own root, not the
;; process directory.
(defn root-cwd-probe
  "A plain engine-bound symbol: no :handler, :inject-env? true so the live env
   lands as its first argument."
  [env]
  (extension/success {:result {"root" (str workspace/*workspace-root*)
                               "env-root" (str (:workspace/root env))}}))

(defdescribe invoke-symbol-wrapper-workspace-root-test
             (it "binds workspace/*workspace-root* from :workspace/root for a plain engine symbol"
                 (let [session-root
                       (.getCanonicalPath (java.io.File. "target/test-root-cwd-probe"))

                       sym
                       (extension/symbol #'root-cwd-probe {:tag :observation :inject-env? true})

                       ext
                       {:ext/name "test.root-cwd-probe" :ext/engine {:ext.engine/symbols [sym]}}

                       result
                       (extension/invoke-symbol-wrapper ext sym [] {:workspace/root session-root})]

                   (expect (= session-root (get result "root")))
                   (expect (= session-root (get result "env-root"))))))

(defdescribe every-function-is-a-python-name-test
             (it "binds every doc-bearing symbol under a Python member path"
                 (let [docs
                       (extension/sandbox-symbol-docs)

                       bound
                       (set (keys (extension/builtin-sandbox-bindings (fn []
                                                                        nil))))]

                   (expect (seq docs))
                   (doseq [sym (keys docs)]
                     ;; Council is a dotted namespace; each path segment is a Python name.
                     (expect (re-matches #"[A-Za-z_][A-Za-z0-9_-]*(?:\.[A-Za-z_][A-Za-z0-9_-]*)*"
                                         (name sym))
                             (str sym)))
                   ;; Public doors have a page. Hidden raw transports do not.
                   (let [private (into #{}
                                       (comp (mapcat extension/ext-symbols)
                                             (filter #(and (:ext.symbol/raw? %) (:ext.symbol/hidden? %)))
                                             (map :ext.symbol/symbol))
                                       (extension/registered-extensions))]
                     (doseq [sym bound]
                       (expect (= (not (contains? private sym)) (contains? docs sym))
                               (str sym)))))))

(defdescribe
  symbol-signature-test
  ;; Before this, a bound tool reported the async trampoline's own `(*a, **k)`
  ;; and no docstring, so `inspect.signature(grep)` / `help(grep)`
  ;; could not show a single parameter the host declares for it.
  (it "reads a Python parameter list off the declared :call shape"
      (expect (= "(mode=None, **kwargs)"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                          :call {:lead-opt "mode" :rest :always}})))
      (expect (= "(server, tool=None, args=None)"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                          :call {:pos ["server"]
                                                                 :opt-pos ["tool" "args"]}}))))
  (it "falls back to the arglists, dropping the injected env and snake-casing"
      (expect (= "(command, opts=None, **kwargs)"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                          :arglists '([command] [command opts])})))
      (expect (= "(session_id=None, **kwargs)"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                          :arglists '([] [session-id])})))
      (expect (= "(id)"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                          :inject-env? true
                                                          :arglists '([env id])
                                                          :call {:pos ["id"]}}))))
  (it "answers nil when the entry declares nothing but a rest argument"
      (expect (nil? (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                             :arglists '([& args])})))
      (expect (nil? (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                             :inject-env? true
                                                             :arglists '([env & args])}))))
  (it "answers the EMPTY parameter list for a tool that takes nothing"
      ;; `council.threads()`. nil here would leave the sandbox reporting the async
      ;; trampoline's `(*a, **k)` — arguments the tool actually refuses.
      (expect (= "()"
                 (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn :arglists '([])})))
      (expect (= "()"
                 (extension/symbol-signature
                   #:ext.symbol{:fn sample-channel-fn :inject-env? true :arglists '([env])}))))
  (it "exposes declared option keys, requiredness and masked defaults"
      ;; #232 follow-up: generic **kwargs hid the host's registered call contract.
      (doseq [[entry expected]
              [[#:ext.symbol{:call {:pos ["content"] :rest :always}
                             :params [{:name "kind" :required? true} {:name "title"}]}
                "(content, *, kind, title=..., **kwargs)"]
               [#:ext.symbol{:call {:lead-opt "mode" :rest :always}
                             :params [{:name "mode"} {:name "code" :required? true} {:name "cwd"}]}
                "(mode=None, *, code, cwd=..., **kwargs)"]
               [#:ext.symbol{:call {:pos [] :rest :always} :params [{:name "group_id"}]}
                "(*, group_id=..., **kwargs)"]
               [#:ext.symbol{:call {:pos ["options"] :rest :always}
                             :params [{:name "query"} {:name "paths"}]}
                "(*, query=..., paths=..., **kwargs)"]
               [#:ext.symbol{:arglists '([command] [command opts])
                             :params [{:name "cwd"} {:name "env"}]}
                "(command, opts=None, *, cwd=..., env=..., **kwargs)"]
               [#:ext.symbol{:arglists '([id] [id opts])
                             :params [{:name "id" :required? true} {:name "lines"}]}
                "(id, opts=None, *, lines=..., **kwargs)"]]]
        (expect (= expected
                   (extension/symbol-signature (assoc entry :ext.symbol/fn sample-channel-fn))))))
  (it
    "does not add options to closed shapes or replace Python extension signatures"
    (expect (= "(message=None)"
               (extension/symbol-signature #:ext.symbol{:fn sample-channel-fn
                                                        :call {:lead-opt "message" :rest :never}
                                                        :params [{:name "message"}]})))
    ;; #273: a Python contract's signature already carries its annotations and
    ;; return; it ships verbatim.
    (expect
      (=
        "(name: str, /, *, loud: bool = ..., note: str | None = None) -> 'Results'"
        (extension/symbol-signature
          #:ext.symbol{:fn sample-channel-fn
                       :contract
                       {"signature"
                        "(name: str, /, *, loud: bool = ..., note: str | None = None) -> 'Results'"}
                       :call {:pos ["options"] :rest :always}
                       :params [{:name "ignored"}]}))))
  (it "signs the live registry's named options without duplicating leading arguments"
      (let [sigs (extension/sandbox-symbol-signatures)]
        (expect (str/includes? (get sigs 'bash) "cwd=..."))
        (expect (str/starts-with? (get sigs 'grep) "(*, query=..., paths=..."))
        (expect (str/starts-with? (get sigs 'council.publish) "(content, *, group_id=..., "))))
  (it "describes closed session and agent calls without imaginary keyword options"
      (let [sigs (extension/sandbox-symbol-signatures)]
        (doseq [[sym expected] {'read-session
                                "(target=None, *, view=..., search=..., turn=..., iteration=..., block=..., offset=..., limit=..., **kwargs)"
                                'get-session "(target=None)"
                                'list-sessions "(search=None, *, limit=..., cursor=..., **kwargs)"
                                'council.run "(tasks)"}]
          (expect (= expected (get sigs sym)) (str sym)))
        (expect (not-any? #(contains? sigs %) '[_bash-wait _bash-stop council.wait council.cancel]))
        (expect (str/includes? (get sigs '_bash-logs) "offset=..."))
        (expect (str/includes? (get sigs '_bash-type) "is_enter=..."))))
  ;; THE INVARIANT: prose can describe a verb, but only its parameter list says
  ;; what it takes, which of it is required and in what order. A tool that
  ;; declares neither a `:call` shape nor named arglists ships a documented
  ;; handle nobody can call from its own page.
  (it "every documented engine-bound tool declares its parameters"
      (let [sigs
            (extension/sandbox-symbol-signatures)

            unsigned
            (vec (sort (remove #(contains? sigs %) (keys (extension/sandbox-symbol-docs)))))]

        (expect (= [] unsigned) (str "tools with no declared parameters: " unsigned)))))

(defn- live-tool-entries
  "Engine-owned tools, excluding raw/hidden transports and Python extensions,
   whose public contracts come from their Python docstrings."
  []
  ;; Reading the docs table loads the built-in extensions, so the walk below sees
  ;; the same registry a live session does.
  (extension/sandbox-symbol-docs)
  (into []
        (comp (remove #(get-in % [:ext/engine :ext.engine/exact-symbol-names?]))
              (mapcat extension/ext-symbols)
              (filter :ext.symbol/fn)
              (remove :ext.symbol/raw?)
              (remove :ext.symbol/hidden?)
              (remove (fn [entry]
                        (str/starts-with? (str (:ext.symbol/symbol entry)) "_"))))
        (extension/registered-extensions)))

(defn- options-dict-entry?
  "The tool's whole contract lives INSIDE an options dict: its `:call` shape either
   appends the remaining keys (`:rest`) or takes one lone `\"options\"` positional,
   so the Python signature it reports can name none of them."
  [entry]
  (let [shape (:ext.symbol/call entry)]
    (and (map? shape) (or (some? (:rest shape)) (= ["options"] (:pos shape))))))

;; Regression: the system prompt sends a model to `fn.contract` for a result shape,
;; but only Python extensions carried one. `council.publish.contract` raised an
;; AttributeError and failed a Council recovery E2E run.
(defdescribe
  symbol-contract-test
  (it "derives a schema-valid contract from a host verb's declaration"
      (let [contract (extension/symbol-contract #:ext.symbol{:fn sample-channel-fn
                                                             :symbol 'council.publish
                                                             :doc "Publish one entry."
                                                             :tag :external
                                                             :result "`{entry_id, thread_id}`"
                                                             :call {:pos ["content"] :rest :always}
                                                             :params [{:name "kind" :required? true}
                                                                      {:name "title"}]}
                                                "council.publish")]
        (expect (contract-document/valid-json? "symbol" "callable" contract))
        (expect (= {"version" 1
                    "name" "council.publish"
                    "tag" "external"
                    "description" "Publish one entry."
                    "signature" "(content, *, kind, title=..., **kwargs)"
                    "returns" {"kind" "any" "name" "Any" "description" "`{entry_id, thread_id}`"}}
                   (dissoc contract "parameters")))
        (expect
          (= [["content" "positional_or_keyword" true false] ["kind" "keyword_only" true false]
              ["title" "keyword_only" false true] ["kwargs" "var_keyword" false false]]
             (mapv (juxt #(get % "name") #(get % "kind") #(get % "required") #(get % "has_default"))
                   (get contract "parameters"))))))
  (it "shows a None default as source and leaves a hidden default unrendered"
      (let [contract
            (extension/symbol-contract #:ext.symbol{:fn sample-channel-fn
                                                    :doc "Run a command."
                                                    :tag :mutation
                                                    :arglists '([command] [command opts])
                                                    :params [{:name "cwd"}]}
                                       "shell")

            by-name
            (into {} (map (juxt #(get % "name") identity)) (get contract "parameters"))

            default-view
            (juxt #(get % "default_source")
                  #(get % "default_is_none")
                  #(get % "has_default")
                  #(get % "required"))]

        (expect (contract-document/valid-json? "symbol" "callable" contract))
        (expect (= ["None" true true false] (default-view (by-name "opts"))))
        (expect (= [nil false true false] (default-view (by-name "cwd"))))
        (expect (= {"kind" "any" "name" "Any"} (get contract "returns")))))
  (it "keeps a declared Python contract and derives none without a callable"
      (let [declared {"version" 1 "name" "declared"}]
        (expect (= declared
                   (extension/symbol-contract #:ext.symbol{:fn sample-channel-fn :contract declared}
                                              "other")))
        (expect (nil? (extension/symbol-contract
                        #:ext.symbol{:doc "No callable." :tag :observation :arglists '([])}
                        "none")))
        (expect (nil? (extension/symbol-contract #:ext.symbol{:fn sample-channel-fn
                                                              :doc "Rest only."
                                                              :tag :observation
                                                              :arglists '([& args])}
                                                 "none")))))
  (it "gives every live tool a valid contract with its call line and raw result"
      (doseq [entry (live-tool-entries)]
        (let [sym (:ext.symbol/symbol entry)
              contract (extension/symbol-contract entry (str sym))]

          (expect (contract-document/valid-json? "symbol" "callable" contract) (str sym))
          (expect (= (extension/symbol-signature entry) (get contract "signature")) (str sym))
          (expect (= (:ext.symbol/result entry) (get-in contract ["returns" "description"]))
                  (str sym))))))

;; Regression, doc quality: a tool page used to be prose alone — 17 of the bound
 ;; tools never showed a single call, and an options-dict tool stated its required
 ;; keys nowhere `doc(name)` could reach, so the model learned them from refusals.
 ;; Call and key lines are structure rendered by `doc-corpus/entry-text`; the
 ;; document body itself remains the author-written prose.
(defdescribe
  symbol-doc-page-test
  (it "states each declared raw result unchanged, which the page prints under the call"
      (let [results (extension/sandbox-symbol-results)]
        (doseq [entry (live-tool-entries)]
          (let [sym (:ext.symbol/symbol entry)
                line (extension/symbol-result-line entry)]

            (expect (= (str "Raw result: " (:ext.symbol/result entry)) line) (str sym))
            (expect (= line (get results sym)) (str sym))))))
  (it "declares the key vocabulary of every options-dict tool"
      (let [dict-entries (filter options-dict-entry? (live-tool-entries))]
        (expect (seq dict-entries))
        (doseq [entry dict-entries]
          (let [sym (:ext.symbol/symbol entry)
                names (mapv :name (:ext.symbol/params entry))]

            (expect (seq names) (str sym " declares no :params — its keys are invisible"))
            (expect (= (distinct names) (seq names)) (str sym " repeats a key: " names))
            (doseq [n names]
              (expect (re-matches #"[a-z][a-z0-9_]*" n) (str sym " key " n)))))))
  (it "declares the keys in the CALL's order: the lead key first, then what cannot be omitted"
      (doseq [entry (filter options-dict-entry? (live-tool-entries))]
        (let [sym (:ext.symbol/symbol entry)
              params (:ext.symbol/params entry)
              names (mapv :name params)
              lead (:lead-opt (:ext.symbol/call entry))
              tail (if (and lead (some #{lead} names))
                     (vec (remove #(= lead (:name %)) params))
                     (vec params))
              flags (mapv (comp boolean :required?) tail)]

          (when (and lead (some #{lead} names))
            (expect (= lead (first names))
                    (str sym " leads the call with " lead " but declares " names)))
          (expect (= flags (vec (concat (filter true? flags) (remove true? flags))))
                  (str sym " declares an optional key before a required one: " names)))))
  (it "ships the keys line to the sandbox next to the signature, not inside the doc"
      (let [ks
            (extension/sandbox-symbol-keys)

            docs
            (extension/sandbox-symbol-docs)]

        (expect (str/starts-with? (str (get ks 'council.publish)) "Keys: ")
                (str (get ks 'council.publish)))
        (expect (str/includes? (str (get ks 'council.publish)) "reply_required")
                (str (get ks 'council.publish)))
        (expect (not (str/includes? (str (get docs 'council.publish)) (get ks 'council.publish))))
        (expect (every? #(str/starts-with? (str %) "Keys: ") (vals ks))))))

(defn activity-success-probe
  "Observed test operation that returns one canonical successful envelope."
  [_]
  (extension/success {:result {:ok true}}))

(defn activity-failure-probe
  "Observed test operation that fails before producing an envelope."
  [_]
  (throw (ex-info "probe failed" {:probe true})))

(defn activity-cancel-probe
  "Observed test operation interrupted like a cancelled host wait."
  [_]
  (throw (InterruptedException. "cancelled")))

(defn activity-interrupt-probe
  "Observed test operation that a stop interrupts: the exception has no message."
  [_]
  (throw (InterruptedException.)))

(defn activity-diff-probe
  "Observed write operation whose internal envelope carries renderer metadata."
  [_]
  (extension/success {:result "patched fixture.clj"
                      :metadata {:target {:resolved "fixture.clj"}
                                 :diff "@@ -1 +1 @@\n-before\n+after"
                                 :lines {"added" 0 "removed" 0 "modified" 1}}}))

(defn activity-content-probe
  "Observed test operation that publishes a presentation the contract refuses."
  [_]
  (extension/publish-activity! {"headline" "echo \"\bvis\b\"" "summary" "" "content" []})
  (extension/success {:result {:ok true}}))

(defdescribe
  refused-presentation-test
  ;; Regression, user report: a presentation the contract refuses blocked the whole call,
  ;; so `await bash('echo "\bvis\b"')` never ran. The picture is optional; the call is not.
  (it "runs the call whose start presentation the contract refuses"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-success-probe
                              {:tag :observation :activity {:headline "echo \"\bvis\b\""}})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            result
            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (extension/invoke-symbol-wrapper ext sym [{}] {}))]

        (expect (true? (:ok result)))
        (expect (= [:start :terminal] (mapv :phase @events)))
        (expect (nil? (:presentation (first @events))))
        (expect (every? nil? (map activity-event/event-error @events)))))
  (it "still fails the call when the writer refuses for another reason"
      ;; Regression, verifier report: the refusal guard swallowed every content error, so a
      ;; malformed invocation id reported success instead of failing the call.
      (let [sym
            (extension/symbol #'activity-content-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            failure
            (try (with-redefs [activity-event/content-event
                               (fn [& _]
                                 (throw (ex-info "Invalid Activity event: malformed invocation id"
                                                 {:type :activity/invalid-event})))]
                   (binding [extension/*tool-event-sink* (fn [_])]
                     (extension/invoke-symbol-wrapper ext sym [{}] {})))
                 nil
                 (catch Throwable t (ex-message t)))]

        (expect (= "Invalid Activity event: malformed invocation id" failure))))
  (it "keeps a running row when a published presentation is refused"
      (let [sym
            (extension/symbol #'activity-content-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            result
            (binding [extension/*tool-event-sink* (fn [_])]
              (extension/invoke-symbol-wrapper ext sym [{}] {}))]

        (expect (true? (:ok result))))))

(defdescribe
  invocation-lifecycle-event-test
  (it "carries exact argument identity from real invocation wrappers to the reader"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-success-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}]

        (binding [extension/*tool-event-sink*
                  #(swap! events conj %)

                  extension/*tool-event-context*
                  (activity-event/context)]

          (doseq [args [[{:query ["same"] :paths ["src"]}]
                        [(array-map :paths ["src"] :query ["same"])]
                        [{:query ["different"] :paths ["src"]}]]]
            (expect (:ok (extension/invoke-symbol-wrapper ext sym args {})))))
        (let [projection
              (-> @events
                  activity/replay
                  activity/presentation)

              groups
              (activity-contract/argument-groups (:rows projection))]

          (expect (activity-contract/valid-projection? projection))
          (expect (= [2 1] (mapv (comp count :rows) groups)))
          (expect (= 3 (get-in projection [:counts :succeeded])))
          (expect (= 6 (count @events))))))
  (it "emits exactly one start and public-success terminal"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-success-probe {:tag :observation :presenter :tests})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            result
            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (extension/invoke-symbol-wrapper ext sym [{}] {}))]

        (expect (true? (:ok result)))
        (expect (= [:start :terminal] (mapv :phase @events)))
        (expect (= [:tests :tests] (mapv :presenter @events)))
        (expect (= [:observation :observation] (mapv :classification @events)))
        (expect (= 1 (count (set (map :invocation-id @events)))))
        (expect (true? (:succeeded (second @events))))))
  (it "does not record Activity for a symbol that opts out"
      (doseq [[opts phases] [[{:record-activity? false} []]
                             [{} [:start :terminal]]]]
        (let [events
              (atom [])

              sym
              (extension/symbol #'activity-success-probe (assoc opts :tag :observation))

              ext
              {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

              result
              (binding [extension/*tool-event-sink* #(swap! events conj %)]
                (extension/invoke-symbol-wrapper ext sym [{}] {}))]

          (expect (true? (:ok result)))
          (expect (= phases (mapv :phase @events))))))
  (it "emits one failed terminal while preserving the thrown exception"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-failure-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            message
            (try (binding [extension/*tool-event-sink* #(swap! events conj %)]
                   (extension/invoke-symbol-wrapper ext sym [{}] {}))
                 nil
                 (catch Throwable t (ex-message t)))]

        (expect (= "probe failed" message))
        (expect (= [:start :terminal] (mapv :phase @events)))
        (expect (true? (:failed (second @events))))))
  (it "classifies interruption as cancellation rather than failure"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-cancel-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}]

        (try (binding [extension/*tool-event-sink* #(swap! events conj %)]
               (extension/invoke-symbol-wrapper ext sym [{}] {}))
             (catch Throwable _ nil))
        (expect (= 2 (count @events)))
        (expect (true? (:cancelled (second @events))))
        (expect (nil? (:failed (second @events))))))
  ;; Regression, user report: a stop is a failure too. The shell and editing error hooks turn
  ;; a user interrupt into a failure envelope, and Activity counts the stopped call as failed.
  (it "counts an interrupted failure envelope as a failed call"
      (let [events
            (atom [])

            interrupted
            (fn [_err _env _f _args]
              {:result (extension/failure {:result nil
                                           :metadata {:interrupted? true :status :interrupted}
                                           :error {:message "probe interrupted while running"}})})

            sym
            (extension/symbol #'activity-cancel-probe {:tag :observation :on-error-fn interrupted})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            message
            (try (binding [extension/*tool-event-sink* #(swap! events conj %)]
                   (extension/invoke-symbol-wrapper ext sym [{}] {}))
                 nil
                 (catch Throwable t (ex-message t)))]

        (expect (= "probe interrupted while running" message))
        (expect (= [:start :terminal] (mapv :phase @events)))
        (expect (true? (:failed (second @events))))
        (expect (nil? (:cancelled (second @events))))))
  ;; Log triage 2026-11-22: a stopped `_shell-wait` logged a warning that ended in
  ;; `handling: ` with no text, because an interrupt has no message.
  (it "logs an interrupted call below the problem levels and names the exception"
      (let [sym
            (extension/symbol #'activity-interrupt-probe
                              {:tag :observation
                               :on-error-fn (fn [_err _env _f _args]
                                              {:result (extension/success {:result nil})})})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            {:keys [signals]}
            (tel/with-signals (extension/invoke-symbol-wrapper ext sym [{}] {}))

            handled
            (first (filter #(= ::extension/on-error-fn (:id %)) signals))]

        (expect (= :info (:level handled)))
        (expect (str/ends-with? (:msg_ handled) "handling: java.lang.InterruptedException"))))
  ;; Regression, issue td-e72bfd: the generic live ticker truncated a path at 64
  ;; characters before the width-aware Activity row could use available columns.
  (it "preserves the primary path until the bounded Activity event boundary"
      (let [events
            (atom [])

            path
            (str "/Users/example/workspace/vis/apps/vis-tui/"
                 "src/com/example/a_long_but_visible_file.clj")

            sym
            (extension/symbol #'activity-success-probe {:tag :mutation :presenter :patch})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}]

        (binding [extension/*tool-event-sink* #(swap! events conj %)]
          (extension/invoke-symbol-wrapper ext sym [path] {}))
        (expect (= path (:label (first @events))))))
  ;; Regression, T120: a tool's live label carried the absolute home path, so every
  ;; Activity row opened with the same long `/Users/<name>/` prefix nobody can read past.
  (it "renders a label's home directory as `~/`, the spelling every other surface uses"
      (let [events
            (atom [])

            path
            (str (System/getProperty "user.home") "/vis/src/com/example/probe.clj")

            sym
            (extension/symbol #'activity-success-probe {:tag :mutation :presenter :patch})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}]

        (binding [extension/*tool-event-sink* #(swap! events conj %)]
          (extension/invoke-symbol-wrapper ext sym [path] {}))
        (expect (= "~/vis/src/com/example/probe.clj" (:label (first @events))))))
  ;; Issue #291: tool arguments arrive from the sandbox as parsed JSON, so a leading
  ;; options map is labeled by its JSON key names, the one spelling that exists there.
  (it "labels a leading options map by its JSON key name"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-success-probe {:tag :observation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}]

        (binding [extension/*tool-event-sink* #(swap! events conj %)]
          (extension/invoke-symbol-wrapper ext sym [{"query" "reasoning" "paths" ["src"]}] {}))
        (expect (= "reasoning" (:label (first @events))))))
  (it "captures diff metadata before returning only the public value"
      (let [events
            (atom [])

            sym
            (extension/symbol #'activity-diff-probe {:tag :mutation})

            ext
            {:ext/name "test.activity" :ext/engine {:ext.engine/symbols [sym]}}

            result
            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (extension/invoke-symbol-wrapper ext sym [{}] {}))

            evidence
            (first (:diff-evidence (second @events)))]

        (expect (= "patched fixture.clj" result))
        (expect (= :diff (:kind evidence)))
        (expect (= "fixture.clj" (:text evidence)))
        (expect (= [:hunk :deletion :addition] (mapv :kind (:lines evidence)))))))

(defdescribe extension-registry-order-test
             (it "installs extensions in the one explicit registry order"
                 (let [exts
                       (mapv (fn [i]
                               {:ext/name (str "extension-" i)})
                             (range 16))

                       installed
                       (atom [])

                       environment
                       ::environment]

                   (with-redefs [extension/registered-extensions (constantly exts)]
                     (expect (= environment
                                (extension/register-extensions! environment
                                                                (fn [_ ext]
                                                                  (swap! installed conj ext))))))
                   (expect (= exts @installed)))))

(defdescribe compact-arity-errors-test
             "The existing error hook keeps public arity errors separate from diagnostic traces."
             (let [entry
                   {:ext.symbol/symbol 'arity_probe
                    :ext.symbol/tag :observation
                    :ext.symbol/fn (fn [arg]
                                     (extension/success {:result arg}))}

                   ext
                   {:ext/name "arity-probe"}]

               (it "uses the declared name even without a custom error hook, retaining the trace"
                   (let [err (try (extension/invoke-symbol-wrapper ext entry [] {})
                                  (catch clojure.lang.ExceptionInfo e e))]
                     (expect (= "arity_probe: wrong number of arguments; see doc(\"arity_probe\")."
                                (ex-message err)))
                     (expect (= :vis/tool-failure (:type (ex-data err))))
                     (expect (re-find #"ArityException" (get-in (ex-data err) [:error :trace])))))
               (it "does not replace a custom hook's successful recovery"
                   (expect (= "recovered"
                              (extension/invoke-symbol-wrapper
                                ext
                                (assoc entry
                                  :ext.symbol/on-error-fn (fn [& _]
                                                            {:result (extension/success
                                                                       {:result "recovered"})}))
                                []
                                {}))))))

(defdescribe
  extension-call-parks-execution-test
  ;; Issue #187: ordinary extension calls, not only views, own their lifetime.
  (it
    "parks observed and raw calls, then resets the full five-minute budget"
    (doseq [raw?
            [false true]

            observed?
            [false true]]

      (let [clock
            (atom 299000)

            {:keys [deadline park]}
            (rt/parkable-wall 0 300000)

            entry
            {:ext.symbol/symbol 'pause
             :ext.symbol/tag :observation
             :ext.symbol/raw? raw?
             :ext.symbol/fn (fn []
                              (expect (nil? @deadline))
                              (reset! clock 900000)
                              (if raw? :done (extension/success {:result :done})))}

            ext
            {:ext/name "test.watchdog" :ext/engine {:ext.engine/symbols [entry]}}

            invoke
            (get (extension/wrap-extension ext {}) 'pause)]

        (with-redefs [util/now-ms (fn ^long []
                                    (long @clock))]
          (binding [rt/*blocking-wall-park* park
                    extension/*tool-event-sink* (when observed?
                                                  (fn [_]))]

            (expect (= :done (invoke)))))
        (expect (= 1200000 @deadline)))))
  (it "parks direct observed invocations as well as installed symbols"
      (let [{:keys [deadline park]}
            (rt/parkable-wall 0 300000)

            entry
            {:ext.symbol/symbol 'pause
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn []
                              (expect (nil? @deadline))
                              (extension/success {:result :done}))}]

        (with-redefs [util/now-ms (fn ^long []
                                    900000)]
          (binding [rt/*blocking-wall-park* park]
            (expect (= :done
                       (extension/invoke-symbol-wrapper {:ext/name "test.watchdog"} entry [] {})))))
        (expect (= 1200000 @deadline))))
  (it
    "parks hooks and lifecycle observers through the final terminal"
    (let [{:keys [deadline park]}
          (rt/parkable-wall 0 300000)

          clock
          (atom 0)

          stages
          (atom [])

          stage!
          (fn [stage]
            (expect (nil? @deadline))
            (swap! stages conj stage)
            (swap! clock + 300000))

          entry
          {:ext.symbol/symbol 'pause
           :ext.symbol/tag :observation
           :ext.symbol/before-fn (fn [& _]
                                   (stage! :before)
                                   {})
           :ext.symbol/fn (fn []
                            (stage! :call)
                            (extension/success {:result :done}))
           :ext.symbol/after-fn (fn [& _]
                                  (stage! :after)
                                  {})}]

      (with-redefs [util/now-ms (fn ^long []
                                  (long @clock))]
        (binding [rt/*blocking-wall-park* park
                  extension/*tool-event-sink* (fn [_]
                                                (stage! :event))]

          (expect (= :done
                     (extension/invoke-symbol-wrapper {:ext/name "test.watchdog"} entry [] {})))))
      (expect (= [:event :before :call :after :event] @stages))
      (expect (= 1800000 @deadline))))
  (it "resets after observed and raw invocation errors without swallowing them"
      (doseq [raw?
              [false true]

              observed?
              [false true]]

        (let [{:keys [deadline park]}
              (rt/parkable-wall 0 300000)

              entry
              {:ext.symbol/symbol 'pause
               :ext.symbol/tag :observation
               :ext.symbol/raw? raw?
               :ext.symbol/fn (fn []
                                (expect (nil? @deadline))
                                (throw (ex-info "extension failed" {})))}

              ext
              {:ext/name "test.watchdog" :ext/engine {:ext.engine/symbols [entry]}}

              invoke
              (get (extension/wrap-extension ext {}) 'pause)]

          (with-redefs [util/now-ms (fn ^long []
                                      900000)]
            (binding [rt/*blocking-wall-park* park
                      extension/*tool-event-sink* (when observed?
                                                    (fn [_]))]

              (expect (some? (try (invoke) nil (catch Exception e e))))))
          (expect (= 1200000 @deadline)))))
  (it "keeps error recovery inside the parked invocation"
      (let [{:keys [deadline park]}
            (rt/parkable-wall 0 300000)

            entry
            {:ext.symbol/symbol 'pause
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn []
                              (throw (ex-info "extension failed" {})))
             :ext.symbol/on-error-fn (fn [& _]
                                       (expect (nil? @deadline))
                                       {:result (extension/success {:result :recovered})})}]

        (with-redefs [util/now-ms (fn ^long []
                                    900000)]
          (binding [rt/*blocking-wall-park* park]
            (expect (= :recovered
                       (extension/invoke-symbol-wrapper {:ext/name "test.watchdog"} entry [] {})))))
        (expect (= 1200000 @deadline))))
  (it "does not restore the clock when a nested tool returns to its caller"
      (let [{:keys [deadline park]}
            (rt/parkable-wall 0 300000)

            ext
            {:ext/name "test.watchdog"}

            inner
            {:ext.symbol/symbol 'inner
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn []
                              (extension/success {:result :done}))}

            outer
            {:ext.symbol/symbol 'outer
             :ext.symbol/tag :observation
             :ext.symbol/fn (fn []
                              (expect (= :done (extension/invoke-symbol-wrapper ext inner [] {})))
                              (expect (nil? @deadline))
                              (extension/success {:result :done}))}]

        (with-redefs [util/now-ms (fn ^long []
                                    900000)]
          (binding [rt/*blocking-wall-park* park]
            (expect (= :done (extension/invoke-symbol-wrapper ext outer [] {})))))
        (expect (= 1200000 @deadline))))
  (it "does not park or reset the clock when merely installing data symbols"
      (let [{:keys [deadline park]} (rt/parkable-wall 0 300000)]
        (binding [rt/*blocking-wall-park* park]
          (expect (= {'value 42}
                     (extension/wrap-extension {:ext/name "test.watchdog"
                                                :ext/engine {:ext.engine/symbols
                                                             [{:ext.symbol/symbol 'value
                                                               :ext.symbol/val 42}]}}
                                               {}))))
        (expect (= 300000 @deadline)))))

(defdescribe
  symbol-binding-test
  (it "names each symbol as py3 binds it"
      (expect (= 'gh/runs (extension/symbol-binding {:ext/engine {:ext.engine/alias 'gh}} 'runs)))
      (expect (= 'spel.reserve
                 (extension/symbol-binding {:ext/engine {:ext.engine/alias 'spel
                                                         :ext.engine/exact-symbol-names? true}}
                                           'spel.reserve)))
      (expect (= 'cat (extension/symbol-binding {:ext/engine {}} 'cat)))))

(defdescribe slash-saveable-contract-test
             ;; Regression for #360: a slash declaration says whether a client saves it as a prompt.
             (it "accepts a boolean saveable flag and refuses other values"
                 (let [slash {:slash/name "keep"
                              :slash/run-fn (fn [_]
                                              {:slash/status :ok})}]
                   (expect (true? (#'extension/slash? slash)))
                   (expect (true? (#'extension/slash? (assoc slash :slash/saveable? true))))
                   (expect (true? (#'extension/slash? (assoc slash :slash/saveable? false))))
                   (expect (false? (#'extension/slash? (assoc slash :slash/saveable? "yes")))))))

(defdescribe
  observe-host-call-test
  "A change through the extension host door has its own Activity (#405)."
  (let [observe (fn [failure thunk]
                  (let [events (atom [])
                        value (try (binding [extension/*tool-event-sink* #(swap! events conj %)]
                                     (extension/observe-host-call "test.host"
                                                                  :vis.sessions.create
                                                                  "Create session"
                                                                  false
                                                                  failure
                                                                  thunk))
                                   (catch Throwable t (ex-message t)))]

                    [value @events]))]
    (it "only runs the call without an Activity sink"
        (expect (= :answer
                   (extension/observe-host-call "test.host"
                                                :vis.sessions.create
                                                "Create session"
                                                false
                                                (constantly nil)
                                                (constantly :answer)))))
    (it "records an end-only start and a success"
        (let [[value events] (observe (constantly nil) (constantly {:status 201}))]
          (expect (= {:status 201} value))
          (expect (= [:start :terminal] (mapv :phase events)))
          (expect (= "Create session" (:label (first events))))
          (expect (false? (:show-start (first events))))
          (expect (= "test.host" (:extension (first events))))
          (expect (nil? (:failed (second events))))))
    (it "records a refused answer as a failure and returns the answer"
        (let [[value events] (observe (constantly "Not yours") (constantly {:status 403}))]
          (expect (= {:status 403} value))
          (expect (true? (:failed (second events))))))
    (it "records a thrown error as a failure and throws it again"
        (let [[value events] (observe (constantly nil) #(throw (ex-info "No gateway" {})))]
          (expect (= "No gateway" value))
          (expect (= [:start :terminal] (mapv :phase events)))
          (expect (true? (:failed (second events))))))))

;; Regression: the live ticker printed an Activity label after `Vis is` without a
;; change, so a tool showed `Vis is Sign in to GitHub`.
(defdescribe
  activity-label-ticker-test
  (it "puts the label's verb in its -ing form for the live ticker"
      (let [contract
            (extension/symbol-contract
              #:ext.symbol{:fn sample-channel-fn :doc "Sign in." :tag :external :arglists '([])}
              "gh.login")

            entry
            (extension/python-symbol-entry
              'gh.login
              {"contract" contract
               "tag" "external"
               "doc" "Sign in."
               "params" []
               "activity" {"presenter" "generic" "label" "Sign in to GitHub" "show_start" true}}
              (constantly nil))]

        (expect (= "signing in to GitHub" ((:ext.symbol/ticker-fn entry) {} []))))))
